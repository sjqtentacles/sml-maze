(* maze.sml — seeded maze generation and solving

   Representation: two boolean arrays, openE and openS, each of size rows*cols.
   openE.(r*cols+c) = true means there is a passage east from (r,c) to (r,c+1).
   openS.(r*cols+c) = true means there is a passage south from (r,c) to (r+1,c).

   Seeded RNG: a simple LCG (a=1664525, c=1013904223, m=2^32) giving
   deterministic shuffling independent of external state.
*)

structure Maze :> MAZE =
struct

  exception Dimensions

  type maze =
    { rows  : int
    , cols  : int
    , openE : bool array
    , openS : bool array
    }

  fun rows (m : maze) = #rows m
  fun cols (m : maze) = #cols m

  fun idx m r c = r * #cols m + c
  fun inBounds (m : maze) r c =
    r >= 0 andalso r < #rows m andalso c >= 0 andalso c < #cols m
  (* the flat index of an off-grid cell can be that of another, valid cell *)
  fun lookup m arr r c =
    if inBounds m r c then Array.sub (arr, idx m r c) else raise Subscript
  fun openEast  (m : maze) r c = lookup m (#openE m) r c
  fun openSouth (m : maze) r c = lookup m (#openS m) r c

  (* Simple LCG RNG state ref: returns next int in [0, 2^31) *)
  fun makeLcg seed =
    (* Xorshift32 — much better distribution than LCG for small mod.
       Word32 explicitly: the default Word is 32-bit under MLton but 63-bit
       under Poly/ML, which would give different sequences per compiler. *)
    let val state = ref (if seed = 0 then 0w2463534242 : Word32.word
                         else Word32.fromInt (seed mod 0x7FFFFFFF + 1))
        fun next () =
          let val s = !state
              val s = Word32.xorb (s, Word32.<< (s, 0w13))
              val s = Word32.xorb (s, Word32.>> (s, 0w17))
              val s = Word32.xorb (s, Word32.<< (s, 0w5))
              val () = state := s
          in Word32.toInt (Word32.andb (s, 0w2147483647)) end
    in next end

  (* Fisher-Yates shuffle *)
  fun shuffle rng arr =
    let val n = Array.length arr
        val () = List.app (fn i =>
          let val j = i + (rng () mod (n - i))
              val tmp = Array.sub (arr, i)
              val () = Array.update (arr, i, Array.sub (arr, j))
              val () = Array.update (arr, j, tmp)
          in () end) (List.tabulate (Int.max (n - 1, 0), fn i => i))
    in arr end

  fun emptyMaze r c =
    if r < 1 orelse c < 1 then raise Dimensions else
    { rows = r, cols = c
    , openE = Array.array (r * c, false)
    , openS = Array.array (r * c, false)
    }

  fun setE (m : maze) r c v = Array.update (#openE m, idx m r c, v)
  fun setS (m : maze) r c v = Array.update (#openS m, idx m r c, v)

  (* ---- DFS (recursive backtracker) ---- *)
  fun generateDFS rows cols seed =
    let
      val rng = makeLcg seed
      val m = emptyMaze rows cols
      val visited = Array.array (rows * cols, false)
      fun visit r c =
        let val () = Array.update (visited, idx m r c, true)
            val dirs = shuffle rng (Array.fromList [(0,1),(0,~1),(1,0),(~1,0)])
        in  Array.app (fn (dr, dc) =>
              let val nr = r + dr  val nc = c + dc
              in  if nr >= 0 andalso nr < rows andalso
                     nc >= 0 andalso nc < cols andalso
                     not (Array.sub (visited, idx m nr nc))
                  then (
                    (* Remove wall *)
                    if dr = 0 then (if dc = 1 then setE m r c true
                                    else setE m nr nc true)
                    else (if dr = 1 then setS m r c true
                          else setS m nr nc true) ;
                    visit nr nc
                  ) else ()
              end) dirs
        end
      val () = visit 0 0
    in m end

  (* ---- Prim's ---- *)
  fun generatePrim rows cols seed =
    let
      val rng = makeLcg seed
      val m = emptyMaze rows cols
      val inMaze = Array.array (rows * cols, false)
      val frontier = ref []
      fun addFrontier r c =
        List.app (fn (dr,dc) =>
          let val nr = r+dr  val nc = c+dc
          in  if nr >= 0 andalso nr < rows andalso nc >= 0 andalso nc < cols andalso
                 not (Array.sub (inMaze, idx m nr nc))
              then frontier := (r,c,nr,nc) :: !frontier
              else ()
          end) [(0,1),(0,~1),(1,0),(~1,0)]
      fun add r c =
        ( Array.update (inMaze, idx m r c, true) ; addFrontier r c )
      val () = add 0 0
      fun step () =
        if null (!frontier) then ()
        else
          let
            val n = List.length (!frontier)
            val pick = rng () mod n
            val (fr, fc, tr, tc) = List.nth (!frontier, pick)
            val () = frontier := List.filter (fn x => x <> (fr,fc,tr,tc)) (!frontier)
          in
            if Array.sub (inMaze, idx m tr tc) then step ()
            else (
              if fr = tr then (if fc < tc then setE m fr fc true
                               else setE m tr tc true)
              else (if fr < tr then setS m fr fc true
                    else setS m tr tc true) ;
              add tr tc ;
              step ()
            )
          end
      val () = step ()
    in m end

  (* ---- Kruskal's (union-find) ---- *)
  fun generateKruskal rows cols seed =
    let
      val rng = makeLcg seed
      val m = emptyMaze rows cols
      val parent = Array.tabulate (rows * cols, fn i => i)
      fun find x =
        if Array.sub (parent, x) = x then x
        else let val r = find (Array.sub (parent, x))
             in Array.update (parent, x, r) ; r end
      fun union x y =
        let val px = find x  val py = find y
        in  if px = py then false
            else (Array.update (parent, px, py) ; true)
        end
      (* All walls *)
      val walls = ref []
      val () = List.app (fn r =>
        List.app (fn c =>
          ( if c+1 < cols then walls := (r,c,r,c+1) :: !walls else () ;
            if r+1 < rows then walls := (r,c,r+1,c) :: !walls else () ))
          (List.tabulate (cols, fn i => i)))
        (List.tabulate (rows, fn i => i))
      val arr = Array.fromList (!walls)
      val shuffled = shuffle rng arr
      val () = Array.app (fn (r1,c1,r2,c2) =>
        if union (idx m r1 c1) (idx m r2 c2) then (
          if r1 = r2 then setE m r1 (Int.min (c1,c2)) true
          else setS m (Int.min (r1,r2)) c1 true
        ) else ()) shuffled
    in m end

  (* ---- Wilson's loop-erased random walk ---- *)
  (* Implementation: iterative random walk with loop erasure via "next" array.
     next.(i) = the index we chose to walk to from cell i.
     When we re-visit a cell, we overwrite next.(i), which implicitly erases
     the loop (we just ignore the old tail). *)
  fun generateWilson rows cols seed =
    let
      val rng = makeLcg seed
      val m = emptyMaze rows cols
      val inMaze = Array.array (rows * cols, false)
      val () = Array.update (inMaze, 0, true)
      val total = rows * cols
      val inCount = ref 1
      fun randomNeighbour r c =
        let val dirs = [(0,1),(0,~1),(1,0),(~1,0)]
            fun try () =
              let val (dr,dc) = List.nth (dirs, rng () mod 4)
                  val nr = r+dr  val nc = c+dc
              in  if nr >= 0 andalso nr < rows andalso nc >= 0 andalso nc < cols
                  then (nr,nc)
                  else try ()
              end
        in try () end
      fun nextUnvisited () =
        let fun go i =
              if not (Array.sub (inMaze, i)) then i
              else go ((i+1) mod total)
        in go ((rng () mod total)) end
      fun addEdge i j =
        let val r1 = i div cols  val c1 = i mod cols
            val r2 = j div cols  val c2 = j mod cols
        in  if r1 = r2 then (if c1 < c2 then setE m r1 c1 true else setE m r2 c2 true)
            else (if r1 < r2 then setS m r1 c1 true else setS m r2 c2 true) end
      fun walkFrom si =
        let
          val next = Array.array (total, ~1)   (* fresh per walk *)
          fun phase1 cur =
            if Array.sub (inMaze, cur) then ()
            else
              let val (nr,nc) = randomNeighbour (cur div cols) (cur mod cols)
                  val ni = nr*cols+nc
                  val () = Array.update (next, cur, ni)
              in  phase1 ni end
          val () = phase1 si
          fun phase2 p =
            if Array.sub (inMaze, p) then ()
            else
              let val ni = Array.sub (next, p)
                  val () = addEdge p ni
                  val () = Array.update (inMaze, p, true)
                  val () = inCount := !inCount + 1
              in  phase2 ni end
          val () = phase2 si
        in () end
      fun generate () =
        if !inCount >= total then ()
        else ( walkFrom (nextUnvisited ()) ; generate () )
      val () = generate ()
    in m end

  (* ---- Edge count ---- *)
  fun edgeCount (m : maze) =
    let val r = rows m  val c = cols m
        fun countArr arr = Array.foldl (fn (v, acc) => if v then acc+1 else acc) 0 arr
    in countArr (#openE m) + countArr (#openS m) end

  (* ---- Connected ---- *)
  fun connected (m : maze) r1 c1 r2 c2 =
    if not (inBounds m r1 c1 andalso inBounds m r2 c2) then false
    else if r1 = r2 then
      if c1 + 1 = c2 then openEast m r1 c1
      else if c2 + 1 = c1 then openEast m r2 c2
      else false
    else if c1 = c2 then
      if r1 + 1 = r2 then openSouth m r1 c1
      else if r2 + 1 = r1 then openSouth m r2 c2
      else false
    else false

  (* ---- BFS solve ---- *)
  fun solveBFS (m : maze) =
    let
      val r = rows m  val c = cols m
      val visited = Array.array (r * c, false)
      val prev = Array.array (r * c, (~1,~1))
      val queue = ref [(0,0)]
      val () = Array.update (visited, 0, true)
      val goal = (r-1, c-1)
      fun bfs () =
        case !queue of
          [] => ()
        | ((cr,cc)::rest) =>
            ( queue := rest ;
              if (cr,cc) = goal then ()
              else (
                List.app (fn (nr,nc) =>
                  if nr >= 0 andalso nr < r andalso nc >= 0 andalso nc < c andalso
                     not (Array.sub (visited, nr*c+nc)) andalso
                     connected m cr cc nr nc
                  then ( Array.update (visited, nr*c+nc, true) ;
                         Array.update (prev, nr*c+nc, (cr,cc)) ;
                         queue := !queue @ [(nr,nc)] )
                  else ()) [(cr,cc+1),(cr,cc-1),(cr+1,cc),(cr-1,cc)] ;
                bfs () ) )
      val () = bfs ()
      fun buildPath r2 c2 acc =
        if (r2,c2) = (~1,~1) then acc
        else let val (pr,pc) = Array.sub (prev, r2*c+c2)
             in  buildPath pr pc ((r2,c2)::acc) end
    in buildPath (r-1) (c-1) [] end

  (* ---- DFS solve ---- *)
  fun solveDFS (m : maze) =
    let
      val r = rows m  val c = cols m
      val visited = Array.array (r * c, false)
      val goal = (r-1, c-1)
      fun dfs cr cc =
        if (cr,cc) = goal then SOME [(cr,cc)]
        else
          ( Array.update (visited, cr*c+cc, true) ;
            let val ms = [(cr,cc+1),(cr,cc-1),(cr+1,cc),(cr-1,cc)]
                fun try [] = NONE
                  | try ((nr,nc)::rest) =
                      if nr >= 0 andalso nr < r andalso nc >= 0 andalso nc < c andalso
                         not (Array.sub (visited, nr*c+nc)) andalso
                         connected m cr cc nr nc
                      then case dfs nr nc of
                             SOME path => SOME ((cr,cc) :: path)
                           | NONE => try rest
                      else try rest
            in try ms end )
    in case dfs 0 0 of SOME p => p | NONE => [] end

  (* ---- ASCII render ---- *)
  fun toAscii (m : maze) =
    let
      val r = rows m  val c = cols m
      (* Each cell = 1 char; walls between = chars *)
      (* Top border *)
      val top = "#" ^ String.concat (List.tabulate (c, fn _ => "##")) ^ "\n"
      fun cellRow cr =
        let
          val left = "#"
          fun cell cc =
            " " ^ (if cc+1 < c andalso openEast m cr cc then " " else "#")
          val line = left ^ String.concat (List.tabulate (c, fn cc => cell cc))
        in line ^ "\n" end
      fun wallRow cr =
        let
          fun seg cc =
            (if openSouth m cr cc then " " else "#") ^ "#"
          val line = "#" ^ String.concat (List.tabulate (c, fn cc => seg cc))
        in line ^ "\n" end
      val body = String.concat (List.concat (List.tabulate (r, fn cr =>
        [cellRow cr] @
        (if cr + 1 < r then [wallRow cr] else []))))
      val bottom = "#" ^ String.concat (List.tabulate (c, fn _ => "##")) ^ "\n"
    in top ^ body ^ bottom end

end

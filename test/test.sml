(* test.sml — tests for sml-maze *)
structure Tests =
struct
  open Harness

  fun runAll () =
    let
      val () = section "DFS generation invariants"
      val m4 = Maze.generateDFS 4 4 42
      val () = checkInt "rows=4" (4, Maze.rows m4)
      val () = checkInt "cols=4" (4, Maze.cols m4)
      (* Perfect maze = spanning tree: rows*cols-1 = 15 edges *)
      val () = checkInt "edge count = rows*cols-1" (15, Maze.edgeCount m4)

      val () = section "DFS solve"
      val path = Maze.solveBFS m4
      val () = check "path starts at (0,0)" (hd path = (0,0))
      val () = check "path ends at (3,3)" (List.last path = (3,3))
      val () = check "path is connected" (
        let fun pairs [] = true
              | pairs [_] = true
              | pairs ((r1,c1)::(r2,c2)::rest) =
                  Maze.connected m4 r1 c1 r2 c2 andalso pairs ((r2,c2)::rest)
        in pairs path end)

      val () = section "Prim generation"
      val mp = Maze.generatePrim 5 6 7
      val () = checkInt "Prim edges=29" (29, Maze.edgeCount mp)
      val () = check "Prim BFS path exists" (not (null (Maze.solveBFS mp)))

      val () = section "Kruskal generation"
      val mk = Maze.generateKruskal 3 3 99
      val () = checkInt "Kruskal edges=8" (8, Maze.edgeCount mk)

      val () = section "Wilson generation"
      val mw = Maze.generateWilson 4 4 1
      val () = checkInt "Wilson edges=15" (15, Maze.edgeCount mw)

      val () = section "DFS solve"
      val path2 = Maze.solveDFS m4
      val () = check "DFS path starts (0,0)" (hd path2 = (0,0))
      val () = check "DFS path ends (3,3)" (List.last path2 = (3,3))

      val () = section "toAscii"
      val str = Maze.toAscii m4
      val () = check "toAscii non-empty" (String.size str > 0)
      val () = check "toAscii contains #" (String.isSubstring "#" str)

      val generators =
        [ ("DFS", Maze.generateDFS), ("Prim", Maze.generatePrim)
        , ("Kruskal", Maze.generateKruskal), ("Wilson", Maze.generateWilson) ]

      val () = section "1x1 maze"
      val () = List.app (fn (name, gen) =>
        check (name ^ " 1x1")
          (let val m = gen 1 1 7
           in Maze.edgeCount m = 0 andalso Maze.solveBFS m = [(0,0)] end
           handle _ => false)) generators

      val () = section "openEast/openSouth/connected off the grid"
      val m2 = Maze.generateDFS 2 2 1
      fun subscript f = (ignore (f ()); false) handle Subscript => true
      val () = check "openEast (1,0)" (Maze.openEast m2 1 0)
      val () = check "openEast column = cols" (subscript (fn () => Maze.openEast m2 0 2))
      val () = check "openSouth column = cols" (subscript (fn () => Maze.openSouth m2 0 2))
      val () = check "openEast column = -1" (subscript (fn () => Maze.openEast m2 1 ~1))
      val () = check "openSouth row = rows" (subscript (fn () => Maze.openSouth m2 2 0))
      val () = check "connected off grid is false"
        (not (Maze.connected m2 0 2 0 3) andalso not (Maze.connected m2 5 5 5 6)
         andalso not (Maze.connected m2 1 1 1 2))

      val () = section "invalid dimensions"
      val () = List.app (fn (name, gen) =>
        List.app (fn (r, c) =>
          check (name ^ " " ^ Int.toString r ^ "x" ^ Int.toString c)
            ((ignore (gen r c 1); false)
             handle Maze.Dimensions => true | _ => false))
          [(0,0), (0,3), (3,0), (~1,3), (3,~1), (~2,~3)]) generators
    in
      Harness.run ()
    end

  val run = runAll
end

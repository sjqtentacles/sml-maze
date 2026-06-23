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
    in
      Harness.run ()
    end

  val run = runAll
end

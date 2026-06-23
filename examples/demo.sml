(* examples/demo.sml — sml-maze *)
val () =
  let
    val () = print "=== Maze (DFS generation, seed=42) ===\n"
    val m = Maze.generateDFS 7 15 42
    val () = print (Maze.toAscii m)
    val path = Maze.solveBFS m
    val () = print ("BFS solution length: " ^ Int.toString (List.length path) ^ " cells\n")
    val () = print "\n=== Kruskal maze 5x5 ===\n"
    val mk = Maze.generateKruskal 5 5 99
    val () = print (Maze.toAscii mk)
    val () = print ("Edges: " ^ Int.toString (Maze.edgeCount mk) ^ "\n")
  in () end

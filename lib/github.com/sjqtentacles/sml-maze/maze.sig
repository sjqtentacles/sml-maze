(* maze.sig — seeded deterministic maze generation and solving *)
signature MAZE =
sig
  (* A maze on a rows × cols grid.
     Cells are (row, col).  A wall exists between two adjacent cells unless
     that wall has been removed during generation.  Only cells with both
     row in [0,rows) and col in [0,cols) are valid. *)
  type maze

  (* Raised by every generator when rows < 1 or cols < 1. *)
  exception Dimensions

  (* --- Generation --- *)
  (* Recursive backtracker (DFS), seeded *)
  val generateDFS    : int -> int -> int -> maze   (* rows cols seed *)
  (* Prim's algorithm, seeded *)
  val generatePrim   : int -> int -> int -> maze
  (* Kruskal's algorithm (union-find), seeded *)
  val generateKruskal : int -> int -> int -> maze
  (* Wilson's loop-erased random walk, seeded *)
  val generateWilson  : int -> int -> int -> maze

  (* --- Accessors --- *)
  val rows  : maze -> int
  val cols  : maze -> int
  (* Is there a passage (no wall) from cell to its eastern/southern neighbour?
     Raises Subscript if the cell is off the grid. *)
  val openEast  : maze -> int -> int -> bool
  val openSouth : maze -> int -> int -> bool

  (* --- Solve --- *)
  (* BFS from (0,0) to (rows-1,cols-1); returns path as list of (row,col) *)
  val solveBFS : maze -> (int * int) list
  (* DFS solve *)
  val solveDFS : maze -> (int * int) list

  (* --- Invariants --- *)
  (* A perfect maze is a spanning tree: exactly rows*cols-1 edges *)
  val edgeCount : maze -> int
  (* Is (r1,c1)-(r2,c2) passable? False unless the cells are
     adjacent and both on the grid. *)
  val connected : maze -> int -> int -> int -> int -> bool

  (* --- Display --- *)
  val toAscii : maze -> string
end

# sml-maze

[![CI](https://github.com/sjqtentacles/sml-maze/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-maze/actions/workflows/ci.yml)

Pure Standard ML **maze generation and solving**: recursive-backtracker (DFS), Prim's, Kruskal's, and Wilson's loop-erased random walk, all seeded and deterministic; plus BFS/DFS solvers and ASCII rendering.

No dependencies. Byte-identical under **MLton** and **Poly/ML**.

## Running `make example` prints:

```
=== Maze (DFS generation, seed=42) ===
###############################
#   #   #   #         #   #   #
### # # # # ### ##### # # # # #
...
BFS solution length: 53 cells

=== Kruskal maze 5x5 ===
###########
#         #
...
Edges: 24
```

## API

```sml
exception Dimensions  (* raised by the generators if rows < 1 or cols < 1 *)
val generateDFS    : int -> int -> int -> maze   (* rows cols seed *)
val generatePrim   : int -> int -> int -> maze
val generateKruskal : int -> int -> int -> maze
val generateWilson  : int -> int -> int -> maze
val solveBFS       : maze -> (int * int) list
val solveDFS       : maze -> (int * int) list
val edgeCount      : maze -> int                 (* rows*cols-1 for perfect maze *)
val connected      : maze -> int -> int -> int -> int -> bool
val rows : maze -> int   val cols : maze -> int
val openEast  : maze -> int -> int -> bool
val openSouth : maze -> int -> int -> bool
val toAscii   : maze -> string
```

## Build & test

```sh
make test && make test-poly && make example
```

## Tests

**48 deterministic checks**: DFS spanning-tree invariant (edges=rows*cols-1), BFS path from (0,0) to (rows-1,cols-1) is valid and connected, Prim/Kruskal/Wilson edge counts, DFS solve, toAscii non-empty, 1x1 and invalid dimensions for all four generators, off-grid cells.

## License

MIT. See [LICENSE](LICENSE).

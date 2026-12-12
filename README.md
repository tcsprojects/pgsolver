PGSolver
========

A collection of tools for generating, manipulating and - most of all - solving parity games.

Version 5.0, Copyright (c) 2008-2026, BSD 3 LICENSE

It is developed and maintained by:
- (c) Oliver Friedmann, University of Munich (http://oliverfriedmann.com)
- (c) Martin Lange, University of Kassel (http://carrick.fmv.informatik.uni-kassel.de/~mlange/)

The manual [`doc/pgsolver.pdf`](https://github.com/tcsprojects/pgsolver/blob/master/doc/pgsolver.pdf)
describes the solvers, the game format, the tools and how to add your own
solvers and generators. This file is a short introduction.


## Installation

From opam:
```
opam install pgsolver
```

From the sources (needs OCaml >= 4.12 and the opam packages listed in
`pgsolver.opam`, which `opam install . --deps-only` installs):
```
dune build
dune install
```

Both install the program `pgsolver` and the tools listed below into the `bin`
directory of the current opam switch. Without installing, run them from the
source directory with `dune exec`, e.g. `dune exec pgsolver -- --help`, or call
them directly in `_build/default/src/apps/`, e.g.
`_build/default/src/apps/pgsolver/pgsolver.exe`.


## Quick start

A parity game in PGSolver's format (`game.gm`):
```
parity 4;
0 3 0 1,2 "a";
1 2 1 0,3 "b";
2 1 0 2 "c";
3 0 1 3 "d";
```
Solve it with Zielonka's recursive algorithm:
```
pgsolver -global recursive game.gm
```
```
Player 0 wins from nodes:
  {3}
with strategy
  []

Player 1 wins from nodes:
  {2, 1, 0}
with strategy
  [1->0]
```
Generate a game and solve it in one go:
```
pgsolver-generator -gen laddergame 100 | pgsolver -global recursive
```
or let `pgsolver` generate it itself:
```
pgsolver -gen laddergame "100" -global recursive
```


## Game format

```
parity <n>;
<node> <priority> <owner> <successor>,<successor>,... "<name>";
...
```
- `n` is the number of nodes; nodes are numbered `0` to `n-1`. The header
  line is optional, and the parser only uses `n` as a hint for the size of
  the game.
- The owner is `0` (player 0, also called Even) or `1` (player 1, Odd).
- Player 0 wins a play if the largest priority that occurs infinitely often
  is even, player 1 if it is odd.
- The name is optional. Every node needs at least one successor.
- An optional line `start <node>;` after the header names a start node for
  local solving.

See the manual for the full syntax.


## Running PGSolver

```
pgsolver [options] [game file]
```
reads the game from the file, or from standard input if none is given.
Frequently used options:

| Option | Meaning |
|---|---|
| `-global <solver>` | solve the whole game with `<solver>`, e.g. `recursive`, `prioprom`, `stratimprove`, `smallprog`, `fpiter` |
| `-local <solver> <node>` | solve only as much as needed for `<node>` (`stratimprloc2`, `stratimprlocal`, `modelchecker`) |
| `-x "<args>"` | arguments for the solver; `-x "--help"` lists them |
| `-gen <generator> "<args>"` | generate the game instead of reading it |
| `--verify` | check the computed solution |
| `--printsolonly` | print only the solution, in a parsable format |
| `-d <file>` | write the game with its solution to `<file>` in dot format (Graphviz) |
| `-v <level>` | verbosity from 0 (quiet) to 3 (debugging) |
| `--seed <n>` | seed the random number generator, for reproducible runs |
| `-dgo`, `-dsd`, `-dsg` | switch off parts of the preprocessing done before the solver runs: self-cycle optimisations, SCC decomposition, special games |

`pgsolver --help` lists all options, all solvers and all generators.

On large games the fastest solvers are usually `prioprom` (and its variants)
and `recursive`.


## Tools

| Program | Purpose |
|---|---|
| `pgsolver-generator` | benchmark games, e.g. `-gen randomgame 1000 1000 1 5`, `-gen jurdzinskigame 10 10`, `-gen towersofhanoi 6`; `--help` lists all |
| `pgsolver-stratimprgen` | lower-bound games for strategy improvement, e.g. `-pg friedmannsubexp 3` |
| `pgsolver-transformer` | transformations of games, e.g. `--alternating` |
| `pgsolver-obfuscator` | reorders the nodes and edges of a game |
| `pgsolver-compressor` | compresses the priorities or the nodes of a game |
| `pgsolver-combine` | combines several games into one |
| `pgsolver-benchmark` | runs several solvers on the same games and compares their times |

Each prints its options with `--help`. Generator arguments that start with `-`
are passed with `-x`, e.g. `pgsolver-generator -gen elevatorvergm -x "-u 5"`.

The source tree has further research tools in `src/apps/tools/` that are built
but not installed.


## Using PGSolver as a library

The dune library `pgsolver` contains the game data structure (module
`Paritygame`), the parser, all solvers and all generators, as submodules of
the module `Pgsolver` (since 5.0; before, they were top-level modules, so code
written for 4.x needs `open Pgsolver` or the `Pgsolver.` prefix). A program
that reads a game from standard input, solves it and prints the solution:
```ocaml
(* dune: (executable (name main) (libraries pgsolver)) *)
open Pgsolver
open Paritygame

let () =
  let game = Parsers.parse_parity_game stdin in
  let (solution, strategy) = Recursive.solve game in
  print_solution_strategy_parsable solution strategy
```
The library does not seed the random number generator itself; programs that
use randomised solvers or generators should call `Random.self_init` or
`Random.init`.


## Development

### Test

```
dune test
```
runs the regression suite (all solvers on fixed random and structured games,
cross-checked against each other and verified). `scripts/bench.sh OUT.tsv`
times all solvers on a fixed set of benchmark games.

### Manual

```
cd doc && pdflatex main && bibtex main && pdflatex main && pdflatex main && mv main.pdf pgsolver.pdf
```

### Release

1. Change version in `dune-project` (and `src/lib/paritygame/info.ml`,
   `doc/main.tex`, this file).
2. Update `CHANGES.md` and `doc/changelog.tex`; rebuild `doc/pgsolver.pdf`.
3. Run `dune build` and `dune test`.
4. Commit
```
  git status
  git add -A
  git commit -m "message"
  git tag v0.x [--force]
  git push origin master --tags [--force]
```
5. Release
```
  dune-release tag
  dune-release distrib
  dune-release publish
  dune-release opam pkg
  dune-release opam submit
```

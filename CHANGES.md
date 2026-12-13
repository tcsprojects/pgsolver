## v5.0

Performance:

- Parity games are stored as arrays (priority, owner, successors,
  predecessors, description), and node sets as sorted integer arrays. The
  attractor looks at each edge once.
- The `recursive` solver (Zielonka) runs in place on the game, marking
  subgames instead of copying them, and applies the universal
  preprocessing (SCC decomposition, special games) only to the input game.
  The old behaviour, preprocessing at every recursion level, is the solver
  option `-el` (`--everylevel`), e.g. `pgsolver -global recursive -x "-el"`.
- Players, nodes and node sets are compared as integers; there were
  polymorphic comparisons in all solvers. Strategy improvement uses its
  own integer-keyed graph and table modules.
- Removed several quadratic steps, e.g. in `subgame_by_node_filter` and in
  the single-player solver of the universal preprocessing.
- A faster game parser, which also accepts Windows line endings. Games are
  built from successor arrays, which are only sorted if necessary.
- `pgsolver` prints the winning regions with one write per region; before,
  every node was written and flushed separately, which took about a third
  of the running time on a random game with 1,000,000 nodes.
- Universal preprocessing: the SCC decomposition works on integer arrays
  (same SCCs and order as before), subgames of SCCs are copied without
  sorting, and priority compression handles each distinct priority once.
- Games in which only one player has choices (in the universal
  preprocessing and in `--verify`) are solved by SCC refinement, close to
  linear time instead of quadratic: `recursive` solves modelcheckerladder
  with 200,000 nodes in 1.0 s and elevatorvergm 7 in 1.4 s instead of
  timing out after 30 s. The winning regions are the same as before, but
  the strategies in such games can differ from those of 4.5.
- Examples: a random game with 1,000,000 nodes is parsed and solved by
  `recursive` in 5.0 s instead of 13.8 s; `stratimprove` on road5 takes
  0.7 s instead of 5.8 s, `policyiter` on clique300 0.2 s instead of
  3.3 s, `bigstep` on ladder10k 4.6 s instead of 12.2 s.
- `optstratimprov` keeps its candidates in a priority queue instead of
  rescanning all nodes at every step, and no longer copies estimation
  vectors per edge (ladder10k 22 s -> 0.2 s, rg2k 11.9 s -> 0.6 s).
  `stratimprloc2` and `stratimprlocal` compare path valuations from the most
  relevant node down and stop at the first difference (`stratimprloc2`
  ladder10k 10.9 s -> 0.2 s; `stratimprlocal` ladder2k > 60 s -> 8 s).
  These three solvers return the same solutions as before.

Changes for users of the library:

- **The library is wrapped**: its modules are now submodules of `Pgsolver`,
  e.g. `Pgsolver.Paritygame` and `Pgsolver.Parsers` instead of `Paritygame`
  and `Parsers`. Code that uses the library needs `open Pgsolver` at the top
  of each file, or the `Pgsolver.` prefix. This avoids clashes of generic
  module names such as `Info`, `Basics` or `Parsers` with other libraries.
- `Paritygame.player` is `private int`.
- New functions on games: `pg_succ_count`, `pg_pred_count`, `pg_iter_succ`,
  `pg_iter_pred`, `pg_fold_succ`, `pg_fold_pred`, `pg_exists_succ`,
  `pg_forall_succ`, `pg_has_edge`, `pg_pack`, `pg_init_arrays`; the module
  `Paritygame.NodeQueue`; `ns_random` for a random element of a node set.
  `ns_some` now returns a fixed element instead of a random one.
- `dynamic_paritygame` uses `Pgdyngraph.DynamicGraph`, which has the same
  interface as tcs-lib's `Tcsgraph.DynamicGraph`.
- Generators raise `Generatorregistry.Invalid_arguments` on wrong arguments
  instead of exiting the program.
- The library no longer seeds the random number generator; programs using
  it must call `Random.self_init` or `Random.init` themselves.

Bug fixes (all present in 4.5):

- `smallprog` returned wrong winning regions and `succinctsmallprog` failed
  with `Invalid_argument("Array.make")` on games in which every priority is
  0, when run without the universal preprocessing.
- `policyiter -sirr` (round robin) did not terminate on games in which
  player 0 owns no node; the same for its lower-bound variant.

Other changes:

- The solver `viasat` is renamed to `smallprogsat` (short name `sps`,
  before `vs`), in line with `stratimprsat`.
- Games are written with the number of nodes in the header (`parity n;`
  for nodes 0 to n-1), as the manual has said since 4.0; before, the tools
  wrote the largest node identifier. The same for the `paritysol` header of
  solutions. The parser only uses the number as a hint, so files of either
  kind are read correctly.
- PGSolver requires OCaml 4.12 or newer; it is tested with 4.12, 4.14
  and 5.x.
- `opam install pgsolver` and `dune install` install the programs
  `pgsolver`, `pgsolver-generator`, `pgsolver-stratimprgen`,
  `pgsolver-transformer`, `pgsolver-obfuscator`, `pgsolver-compressor`,
  `pgsolver-combine` and `pgsolver-benchmark` (until 4.5 only the library was
  installed). The manual uses these names.
- `pgsolver-generator -x "<args>"` passes arguments that start with `-` to the
  generator, e.g. `-gen elevatorvergm -x "-u 5"`.
- `pgsolver -pg` without a solver prints the game instead of failing.
- The README explains installation, usage, the game format and the tools.
- `pgsolver` and `generator` have the option `--seed <n>` for reproducible
  runs.
- A regression test suite: `dune test` runs every solver on random games
  and checks the results against each other and with the verifiers.
- Removed the old `*_aux.ml` programs, the unused `philosophers` generator
  and the dependency on `num`.
- The licence text in LICENSE.md and the manual is the BSD 3-Clause
  licence.


## v4.5

- The apps `generator` (parity game generators, e.g. `generator --generator
  recursiveladder 4`) and `stratimprgen` (lower-bound families for strategy
  improvement, e.g. `stratimprgen -pg friedmannsubexp 3`) are available again
  (Guillermo A. Perez).
- Fixed `Transformations.sort_game_by_prio`, which used its two index maps
  the wrong way round (since 2016): the returned game was not sorted by
  priority, and the returned maps pointed in the wrong direction. As a
  result, the `stratimprsat` solver aborted with "impossible: unsatisfiable"
  on many games (e.g. `laddergame` with n >= 3, Jurdzinski games) with every
  SAT solver, and `transformer --uniquizeprios` could change the parity of
  priorities.


## v4.4

- Change from OASIS to DUNE


## v4.3

Jun 3 2017      Oliver Friedmann
 - Use OASIS and OPAM instead of submodules and make

Aug 5 2016		Oliver Friedmann
 - Change Makefile to use Ocamlbuild instead

Jul 1 2016		Oliver Friedmann
 - Added unit tests

Jun 27 2016		Oliver Friedmann
 - Added support for generating MDP-like valuations

May 8 2014		Oliver Friedmann
 - Added tool for analyzing winning strategies

Sep 11 2013		Martin Lange
 - Added Fixpoint Iteration Algorithm

Aug 07 2013     Oliver Friedmann
 - Fixed a bug in the verification algorithm (thanks to Maks Verver for finding it!)

Jun 24 2013     Michael Falk
 - Added a new solver based on a reduction to mu-calculus model checking

Jun 6 2013      Martin Lange
 - Added a functor Build in src/paritygame/paritygame.ml which turns a datatype 
   for paritygame nodes into a function that creates a parity game from some
   initial node given functions that create the successors etc. of a node.
 - Added a new benchmark "langincl" formalising an inclusion problem between
   an NBA and a DBA as a solitaire game of index 3. See this for the use of the 
   functor Build.

Apr 26 2013     Oliver Friedmann
 - Added a parity game to abstract unique sink / grid unique sink orientations
   called "auso"

Oct 16 2012		Oliver Friedmann
 - You can now compile PGSolver with ocamlc; just create copies of all three
   (./, ./satsolvers, ./tcslib) "Config.default" and name them "Config"; set
   "COMPILE_WITH_OPT=NO"

May 17 2012		Oliver Friedmann
 - Added visualization scripts for strategy iteration
 - Changed the strategy iteration lower bound generators into one big generating tool

Apr 30 2012		Oliver Friedmann
 - Updated Generators
 - Added LP'fication tool
 - Added Improvement Arena tool

Feb 24 2012		Oliver Friedmann
 - Changed inclusion of config files
 - Renamed "Libversion" to "Libpgsolver"

May 08 2011		Oliver Friedmann
 - Added round-robin lower bound generator

Apr 28 2011		Martin Lange
 - Added smt-based solver

Jan 23 2011		Oliver Friedmann
 - Added lower bound generator for Fearnley's non-oblivious rule

Jan 05 2011		Oliver Friedmann
 - Solvers are now parameterized via the command line
 - All strategy improvement solvers are now seen as one solver
 
Dec 02 2010		Martin Lange
 - Added Genetic Solver

Nov 28 2010		Oliver Friedmann
 - Changed definition of partial solvers
 - Fixed minor bug in stratimprlocal

Feb 02 2010		Oliver Friedmann
 - Removed Recursive Preservation Algorithm (it was just experimental
   and didn't prove to be a real improvement...)
 - Removed Force Reach Algorithm (that was an experimental incomplete
   algorithm and it wasn't good either)

Jan 17 2010		Oliver Friedmann
 - New Generator Towers Of Hanoi
 - New Solver Strategy Iteration by Reduction to DPG
 - New Solver Vorobyov's Randomized Approach #1
 - New Solver Vorobyov's Randomized Approach #2
 - New Genuine Solver Local Strategy Improvement
 - Improved Solver Implementation Model Checker by Stevens / Stirling
 - Outsourced almost all utility functions and modules to TCSLib
 - Enabled Local Solving in PGSolver and Benchmark
 - Library Version of PGSolver
 
 
Mar 28 2009		Oliver Friedmann
 - Added GeneratorList containing a list of all generators; Makefile
   now automatically compiles these generators.
 - Added new generator expstratvoege which is a simplified version
   of expstratimpr enforcing exponential behaviour w.r.t. Voege and Puri.


Mar 27 2009		Martin Lange
 - Added .depend compilation
 - Added new elevator verification generator
 - Jurdzinski Generator is currently broken.


Mar 23 2009		Oliver Friedmann
 - Removed external solver for linear inequality systems. Created a
   very slow but exact solution for dpgs. Megiddo's algorithm for
   solving inequality systems should be implemented.
   Note: Exponential Strategy Improvement Examples also work with
   Puri's Algorithm.


Mar 22 2009		Oliver Friedmann
 - Added experimental solver using the standard reduction to DPG (experimental).
   It requires GLPK as well as OCAMLGLPK to be compiled into PGSolver.
   Unfortunately, floating point precision only suffices for very very very
   small games. Therefore, this algorithm is practically unusable in this
   context. One should implement another version relying on exact rational
   numbers; since GLPK is not able to exact parameters other than float,
   one has to implement a native linear inequality solver. Megiddo's
   algorithm should suffice.


Mar 20 2009		Oliver Friedmann
 - Improved Small Progress Measures Implementation: It now computes the SPM for both
   players simultaneously and checks after a number of steps if there is already a
   stable dominion and if so, the respective spms of the other player are marked as top.


Mar 17 2009		Oliver Friedmann
 - Enriched Arg2-Module s.t. sub-parsing is supported
 - Added support for generators in PGSolver; use LINKGENERATORS=YES in Config
   file to enable linking of generators into PGSolver

 
Mar 10 2009		Oliver Friedmann
 - Added SATSolversForOcaml/SatSolverMods which should be included in Makefiles using Sat Solvers
 - Added PGSolver/SolverList which should be included in Makefiles using Parity Game Solvers


Mar 08 2009		Oliver Friedmann
 - Renamed expstratimpr --> superpolystratimpr
 - Added new expstratimpr with linear number of edges


Mar 02 2009		Oliver Friedmann
 - Removed Benchmarks, Preciousgames, demos and satsolvers subdirectory
 - Outsourced satsolvers as separate package
 - Outsourced mlsolver as separate package
 - Added printing of parsable solution and strategy
 - Added parsing of parsable solution and strategy


Feb 26 2009		Oliver Friedmann
 - Moved global fixed point algorithm to temporary folder


Feb 25 2009		Oliver Friedmann
 - Added global fixed point algorithm; generated strategy is NOT correct ATM
 - Fixed Makefiles s.t. it really compiles without gcc


Feb 12 2009		Oliver Friedmann
 - Updated configuration files s.t. SATSolvers have to be configured only in the respective config file
 - Updated documentation as well


Feb 11 2009		Martin Lange
 - Added min-party / max-parity coversion
 - Node: jurdzinskigame generates min-parity games!


Jan 28 2009		Oliver Friedmann
 - Added strategy improvement SAT reduction


Jan 26 2009		Oliver Friedmann
 - Added install.txt
 - Updated documentation w.r.t. parser
 - Updated tools w.r.t. parser
 - Added Parserhelper.parse_from_channel: in_channel -> bool -> Paritygame.paritygame
   The second parameter enables / disables sanity checking
 - Parser: Removed parser routines from Paritygame.ml (and moved them to parser.mly)
 - Model Checker: Now it returns an underapproximation instead of a solution to the whole scc. Major speed up.


Jan 25 2009		Oliver Friedmann
 - Updated documentation: Model Checker Generator, Obfuscator
 - Added Model Checker worst-case generator
 - Obfuscator: Fixed edge obfuscation, New command line parameters.
 - Model Checker: A bit more output


Jan 24 2009		Oliver Friedmann
 - Documentation Update: Benchmarks, Developer's Guide


Jan 22 2009		Oliver Friedmann
 - Documentation Update: Combine Tool, Transformer, Benchmark Tool
 - Added Combine Tool
 - Added Transformations.combine_games: paritygame list -> paritygame
 - Tested compiling and integrating SAT solvers on a clean machine and it worked. It's a miracle!
 - Documentation Update: Installation, Compilation, Supported Sat Solvers, Parameters of PGSolver, Invocation Output, Specification, Compressor, Obfuscator


Jan 21 2009		Oliver Friedmann
 - Enhanced Clustered Random Generator
 - Renamed GameBased Algorithm to LocalModelChecker
 - Improved Attractor Computation


Jan 21 2009		Martin Lange
 - Added Clique Game


Jan 20 2009		Oliver Friedmann
 - Documentation Update: Updated intro, algorithms, License
 - Added version info (src/pgsolver/info.ml)
 - Updated tool and generator output


Jan 19 2009		Oliver Friedmann
 - Altered parser s.t. it reads both formats
 - Removed local config files from repository
 - Added changelog.txt, will be included in make package
 - Added Makefile commands
 	- satsolvers: Compiles Sat Solvers
 	- cleansat: Cleans Sat Solvers
 	- cleanall: Cleans everything and sat solvers
 - Modified Makefile commands
 	- all, pgsolver: Call now automatically satsolvers
 - Added Config.default and satsolvers/Config.default disabling by default
   all external sat solvers
 - Modified Makefile and satsolvers/Makefile s.t. Config.default is used iff
   Config is not existing
 - Updated make package. Includes default config files. Creates a pgsolver
   sub-directory. Tested it on a clean machine without any sat solver and
   it worked.
 - All tools, generators etc. should output the new format of parity games.
 - Removed useless generators: Centeredcycleinvariantdemo, Stratimprovelift,
   Succcollapse


Jan 16 2009		Martin Lange
 - Altered random generation: See src/tools/randomutils.ml
   val get_pairwise_different_from_range : int -> int -> int -> int list
 - Altered parser: Parity games now need to start with the line "parity n;"
   where n is supposed to be the heighest occurring node number. Increases
   parser performance.

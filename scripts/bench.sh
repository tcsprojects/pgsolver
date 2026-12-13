#!/bin/bash
# Benchmark the global solvers on a fixed set of games.
#
# usage: scripts/bench.sh [-t TIMEOUT] [-g GAMEDIR] [-s "SOLVERS"] OUT.tsv
#
# Games are generated into GAMEDIR (default: bench-games) on the first run and
# reused afterwards, so that runs of different builds see the same games
# (randomgame has no seed option yet). Each line of OUT.tsv is
#   game <TAB> solver <TAB> seconds | TO | ERR<rc>
# where the time includes parsing, the universal solver and --verify.

set -u
cd "$(dirname "$0")/.."
T=60; G=bench-games
SOLVERS="recursive bigstep dominiondec fpiter genetic guessstrategy modelchecker optstratimprov policyiter prioprom priopromdel priopromplus priopromrec smallprog stratimprdisc stratimprloc2 stratimprlocal stratimprove succinctsmallprog"
while getopts "t:g:s:" o; do
  case $o in t) T=$OPTARG;; g) G=$OPTARG;; s) SOLVERS=$OPTARG;; *) exit 2;; esac
done
shift $((OPTIND-1))
OUT=${1:?usage: scripts/bench.sh [-t TIMEOUT] [-g GAMEDIR] [-s SOLVERS] OUT.tsv}

dune build 2>/dev/null || { echo "build failed" >&2; exit 1; }
PG=_build/default/src/apps/pgsolver/pgsolver.exe
GEN=_build/default/src/apps/generators/generator.exe

now() { perl -MTime::HiRes=time -e 'printf "%.3f", time'; }
with_timeout() { perl -e 'alarm shift; exec @ARGV' "$@"; }

if [ ! -d "$G" ]; then
  mkdir -p "$G"
  while read -r name args; do
    $GEN -gen $args > "$G/$name.gm" || { echo "cannot generate $name" >&2; rm -f "$G/$name.gm"; }
  done <<'EOF'
clique300 cliquegame 300
elev5 elevatorvergm 5
hanoi8 towersofhanoi 8
jurd10 jurdzinskigame 10 10
ladder10k laddergame 10000
mcladder5k modelcheckerladder 5000
recladder10 recursiveladder 10
rg5k randomgame 5000 5000 1 5 x
rg20k randomgame 20000 20000 1 5 x
rg20k_p50 randomgame 20000 50 1 5 x
EOF
fi

: > "$OUT"
for f in "$G"/*.gm; do
  for s in $SOLVERS; do
    t0=$(now)
    with_timeout "$T" $PG -global $s -v 0 --verify "$f" >/dev/null 2>&1; rc=$?
    t1=$(now)
    r=$(perl -e "printf '%.2f', $t1-$t0")
    [ $rc -eq 142 ] && r=TO
    [ $rc -ne 0 ] && [ $rc -ne 142 ] && r="ERR$rc"
    printf "%s\t%s\t%s\n" "$(basename "$f" .gm)" "$s" "$r" | tee -a "$OUT"
  done
done

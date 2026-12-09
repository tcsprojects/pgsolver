Policy iteration animations
===========================

`buildanim.sh` runs a strategy improvement lower-bound game through
`policyitervis` and renders the iterations as a MetaPost/LaTeX animation.
`commands.txt` lists the calls for the games in `graphs/`.

Requirements:

- PGSolver built with `dune build` in the repository root.
- The MetaPost graph library in `metapostgraphs/` (not part of this
  repository):

  ```
  git clone https://github.com/oliverfriedmann/metapostgraphs.git scripts/policyitervis/metapostgraphs
  ```
- `mpost` and `pdflatex`.

Run the commands from this directory, e.g.

```
./buildanim.sh "stratimprgen -pg zadehexp 3" "-sfse" animation graphs/zadehexptemplate.mp template.tex
```

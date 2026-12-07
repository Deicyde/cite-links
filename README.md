# cite-links

Mathlib's Verso role `{cite "key"}[place]` lets a docstring say which place in which work a
declaration formalizes, as in `{cite "milne2006"}[Chapter I, Corollary 2.3]`, where the key is an
entry of `docs/references.bib`. `cite-links` reads these roles from a project's compiled modules
and writes one [Literature Links](https://github.com/mathlib-initiative/literature-links)
annotation for each.

Add it to your `lakefile.toml`:

    [[require]]
    name = "cite-links"
    git = "https://github.com/Deicyde/cite-links"
    rev = "main"

and after `lake build` run, from the root of your project,

    lake exe cite-links --repo https://github.com/you/project --commit $(git rev-parse HEAD) MyProject

It loads the modules named at the end and reads the roles in every loaded module whose name starts
with the same first component; `--root Other` adds the modules under `Other`. The annotations go to
`citations/citations.jsonl` (`--out` changes the folder), and their Lean ends point to `--commit`
of `--repo`.

Each annotation takes the work's metadata and address from its BibTeX entry, which must have a
`doi`, `zbl`, `mrnumber` or arXiv `eprint`. To say more about a citation, such as a page, a
quotation or how closely the declaration follows the source, write its annotation in
`docs/literature-links/citations.jsonl` with the declaration as `location.declaration` of the
object and the key and place as `citation.id` and `title` of the subject; the export fills in the
rest. The export stops without writing anything when a line there matches no role or a key is
missing from `docs/references.bib`. The full rules are in `CiteLinks/Annotations.lean`.

`test/run.sh` runs the tests. The code reads Lean's internal docstring data, which can change
between Lean versions.

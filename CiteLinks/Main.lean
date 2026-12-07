import CiteLinks

/-!
# `lake exe cite-links`

    lake exe cite-links --repo URL --commit COMMIT [--out DIR] [--root NAME]... MODULE...

loads the modules `MODULE...` and writes the annotations of the `{cite}` roles in every loaded
module whose first name is that of one of them, or a `--root`, to `DIR/citations.jsonl`, by default
`citations/citations.jsonl`. Run it from the root of the project after `lake build`: it reads
`docs/references.bib` and `docs/literature-links/citations.jsonl` there.
-/

open Lean CiteLinks

/-- The command line of `cite-links`. -/
structure Args where
  repo : String := ""
  commit : String := ""
  out : System.FilePath := "citations"
  roots : List Name := []
  modules : List Name := []

def usage : String :=
  "usage: lake exe cite-links --repo URL --commit COMMIT [--out DIR] [--root NAME]... MODULE..."

/-- The command line `args`, read into `a`. -/
def Args.parse (a : Args) : List String → Except String Args
  | "--repo" :: v :: rest => Args.parse { a with repo := v } rest
  | "--commit" :: v :: rest => Args.parse { a with commit := v } rest
  | "--out" :: v :: rest => Args.parse { a with out := v } rest
  | "--root" :: v :: rest => Args.parse { a with roots := a.roots ++ [v.toName] } rest
  | arg :: rest =>
    if arg.startsWith "-" then throw s!"unknown option, or one without a value: `{arg}`"
    else Args.parse { a with modules := a.modules ++ [arg.toName] } rest
  | [] => return a

def main (args : List String) : IO UInt32 := do
  try
    let a ← IO.ofExcept <| (Args.parse {} args).mapError (s!"{·}\n{usage}")
    if a.repo.isEmpty || a.commit.isEmpty || a.modules.isEmpty then
      throw <| .userError usage
    initSearchPath (← findSysroot)
    let env ← importModules (a.modules.toArray.map ({ module := · })) {}
    let found := roles env (a.roots ++ a.modules.map Name.getRoot)
    let lines ← annotations found "docs/references.bib" "docs/literature-links/citations.jsonl"
      a.repo a.commit
    IO.FS.createDirAll a.out
    IO.FS.writeFile (a.out / "citations.jsonl") (String.join (lines.toList.map (· ++ "\n")))
    IO.println s!"Wrote {lines.size} Literature Links annotations to {a.out / "citations.jsonl"}"
    return 0
  catch e =>
    IO.eprintln e
    return 1

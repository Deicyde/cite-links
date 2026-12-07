import CiteLinks.Roles

/-!
# Citations as Literature Links annotations

Each `{cite}` role becomes one [Literature Links](https://github.com/mathlib-initiative/literature-links)
annotation, whose subject is the place in the work and whose object is the declaration. What else
there is to say about a citation is a line of `docs/literature-links/citations.jsonl`, an
annotation whose object names the declaration, as `location.declaration`, and whose subject has the
key as `citation.id` and the place as `title`.

* The line of a role is exported completed: `citation` is the BibTeX entry as a CSL-JSON item,
  `identifiers` gets its arXiv identifier, zbMATH number and MathSciNet number, each Lean end gets
  its `module`, the repository as `uri` and the commit as `version`, and `id` is `key:place`,
  unless the line has one. Everything else is as in the file.
* A role without a line is exported bare: its subject is the entry's `url`, else the address of
  its DOI, arXiv identifier, zbMATH number or MathSciNet number, and the place is its `title` and
  its `location`.
* A line that belongs to no role, or two lines for one role, stop the export.
* Mathlib's build only warns about a key that `docs/references.bib` lacks. The export stops on one,
  and on a cited entry without a well-formed `doi`, `zbl`, `mrnumber` or arXiv `eprint`, under
  which a catalogue lists the work.
-/

open Lean

namespace CiteLinks

/-- The location of the place `place` of a work, under the profile of numbered items: its `label`
and, when the place ends with short pieces in parentheses after a number or a capital, as in
`Theorem 14 (a)` or `Theorem A (i), (ii)`, the `part` that narrows it. -/
def placeLocation (place : String) : Json :=
  let isPart (s : String) : Bool := (s.splitOn ", ").all fun piece =>
    match piece.toList with
    | '(' :: rest => rest.getLast? == some ')' && 2 ≤ rest.length && rest.length ≤ 5 &&
      rest.dropLast.all fun c => c.isAlphanum || c == '.' || c == '\''
    | _ => false
  let (label, part) := match place.splitOn " (" with
    | label :: rest@(_ :: _) =>
      let part := "(" ++ " (".intercalate rest
      let number := ((label.splitOn " ").getLast?.getD "").toList
      if isPart part && (number.any Char.isDigit ||
          (!number.isEmpty && number.all fun c => c.isUpper || c == '.')) then (label, some part)
      else (place, none)
    | _ => (place, none)
  (json% { profile : "https://leanmachinelearning.org/LMLExplore/literature/#numbered-item",
    label : $(label) }).mergeObj <| Json.mkObj <| opt "part" part

/-- The string at the path `path` of `j`, when there is one. -/
def str? (j : Json) (path : List String) : Option String :=
  (path.foldlM (fun (j : Json) key => (j.getObjVal? key).toOption) j).bind (·.getStr?.toOption)

/-- The ends of the side `side` of the annotation `a`: its `subject` or its `object`. -/
def ends (a : Json) (side : String) : Array Json :=
  ((a.getObjVal? side).bind (·.getArr?)).toOption.getD #[]

/-- Whether the Lean end `o` names the declaration of `r`, in its module if `o` gives one. -/
def Role.isAt (r : Role) (o : Json) : Bool :=
  str? o ["location", "declaration"] == some r.decl &&
    (str? o ["location", "module"]).all (· == r.module)

/-- The roles that the line `a` of the Literature Links file belongs to: one for each of its Lean
ends and each of its cited places. It is an error if one of them is not a role. -/
def rolesOf (bib : Array BibEntry) (roles : Array Role) (a : Json) :
    Except String (Array Role) := do
  let places := (ends a "subject").filterMap fun s =>
    (str? s ["citation", "id"]).bind fun key => (str? s ["title"]).map fun place => (key, place, s)
  let lean := (ends a "object").filterMap fun o =>
    (str? o ["location", "declaration"]).map fun decl => (decl, o)
  if places.isEmpty || lean.isEmpty then
    throw s!"the line {a.compress} needs a subject with `citation.id` and `title`, and an object \
      with `location.declaration`"
  let mut found := #[]
  for (decl, o) in lean do
    for (key, place, s) in places do
      let line := s!"the line for `{decl}`, `{key}`, `{place}`"
      let cited := roles.filter fun r => r.decl == decl && r.key == key
      let some r := cited.find? fun r => r.place == place && r.isAt o
        | throw s!"{line} belongs to no role: `{decl}` cites `{key}` at {if cited.isEmpty then
            "no place" else ", ".intercalate (cited.map fun r =>
              s!"`{r.place}` in `{r.module}`").toList}"
      let type := (bib.find? (·.key == key)).map (cslType ·.type)
      unless str? s ["citation", "type"] == type do
        throw s!"{line} gives the `citation.type` `{(str? s ["citation", "type"]).getD ""}`, and \
          the BibTeX entry is `{type.getD ""}`"
      found := found.push r
  return found

/-- The line `a` of the Literature Links file as it is exported, for the roles `roles` that it
belongs to: `citation` and `identifiers` from the BibTeX entries `bib`, the Lean ends with their
module at `commit` of `repo`, and the `id`. -/
def complete (bib : Array BibEntry) (roles : Array Role) (repo commit : String) (a : Json) : Json :=
  let subject := (ends a "subject").map fun s =>
    match (str? s ["citation", "id"]).bind fun key => bib.find? (·.key == key) with
    | none => s
    | some e =>
      let ids := ((s.getObjVal? "identifiers").toOption.getD (Json.mkObj [])).mergeObj
        e.otherIdentifiers
      (s.setObjVal! "citation" e.csl).mergeObj <| Json.mkObj <|
        if ids == Json.mkObj [] then [] else [("identifiers", ids)]
  let object := (ends a "object").map fun o =>
    match roles.find? (·.isAt o) with
    | none => o
    | some r => o.mergeObj <| json% { uri : $(repo), version : $(commit),
        location : $(((o.getObjVal? "location").toOption.getD (Json.mkObj [])).setObjVal! "module"
          r.module) }
  (Json.mkObj (opt "id" (roles[0]?.map fun r => s!"{r.key}:{r.place}"))).mergeObj <| a.mergeObj <|
    json% { subject : $(subject), object : $(object) }

/-- The annotation of the role `r` when the Literature Links file has no line for it, given the
entry `e` that it cites. -/
def bare (e : BibEntry) (r : Role) (repo commit : String) : Except String Json := do
  let some (uri, version) := e.address
    | throw s!"the entry `{r.key}` has no `url` and no identifier with an address"
  let subject := json% { type : $(if uri.toLower.endsWith ".pdf" then "pdf" else "html"),
    uri : $(uri), title : $(r.place), location : $(placeLocation r.place), citation : $(e.csl) }
  let ids := e.otherIdentifiers
  return json% { id : $(s!"{r.key}:{r.place}"),
    subject : [$(subject.mergeObj <| Json.mkObj <| opt "version" version ++
      if ids == Json.mkObj [] then [] else [("identifiers", ids)])],
    object : [{ type : "lean", uri : $(repo), version : $(commit),
      location : { declaration : $(r.decl), module : $(r.module) } }] }

/-- The annotations of the roles `roles`, one JSON line each, sorted by `id`, then by declaration:
the lines of the Literature Links file `links`, completed, and a bare annotation for each role
without a line. Every problem with the files `bibFile` and `links` is reported, and then nothing
is exported. -/
def annotations (roles : Array Role) (bibFile links : System.FilePath) (repo commit : String) :
    IO (Array String) := do
  let bib ← if roles.isEmpty then pure #[] else readBib bibFile
  let mut errors := #[]
  for key in (roles.map (·.key)).toList.eraseDups do
    let by_ := ", ".intercalate ((roles.filter (·.key == key)).map (s!"`{·.decl}`")).toList
    match (bib.find? (·.key == key)).map (·.identifiers) with
    | none => errors := errors.push s!"`{bibFile}` has no entry `{key}`, cited by {by_}"
    | some (.error msg) => errors := errors.push s!"{msg} (cited by {by_})"
    | some (.ok #[]) => errors := errors.push s!"the entry `{key}`, cited by {by_}, has no `doi`, \
        `zbl`, `mrnumber` or arXiv `eprint`, so nobody can look the work up in a catalogue"
    | some (.ok _) => pure ()
  let mut lines := #[]
  let mut joined := #[]
  if errors.isEmpty && (← links.pathExists) then
    for line in (← IO.FS.lines links).filter (!·.all Char.isWhitespace) do
      match (Json.parse line).bind (rolesOf bib roles) with
      | .error msg => errors := errors.push msg
      | .ok found =>
        if let some r := found.find? joined.contains then
          errors := errors.push s!"two lines for `{r.decl}`, `{r.key}`, `{r.place}`"
        joined := joined ++ found
        let annotation := complete bib found repo commit ((Json.parse line).toOption.getD .null)
        lines := lines.push ((str? annotation ["id"]).getD "", found[0]!.decl, annotation.compress)
  for r in roles do
    if !errors.isEmpty || joined.contains r then continue
    match bare (bib.find? (·.key == r.key)).get! r repo commit with
    | .ok annotation => lines := lines.push (s!"{r.key}:{r.place}", r.decl, annotation.compress)
    | .error msg => errors := errors.push msg
  unless errors.isEmpty do
    throw <| .userError <| "cannot export the citations: the `{cite}` roles do not agree with " ++
      s!"`{bibFile}` and `{links}`.{String.join (errors.toList.eraseDups.map ("\n  " ++ ·))}"
  -- a canonical order, by `id`, then declaration, keeps the published file stable
  let sorted := lines.qsort fun a b =>
    (compare a.1 b.1 |>.then (compare a.2.1 b.2.1) |>.then (compare a.2.2 b.2.2)).isLT
  return sorted.map (·.2.2)

end CiteLinks

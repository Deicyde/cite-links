import Lean.Data.Json.Elab
import Lean.Data.Position
import Std.Internal.Parsec

/-!
# BibTeX entries

The entries of a BibTeX file, the identifiers under which a catalogue lists them, and their
CSL-JSON items.
-/

open Lean

namespace CiteLinks

/-- An entry of a BibTeX file: its type and field names in lowercase, its key, and its fields as
written but for the outer braces or quotes. -/
structure BibEntry where
  type : String
  key : String
  fields : Array (String × String)
  deriving Inhabited

/-- The value of the field `name` of the entry, when it has one. -/
def BibEntry.field? (e : BibEntry) (name : String) : Option String :=
  (e.fields.find? (·.1 == name)).map (·.2)

namespace Bib
open Std.Internal.Parsec String

/-- The text up to the `close` that ends a `{` or a `"` already read, outside nested braces. -/
partial def delimited (close : Char) (depth : Nat := 0) (acc : String := "") : Parser String := do
  let c ← any
  if c == close && depth == 0 then return acc
  delimited close (if c == '{' then depth + 1 else if c == '}' then depth - 1 else depth)
    (acc.push c)

/-- A field's value: braced, quoted or bare pieces, such as a number or `jan`, joined by `#`. -/
partial def value : Parser String := do
  let piece ← match ← peek? with
    | some '{' => skip *> delimited '}'
    | some '"' => skip *> delimited '"'
    | _ => many1Chars (satisfy Char.isAlphanum)
  ws
  if (← peek?) == some '#' then skip; ws; return piece ++ (← value) else return piece

/-- One `type{key, field = value, …}` after its `@`; `none` for a `@comment`, or for an `@` that no
entry type follows, which is text between entries. -/
def entry : Parser (Option BibEntry) := do
  let type := (← manyChars asciiLetter).toLower
  if type.isEmpty then return none
  ws; skipChar '{'
  if type == "comment" then discard <| delimited '}'; return none
  if type == "string" || type == "preamble" then fail s!"`@{type}` is not supported"
  let key ← ws *> many1Chars (satisfy fun c => !c.isWhitespace && !",{}".contains c)
  ws; skipChar ','
  let mut fields := #[]
  repeat
    ws
    if (← peek?) == some '}' then skip; break
    let name ← many1Chars (satisfy fun c => c.isAlphanum || "-_.:+".contains c)
    ws; skipChar '='; ws
    fields := fields.push (name.toLower, ← value)
    if (← peek?) == some ',' then skip
  return some { type, key, fields }

/-- Every entry of a BibTeX file. As in BibTeX, the text between entries is ignored. -/
def file : Parser (Array BibEntry) := do
  let mut entries := #[]
  repeat
    discard <| manyChars (satisfy (· != '@'))
    if (← peek?).isNone then break
    skip
    if let some e ← entry then
      if entries.any (·.key == e.key) then fail s!"the key `{e.key}` is given twice"
      entries := entries.push e
  return entries

end Bib

/-- The entries of the BibTeX file `path`. -/
def readBib (path : System.FilePath) : IO (Array BibEntry) := do
  let text ← IO.FS.readFile path
  match Bib.file ⟨text, text.startPos⟩ with
  | .success _ entries => return entries
  | .error ⟨s, pos⟩ err =>
    throw <| .userError s!"{path}:{((FileMap.ofString s).toPosition pos.offset).line}: {err}"

/-- `s` with each run of whitespace turned into one space, and none at the ends. -/
def squash (s : String) : String :=
  " ".intercalate ((s.splitToList Char.isWhitespace).filter (!·.isEmpty))

/-- Whether `l` is nonempty and made of digits. -/
def allDigits (l : List Char) : Bool := !l.isEmpty && l.all Char.isDigit

/-- `l` without a version suffix, a `v` followed by digits, when it has one. -/
def dropVersion (l : List Char) : List Char :=
  let digits := l.reverse.takeWhile Char.isDigit
  match l.reverse.drop digits.length with
  | 'v' :: rest => if digits.isEmpty then l else rest.reverse
  | _ => l

/-- The fields that identify an entry in a catalogue, each with a test of its value: a DOI, a
zbMATH number such as `0940.14012`, a MathSciNet number, and an arXiv identifier, `YYMM.NNNNN` or
`archive/YYMMNNN`, with or without a version. -/
def identifierFields : List (String × (List Char → Bool)) := [
  ("doi", fun l => l.take 3 == "10.".toList && allDigits ((l.drop 3).takeWhile (· != '/')) &&
    l.contains '/' && l.getLast? != some '/' && !l.any Char.isWhitespace),
  ("zbl", fun l => l.length == 10 && allDigits (l.take 4) && l[4]? == some '.' &&
    allDigits (l.drop 5)),
  ("mrnumber", allDigits),
  ("eprint", fun l =>
    let l := dropVersion l
    let number := (l.dropWhile (· != '/')).drop 1
    (allDigits (l.take 4) && l[4]? == some '.' && allDigits (l.drop 5) && l.length ≤ 10) ||
      (l.head?.any Char.isAlpha && number.length == 7 && allDigits number))]

/-- The identifiers of the entry, `(field, value)` for each of `identifierFields` that it has, or
an error naming one that is malformed. A DOI is given without a resolver address, a MathSciNet
number without `MR`, and an `eprint` counts when the entry has no `archiveprefix`, or `arXiv`. -/
def BibEntry.identifiers (e : BibEntry) : Except String (Array (String × String)) := do
  let arxiv := ((e.field? "archiveprefix").map (squash · |>.toLower)).all (· == "arxiv")
  let mut ids := #[]
  for (name, isValid) in identifierFields do
    let some v := (e.field? name).map squash | continue
    if name == "eprint" && !arxiv then continue
    let v := match name with
      | "doi" => (v.splitOn "doi.org/").getLast!
      | "mrnumber" => if v.startsWith "MR" then (v.drop 2).toString else v
      | _ => v
    unless isValid v.toList do throw s!"the field `{name}` of `{e.key}` is malformed: `{v}`"
    ids := ids.push (name, v)
  return ids

/-- The value of the identifier `name` of the entry, when it has a well-formed one. -/
def BibEntry.identifier? (e : BibEntry) (name : String) : Option String :=
  (e.identifiers.toOption.getD #[]).find? (·.1 == name) |>.map (·.2)

/-! ### CSL-JSON -/

/-- The member `key` of a JSON object, when there is a value for it. -/
def opt {α : Type} [ToJson α] (key : String) (value : Option α) : List (String × Json) :=
  (value.map fun v => (key, toJson v)).toList

/-- `s` without its braces, and with its whitespace squashed. -/
def unbrace (s : String) : String := squash ((s.replace "{" "").replace "}" "")

/-- The pieces of `s` between the characters satisfying `sep` outside braces. -/
def splitTop (s : String) (sep : Char → Bool) : List String :=
  let (parts, cur, _) := s.foldl (init := (#[], "", 0)) fun (parts, cur, depth) c =>
    if depth == 0 && sep c then (parts.push cur, "", depth)
    else (parts, cur.push c, if c == '{' then depth + 1 else if c == '}' then depth - 1 else depth)
  (parts.push cur).toList

/-- A CSL-JSON name: `family` and `given` from `Last, First` or `First Last`, else `literal`. -/
def cslName (words : List String) : Json :=
  let name := " ".intercalate words
  let person (family given : String) :=
    if (unbrace family).isEmpty || (unbrace given).isEmpty then json% { literal : $(unbrace name) }
    else json% { family : $(unbrace family), given : $(unbrace given) }
  match splitTop name (· == ','), words.dropLast, words.getLast? with
  | [family, given], _, _ => person family given
  | [_], given@(_ :: _), some family => person family (" ".intercalate given)
  | _, _, _ => json% { literal : $(unbrace name) }

/-- The CSL-JSON names of a BibTeX name list: names separated by ` and ` outside braces. -/
def cslNames (names : String) : Array Json :=
  let words := (splitTop (squash names) (· == ' ')).filter (!·.isEmpty)
  ((words.splitOn "and").filter (!·.isEmpty)).toArray.map cslName

/-- The CSL-JSON type of a BibTeX entry type. -/
def cslType : String → String
  | "article" => "article-journal"
  | "book" => "book"
  | "incollection" | "inbook" => "chapter"
  | "inproceedings" => "paper-conference"
  | "phdthesis" | "mastersthesis" => "thesis"
  | "techreport" => "report"
  | _ => "document"

/-- The CSL-JSON item of a BibTeX entry. Its fields are the BibTeX ones without their braces:
LaTeX in them is kept as it is written. `number` is the issue of a journal, the number of a book
in its series, and otherwise the number of the work itself. -/
def BibEntry.csl (e : BibEntry) : Json :=
  let text (csl bib : String) := opt csl ((e.field? bib).map unbrace)
  let number := if e.type == "article" then "issue"
    else if ["book", "incollection", "inbook", "inproceedings", "proceedings"].contains e.type
    then "collection-number" else "number"
  let year := (e.field? "year").map squash |>.filter (allDigits ·.toList)
  (json% { id : $(e.key), type : $(cslType e.type) }).mergeObj <| Json.mkObj <|
    text "title" "title" ++ opt "author" ((e.field? "author").map cslNames) ++
    opt "editor" ((e.field? "editor").map cslNames) ++
    text "container-title" (if (e.field? "journal").isSome then "journal" else "booktitle") ++
    text "collection-title" "series" ++ opt "volume" ((e.field? "volume").map squash) ++
    opt number ((e.field? "number").map squash) ++
    opt "page" ((e.field? "pages").map fun p => (squash p).replace "--" "–") ++
    text "edition" "edition" ++ text "publisher" "publisher" ++
    text "publisher-place" "address" ++ text "note" "note" ++
    opt "issued" (year.map fun y => json% { "date-parts" : [[$(y.toNat!)]] }) ++
    opt "DOI" (e.identifier? "doi") ++ opt "URL" ((e.field? "url").map squash)

/-- The address of a BibTeX entry, its `url` or else the address of one of its identifiers, and
the version of the work there, when the address is arXiv's and the identifier names one. -/
def BibEntry.address (e : BibEntry) : Option (String × Option String) :=
  let plain (uri : String) : String × Option String := (uri, none)
  ((e.field? "url").map (plain <| squash ·)).orElse fun _ =>
  ((e.identifier? "doi").map (plain s!"https://doi.org/{·}")).orElse fun _ =>
  ((e.identifier? "eprint").map fun id =>
    let bare := String.ofList (dropVersion id.toList)
    (s!"https://arxiv.org/abs/{bare}", some (id.drop bare.length).toString |>.filter (· != ""))
  ).orElse fun _ =>
  ((e.identifier? "zbl").map (plain s!"https://zbmath.org/?q=an:{·}")).orElse fun _ =>
  (e.identifier? "mrnumber").map (plain s!"https://mathscinet.ams.org/mathscinet-getitem?mr={·}")

/-- The identifiers of a BibTeX entry other than its DOI, which its CSL-JSON item has, under
their Literature Links keys; the arXiv identifier is without its version. -/
def BibEntry.otherIdentifiers (e : BibEntry) : Json :=
  Json.mkObj <| opt "arxiv" ((e.identifier? "eprint").map fun id =>
      String.ofList (dropVersion id.toList)) ++
    opt "zbl" (e.identifier? "zbl") ++ opt "mr" (e.identifier? "mrnumber")

end CiteLinks

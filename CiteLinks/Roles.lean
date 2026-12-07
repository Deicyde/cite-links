import Mathlib.Util.VersoRoles
import CiteLinks.Bib

/-!
# The `{cite}` roles of a project

Mathlib's role `{cite "key"}[place]` in a Verso docstring cites the place `place` of the work with
the key `key` in `docs/references.bib`. This file reads the roles back from the docstrings of
compiled modules.

The docstrings are in the `.olean.server` and `.olean.private` files of a `module`, so a reader
must load those: `importModules` does in a file that is not a `module`, such as this one.
-/

open Lean

namespace CiteLinks

/-- A citation: a role `{cite "key"}[place]` in the docstring of the declaration `decl`, named as
Lean prints it, of the module `module`. -/
structure Role where
  decl : String
  module : String
  key : String
  place : String
  deriving BEq, Inhabited

open Doc in
/-- The text of an inline element of a docstring. -/
partial def inlineText : Inline ElabInline → String
  | .text s | .code s | .math _ s | .linebreak s => s
  | .emph xs | .bold xs | .concat xs | .link xs _ | .footnote _ xs | .other _ xs =>
    String.join (xs.map inlineText).toList
  | .image alt _ => alt

open Doc in
/-- The key and the text of each `{cite}` role in an inline element of a docstring. -/
partial def inlineCites : Inline ElabInline → Array (String × String)
  | .other (.custom v) xs =>
    let here := (v.get? Mathlib.VersoRoles.Citation).map fun cite =>
      (cite.key, String.join (xs.map inlineText).toList)
    here.toArray ++ xs.flatMap inlineCites
  | .emph xs | .bold xs | .concat xs | .link xs _ | .footnote _ xs | .other _ xs =>
    xs.flatMap inlineCites
  | _ => #[]

open Doc in
/-- The key and the text of each `{cite}` role in a block of a docstring. -/
partial def blockCites : Block ElabInline ElabBlock → Array (String × String)
  | .para xs => xs.flatMap inlineCites
  | .ul items | .ol _ items => items.flatMap (·.contents.flatMap blockCites)
  | .dl items => items.flatMap fun d => d.term.flatMap inlineCites ++ d.desc.flatMap blockCites
  | .blockquote bs | .concat bs | .other _ bs => bs.flatMap blockCites
  | _ => #[]

open Doc in
/-- The key and the text of each `{cite}` role in a section of a docstring. -/
partial def partCites (p : Part ElabInline ElabBlock Empty) : Array (String × String) :=
  p.title.flatMap inlineCites ++ p.content.flatMap blockCites ++ p.subParts.flatMap partCites

/-- The roles in the docstrings of the imported modules whose first name is one of `roots`, in
the order of the modules and of each docstring; one for each key and place of a declaration. -/
def roles (env : Environment) (roots : List Name) : Array Role := Id.run do
  let mut found := #[]
  for module in env.header.moduleNames, idx in [0:env.header.moduleNames.size] do
    unless roots.contains module.getRoot do continue
    for (decl, doc) in versoDocStringExt.getModuleEntries (level := .server) env idx do
      for (key, place) in doc.text.flatMap blockCites ++ doc.subsections.flatMap partCites do
        let role : Role :=
          ⟨(privateToUserName decl).toString, module.toString, key, squash place⟩
        unless found.contains role do found := found.push role
  return found

end CiteLinks

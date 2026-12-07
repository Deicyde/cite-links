module

public import Mathlib.Util.VersoRoles

/-! Declarations for `test/run.sh`. The works of `docs/references.bib` in this folder are
not works: their identifiers have the right shape and nothing more. -/

namespace Fixture

set_option doc.verso true in
/-- A role inside a sentence (Reader–Writer, {cite "testDoi"}[Theorem 2.3]), with a line in the
Literature Links file. -/
public theorem joined : True := trivial

set_option doc.verso true in
set_option doc.verso.suggestions false in
/-- A role without a line, on a declaration that is not `public`.

Reference: {cite "testZbl"}[Theorem 14 (a)]. -/
theorem bare : True := trivial

set_option doc.verso true in
/-- Two places of one work, the second with a line and the first without.

References: {cite "testArxiv"}[Lemma 2]; {cite "testArxiv"}[Lemma 1]. -/
public theorem twice : True := trivial

/-- Not a Verso docstring, so `{cite "testDoi"}[Theorem 9]` is not a role. -/
public theorem markdown : True := trivial

end Fixture

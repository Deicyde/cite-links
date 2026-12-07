#!/usr/bin/env bash
# Tests of `cite-links` on the declarations of test/Fixture.lean, whose folder has a `docs` of its
# own. Run from anywhere in the package: test/run.sh
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
if [ -z "${LEAN_PATH:-}" ]; then
  cd "$root" && lake build -q cite-links && exec lake env "$root/test/run.sh" "$@"
fi
lean=${LEAN:-lean}
exe=$root/.lake/build/bin/cite-links
tmp=$(mktemp -d); trap 'rm -rf "$tmp"' EXIT
export LEAN_PATH=$tmp:$LEAN_PATH

# the export of `Fixture` in the folder $1, to $tmp/out/citations.jsonl and $tmp/log
run() {
  rm -rf "$tmp/out"
  (cd "$1" && "$exe" --repo https://example.com/fixture --commit 0000000 --out "$tmp/out" Fixture) \
    > "$tmp/log" 2>&1
}
fail() { echo "FAILED: $1"; cat "$tmp/log"; exit 1; }

cd "$root/test"
# the build checks the keys against `docs/references.bib` of this folder, and has nothing to say
$lean -R . -o "$tmp/Fixture.olean" Fixture.lean > "$tmp/log" 2>&1 && [ ! -s "$tmp/log" ] ||
  fail "Fixture.lean does not compile without a message"

# a joined role, a bare one and two roles with one key on one declaration, sorted
run . || fail "the export stops"
cmp "$tmp/out/citations.jsonl" expected.jsonl || fail "the export is not expected.jsonl"
cp "$tmp/out/citations.jsonl" "$tmp/first.jsonl"
run . && cmp "$tmp/out/citations.jsonl" "$tmp/first.jsonl" || fail "a second run differs"

# without `--commit` the command only prints its usage
if "$exe" --repo https://example.com/fixture Fixture > "$tmp/log" 2>&1; then
  fail "the command runs without --commit"
fi
grep -q '^usage: ' "$tmp/log" || fail "the command does not print its usage"

# the export stops, with the message $1, once `sed` has run $2 on the file $3 of `docs`
stops() {
  rm -rf "$tmp/docs"; cp -r docs "$tmp/docs"; sed -i.orig "$2" "$tmp/docs/$3"
  if run "$tmp"; then fail "the export does not stop: $1"; fi
  grep -qF "$1" "$tmp/log" || fail "the export does not say: $1"
  [ ! -e "$tmp/out" ] || fail "the export writes a file and stops: $1"
}
stops 'the line for `Fixture.joined`, `testDoi`, `Theorem 2.4` belongs to no role: `Fixture.joined` cites `testDoi` at `Theorem 2.3` in `Fixture`' \
  's/"Theorem 2.3"/"Theorem 2.4"/' literature-links/citations.jsonl
stops 'the line for `Fixture.gone`, `testDoi`, `Theorem 2.3` belongs to no role: `Fixture.gone` cites `testDoi` at no place' \
  's/Fixture.joined/Fixture.gone/' literature-links/citations.jsonl
stops 'the BibTeX entry is `article-journal`' 's/"article-journal"/"book"/' literature-links/citations.jsonl
stops 'two lines for `Fixture.twice`, `testArxiv`, `Lemma 1`' '$p' literature-links/citations.jsonl
stops 'has no entry `testZbl`, cited by `Fixture.bare`' 's/testZbl,/testOther,/' references.bib
stops 'the entry `testZbl`, cited by `Fixture.bare`, has no `doi`, `zbl`, `mrnumber` or arXiv `eprint`' \
  '/zbl  /d;/mrnumber  /d' references.bib
stops 'the field `zbl` of `testZbl` is malformed: `940.14012`' 's/0000.00000/940.14012/' references.bib
stops 'the key `testDoi` is given twice' 's/testZbl,/testDoi,/' references.bib
echo "test/run.sh: all tests pass"

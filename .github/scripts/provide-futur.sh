#!/bin/bash
# Provide the reviewed Futur 2.1 test input for CI: the top-level
# dispatch Futur leg.
#
# Futur is a test-only input: Clime never requires it at runtime.  The
# pinned archive and member digests below are the reviewed artifact; any
# change to them needs a renewed review.  Each gate verifies before the
# next step runs, and the step output is written last, so any refusal
# leaves it unchanged.
#
# Usage: provide-futur.sh PARENT_DIR   (appends futur_file=... to $GITHUB_OUTPUT)
set -euo pipefail

readonly URL=https://elpa.gnu.org/packages/futur-2.1.tar
readonly ARCHIVE_SHA256=9d9148262a07b8520f27723bd32b34cae2f6ed25f4e7e5fe6bfb53f2809114f9
readonly MEMBER=futur-2.1/futur.el
readonly MEMBER_SHA256=949a17f09cb21df42eb3585f6432041c0b1cb26f0f64b0de6715d096e159f2b6

[ $# -eq 1 ] || { echo "usage: provide-futur.sh PARENT_DIR" >&2; exit 2; }
: "${GITHUB_OUTPUT:?GITHUB_OUTPUT must name the step output file}"
mkdir -p "$1"
parent=$(cd "$1" && pwd)

archive=$(mktemp "$parent/futur-archive.XXXXXX")
dir=
trap 'rm -f "$archive"' EXIT

sha256() { sha256sum < "$1" | cut -d' ' -f1; }
refuse() {
  echo "provide-futur: $1 REFUSED: $2" >&2
  if [ -n "$dir" ]; then rm -rf "$dir"; fi
  exit 1
}

# No -L: a redirect is refused by the status check, never followed.
code=$(curl -fsS --proto '=https' --tlsv1.2 -o "$archive" -w '%{http_code}' "$URL") \
  || refuse fetch "curl failed for $URL"
# gate:http begin
[ "$code" = 200 ] || refuse "http=$code" "expected 200 from $URL"
echo "provide-futur: http=$code ok" >&2
# gate:http end

# gate:archive begin
actual=$(sha256 "$archive")
[ "$actual" = "$ARCHIVE_SHA256" ] \
  || refuse "archive sha256" "expected $ARCHIVE_SHA256, got $actual"
echo "provide-futur: archive sha256 ok $actual" >&2
# gate:archive end

dir=$(mktemp -d "$parent/futur.XXXXXX")
file=$dir/futur.el
tar -xOf "$archive" "$MEMBER" > "$file" || refuse extract "cannot extract $MEMBER"

# gate:member begin
actual=$(sha256 "$file")
[ "$actual" = "$MEMBER_SHA256" ] \
  || refuse "member sha256" "expected $MEMBER_SHA256, got $actual"
echo "provide-futur: member sha256 ok $actual" >&2
# gate:member end

echo "provide-futur: futur_file=$file" >&2
echo "futur_file=$file" >> "$GITHUB_OUTPUT"

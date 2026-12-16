#!/usr/bin/env bash
#
# The resyntax-lint-test gate: scripts/resyntax-lint.sh on a scratch tree,
# with resyntax and raco stubbed.
#
# Usage: scripts/resyntax-lint-test.sh
set -euo pipefail

scripts="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
export HOME="$work/home" RESYNTAX_JOBS=2
unset CI XDG_CACHE_HOME

tree="$work/tree"
mkdir -p "$work/bin" "$tree"/{scripts,polars,examples,user-guide,bench}
cp "$scripts/resyntax-lint.sh" "$tree/scripts/"
cat > "$work/bin/resyntax" << STUB
#!/bin/sh
echo "\$*" >> "$work/resyntax.log"
[ "\$1" = fix ] || cat "$work/output"
exit "\$(cat "$work/rc")"
STUB
printf '#!/bin/sh\ncat > /dev/null\n' > "$work/bin/raco"
chmod +x "$work/bin"/*
export PATH="$work/bin:$PATH"

status=0
# expect LABEL WANT-STATUS OUTPUT RC [ARG]: runs the gate on resyntax's OUTPUT
# and exit status RC, holding the gate's own to WANT-STATUS; leaves the
# arguments of every resyntax run in $calls.
expect() {
  local label=$1 want=$2 got=0 out
  printf '%s\n' "$3" > "$work/output"
  echo "$4" > "$work/rc"
  : > "$work/resyntax.log"
  shift 4
  out=$("$BASH" "$tree/scripts/resyntax-lint.sh" "$@" 2>&1) || got=$?
  calls=$(cat "$work/resyntax.log")
  if [ "$got" -ne "$want" ]; then
    status=1
    echo "FAIL: $label: exit $got, not $want; output:"$'\n'"$out" >&2
  else
    echo "ok: $label"
  fi
}

# called LABEL WANT: the last expect ran resyntax with exactly WANT.
called() {
  if [ "$calls" != "$2" ]; then
    status=1
    echo "FAIL: $1: resyntax ran with [$calls], not [$2]" >&2
  else
    echo "ok: $1"
  fi
}

suite="--refactoring-suite lint polars-style --analyzer-timeout 30000"

expect "no sources" 2 "" 0

touch "$tree/polars/a b.rkt" "$tree/polars/info.rkt"
found="resyntax: $tree/polars/a b.rkt:3:2 [some-rule]"

expect "no suggestions" 0 "" 0
called "the cache is used" \
  "analyze --jobs 2 --cache $HOME/.cache/resyntax --file polars/a b.rkt $suite"

CI=true expect "no suggestions in CI" 0 "" 0
called "CI does not use the cache" "analyze --jobs 2 --file polars/a b.rkt $suite"

expect "a suggestion" 1 "$found" 0
expect "a skipped file" 1 "resyntax: skipping $tree/polars/a b.rkt" 0
expect "dropped suggestions" 1 "resyntax: dropping 1 refactoring suggestion" 0
expect "a failed rule" 1 "resyntax: some-rule: refactoring attempt failed" 0
expect "a crash" 3 "" 3

expect "fix, with a suggestion" 0 "$found"$'\n'"$found" 0 fix
called "fix runs once per file with suggestions" \
  "analyze --jobs 2 --cache $HOME/.cache/resyntax --file polars/a b.rkt $suite
fix --file $tree/polars/a b.rkt $suite"

expect "fix, with none" 0 "" 0 fix
called "fix has nothing to run" \
  "analyze --jobs 2 --cache $HOME/.cache/resyntax --file polars/a b.rkt $suite"

exit "$status"

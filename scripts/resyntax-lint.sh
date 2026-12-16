#!/usr/bin/env bash
#
# The resyntax gate: the project's suite (lint/, module path `lint`) over
# the Racket sources, red on any suggestion.  `resyntax analyze` exits 0
# whether or not it suggests anything, and also when it skips a file or
# drops a file's suggestions, so its output is matched for all three.
# RESYNTAX_JOBS (default: every core) files are analyzed at a time.  Outside
# CI, files unchanged since an earlier run are skipped, through a cache in
# ~/.cache/resyntax; it misses a change to a macro that an unchanged file
# uses.  Runs in the dev shell, which installs Resyntax.
#
# Usage: scripts/resyntax-lint.sh          report, exit 1 on any suggestion
#        scripts/resyntax-lint.sh fix      apply the suggestions in place
set -euo pipefail

cd "$(dirname "${BASH_SOURCE[0]}")/.."

dirs=(polars examples user-guide bench scripts)
suite=(--refactoring-suite lint polars-style --analyzer-timeout 30000)

case "${1:-}" in
  "") command=analyze ;;
  fix) command=fix ;;
  *)
    echo "usage: scripts/resyntax-lint.sh [fix]" >&2
    exit 2
    ;;
esac

jobs=${RESYNTAX_JOBS:-$(nproc)}
# info.rkt files are `#lang info`, which Resyntax skips.
sources() {
  find "${dirs[@]}" -name '*.rkt' -not -name info.rkt -not -path '*/compiled/*' -print0
}

# Stale or foreign bytecode would be recompiled in memory by every process.
# Not resyntax's --make, which would compile lint/ too (lint/info.rkt).
sources | xargs -0 raco make -j "$jobs"

targets=()
while IFS= read -r -d '' file; do
  targets+=(--file "$file")
done < <(sources)
if [ ${#targets[@]} -eq 0 ]; then
  echo "resyntax-lint: no Racket sources under ${dirs[*]}" >&2
  exit 2
fi
flags=(--jobs "$jobs")
if [ -z "${CI:-}" ]; then
  flags+=(--cache "${XDG_CACHE_HOME:-$HOME/.cache}/resyntax")
fi

status=0
out=$(resyntax analyze "${flags[@]}" "${targets[@]}" "${suite[@]}" 2>&1) || status=$?
printf '%s\n' "$out"
if [ "$status" -ne 0 ]; then
  echo "resyntax-lint: resyntax exited $status without completing the analysis" >&2
  exit "$status"
fi

if [ "$command" = fix ]; then
  targets=()
  while IFS= read -r file; do
    targets+=(--file "$file")
  done < <(sed -nE 's/^resyntax: (.*\.rkt):[0-9]+:[0-9]+ \[.*/\1/p' <<< "$out" | sort -u)
  if [ ${#targets[@]} -eq 0 ]; then
    echo "resyntax-lint: nothing to fix"
    exit 0
  fi
  resyntax fix "${targets[@]}" "${suite[@]}"
  exit
fi

timeouts=$(grep -c "timed out" <<< "$out" || true)
if [ "$timeouts" -gt 0 ]; then
  echo "resyntax-lint: an analyzer timed out on $timeouts file(s); those files were analyzed in part" >&2
fi

red=0
if grep -qE '^resyntax: (skipping|dropping)|refactoring attempt failed' <<< "$out"; then
  echo "resyntax-lint: Resyntax skipped a file or dropped suggestions (above)" >&2
  red=1
fi
if grep -qE 'resyntax: .*\.rkt:[0-9]+:[0-9]+ \[' <<< "$out"; then
  echo "resyntax-lint: suggestions above; apply them with scripts/resyntax-lint.sh fix" >&2
  red=1
fi
if [ "$red" -eq 0 ]; then
  echo "resyntax-lint: no suggestions"
fi
exit "$red"

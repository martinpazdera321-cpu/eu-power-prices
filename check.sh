#!/usr/bin/env bash
# One command that checks the whole project, so nobody has to take "it's good" on trust.
#
#   ./check.sh                 compile with every warning as an error, then run all tests
#   ./check.sh --same-output   also prove the backtest and dashboard are byte-identical to the
#                              last commit on today's data (for refactors; takes ~5 minutes)
set -euo pipefail
cd "$(dirname "$0")"

step() { printf '\n== %s\n' "$1"; }

step "Compile: any warning (unused code, deprecation) fails the check"
scala compile . -O -Werror

step "Tests"
scala test .

if [[ "${1:-}" == "--same-output" ]]; then
  # The last commit, unpacked next to us, reading the same data folder
  base=$(mktemp -d)
  trap 'rm -rf "$base"' EXIT
  git archive HEAD | tar -x -C "$base"
  ln -s "$PWD/data" "$base/data"
  quiet() { grep -vE 'WARNING|Compil'; }

  step "Backtest: same output as the last commit?"
  diff <(scala run . -- backtest 2>&1 | quiet) <(cd "$base" && scala run . -- backtest 2>&1 | quiet)

  step "Dashboard: same page as the last commit? (the 'Made ...' timestamp aside)"
  scala run . -- dashboard >/dev/null 2>&1
  (cd "$base" && scala run . -- dashboard >/dev/null 2>&1)
  diff <(grep -v 'Made ' reports/dashboard.html) <(grep -v 'Made ' "$base/reports/dashboard.html")
fi

step "All checks passed"

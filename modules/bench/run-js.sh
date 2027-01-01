#!/bin/sh
# Builds the benchmark for Node.js with full optimization, and then measures both candidates in several rounds.
# Each measurement is a new process. The result is the best and the median value in nanoseconds for one order.
# Usage: run-js.sh [rounds] [operation ...]
# SCALA_VERSION selects the Scala version of the build.
set -eu
cd "$(dirname "$0")/../.."

rounds=${1:-5}
[ $# -gt 0 ] && shift
[ $# -gt 0 ] || set -- ReadString ReadBytes WriteString WriteStringAndUseIt WriteBytes

results=$(mktemp "${TMPDIR:-/tmp}/json5s-bench-js.XXXXXX")
trap 'rm -f "$results"' EXIT

sbt "++${SCALA_VERSION:-3}.x" "benchJS/fullLinkJS" > "$results" || {
  cat "$results" >&2
  exit 1
}
program=$(ls -t modules/bench/js/target/scala-*/json5s-bench-opt/main.js | head -n 1)

: > "$results"
round=1
while [ "$round" -le "$rounds" ]; do
  for operation in "$@"; do
    for documents in ascii korean; do
      for candidate in json5s baseline; do
        node "$program" "$operation" "$candidate" "$documents" >> "$results"
      done
    done
  done
  round=$((round + 1))
done

# the best value of all rounds, and the median of the best values of the rounds
sort -k1,3 -k4,4n "$results" | awk '
  function finish() {
    if (count > 0) printf "%-20s %-7s %-9s %9.1f %9.1f\n", operation, documents, candidate, value[1], value[int((count + 1) / 2)]
  }
  BEGIN { printf "%-20s %-7s %-9s %9s %9s\n", "operation", "text", "candidate", "best", "median" }
  $1 " " $2 " " $3 != key { finish(); key = $1 " " $2 " " $3; operation = $1; documents = $2; candidate = $3; count = 0 }
  { value[++count] = $4 }
  END { finish() }
'

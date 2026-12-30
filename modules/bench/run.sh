#!/bin/sh
# Builds the benchmarks, stops sbt, and then measures all candidates in several rounds.
# The options are in README.md. SCALA_VERSION selects the Scala version of the build.
set -eu
cd "$(dirname "$0")/../.."

classpath_file=$(mktemp "${TMPDIR:-/tmp}/json5s-bench.XXXXXX")
trap 'rm -f "$classpath_file"' EXIT

sbt "++${SCALA_VERSION:-3}.x" "benchJVM/Jmh/compile" "export benchJVM/Jmh/fullClasspath" > "$classpath_file" || {
  cat "$classpath_file" >&2
  exit 1
}

"${JAVA_HOME:+$JAVA_HOME/bin/}java" -Djava.io.tmpdir="${TMPDIR:-/tmp}" -cp "$(tail -n 1 "$classpath_file")" \
  json5s.bench.rounds.Rounds --local-candidates modules/bench/local/candidates.txt "$@"

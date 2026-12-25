#!/usr/bin/env bash
# Verifies the game with Stainless: the rules, the view, and the class that connects them to SGL.
# It needs the branch sgl-verified of https://github.com/regb/stainless, and z3 and cvc5 on the PATH.
#   STAINLESS_HOME  the checkout of Stainless, after
#                   `sbt stainless-dotty/compile "export stainless-dotty/Runtime/dependencyClasspath"`
#   STAINLESS_JAVA  a java 21 or later (default: java)
set -euo pipefail
cd "$(dirname "$0")"
# Written by sbt when it exports the classpath: compiling is not enough
classpath_file="${STAINLESS_HOME:?}/frontends/dotty/target/streams/runtime/dependencyClasspath/_global/streams/export"
if [ ! -f "$classpath_file" ]; then
  echo "error: no $classpath_file" >&2
  echo "In $STAINLESS_HOME, run: sbt stainless-dotty/compile \"export stainless-dotty/Runtime/dependencyClasspath\"" >&2
  exit 1
fi
bazel build --remote_download_outputs=all @sgl//core:sgl-core
library="$(bazel cquery --output=files @sgl//core:sgl-core 2> /dev/null | grep 'sgl-core.jar$')"
classpath="$(cat "$classpath_file")"
cache="${XDG_CACHE_HOME:-$HOME/.cache}/game2048-stainless"

run() { # NAME OPTIONS...
  local name="$1"; shift
  echo "== $name"
  "${STAINLESS_JAVA:-java}" -Xss1G -Xmx6G -cp "$classpath" stainless.Main --no-colors --infer-measures=false --timeout=60 \
    "--cache-dir=$cache/$name" "--classpath=$library" "$@" | tr '\r' '\n' | grep -E '^total|error|(invalid|unknown|timeout) '
}

functions() { grep -oE 'def [a-zA-Z]+' "$1" | cut -c5- | paste -sd,; }

run rules --solvers=nativez3,smt-cvc5 --check-measures=true game/Rules.scala game/Layout.scala game/Session.scala
# The native Z3 of the rules has no floating point, which the canvas uses
run view --solvers=smt-z3,smt-cvc5 --check-measures=true "--functions=$(functions game/View.scala)" \
  game/Rules.scala game/Layout.scala game/Session.scala game/View.scala
# A class that is not supported as a whole: verified against the contracts of what it calls
run app --solvers=smt-z3,smt-cvc5 --source-version=3.3 --allow-unsupported "--functions=$(functions game/App.scala)" game/*.scala

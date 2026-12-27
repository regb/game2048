#!/usr/bin/env bash
# Verifies the game with Stainless: the rules, the view, and the class that connects them to SGL.
# It needs the branch sgl-verified of https://github.com/regb/stainless, and z3 and cvc5 on the PATH.
#   verify.sh            proves everything
#   verify.sh --vacuity  checks instead that the proofs do not hold for nothing: that no contracts
#                        contradict each other. It takes a copy of the game where each method that
#                        returns nothing, as all lemmas, ends by asserting false, and none may be proved.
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
library="$(realpath "$library")"
cache="${XDG_CACHE_HOME:-$HOME/.cache}/game2048-stainless"

stainless() { # NAME OPTIONS...
  local name="$1"; shift
  "${STAINLESS_JAVA:-java}" -Xss1G -Xmx6G -cp "$classpath" stainless.Main --no-colors --infer-measures=false \
    "--cache-dir=$cache/$name" "--classpath=$library" "$@" 2>&1 | tr '\r' '\n'
}

run() { # NAME OPTIONS...
  echo "== $1"
  stainless "$@" --timeout=60 | grep -E '^total|error|(invalid|unknown|timeout) '
}

# Asserts false at the end of the methods that return nothing
asserting_false() {
  awk '/^  (private )?def .*\($/ { long = 1 }
    /^  (private )?def .*Unit = \{$/ || (long && /^  \): Unit = \{$/) { inside = 1 }
    /^  \)/ { long = 0 }
    inside && /^  \}/ { print "    assert(false)"; inside = 0 }
    { print }' "$1"
}

# The assertions of false that are proved: with several ways to the end, only when all of them are
proved_false() { # NAME OPTIONS...
  local log="$copy/$1.log" ends
  stainless "$@" --timeout=5 > "$log" || true
  # App.scala has no assertions: --vacuity adds them
  ends="$(grep -E '\.scala:[0-9]+:[0-9]+: .* (valid|valid from cache|trivial|invalid|unknown|timeout) ' "$log" |
    awk -v copy="$copy" '
      function is_false(place,   part, text, i) {
        if(/the end is unreachable/) return 1
        if(!/ body assertion  /) return 0
        split(place, part, ":")
        while((getline text < (copy "/" part[1])) > 0) if(++i == part[2]) break
        close(copy "/" part[1])
        return text == "    assert(false)"
      }
      { sub(/^ */, ""); place = $1 " " $2 }
      is_false($1) { print place, (/ (invalid|unknown|timeout) / ? "open" : "proved") }' | sort -u)"
  local open
  open="$(awk '$3 == "open" { print $1 }' <<< "$ends" | sort -u)"
  echo "== $1: $(grep -c . <<< "$open") ends can be reached"
  # Without any, nothing was checked
  [ -n "$open" ] || return 1
  ! awk '$3 == "proved" { print "contradiction, or never returns: " $1, $2 }' <<< "$ends" | grep -vFf <(sed 's/$/ /' <<< "$open")
}

functions() { grep -oE 'def [a-zA-Z]+' "$1" | cut -c5- | paste -sd,; }
# What is verified against contracts only has the name of its class too
methods() { (echo init; functions "$2" | tr , '\n') | sed "s/^/$1#/" | paste -sd,; }

rules=(game/Rules.scala game/Layout.scala game/Session.scala game/Controls.scala game/Scene.scala)
rules_options=(--solvers=nativez3,smt-cvc5 --check-measures=true)
# The native Z3 of the rules has no floating point, which the canvas uses
view_options=(--solvers=smt-z3,smt-cvc5 --check-measures=true "--functions=$(functions game/View.scala)")
# A class that is not supported as a whole: verified against the contracts of what it calls
app_options=(--solvers=smt-z3,smt-cvc5 --source-version=3.3 --allow-unsupported "--functions=$(methods AbstractApp game/App.scala)")

if [ "${1:-}" = --vacuity ]; then
  copy="$(mktemp -d)"
  trap 'rm -rf "$copy"' EXIT
  mkdir "$copy/game"
  for file in game/*.scala; do asserting_false "$file" > "$copy/$file"; done
  cp game/App.scala "$copy/game"
  cache="$copy/cache"
  cd "$copy"
  failed=0
  proved_false rules "${rules_options[@]}" "${rules[@]}" || failed=1
  proved_false view "${view_options[@]}" "${rules[@]}" game/View.scala || failed=1
  proved_false app "${app_options[@]}" --vacuity game/*.scala || failed=1
  exit $failed
fi
run rules "${rules_options[@]}" "${rules[@]}"
run view "${view_options[@]}" "${rules[@]}" game/View.scala
run app "${app_options[@]}" game/*.scala

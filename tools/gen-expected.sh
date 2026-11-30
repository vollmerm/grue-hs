#!/bin/bash
# Regenerate the frozen expected output for the precise-test stories.
#
# For each compiled story in test/stories/precise/, run grue-hs over its
# <name>.in input (empty if absent) and write the exact game output to
# <name>.out.  The seed is pinned to the one grue boots with, so the
# output matches what the test suite's fixed-seed machine prints.  Each
# story is written so its correct output follows from the Z-machine
# standard; regenerate whenever a story or its input changes, then check
# the diff by hand against that expectation before committing.
set -eu
dir="$(cd "$(dirname "$0")/.." && pwd)/test/stories/precise"
grue="$(cd "$(dirname "$0")/.." && cabal list-bin exe:grue-hs 2>/dev/null)"
if [ ! -x "$grue" ]; then
  echo "error: build grue-hs first (cabal build exe:grue-hs)" >&2
  exit 2
fi

shopt -s nullglob
for story in "$dir"/*.z3 "$dir"/*.z4; do
  base="${story%.*}"
  in="$base.in"
  [ -f "$in" ] || in=/dev/null
  "$grue" --console --seed 42 "$story" < "$in" > "$base.out"
  echo "froze $(basename "$base").out"
done

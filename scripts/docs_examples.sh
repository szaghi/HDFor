#!/usr/bin/env bash
# Build and run the documentation examples, regenerating everything the pages include from them (the scheme of the
# family's projects).
#
#   docs/examples/mpi/*.F90    the example programs of several ranks: built and run by the MPI tests (modes tests-*-mpi),
#                              not here; only their regions are extracted
#   docs/examples/src/*.F90    the example programs (hand-written), with marker comments:
#                                !run ID COMMAND        a run shown in the pages (!run -s: with its exit status)
#                                !region NAME ... !endregion NAME   a part of the program included on its own
#   docs/examples/data/        the files the examples read, copied into the run directory
#   docs/examples/snippets/    generated: <program>.F90 without the markers, and <program>-<region>.F90 (dedented)
#   docs/examples/output/      generated: <ID>.txt, "$ COMMAND" then its output (and [exit status N] with -s)
#   docs/public/figures/       generated, by scripts/figures.py once the examples have run
#
# The library is built by FoBiS (mode static-gnu) and every example is compiled against it exactly as a user program
# would be: `gfortran -I<mods> prog.F90 libhdfor.a` (with -fcheck: an example that reads out of bounds fails). The
# examples must print only what does not depend on the machine: explicit formats, no times, no compiler messages. Each
# program runs in a scratch directory with a minimal environment. The docs-examples workflow fails when the committed
# snippets or outputs differ from the regenerated ones.
#
# Usage: bash scripts/docs_examples.sh      (FC=/path/to/gfortran: another gfortran, the one fobis uses)
set -euo pipefail
root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
ex=$root/docs/examples
build=$root/build/docs-examples # git-ignored
lib=$root/lib/gnu/static        # fobis build --mode static-gnu
run_dir=$build/run
home=/home/user                 # how the run directory is shown
fc=${FC:-gfortran}
command -v "$fc" > /dev/null || { echo "docs_examples: compiler '$fc' not found (set FC)" >&2; exit 1; }
(cd "$root" && { [ -d src/third_party/PENF ] || fobis fetch; } && fobis build --mode static-gnu) > "$root/build-docs-examples.log" 2>&1 || {
  cat "$root/build-docs-examples.log"; echo "docs_examples: library build failed" >&2; exit 1; }
rm -f "$root/build-docs-examples.log"
rm -rf -- "$build"
mkdir -p "$build/bin" "$build/mod" "$run_dir" "$ex/snippets" "$ex/output"
cp -- "$ex"/data/* "$run_dir"/
rm -f -- "$ex"/snippets/*.F90 "$ex"/output/*.txt
markers='^ *!(run|region|endregion) '
dedent() { awk '{l[NR]=$0; if ($0 ~ /[^ ]/) {match($0, /^ */); if (m == "" || RLENGTH < m) m = RLENGTH}}
                END {for (i = 1; i <= NR; i++) print substr(l[i], m + 1)}' "$1"; }
for src in "$ex"/src/*.F90 "$ex"/mpi/*.F90; do
  name=$(basename "$src" .F90)
  grep -Ev "$markers" "$src" > "$ex/snippets/$name.F90" || true
  for region in $(sed -n 's/^ *!region \([A-Za-z0-9_-]*\).*/\1/p' "$src"); do
    awk -v r="$region" '$1 == "!endregion" && $2 == r {on = 0}
                        on && $0 !~ /^ *!(run|region|endregion) / {print}
                        $1 == "!region" && $2 == r {on = 1}' "$src" > "$build/region.F90"
    dedent "$build/region.F90" > "$ex/snippets/$name-$region.F90"
  done
done
for src in "$ex"/src/*.F90; do
  "$fc" -O2 -fcheck=bounds,do,mem,pointer -I"$lib/mod" -J"$build/mod" -o "$build/bin/$(basename "$src" .F90)" \
        "$src" "$lib/libhdfor.a"
done
path=$build/bin
run() { # run [-s] ID COMMAND
  local show=0 status=0
  if [ "$1" = -s ]; then show=1; shift; fi
  local id=$1; shift
  local cmd="$*"
  {
    printf '$ %s\n' "$cmd"
    (cd "$run_dir" && env -i HOME="$run_dir" PATH="$path:/usr/bin:/bin" SHELL=/bin/bash LC_ALL=C \
                     LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}" GFORTRAN_ERROR_BACKTRACE=0 bash -c "$cmd" < /dev/null 2>&1) || status=$?
    if [ $show = 1 ]; then printf '[exit status %d]\n' "$status"; fi
  } | sed -E -e "s|$run_dir|$home|g" > "$ex/output/$id.txt"
}
for src in "$ex"/src/*.F90; do
  while IFS= read -r line; do
    line=${line#*!run }
    if [ "${line%% *}" = -s ]; then line=${line#-s }; run -s "${line%% *}" "${line#* }"
    else run "${line%% *}" "${line#* }"; fi
  done < <(grep -E '^ *!run ' "$src" || true)
done
echo "docs_examples: $(ls "$ex"/src/*.F90 | wc -l) programs, $(ls "$ex"/output/*.txt | wc -l) runs"
# the figures of the pages: one is drawn from a file these runs write (plate.h5), the others from pages that may have changed
python3 "$root/scripts/figures.py"
python3 "$root/scripts/check_anchors.py" # every link to a part of a page leads to a heading of it

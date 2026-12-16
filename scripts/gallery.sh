#!/usr/bin/env bash
# Render the gallery of the landing pages: terminal captures of three examples of the tutorial, as SVG images.
#
#   docs/public/gallery/<name>.svg and <name>-dark.svg    generated here, never edited by hand
#
# HDFor draws no figures: the gallery shows what it writes and what the HDF5 tools read back. This script builds the
# library with fobis (mode static-gnu), compiles three examples of the tutorial against it as docs_examples.sh does,
# runs them in a scratch directory and captures, command by command, what they print and what h5ls and h5dump read
# from their files. The outputs are free of timings, dates and paths. Each image is a terminal window of 60 columns and
# 13 lines, rendered by scripts/ansi2svg.py in the documentation's colours (light and dark). Running it twice gives the
# same bytes.
#
# Usage: bash scripts/gallery.sh      (FC=/path/to/gfortran: another gfortran, the one fobis uses)
#   HDF5_ROOT=/path/to/hdf5   its bin/ supplies h5ls and h5dump, if they are not in PATH.
set -euo pipefail
root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
ex=$root/docs/examples
gallery=$root/docs/public/gallery
lib=$root/lib/gnu/static # fobis build --mode static-gnu
fc=${FC:-gfortran}
HDF5_ROOT=${HDF5_ROOT:-${HDF5_DIR:-}}
if [[ -n "$HDF5_ROOT" ]]; then export PATH="$HDF5_ROOT/bin:$PATH"; fi
for tool in "$fc" h5ls h5dump; do
  command -v "$tool" > /dev/null || { echo "gallery: '$tool' not found (set FC, or HDF5_ROOT for the HDF5 tools)" >&2; exit 1; }
done
tools=$(dirname "$(command -v h5dump)")
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT

(cd "$root" && { [ -d src/third_party/PENF ] || fobis fetch; } && fobis build --mode static-gnu) > "$scratch/build.log" 2>&1 || {
  cat "$scratch/build.log"; echo "gallery: library build failed" >&2; exit 1; }
mkdir -p "$scratch/bin" "$scratch/mod" "$scratch/run" "$scratch/captures"
cp -- "$ex"/data/* "$scratch/run"/
for name in t01_first_file t05_compression t06_robust_input; do
  "$fc" -O2 -I"$lib/mod" -J"$scratch/mod" -o "$scratch/bin/$name" "$ex/src/$name.F90" "$lib/libhdfor.a"
done

capture() { # capture [-s] ID COMMAND...: each command as typed, then what it prints (-s: and its exit status)
  local show=0
  if [ "$1" = -s ]; then show=1; shift; fi
  local id=$1; shift
  local command status
  for command in "$@"; do
    printf '$ %s\n' "$command"
    status=0
    (cd "$scratch/run" && env -i HOME="$scratch/run" PATH="$scratch/bin:$tools:/usr/bin:/bin" LC_ALL=C \
                          LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}" GFORTRAN_ERROR_BACKTRACE=0 \
                          bash -o pipefail -c "$command" < /dev/null 2>&1) || status=$?
    if [ $show = 1 ]; then printf '[exit status %d]\n' "$status"; fi
  done > "$scratch/captures/$id.txt"
}
capture files 't01_first_file' \
              'h5ls plate.h5' \
              'h5dump -H -d /temperature plate.h5'
capture compression 't05_compression' \
                    'h5dump -p -H -d /temperature double.h5 | grep -A3 FILTERS'
capture -s errors 't06_robust_input'

mkdir -p "$gallery"
rm -f -- "$gallery"/*.svg
image() { # image NAME TITLE CAPTURE
  python3 "$root/scripts/ansi2svg.py" --theme light --cols 60 --rows 13 --title "$2" "$scratch/captures/$3.txt" \
          "$gallery/$1.svg"
  python3 "$root/scripts/ansi2svg.py" --theme dark --cols 60 --rows 13 --title "$2" "$scratch/captures/$3.txt" \
          "$gallery/$1-dark.svg"
}
image files       'a file of HDFor, read by the HDF5 tools' files
image compression 'compressed in Fortran, no zlib'          compression
image errors      'four bad inputs, four messages'          errors
echo "gallery: $(ls "$gallery"/*.svg | wc -l) images in docs/public/gallery"

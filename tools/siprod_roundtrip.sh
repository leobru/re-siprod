#!/bin/sh
# Compile recovered Fortran with *FTN, DTRAN it, and diff against the
# original SIPROD listing in build/<NAME>.dtran.
#
# Usage: tools/siprod_roundtrip.sh [--fuzzy] NAME [source.f]
#   --fuzzy  also strip NTR,3 / NTR,22B before compare (FTN patch noise)
# Environment:
#   ROUND_OUT  working directory (default build/roundtrip)
# Exits 0 when normalized DTRAN listings match.
set -eu
fuzzy=
if [ "${1:-}" = "--fuzzy" ]; then
	fuzzy=1
	shift
fi
raw=$1
name=$(echo "$raw" | tr 'a-z' 'A-Z')
src=${2:-recovered/$(echo "$name" | tr '*/' '#_').f}
out=${ROUND_OUT:-build/roundtrip}
here=$(CDPATH= cd -- "$(dirname "$0")/.." && pwd)
mkdir -p "$out"
fn=$(echo "$name" | tr '*/' '#_')
ref=$here/build/$fn.dtran
if [ ! -f "$ref" ]; then
	echo "missing reference $ref" >&2
	exit 2
fi
if [ ! -f "$src" ]; then
	# allow relative src from repo root
	if [ -f "$here/$src" ]; then
		src=$here/$src
	else
		echo "missing source $src" >&2
		exit 2
	fi
fi

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cat > "$work/job.b6" << EOF
*name roundtrip
*disc:1/local
*libra:23
*call setftn:one,long
EOF
cat "$src" >> "$work/job.b6"
cat >> "$work/job.b6" << EOF
*call dtran($name)
*edit
*r:1
*ll
*ee
*end file
EOF

(cd "$work" && dubna job.b6) | sed '/,NAME,/,/,END,/!d' > "$out/$fn.dtran"
if [ ! -s "$out/$fn.dtran" ]; then
	cp "$work/job.b6" "$out/$fn.err"
	echo "FTN/DTRAN failed; see $out/$fn.err" >&2
	exit 1
fi

norm_flags=
if [ -n "$fuzzy" ]; then
	norm_flags=--strip-ntr-mode
fi
python3 "$here/tools/normalize_dtran.py" $norm_flags "$ref" -o "$out/$fn.ref.norm"
python3 "$here/tools/normalize_dtran.py" $norm_flags "$out/$fn.dtran" -o "$out/$fn.new.norm"

if cmp -s "$out/$fn.ref.norm" "$out/$fn.new.norm"; then
	if [ -n "$fuzzy" ]; then
		echo "MATCH-FUZZY $name"
	else
		echo "MATCH $name"
	fi
	exit 0
fi
echo "DIFF $name" >&2
diff -u "$out/$fn.ref.norm" "$out/$fn.new.norm" | head -160 >&2 || true
exit 1

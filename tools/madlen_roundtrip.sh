#!/bin/sh
# Assemble an annotated Madlen source with *MADLEN, DTRAN it, and diff
# against the original SIPROD listing in build/<NAME>.dtran.
#
# Usage: tools/madlen_roundtrip.sh NAME [source.mad]
# Environment:
#   ROUND_OUT  working directory (default build/roundtrip)
# Exits 0 when normalized DTRAN listings match.
set -eu
raw=$1
name=$(echo "$raw" | tr 'a-z' 'A-Z')
fn=$(echo "$name" | tr '*/' '#_')
src=${2:-madlen/$fn.mad}
out=${ROUND_OUT:-build/roundtrip}
here=$(CDPATH= cd -- "$(dirname "$0")/.." && pwd)
mkdir -p "$out"
ref=$here/build/$fn.dtran
if [ ! -f "$ref" ]; then
	echo "missing reference $ref" >&2
	exit 2
fi
if [ ! -f "$src" ]; then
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
*name madrt
*disc:1/local
*libra:23
*call setftn:one,long
*madlen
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

(cd "$work" && dubna job.b6) | sed '1,/*EDIT/d' | sed '/,NAME,/,/,END,/!d' > "$out/$fn.dtran"
if [ ! -s "$out/$fn.dtran" ]; then
	cp "$work/job.b6" "$out/$fn.err"
	echo "MADLEN/DTRAN failed; see $out/$fn.err" >&2
	exit 1
fi

python3 "$here/tools/normalize_dtran.py" "$ref" -o "$out/$fn.ref.norm"
python3 "$here/tools/normalize_dtran.py" "$out/$fn.dtran" -o "$out/$fn.new.norm"

if cmp -s "$out/$fn.ref.norm" "$out/$fn.new.norm"; then
	echo "MATCH $name"
	exit 0
fi
echo "DIFF $name" >&2
diff -u "$out/$fn.ref.norm" "$out/$fn.new.norm" | head -160 >&2 || true
exit 1

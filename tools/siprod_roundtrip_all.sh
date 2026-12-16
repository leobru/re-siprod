#!/bin/sh
# Round-trip every Fortran source under fortran/ (preferred) or recovered/.
# Usage: tools/siprod_roundtrip_all.sh [--fuzzy]
set -eu
here=$(CDPATH= cd -- "$(dirname "$0")/.." && pwd)
cd "$here"
fuzzy=
if [ "${1:-}" = "--fuzzy" ]; then
	fuzzy=--fuzzy
fi
status=$here/build/roundtrip-status.txt
mkdir -p build/roundtrip
: > "$status"
ok=0
fail=0
for src in fortran/*.f recovered/*.f; do
	[ -f "$src" ] || continue
	# Prefer fortran/ over recovered/ for the same module name.
	base=$(basename "$src" .f)
	if [ -f "fortran/$base.f" ] && [ "$src" != "fortran/$base.f" ]; then
		continue
	fi
	if tools/siprod_roundtrip.sh $fuzzy "$base" "$src" >> "$status" 2>&1; then
		ok=$((ok + 1))
	else
		fail=$((fail + 1))
		echo "FAIL $base" >> "$status"
	fi
done
echo "summary: match=$ok fail=$fail" | tee -a "$status"

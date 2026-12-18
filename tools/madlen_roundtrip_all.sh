#!/bin/sh
# Round-trip every Madlen source under madlen/.
# Usage: tools/madlen_roundtrip_all.sh
set -eu
here=$(CDPATH= cd -- "$(dirname "$0")/.." && pwd)
cd "$here"
status=$here/build/madlen-roundtrip-status.txt
mkdir -p build/roundtrip
: > "$status"
ok=0
fail=0
for src in madlen/*.mad; do
	[ -f "$src" ] || continue
	fn=$(basename "$src" .mad)
	name=$(echo "$fn" | tr '#_' '*/')
	if tools/madlen_roundtrip.sh "$name" "$src" >> "$status" 2>&1; then
		ok=$((ok + 1))
	else
		fail=$((fail + 1))
		echo "FAIL $name" >> "$status"
	fi
done
echo "summary: match=$ok fail=$fail" | tee -a "$status"

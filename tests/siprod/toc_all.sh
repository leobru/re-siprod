#!/bin/sh
# Regression for unused TURINYS (TOC) harnesses.
# Usage: tests/siprod/toc_all.sh [-u]     (-u: rewrite cases/toc-*.out)
set -u
D=$(CDPATH= cd -- "$(dirname "$0")" && pwd)
update=0
[ "${1:-}" = -u ] && update=1
fail=0
tmp=$(mktemp)
trap 'rm -f "$tmp"' EXIT
for case in basic wide err101; do
    exp=$D/cases/toc-$case.out
    # File redirect (not $(...)): ENDTUR pads the sheet with trailing blank lines.
    "$D/toc_run.sh" "$case" > "$tmp"
    if [ $update = 1 ]; then
        cp "$tmp" "$exp"
        echo "upd  toc-$case"
    elif [ ! -f "$exp" ]; then
        echo "MISS toc-$case (no $exp)"
        fail=1
    elif cmp -s "$tmp" "$exp"; then
        echo "ok   toc-$case"
    else
        echo "FAIL toc-$case"
        fail=1
    fi
done
exit $fail

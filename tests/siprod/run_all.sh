#!/bin/sh
# Regression set: run every tests/siprod/cases/*.txt through SIPROD (run.sh)
# and compare with the expected output in the matching .out file.
# Usage: tests/siprod/run_all.sh [-u] [-T]
#   -u  rewrite .out files
#   -T  run every case with the table-of-contents overrides (run.sh -T);
#       tur-*.txt cases always use them
set -u
D=$(cd "$(dirname "$0")" && pwd)
update=0 toc=
while getopts uT o; do
    case $o in
    u) update=1 ;;
    T) toc=-T ;;
    *) sed -n '4,7s/^# \{0,1\}//p' "$0" >&2; exit 2 ;;
    esac
done
fail=0
for t in "$D"/cases/*.txt; do
    exp=${t%.txt}.out
    opt=$toc
    case $(basename "$t") in tur-*) opt=-T ;; esac
    # shellcheck disable=SC2086
    got=$("$D/run.sh" $opt "$t")
    if [ $update = 1 ]; then
        printf '%s\n' "$got" > "$exp"
    elif printf '%s\n' "$got" | cmp -s - "$exp"; then
        echo "ok   $(basename "$t" .txt)"
    else
        echo "FAIL $(basename "$t" .txt)"
        fail=1
    fi
done
exit $fail

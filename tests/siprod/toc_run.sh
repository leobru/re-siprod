#!/bin/sh
# Run a TURINYS (TOC) harness against the SIPROD personal library on
# disk 2248 (*PERSO:672702), with a local ENDPUS stub so WRITUR can link.
#
# Usage: tests/siprod/toc_run.sh [-r] CASE
#   CASE   basic | wide | err101
#   -r     raw: print the whole dispak output
set -eu
usage() { sed -n '2,9s/^# \{0,1\}//p' "$0" >&2; exit 2; }
raw=0
[ "${1:-}" = -r ] && { raw=1; shift; }
[ $# -eq 1 ] || usage
case=$1
D=$(CDPATH= cd -- "$(dirname "$0")" && pwd)
TOC=$D/toc
case $case in
basic)  main=TOCBAS; src=$TOC/TOCBAS.f ;;
wide)   main=TOCWID; src=$TOC/TOCWID.f ;;
err101) main=TOC101; src=$TOC/TOC101.f ;;
*) echo "unknown case: $case" >&2; usage ;;
esac

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
{
    echo 'ШИФР 419900ЗС5^ОЗУ 32^ТРА 100^АЦП 64^ЛЕН 67(2248)^ЕЕВ1А3'
    echo "*name $main"
    echo '*no lo'
    echo '*perso:672702'
    echo '*call yesmemory'
    echo '*fortran'
    cat "$TOC/ENDPUS.f"
    echo "*main $main"
    echo '*fortran'
    cat "$src"
    echo '*execute'
    echo '*end file'
    echo '``````'
    echo 'ЕКОНЕЦ'
} > "$work/job.b6"

(cd "$work" && dispak job.b6) > "$work/out.txt" 2>&1 || true
if [ $raw = 1 ]; then
    cat "$work/out.txt"
else
    sed -e '1,/\*Е[XХ]Е[CС]UТЕ/d' -e '/^ КОНЕЦ ЗАДАЧИ/,$d' "$work/out.txt"
fi

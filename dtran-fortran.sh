#!/bin/sh -x
# Usage: dtran-fortran.sh <fortran program> <routine name>
fn=`echo "$2" | tr '*/' '#_'`
cat << EOF > tmp$$
*name dtran-fortran
*disc:1/local
*libra:23
*call setftn:one,long
EOF
cat "$1" >> tmp$$
cat << EOF >> tmp$$
*call dtran($2)
EOF
if [ -f "$fn.dtr" ]; then
	cat "$fn.dtr" >> tmp$$
fi
cat << EOF >> tmp$$
*edit
*r:1
*ll
*ee
*end file
EOF
dubna tmp$$ | sed '/,NAME,/,/,END,/!d' > $fn.deftn
if [ -s "$fn.deftn" ]; then
	rm tmp$$
else
	mv tmp$$ $fn.err
fi

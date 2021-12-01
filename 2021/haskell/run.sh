#!/bin/sh
find dist-newstyle/build -name "$1" -type f -exec ln -fs "{}" $1 ";"
./$1 $2 $3

#!/bin/sh
set -eu
cd "$(dirname "$0")/../.."
d=$(mktemp -d)
trap 'rm -rf "$d"' EXIT
mkdir "$d/lib" "$d/pkg"
cp -R DESCRIPTION NAMESPACE R data inst man src "$d/pkg/"
cp tools/kde2/rss.c "$d/"
(cd "$d" && R CMD SHLIB rss.c)
R CMD INSTALL --preclean --no-multiarch -l "$d/lib" "$d/pkg"
export KDE_LIB="$d/lib" KDE_RSS="$d/rss.so"
Rscript --vanilla tools/kde2/run.R "$@"

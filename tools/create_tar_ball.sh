#!/bin/bash
#
# Create the release tarballs (tar.gz, tar.bz2, tar.xz) and the FlexiBLAS
# Octave interface package. The version can be given as the first argument;
# otherwise the default below is used, which is kept up to date by
# tools/new-version.sh.
VERSION=3.6.0
if [ $# -ge 1 ]; then
    VERSION=$1
fi

if [ -z "$DESTDIR" ]; then
    DESTDIR="$(pwd)/../"
fi

D=$(pwd)
TB=$(pwd)/../flexiblas-${VERSION}.tar
TGZ=$(pwd)/../flexiblas-${VERSION}.tar.gz
TBZ2=$(pwd)/../flexiblas-${VERSION}.tar.bz2
TXZ=$(pwd)/../flexiblas-${VERSION}.tar.xz

find . -type d -name "__pycache__" -exec rm -rf {} +
find . -type d -name ".ipynb_checkpoints" -exec rm -rf {} +

git archive --format tar.gz --prefix flexiblas-${VERSION}/ v${VERSION} > "${TGZ}"
gunzip -f -d --keep "${TGZ}"
bzip2 -v  -f --keep "${TB}"
xz -f -z -v --keep "${TB}"

# Build the Octave interface package from the staging copy
cd tools
bash ./create-oct-package.sh
mv flexiblas-octave.tar.gz "${DESTDIR}/flexiblas-octave-${VERSION}.tar.gz"

cd "$DESTDIR"
md5sum flexiblas-$VERSION.tar.gz flexiblas-$VERSION.tar.bz2 flexiblas-$VERSION.tar.xz flexiblas-octave-${VERSION}.tar.gz > flexiblas-${VERSION}.md5sum
sha512sum flexiblas-$VERSION.tar.gz flexiblas-$VERSION.tar.bz2 flexiblas-$VERSION.tar.xz flexiblas-octave-${VERSION}.tar.gz > flexiblas-${VERSION}.sha512sum

cd "$D"
rm -rf $TMPDIR

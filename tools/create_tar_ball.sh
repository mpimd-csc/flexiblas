#!/bin/bash
#
# Create the release tarballs (tar.gz, tar.bz2, tar.xz) and the FlexiBLAS
# Octave interface package. The version can be given as the first argument;
# otherwise the default below is used, which is kept up to date by
# tools/new-version.sh.
VERSION=3.5.0
if [ $# -ge 1 ]; then
    VERSION=$1
fi

if [ -z "$DESTDIR" ]; then
    DESTDIR="$(pwd)/../"
fi

TB=$(pwd)/../fb-inter.tar

find . -type d -name "__pycache__" -exec rm -rf {} +
find . -type d -name ".ipynb_checkpoints" -exec rm -rf {} +

# Intermediate tarball: everything except build directories and the tools
# directory (added back selectively below). Note: "*" does not match dot
# files, so no dot folders (.git, .github, .gitlab, ...) end up in the
# release tarball. The dot files are kept, .version is required by
# tools/get_version.sh inside a source tarball.
tar -c --exclude="build*" --exclude="tools*" -f "$TB" * .editorconfig .gitignore .version

echo "Intermediate tar-ball.. $TB"
D=`pwd`
TMPDIR=`mktemp -d`
echo $TMPDIR
mkdir -p $TMPDIR
cd $TMPDIR
mkdir -p flexiblas-$VERSION && cd flexiblas-$VERSION
tar xf $TB
mkdir -p tools
cp -a ${D}/tools/codegen tools/
cp -a ${D}/tools/backend_builder/ tools/
cp -a ${D}/tools/flexiblas-octave/ tools/
cp -a ${D}/tools/create-oct-package.sh tools/
cp -a ${D}/tools/get_version.sh tools/get_version.sh

cd $TMPDIR
echo "Create ${DESTDIR}/flexiblas-$VERSION.tar.gz"
tar czf "${DESTDIR}/flexiblas-$VERSION.tar.gz" flexiblas-$VERSION
echo "Create ${DESTDIR}/flexiblas-$VERSION.tar.bz2"
tar cjf "${DESTDIR}/flexiblas-$VERSION.tar.bz2" flexiblas-$VERSION
echo "Create ${DESTDIR}/flexiblas-$VERSION.tar.xz"
tar cJf "${DESTDIR}/flexiblas-$VERSION.tar.xz" flexiblas-$VERSION

# Build the Octave interface package from the staging copy
cd $TMPDIR/flexiblas-$VERSION/tools
bash ./create-oct-package.sh
mv flexiblas-octave.tar.gz "${DESTDIR}/flexiblas-octave-${VERSION}.tar.gz"

cd "$DESTDIR"
md5sum flexiblas-$VERSION.tar.gz flexiblas-$VERSION.tar.bz2 flexiblas-$VERSION.tar.xz flexiblas-octave-${VERSION}.tar.gz > flexiblas-${VERSION}.md5sum
sha512sum flexiblas-$VERSION.tar.gz flexiblas-$VERSION.tar.bz2 flexiblas-$VERSION.tar.xz flexiblas-octave-${VERSION}.tar.gz > flexiblas-${VERSION}.sha512sum

cd "$D"
rm -rf $TMPDIR

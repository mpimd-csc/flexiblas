#!/bin/bash

# The version must be given as MAJOR.MINOR.PATCH, e.g. 3.6.1
if ! echo "$1" | grep -Eq '^[0-9]+\.[0-9]+\.[0-9]+$'; then
    echo "Usage: $0 MAJOR.MINOR.PATCH" >&2
    exit 1
fi

# The release replaces the first CHANGELOG heading ("Next:" / "next"),
# which must be present. Checked before anything is modified.
if ! head -n 1 CHANGELOG | grep -Eq '^[Nn]ext:?$'; then
    echo "CHANGELOG: first heading is not 'Next:' - aborting, nothing was modified." >&2
    exit 1
fi

MAJOR=$(echo $1 | cut -d. -f 1)
MINOR=$(echo $1 | cut -d. -f 2)
PATCH=$(echo $1 | cut -d. -f 3)

sed -i -e "s/^version.*\$/version: $1/g" CODE
sed -i -e "s/^version.*\$/version: $1/g" CITATION.cff
sed -i -e "s/^Version.*\$/Version: $1/g" tools/flexiblas-octave/DESCRIPTION
sed -i -e "s/^VERSION=.*\$/VERSION=$1/g" tools/create_tar_ball.sh
sed -i -e "/^PROJECT/ s/VERSION [0-9]\+\.[0-9]\+\.[0-9]\+/VERSION $1/g" CMakeLists.txt
sed -i -e "s/Version [0-9]\+\.[0-9]\+\.[0-9]\+/Version $1/g" README.md

# Replace the first CHANGELOG heading ("Next:" / "next") by the released
# version and today's date, followed by an underline of the same length.
HEADING="$1 ($(LC_TIME=C date +"%B %-d, %Y"))"
UNDERLINE=$(printf '%*s' "${#HEADING}" '' | tr ' ' '-')
sed -i -e "1s/.*/$HEADING/" -e "2s/.*/$UNDERLINE/" CHANGELOG

# Stamp the release date (ISO format) in CODE, CITATION.cff and the Octave
# DESCRIPTION via the dedicated helper, so it stays in one place.
bash tools/update-date.sh

cat > ./.version << EOF
MAJOR=$MAJOR
MINOR=$MINOR
PATCH=$PATCH
EOF



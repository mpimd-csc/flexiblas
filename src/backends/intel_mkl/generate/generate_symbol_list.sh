#!/usr/bin/env sh
# SPDX-License-Identifier LGPL-3.0-or-later
# Copyright 2026 Martin Koehler, MPI Magdeburg
#

while read version
do
    podman run -v $(pwd):/workspace --rm -t intel-base /bin/bash /workspace/mkl_symbol.sh $version
done < mkl_version_list.txt

cp -v *.lst ../

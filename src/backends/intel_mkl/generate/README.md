Symbol Extraction from MKL
==========================

The scripts in this directory are used to check and extract the symbols from the
MKL library. Before starting, a base OCI image must be built:
```shell
podman build -t intel-base .

```

Afterwards, run
```
bash generate_symbol_list.sh
```
to check an extract all BLAS/LAPACK symbols from the MKL. The tested MKL versions
are listed in `mkl_version_list.txt`

If enough resources are available, one can also run the tests in parallel:
```
cat mkl_version_list.txt | parallel podman run -v $(pwd):/workspace --rm -t intel-base /bin/bash /workspace/mkl_symbol.sh {}
```
This requires GNU parallel to be installed.


Afterwards, generate the final symbol lists using:
```bash
for i in *.lst ; do  cat $i | sort | uniq > ../$i ; done
```


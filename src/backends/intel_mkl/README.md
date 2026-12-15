Intel (oneAPI) MKL backend
==========================

This backend is used to setup the MKL. The main difference to the generic
backend is, that it adjust the calling sequence for some ext-blas calls.


The dummy files are generated using:
```bash
for i in *.lst; do out=$(basename $i .lst) ; python generate/symbols_to_decls.py -o ${out}.c --no-main $i; done
```

For generating the symbol files look in `generate/`


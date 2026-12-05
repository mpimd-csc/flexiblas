//    SPDX-License-Identifier: LGPL-3.0-or-later
/*
   This file is part of FlexiBLAS, a BLAS/LAPACK interface wrapper library.
   Copyright (C) 2013-2026 Martin Koehler

   This program is free software; you can redistribute it and/or
   modify it under the terms of the GNU Lesser General Public
   License as published by the Free Software Foundation; either
   version 3 of the License, or (at your option) any later version.

   This program is distributed in the hope that it will be useful,
   but WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
   Lesser General Public License for more details.

   You should have received a copy of the GNU Lesser General Public License
   along with this program; if not, write to the Free Software Foundation,
   Inc., 51 Franklin Street, Fifth Floor, Boston, MA  02110-1301, USA.
   */


#include <stdlib.h>
#include <stdio.h>
#include <string.h>
#include <sys/types.h>
#include <sys/stat.h>
#include <unistd.h>
#include <complex.h>
#include <stdarg.h>

#include "flexiblas.h"
#include "flexiblas_fortran_char_len.h"

#include <dlfcn.h>
#ifndef RTLD_DEFAULT
# define RTLD_DEFAULT   ((void *) 0)
#endif

void flexiblas_internal_xerbla FLEXIBLAS_FORTRAN_XERBLA_ARGS;
#ifdef FLEXIBLAS_ABI_IBM
#ifdef __ELF__
#pragma weak xerbla_
#pragma weak xerbla
void xerbla_ FLEXIBLAS_FORTRAN_XERBLA_ARGS __attribute__ (( alias ("flexiblas_internal_xerbla")));
void xerbla FLEXIBLAS_FORTRAN_XERBLA_ARGS __attribute__ (( alias ("flexiblas_internal_xerbla")));
#else
void xerbla_ FLEXIBLAS_FORTRAN_XERBLA_ARGS {
    flexiblas_internal_xerbla(SNAME, Info, len);
}
void xerbla FLEXIBLAS_FORTRAN_XERBLA_ARGS {
    flexiblas_internal_xerbla(SNAME, Info, len);
}
#endif

#else

#if defined(__ELF__) || ((defined (__PGI) || defined(__NVCOMPILER)) && (defined(__linux__)  || defined(__unix__)))
void xerbla_ FLEXIBLAS_FORTRAN_XERBLA_ARGS __attribute__ ((weak, alias ("flexiblas_internal_xerbla")));
void xerbla  FLEXIBLAS_FORTRAN_XERBLA_ARGS __attribute__ ((weak, alias ("flexiblas_internal_xerbla")));

#else
/* #pragma weak xerbla_
#pragma weak xerbla
#pragma weak XERBLA
*/

/*
#ifdef _WIN32
__declspec(dllexport)
#endif */
void xerbla_ FLEXIBLAS_FORTRAN_XERBLA_ARGS {
    flexiblas_internal_xerbla(SNAME, Info, len);
}

/*
#ifdef _WIN32
__declspec(dllexport)
#endif
*/
void xerbla FLEXIBLAS_FORTRAN_XERBLA_ARGS {
    flexiblas_internal_xerbla(SNAME, Info, len);
}

/* #ifdef _WIN32
__declspec(dllexport)
#endif
*/

void XERBLA FLEXIBLAS_FORTRAN_XERBLA_ARGS {
    	flexiblas_internal_xerbla(SNAME, Info, len);
}
#endif
#endif


#define FLEXIBLAS_FUNCTION_POINTER_ASSIGN2(dst, src) \
    do {                                             \
        __typeof__(dst) _tmp = (src);                \
        memcpy(&(dst), &_tmp, sizeof(dst));          \
    } while (0)

int __flexiblas_setup_xerbla(flexiblas_backend_t *backend)
{
    /* Check if the user supplied a XERBLA function  */
    flexiblas_fortran_xerbla_t xerbla_symbol1, xerbla_symbol2, flexiblas_xerbla_symbol;
    /* RTLD_DEFAULT is NULL with glibc, and __flexiblas_lookup_fortran_function
     * returns NULL for a NULL handle: search the global scope through the
     * handle of the program instead. */
    void *program_handle = dlopen(NULL, RTLD_LAZY);
    FLEXIBLAS_FUNCTION_POINTER_ASSIGN(xerbla_symbol1, __flexiblas_lookup_fortran_function(backend->library_handle,"xerbla", NULL));
    FLEXIBLAS_FUNCTION_POINTER_ASSIGN(xerbla_symbol2, __flexiblas_lookup_fortran_function(program_handle,"xerbla", NULL));
    if (program_handle != NULL)
        dlclose(program_handle);
    FLEXIBLAS_FUNCTION_POINTER_ASSIGN2(flexiblas_xerbla_symbol, flexiblas_internal_xerbla);
    intptr_t xerbla_symbol1_int;
    intptr_t xerbla_symbol2_int;
    intptr_t flexiblas_xerbla_symbol_int;

    memcpy(&xerbla_symbol1_int, &xerbla_symbol1, sizeof(void*));
    memcpy(&xerbla_symbol2_int, &xerbla_symbol2, sizeof(void*));
    memcpy(&flexiblas_xerbla_symbol_int, &flexiblas_xerbla_symbol, sizeof(void*));

    DPRINTF(1, "Available XERBLA ( backend: 0x%lx, user defined: 0x%lx, FlexiBLAS: 0x%lx )\n",
            (unsigned long)(xerbla_symbol1_int),
            (unsigned long)(xerbla_symbol2_int),
            (unsigned long)(flexiblas_xerbla_symbol_int));
    if (flexiblas_internal_xerbla == xerbla_symbol2 || xerbla_symbol2 == NULL) {
        DPRINTF(1,"Use XERBLA of the BLAS backend.\n");
        backend->xerbla = xerbla_symbol1;
    } else {
        DPRINTF(1,"Use XERBLA supplied by the user.\n");
        backend->xerbla = xerbla_symbol2;
        if (backend->set_xerbla_function)
            backend->set_xerbla_function(xerbla_symbol2);
    }
    return 0;
}

void flexiblas_internal_xerbla FLEXIBLAS_FORTRAN_XERBLA_ARGS {
    if (current_backend->xerbla == NULL) {
        int _info = (int) *Info;
        char * ptr = malloc ( sizeof(char) * (len + 1));
        strncpy(ptr, SNAME, len);
        ptr[len] = '\0';
        fprintf(stderr,"XERBLA: Parameter %d was incorrect on entry to %s\n", _info , ptr);
        free(ptr);
        return;
    }
    current_backend->xerbla(SNAME, Info, len);
    return;
}

/* XERBLA_ARRAY handler */

#define FLEXIBLAS_MAX_ROUTINE_NAME 32
void xerbla_array_ (char *srname_array, Int *srname_len, Int *info, flexiblas_fortran_charlen_t srname_array_len)
{
    size_t k = 0;
    size_t len = 0;
    if (*srname_len > 0 ) len = (size_t) *srname_len;
    (void) srname_array_len;
    char tmp[FLEXIBLAS_MAX_ROUTINE_NAME];
    if (len >= FLEXIBLAS_MAX_ROUTINE_NAME) len = FLEXIBLAS_MAX_ROUTINE_NAME-1;
    tmp[len] = '\0';

    for(k = 0; k < len; k++) tmp[k] = srname_array[k];

    flexiblas_internal_xerbla(tmp, info, len);
    return;
}

void xerbla_array(char *srname_array, Int *srname_len, Int *info, flexiblas_fortran_charlen_t srname_array_len)
{
    xerbla_array_(srname_array, srname_len, info, srname_array_len);
}

void XERBLA_ARRAY(char *srname_array, Int *srname_len, Int *info, flexiblas_fortran_charlen_t srname_array_len)
{
    xerbla_array_(srname_array, srname_len, info, srname_array_len);
}



/*
 * CBLAS related stuff
 */

#ifdef FLEXIBLAS_CBLAS

#include "cblas.h"
int RowMajorStrg = 0;

void internal_cblas_xerbla(CBLAS_INT _info, const char *rout, const char *form, ...)
{
    extern int RowMajorStrg;
    char empty[1] = "";
    va_list argptr;

    va_start(argptr, form);
    Int info = _info;

    if (RowMajorStrg)
    {
        if (strstr(rout,"gemm") != 0)
        {
            if      (info == 5 ) info =  4;
            else if (info == 4 ) info =  5;
            else if (info == 11) info =  9;
            else if (info == 9 ) info = 11;
        }
        else if (strstr(rout,"symm") != 0 || strstr(rout,"hemm") != 0)
        {
            if      (info == 5 ) info =  4;
            else if (info == 4 ) info =  5;
        }
        else if (strstr(rout,"trmm") != 0 || strstr(rout,"trsm") != 0)
        {
            if      (info == 7 ) info =  6;
            else if (info == 6 ) info =  7;
        }
        else if (strstr(rout,"gemv") != 0)
        {
            if      (info == 4)  info = 3;
            else if (info == 3)  info = 4;
        }
        else if (strstr(rout,"gbmv") != 0)
        {
            if      (info == 4)  info = 3;
            else if (info == 3)  info = 4;
            else if (info == 6)  info = 5;
            else if (info == 5)  info = 6;
        }
        else if (strstr(rout,"ger") != 0)
        {
            if      (info == 3) info = 2;
            else if (info == 2) info = 3;
            else if (info == 8) info = 6;
            else if (info == 6) info = 8;
        }
        else if ( (strstr(rout,"her2") != 0 || strstr(rout,"hpr2") != 0)
                && strstr(rout,"her2k") == 0 )
        {
            if      (info == 8) info = 6;
            else if (info == 6) info = 8;
        }
    }

    if (info)
        fprintf(stderr, "Parameter %d to routine %s was incorrect\n", (int) info, rout);
    vfprintf(stderr, form, argptr);
    va_end(argptr);
    if (info) {
        if ( !info) {
            FC_GLOBAL(xerbla,XERBLA)(empty, &info, 0);
        }
    }
}
void cblas_xerbla(CBLAS_INT info, const char *rout, const char *form, ...)
#if defined(__ELF__) || ((defined (__PGI) || defined(__NVCOMPILER)) && (defined(__linux__) || defined(__unix__)))
 __attribute__ ((weak, alias ("internal_cblas_xerbla")));
#else
{
    va_list ap;
    void (*fn) ( CBLAS_INT, const char*, const char*, ...);
    size_t a1, a2, a3, a4, a5;
    va_start(ap, form);
    if ( current_backend->cblas_xerbla != NULL) {
        FLEXIBLAS_FUNCTION_POINTER_ASSIGN(fn, current_backend->cblas_xerbla);
        fn(info, rout, form, a1, a2, a3, a4, a5);
    } else {
        internal_cblas_xerbla(info, rout, form, a1, a2, a3, a4, a5);
    }
    va_end(ap);
}
#endif


#ifdef __ELF__
CBLAS_INT  internal_cblas_errprn(CBLAS_INT ierr, CBLAS_INT info, const char *form, ...);
CBLAS_INT  cblas_errprn(CBLAS_INT ierr, CBLAS_INT info, const char *, ...) __attribute__ ((weak, alias ("internal_cblas_errprn")));
CBLAS_INT  internal_cblas_errprn(CBLAS_INT ierr, CBLAS_INT info, const char *form, ...)
#else
CBLAS_INT cblas_errprn(CBLAS_INT ierr, CBLAS_INT info,const char *form, ...)
#endif
{

    va_list argptr;

    va_start(argptr, form);
#ifdef GCCWIN
    vprintf(form, argptr);
#else
    vfprintf(stderr, form, argptr);
#endif
    va_end(argptr);
    if ( ierr < info )
        return ierr;
    else
        return info;
}

int __flexiblas_setup_cblas_xerbla(flexiblas_backend_t *backend)
{
    /* Check if the user supplied a cblas_xerbla function */
    void *xerbla_symbol1 = __flexiblas_dlsym(backend->library_handle,"cblas_xerbla");
    void *xerbla_symbol2 = __flexiblas_dlsym(RTLD_DEFAULT,"cblas_xerbla");
    void *internal;
#ifndef __APPLE__
    void (*flexiblas_internal)(CBLAS_INT, const char *, const char *, ...);
    flexiblas_internal = internal_cblas_xerbla;
    *(void **) &internal = *((void**) & flexiblas_internal);
#else
    *(void**) &internal = (void*) &cblas_xerbla;
#endif
    DPRINTF(1, "Available CBLAS_XERBLA ( backend: 0x%lx, user defined: 0x%lx, FlexiBLAS: 0x%lx )\n",
            (unsigned long)((void*)xerbla_symbol1),
            (unsigned long)((void*)xerbla_symbol2),
            (unsigned long)((void*)internal));
    if (internal == xerbla_symbol2) {
        DPRINTF(1,"Use CBLAS_XERBLA of the BLAS backend.\n");
        backend->cblas_xerbla = xerbla_symbol1;
    } else {
        DPRINTF(1, "Use CBLAS_XERBLA supplied by the user.\n");
        backend->cblas_xerbla = xerbla_symbol2;
    }
    return 0;
}

#endif

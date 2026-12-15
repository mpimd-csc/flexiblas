
CONFIGURE_FILE(${CMAKE_CURRENT_SOURCE_DIR}/flexiblas_api.h.in ${CMAKE_BINARY_DIR}/include/flexiblas_api.h)


ADD_SUBDIRECTORY(fallback_blas)

IF(LAPACK)
    ADD_SUBDIRECTORY(fallback_lapack)
ENDIF()

SET (TOOL_SRC
    paths.c
    hooks.c
    utils.c
    sh_utils.c
    common.c
    )

SET (COMMON_SRC
    mgmt/hooks.c
    mgmt.c
    flexiblas_printf.c
    ${TOOL_SRC}
)

SET ( SRC
    flexiblas.c
    flexiblas_api.c
    loader.c
    xerbla.c
    lsame.c
    set_num_threads.c
    cabs.c
    ${COMMON_SRC}
    )

SET (FLEXIBLAS_MGMT_SRC
    ${COMMON_SRC}
    )

SET (FLEXIBLAS_API_SRC
    flexiblas_api_standalone.c
    sh_utils.c
    paths.c
    common.c
    flexiblas_printf.c
    )

IF ( FLEXIBLAS_ABI_INTEL)
    SET (SRC ${SRC} wrapper_blas_intel.c)
ELSE ()
    SET (SRC ${SRC} wrapper_blas_gnu.c)
ENDIF()

SET (CBLAS_SRC
    wrapper_cblas.c
)
IF (CBLAS STREQUAL ON)
    SET (SRC ${SRC} ${CBLAS_SRC})
ENDIF()

#
# LAPACK
#
IF ( LAPACK )
    # 3.7.1 and 3.7.0 share the same api/abi
    IF(LAPACK_API_VERSION STREQUAL "3.12.1")
        SET(_LAPACK_FILE_SUFFIX 3_12_1)
        SET(_LAPACKE_FILE_SUFFIX 3_12_1)
    ELSEIF (LAPACK_API_VERSION STREQUAL "3.12.1-wodprc")
        SET(_LAPACK_FILE_SUFFIX 3_12_1_wodprc)
        SET(_LAPACKE_FILE_SUFFIX 3_12_1_wodprc)
    ELSEIF(LAPACK_API_VERSION STREQUAL "3.12.0")
        SET(_LAPACK_FILE_SUFFIX 3_12_0)
        SET(_LAPACKE_FILE_SUFFIX 3_12_0)
    ELSEIF (LAPACK_API_VERSION STREQUAL "3.12.0-wodprc")
        SET(_LAPACK_FILE_SUFFIX 3_12_0_wodprc) #
        SET(_LAPACKE_FILE_SUFFIX 3_12_0_wodprc) #
    ELSEIF(LAPACK_API_VERSION STREQUAL "3.11.0")
        SET(_LAPACK_FILE_SUFFIX 3_11_0)
        SET(_LAPACKE_FILE_SUFFIX 3_11_0)
    ELSEIF (LAPACK_API_VERSION STREQUAL "3.11.0-wodprc")
        SET(_LAPACK_FILE_SUFFIX 3_11_0_wodprc) #
        SET(_LAPACKE_FILE_SUFFIX 3_11_0_wodprc) #
    ELSEIF(LAPACK_API_VERSION STREQUAL "3.10.1")
        SET(_LAPACK_FILE_SUFFIX 3_10_1)
        SET(_LAPACKE_FILE_SUFFIX 3_10_1)
    ELSEIF (LAPACK_API_VERSION STREQUAL "3.10.1-wodprc")
        SET(_LAPACK_FILE_SUFFIX 3_10_1_wodprc) #
        SET(_LAPACKE_FILE_SUFFIX 3_10_1_wodprc) #
    ELSEIF(LAPACK_API_VERSION STREQUAL "3.10.0")
        SET(_LAPACK_FILE_SUFFIX 3_10_0)
        SET(_LAPACKE_FILE_SUFFIX 3_10_0)
    ELSEIF (LAPACK_API_VERSION STREQUAL "3.10.0-wodprc")
        SET(_LAPACK_FILE_SUFFIX 3_10_0_wodprc) #
        SET(_LAPACKE_FILE_SUFFIX 3_10_0_wodprc) #
    ELSEIF(LAPACK_API_VERSION STREQUAL "3.9.1")
        SET(_LAPACK_FILE_SUFFIX 3_9_1)
        SET(_LAPACKE_FILE_SUFFIX 3_9_1)
    ELSEIF (LAPACK_API_VERSION STREQUAL "3.9.1-wodprc")
        SET(_LAPACK_FILE_SUFFIX 3_9_1_wodprc)
        SET(_LAPACKE_FILE_SUFFIX 3_9_1_wodprc)
    ELSEIF(LAPACK_API_VERSION STREQUAL "3.9.0")
        SET(_LAPACK_FILE_SUFFIX 3_9_0)
        SET(_LAPACKE_FILE_SUFFIX 3_9_0)
    ELSEIF (LAPACK_API_VERSION STREQUAL "3.9.0-wodprc")
        SET(_LAPACK_FILE_SUFFIX 3_9_0_wodprc)
        SET(_LAPACKE_FILE_SUFFIX 3_9_0_wodprc)
    ELSEIF(LAPACK_API_VERSION STREQUAL "3.8.0")
        SET(_LAPACK_FILE_SUFFIX 3_8_0)
        SET(_LAPACKE_FILE_SUFFIX 3_8_0)
    ELSEIF (LAPACK_API_VERSION STREQUAL "3.8.0-wodprc")
        SET(_LAPACK_FILE_SUFFIX 3_8_0_wodprc)
        SET(_LAPACKE_FILE_SUFFIX 3_8_0_wodprc)
    ELSEIF(LAPACK_API_VERSION STREQUAL "3.7.1")
        SET(_LAPACK_FILE_SUFFIX 3_7_0)
        SET(_LAPACKE_FILE_SUFFIX 3_7_0)
    ELSEIF (LAPACK_API_VERSION STREQUAL "3.7.1-wodprc")
        SET(_LAPACK_FILE_SUFFIX 3_7_0_wodprc)
        SET(_LAPACKE_FILE_SUFFIX 3_7_0_wodprc)
    ELSEIF(LAPACK_API_VERSION STREQUAL "3.7.0")
        SET(_LAPACK_FILE_SUFFIX 3_7_0)
        SET(_LAPACKE_FILE_SUFFIX 3_7_0)
    ELSEIF (LAPACK_API_VERSION STREQUAL "3.7.0-wodprc")
        SET(_LAPACK_FILE_SUFFIX 3_7_0_wodprc)
        SET(_LAPACKE_FILE_SUFFIX 3_7_0_wodprc)
    ELSEIF(LAPACK_API_VERSION STREQUAL "3.6.1")
        SET(_LAPACK_FILE_SUFFIX 3_6_1)
        SET(_LAPACKE_FILE_SUFFIX 3_6_1)
    ELSEIF (LAPACK_API_VERSION STREQUAL "3.6.1-wodprc")
        SET(_LAPACK_FILE_SUFFIX 3_6_1_wodprc)
        SET(_LAPACKE_FILE_SUFFIX 3_6_1_wodprc)
    ELSEIF (LAPACK_API_VERSION STREQUAL "3.6.0")
        SET(_LAPACK_FILE_SUFFIX 3_6_0)
        SET(_LAPACKE_FILE_SUFFIX 3_6_0)
    ELSEIF (LAPACK_API_VERSION STREQUAL "3.6.0-wodprc")
        SET(_LAPACK_FILE_SUFFIX 3_6_0_wodprc)
        SET(_LAPACKE_FILE_SUFFIX 3_6_0_wodprc)
    ELSEIF (LAPACK_API_VERSION STREQUAL "3.5.0")
        SET(_LAPACK_FILE_SUFFIX 3_5_0) #
    ELSEIF (LAPACK_API_VERSION STREQUAL "3.4.2")
        SET(_LAPACK_FILE_SUFFIX 3_4_2) #
    ELSEIF (LAPACK_API_VERSION STREQUAL "3.4.1")
        SET(_LAPACK_FILE_SUFFIX 3_4_1) #
    ELSEIF (LAPACK_API_VERSION STREQUAL "3.4.0")
        SET(_LAPACK_FILE_SUFFIX 3_4_0) #
    ELSEIF (LAPACK_API_VERSION STREQUAL "3.3.1")
        SET(_LAPACK_FILE_SUFFIX 3_3_1) #
    ELSEIF (LAPACK_API_VERSION STREQUAL "3.3.0")
        SET(_LAPACK_FILE_SUFFIX 3_3_0) #
    ENDIF()

    SET (SRC ${SRC} ${LAPACK_SRC} ilaver.c
           lapack/wrapper_lapack_${_LAPACK_FILE_SUFFIX}_${abi}.c
    )


    FILE(COPY lapack/lapack_${_LAPACK_FILE_SUFFIX}_${abi}.h DESTINATION ${PROJECT_BINARY_DIR}/include/)
    FILE(RENAME  ${PROJECT_BINARY_DIR}/include/lapack_${_LAPACK_FILE_SUFFIX}_${abi}.h ${PROJECT_BINARY_DIR}/include/lapack_f77.h)
    FILE(COPY lapack/flexiblas_real_lapack_${_LAPACK_FILE_SUFFIX}.h DESTINATION ${PROJECT_BINARY_DIR}/include/)
    FILE(RENAME  ${PROJECT_BINARY_DIR}/include/flexiblas_real_lapack_${_LAPACK_FILE_SUFFIX}.h ${PROJECT_BINARY_DIR}/include/flexiblas_real_lapack.h)

    IF (FLEXIBLAS_LAPACKE)
        SET(SRC ${SRC} lapacke/wrapper_lapacke_${_LAPACKE_FILE_SUFFIX}.c)
        FILE(COPY lapacke/lapacke_mangling.h DESTINATION ${PROJECT_BINARY_DIR}/include/)
        FILE(COPY lapacke/flexiblas_real_lapacke_${_LAPACKE_FILE_SUFFIX}.h DESTINATION ${PROJECT_BINARY_DIR}/include/)
        FILE(RENAME ${PROJECT_BINARY_DIR}/include/flexiblas_real_lapacke_${_LAPACKE_FILE_SUFFIX}.h ${PROJECT_BINARY_DIR}/include/flexiblas_real_lapacke.h)
        INSTALL(FILES ${PROJECT_BINARY_DIR}/include/flexiblas_real_lapacke.h ${PROJECT_BINARY_DIR}/include/lapacke_mangling.h DESTINATION ${CMAKE_INSTALL_FULL_INCLUDEDIR}/${FLEXIBLAS_INCLUDE_PREFIX}/)
        FOREACH(LH IN ITEMS lapack lapacke lapacke_64 lapacke_utils lapacke_config)
            IF (EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/lapacke/include/${LH}_${_LAPACKE_FILE_SUFFIX}.h)
                MESSAGE(STATUS "Copy lapacke/include/${LH}_${_LAPACKE_FILE_SUFFIX}.h")
                FILE(COPY ${CMAKE_CURRENT_SOURCE_DIR}/lapacke/include/${LH}_${_LAPACKE_FILE_SUFFIX}.h DESTINATION ${PROJECT_BINARY_DIR}/include)
                FILE(RENAME ${PROJECT_BINARY_DIR}/include/${LH}_${_LAPACKE_FILE_SUFFIX}.h ${PROJECT_BINARY_DIR}/include/${LH}.h)
                INSTALL(FILES ${PROJECT_BINARY_DIR}/include/${LH}.h DESTINATION ${CMAKE_INSTALL_FULL_INCLUDEDIR}/${FLEXIBLAS_INCLUDE_PREFIX}/)
            ELSE()
                MESSAGE(STATUS "lapacke/${LH}_${_LAPACKE_FILE_SUFFIX}.h does not exist.")
            ENDIF()
        ENDFOREACH()

    ENDIF()

ENDIF()


INCLUDE_DIRECTORIES(${INCLUDE_DIR} ${CMAKE_CURRENT_SOURCE_DIR} ${CMAKE_CURRENT_SOURCE_DIR}/lapack)
add_library(flexiblas SHARED ${SRC}) #  $<TARGET_OBJECTS:cscutils_src>)
add_executable(flexiblas-tool flexiblas_tool.c tool/hookhandling.c tool/blashandling.c ${TOOL_SRC} ) # $<TARGET_OBJECTS:cscutils_src>)

target_include_directories(flexiblas
    PRIVATE
        ${INCLUDE_DIR}
        ${CMAKE_CURRENT_SOURCE_DIR}
        ${CMAKE_CURRENT_SOURCE_DIR}/lapack
)

target_include_directories(flexiblas-tool
    PRIVATE
        ${INCLUDE_DIR}
        ${CMAKE_CURRENT_SOURCE_DIR}
        ${CMAKE_CURRENT_SOURCE_DIR}/lapack
)



IF (LINK_OPENMP)
    TARGET_LINK_LIBRARIES(flexiblas ${LIBS} cscutils $<$<BOOL:${OpenMP_C_FOUND}>:OpenMP::OpenMP_C> $<$<BOOL:${OpenMP_Fortran_FOUND}>:OpenMP::OpenMP_Fortran> )
    TARGET_LINK_LIBRARIES(flexiblas-tool PRIVATE flexiblas_mgmt ${LIBS} cscutils $<$<BOOL:${OpenMP_C_FOUND}>:OpenMP::OpenMP_C> $<$<BOOL:${OpenMP_Fortran_FOUND}>:OpenMP::OpenMP_Fortran> )
ELSE()
    TARGET_LINK_LIBRARIES(flexiblas ${LIBS} cscutils)
    TARGET_LINK_LIBRARIES(flexiblas-tool PRIVATE flexiblas_mgmt ${LIBS} cscutils)
ENDIF()


add_library(flexiblas_mgmt SHARED ${FLEXIBLAS_MGMT_SRC}) # $<TARGET_OBJECTS:cscutils_src>)
TARGET_LINK_LIBRARIES(flexiblas_mgmt ${LIBS} cscutils )

add_library(flexiblas_api SHARED ${FLEXIBLAS_API_SRC} ) # $<TARGET_OBJECTS:cscutils_src>)
target_compile_definitions(flexiblas_api PRIVATE FLEXIBLAS_API_STANDALONE)
IF (WIN32)
TARGET_LINK_LIBRARIES(flexiblas_api ${DL_LIB} cscutils)
ELSE()
TARGET_LINK_LIBRARIES(flexiblas_api ${DL_LIB} cscutils c)
ENDIF()

set(GENERIC_LIB_VERSION "${FLEXIBLAS_VERSION_MAJOR}.${FLEXIBLAS_VERSION_MINOR}")
set(GENERIC_LIB_SOVERSION "${FLEXIBLAS_VERSION_MAJOR}")


add_executable(flexiblas-config flexiblas-config.c flexiblas_printf.c mgmt.c utils.c paths.c hooks.c common.c sh_utils.c)
TARGET_LINK_LIBRARIES(flexiblas-config PRIVATE ${DL_LIB} cscutils)

IF ( C_W_PEDANTIC )
    target_compile_options(flexiblas PRIVATE "-Wpedantic")
    target_compile_options(flexiblas-tool PRIVATE "-Wpedantic")
    target_compile_options(flexiblas_mgmt PRIVATE "-Wpedantic")
    target_compile_options(flexiblas_api PRIVATE "-Wpedantic")
    target_compile_options(flexiblas-config PRIVATE "-Wpedantic")
ENDIF()






IF( NOT WIN32 )
    IF ( NOT ${CMAKE_C_COMPILER_ID} MATCHES "XL")
        SET_TARGET_PROPERTIES(flexiblas PROPERTIES VERSION ${GENERIC_LIB_VERSION} SOVERSION ${GENERIC_LIB_SOVERSION} LINK_FLAGS "-Bsymbolic" )
        SET_TARGET_PROPERTIES(flexiblas_mgmt PROPERTIES VERSION ${GENERIC_LIB_VERSION} SOVERSION ${GENERIC_LIB_SOVERSION} LINK_FLAGS "-Bsymbolic" )
        SET_TARGET_PROPERTIES(flexiblas_api PROPERTIES VERSION ${GENERIC_LIB_VERSION} SOVERSION ${GENERIC_LIB_SOVERSION} LINK_FLAGS "-Bsymbolic" )
    ENDIF()
ENDIF()



IF (FLEXIBLAS_ABI_INTEL)
    SET_TARGET_PROPERTIES(flexiblas PROPERTIES OUTPUT_NAME flexiblas_intel)
ENDIF()

IF (FLEXIBLAS_ABI_IBM)
    SET_TARGET_PROPERTIES(flexiblas PROPERTIES OUTPUT_NAME flexiblas_xl)
ENDIF()


IF(FLEXIBLAS_INTEGER8)
    SET_TARGET_PROPERTIES(flexiblas      PROPERTIES OUTPUT_NAME ${flexiblasname})
    target_compile_definitions(flexiblas PRIVATE WeirdNEC) # so CBLAS_INT is 64-bit
    SET_TARGET_PROPERTIES(flexiblas_api  PROPERTIES OUTPUT_NAME ${flexiblasname}_api)
    SET_TARGET_PROPERTIES(flexiblas_mgmt PROPERTIES OUTPUT_NAME ${flexiblasname}_mgmt)
    IF (WIN32)
        SET_TARGET_PROPERTIES(flexiblas-tool PROPERTIES OUTPUT_NAME ${flexiblasname}-tool)
    ELSE()
        SET_TARGET_PROPERTIES(flexiblas-tool PROPERTIES OUTPUT_NAME ${flexiblasname})
    ENDIF()
    SET_TARGET_PROPERTIES(flexiblas-config PROPERTIES OUTPUT_NAME ${flexiblasname}-config)

    IF (USE_INTERFACE_INTEL)
        SET_TARGET_PROPERTIES(flexiblas PROPERTIES OUTPUT_NAME ${flexiblasname}_intel)
    ENDIF()
ELSE ()
    SET_TARGET_PROPERTIES(flexiblas      PROPERTIES OUTPUT_NAME ${flexiblasname})
    IF (WIN32)
        SET_TARGET_PROPERTIES(flexiblas-tool PROPERTIES OUTPUT_NAME flexiblas-tool)
    ELSE()
        SET_TARGET_PROPERTIES(flexiblas-tool PROPERTIES OUTPUT_NAME flexiblas)
    ENDIF()
ENDIF()


# If (WIN32)
install(TARGETS flexiblas LIBRARY DESTINATION ${CMAKE_INSTALL_FULL_LIBDIR} ARCHIVE  DESTINATION ${CMAKE_INSTALL_FULL_LIBDIR} RUNTIME DESTINATION ${CMAKE_INSTALL_FULL_BINDIR})
install(TARGETS flexiblas_mgmt LIBRARY DESTINATION ${CMAKE_INSTALL_FULL_LIBDIR} ARCHIVE  DESTINATION ${CMAKE_INSTALL_FULL_LIBDIR} RUNTIME DESTINATION ${CMAKE_INSTALL_FULL_BINDIR})
install(TARGETS flexiblas_api LIBRARY DESTINATION ${CMAKE_INSTALL_FULL_LIBDIR} ARCHIVE  DESTINATION ${CMAKE_INSTALL_FULL_LIBDIR} RUNTIME DESTINATION ${CMAKE_INSTALL_FULL_BINDIR})
# ELSE()
# install(TARGETS flexiblas LIBRARY DESTINATION ${CMAKE_INSTALL_FULL_LIBDIR} ARCHIVE  DESTINATION ${CMAKE_INSTALL_FULL_LIBDIR})
# install(TARGETS flexiblas_mgmt LIBRARY DESTINATION ${CMAKE_INSTALL_FULL_LIBDIR} ARCHIVE  DESTINATION ${CMAKE_INSTALL_FULL_LIBDIR})
# install(TARGETS flexiblas_api LIBRARY DESTINATION ${CMAKE_INSTALL_FULL_LIBDIR} ARCHIVE  DESTINATION ${CMAKE_INSTALL_FULL_LIBDIR})
# ENDIF()

install(TARGETS flexiblas-tool RUNTIME DESTINATION ${CMAKE_INSTALL_FULL_BINDIR})
install(TARGETS flexiblas-config RUNTIME DESTINATION ${CMAKE_INSTALL_FULL_BINDIR})

INCLUDE(CheckBlasZdotcMKL)
INCLUDE(CheckFortranFunctionExists)
INCLUDE(CheckFunctionExists)

macro(BackendDumpVars VENDOR LABEL)
  message(STATUS "${LABEL}(${VENDOR}): ${${VENDOR}_BLAS_LIBRARIES} - ${${VENDOR}_BLAS_LINKER_FLAGS} - ${${VENDOR}_BLAS_EXTRA_FLAGS} DEFAULT_FOUND=${DEFAULT_FOUND}")
endmacro()

macro(BackendSetVars VENDOR LIBRARIES LINKER_FLAGS EXTRA_FLAGS)
  LIST(APPEND EXTRA_BLAS ${VENDOR})
  set(${VENDOR}_BLAS_LIBRARIES "${LIBRARIES}")
  set(${VENDOR}_BLAS_LINKER_FLAGS "${LINKER_FLAGS}")
  set(${VENDOR}_BLAS_EXTRA_FLAGS "${EXTRA_FLAGS}")
  # Check for default setting
  string(TOLOWER "${FLEXIBLAS_DEFAULT_BLAS}" FDB_LOW)
  string(TOLOWER ${VENDOR} ivendor)
  IF ( FDB_LOW STREQUAL ivendor)
      SET(DEFAULT_FOUND TRUE)
  ENDIF()
#  BackendDumpVars(${VENDOR} "BackendSetVars")
endmacro()

macro(BackendUpScope VENDOR)
  SET(EXTRA_BLAS "${EXTRA_BLAS}" PARENT_SCOPE)
  SET(DEFAULT_FOUND "${DEFAULT_FOUND}" PARENT_SCOPE)
#  BackendDumpVars(${VENDOR} "BackendUpScope")
  set(${VENDOR}_BLAS_LIBRARIES "${${VENDOR}_BLAS_LIBRARIES}" PARENT_SCOPE)
  set(${VENDOR}_BLAS_LINKER_FLAGS "${${VENDOR}_BLAS_LINKER_FLAGS}" PARENT_SCOPE)
  set(${VENDOR}_BLAS_EXTRA_FLAGS "${${VENDOR}_BLAS_EXTRA_FLAGS}" PARENT_SCOPE)
endmacro()

MACRO(BuildNVPL)
    SET(BACKEND_CODE backends/nvpl/backend.c )
    FIND_PACKAGE(nvpl COMPONENTS blas lapack QUIET)

    IF (nvpl_FOUND )
        IF (FLEXIBLAS_INTEGER8)
            SET(LP "ilp64")
        ELSE()
            SET(LP "lp64")
        ENDIF()
        #
        # Create the wrapper
        #
        MESSAGE(STATUS "NVPL_THREADING TYPES: ${nvpl_blas_THREADING_TYPES}")

        FOREACH(THR "seq" "omp")
            MESSAGE(STATUS "Build NVPL Backend for ${THR} / ${LP}")
            ADD_LIBRARY(flexiblas_nvpl_${LP}_${THR} SHARED ${BACKEND_CODE})
            TARGET_LINK_LIBRARIES(flexiblas_nvpl_${LP}_${THR} PUBLIC nvpl::blas_${LP}_${THR}  nvpl::lapack_${LP}_${THR})
            set_target_properties(flexiblas_nvpl_${THR} PROPERTIES LIBRARY_OUTPUT_DIRECTORY ${PROJECT_BINARY_DIR}/lib/${FLEXIBLAS_LIBRARY_DIR}/)


            IF (FLEXIBLAS_INTEGER8 OR BLAS_INTERFACE64)
                SET(EXTRA_FLAGS "-DBACKEND_INTEGER8")
            ELSE ()
                SET(EXTRA_FLAGS "")
            ENDIF()
            IF(CBLAS STREQUAL ON)
                MESSAGE(STATUS "Add CBLAS in dummy library")
                SET(EXTRA_FLAGS "${EXTRA_FLAGS} -DCBLAS_INTERFACE")
            ENDIF()
            SET_TARGET_PROPERTIES(flexiblas_nvpl_${LP}_${THR} PROPERTIES COMPILE_FLAGS "${EXTRA_FLAGS}")

            if(THR_TYPE STREQUAL omp)
                target_link_libraries(${name} PRIVATE OpenMP::OpenMP_C)
            endif()

            INSTALL(TARGETS flexiblas_nvpl_${LP}_${THR} LIBRARY DESTINATION ${CMAKE_INSTALL_FULL_LIBDIR}/${FLEXIBLAS_LIBRARY_DIR} RUNTIME DESTINATION ${CMAKE_INSTALL_FULL_BINDIR}/${FLEXIBLAS_LIBRARY_DIR})

            SET(VENDOR "NVPL_${THR}")
            BackendSetVars(${VENDOR} "nvpl::blas_${LP}_${THR};nvpl::lapack_${LP}_${THR}" "${LINKER_FLAGS}" "${EXTRA_FLAGS}")
            BackendUpScope(${VENDOR})

            UNSET(LIBNAME CACHE)
            SET(LIBNAME "${CMAKE_SHARED_LIBRARY_PREFIX}flexiblas_nvpl_${LP}_${THR}${CMAKE_SHARED_LIBRARY_SUFFIX}")
            FILE(WRITE "${CMAKE_BINARY_DIR}/${FLEXIBLAS_RC_DIR}/${VENDOR}.conf" "[${VENDOR}]\nlibrary = ${LIBNAME}\n\n")
            INSTALL(FILES "${CMAKE_BINARY_DIR}/${FLEXIBLAS_RC_DIR}/${VENDOR}.conf" DESTINATION "${CMAKE_INSTALL_FULL_SYSCONFDIR}/${FLEXIBLAS_RC_DIR}")
        ENDFOREACH()

    ENDIF()
ENDMACRO()

MACRO(BuildBackendBlas VENDOR LIBRARY LINKER_FLAGS BACKEND_CODE)
    MESSAGE(STATUS "Build additional BLAS interface: ${VENDOR}")
    MESSAGE(STATUS "-- Libs: ${LIBRARY}")
    MESSAGE(STATUS "-- Linker Flags: ${LINKER_FLAGS}")

    #
    # Macro arguments are substituted textually, i.e. every ${BACKEND_CODE}
    # below would expand to the value given at the call site and ignore any
    # SET(BACKEND_CODE ...) done inside this macro. Copy it into a real
    # variable which can be updated afterwards.
    #
    SET(_BACKEND_CODE "${BACKEND_CODE}")

    #
    # Configure the found backend
    #
    CheckBlasZdotcMKL("${LIBRARY}" "" ${FLEXIBLAS_INTEGER8})
    SET(__CMAKE_REQUIRED_LIBRARIES ${CMAKE_REQUIRED_LIBRARIES})
    SET(CMAKE_REQUIRED_LIBRARIES ${LIBRARY})

    UNSET(ISFLEXIBLAS CACHE)
    UNSET(DAXPY CACHE)
    UNSET(CBLAS_DAXPY CACHE)
    UNSET(_MKL_VERSION CACHE)
    UNSET(_BUILD CACHE)
    Check_Function_Exists(flexiblas_exit ISFLEXIBLAS)
    Check_Fortran_Function_Exists(DAXPY  DAXPY)
    Check_Function_Exists(cblas_daxpy  CBLAS_DAXPY)
    Check_Function_Exists(MKL_Get_Version _MKL_VERSION)

    # Use the MKL Backend Code if it is MKL
    IF(_MKL_VERSION)
        SET(_BACKEND_CODE backends/intel_mkl/backend.c)
        #
        # Detect the version of the MKL backend. cmake/mkl_version_detect.c
        # prints the version of the MKL found in the backend libraries.
        #
        # The include directory for mkl.h: MKLROOT if set, otherwise the
        # location used by the Debian/Ubuntu packages (/usr/include/mkl).
        #
        SET(_MKL_VERSION_DETECT_FLAG "")
        IF ( DEFINED ENV{MKLROOT} AND NOT "$ENV{MKLROOT}" STREQUAL "" )
            SET(_MKL_VERSION_DETECT_FLAG "-DINCLUDE_DIRECTORIES:PATH=$ENV{MKLROOT}/include")
        ELSEIF ( EXISTS "/usr/include/mkl/mkl.h" )
            SET(_MKL_VERSION_DETECT_FLAG "-DINCLUDE_DIRECTORIES:PATH=/usr/include/mkl")
        ENDIF()
        UNSET(_MKL_VERSION_DETECT_RUN CACHE)
        UNSET(_MKL_VERSION_DETECT_COMPILE CACHE)
        TRY_RUN(_MKL_VERSION_DETECT_RUN _MKL_VERSION_DETECT_COMPILE ${CMAKE_BINARY_DIR}
            ${PROJECT_SOURCE_DIR}/cmake/mkl_version_detect.c
            CMAKE_FLAGS "${_MKL_VERSION_DETECT_FLAG}"
            LINK_LIBRARIES ${LIBRARY}
            RUN_OUTPUT_VARIABLE _MKL_VERSION_STRING
            COMPILE_OUTPUT_VARIABLE _MKL_VERSION_DETECT_COMPILE_OUTPUT
            )
        IF ( _MKL_VERSION_DETECT_COMPILE AND NOT _MKL_VERSION_DETECT_RUN )
            MESSAGE(STATUS "-- MKL version: ${_MKL_VERSION_STRING}")
            SET(${VENDOR}_MKL_VERSION "${_MKL_VERSION_STRING}")
        ELSE()
            MESSAGE(STATUS "-- MKL version: unknown (unable to build or run cmake/mkl_version_detect.c)")
            IF (FIND_DEBUG)
                MESSAGE(STATUS "_MKL_VERSION_DETECT_RUN : ${_MKL_VERSION_DETECT_RUN}")
                MESSAGE(STATUS "_MKL_VERSION_DETECT_COMPILE: ${_MKL_VERSION_DETECT_COMPILE}")
                MESSAGE(STATUS "_MKL_VERSION_DETECT_COMPILE_OUTPUT: ${_MKL_VERSION_DETECT_COMPILE_OUTPUT}")
            ENDIF()
        ENDIF()
        SET(_MKL_SYMBOLS_FILE "${CMAKE_CURRENT_SOURCE_DIR}/backends/intel_mkl/symbols-${_MKL_VERSION_STRING}.c")
        IF (EXISTS "${_MKL_SYMBOLS_FILE}")
            MESSAGE(STATUS "Symbols file found.")
            SET(_BACKEND_CODE ${_BACKEND_CODE} backends/intel_mkl/symbols-${_MKL_VERSION_STRING}.c)
        ELSE()
            MESSAGE(STATUS "Symbols file NOT found.")
            SET(_BACKEND_CODE ${_BACKEND_CODE} backends/intel_mkl/symbols-2020.0.c)
        ENDIF()
        UNSET(_MKL_VERSION_DETECT_CMAKE_FLAGS)
    ENDIF()
    MESSAGE(STATUS "-- backend code: ${_BACKEND_CODE}")

    SET(CMAKE_REQUIRED_LIBRARIES ${__CMAKE_REQUIRED_LIBRARIES})

    SET(_BUILD 1)
    IF(NOT DAXPY)
        MESSAGE(WARNING "${VENDOR} library does not contain a BLAS implementation or does not link. If TBB is involved please check if the C++ ABI is compatible TBB")
        SET(_BUILD 0)
    ENDIF()

    IF(ISFLEXIBLAS)
        MESSAGE(WARNING "${VENDOR} (${LIBRARY}) contains FlexiBLAS. Disable the use with -D${VENDOR}=OFF")
        SET(_BUILD 0)
    ENDIF()

    IF (_BUILD)
        UNSET(EXTRA_FLAGS CACHE)
        string(TOLOWER ${VENDOR} ivendor)

        #
        # Create the wrapper
        #
        MESSAGE(STATUS "Build flexiblas_${VENDOR} from ${_BACKEND_CODE}")
        ADD_LIBRARY(flexiblas_${ivendor} SHARED ${_BACKEND_CODE})
        IF (FLEXIBLAS_INTEGER8 OR BLAS_INTERFACE64)
            SET(EXTRA_FLAGS "-DBACKEND_INTEGER8")
        ELSE ()
            SET(EXTRA_FLAGS "")
        ENDIF()
        IF (ZDOTC_MKL)
            MESSAGE(STATUS "${VENDOR} uses Intel ZDOTC")
            SET(EXTRA_FLAGS "${EXTRA_FLAGS} -DZDOTC_MKL")
        ENDIF (ZDOTC_MKL)

        IF(CBLAS_DAXPY AND CBLAS STREQUAL ON)
            MESSAGE(STATUS "Add CBLAS in dummy library")
            SET(EXTRA_FLAGS "${EXTRA_FLAGS} -DCBLAS_INTERFACE")
        ENDIF()

        SET_TARGET_PROPERTIES(flexiblas_${ivendor} PROPERTIES COMPILE_FLAGS "${EXTRA_FLAGS}")
        IF (LINKER_FLAGS)
            SET_TARGET_PROPERTIES(flexiblas_${ivendor} PROPERTIES LINK_FLAGS "${LINKER_FLAGS}")
        ENDIF()

        IF (CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
            SET(BLAS_LIBRARIES ${BLAS_LIBRARIES} gfortran)
        ENDIF()

        TARGET_LINK_LIBRARIES(flexiblas_${ivendor} ${LIBRARY})
        set_target_properties(flexiblas_${ivendor} PROPERTIES LIBRARY_OUTPUT_DIRECTORY ${PROJECT_BINARY_DIR}/lib/${FLEXIBLAS_LIBRARY_DIR}/)
        INSTALL(TARGETS flexiblas_${ivendor} LIBRARY DESTINATION ${CMAKE_INSTALL_FULL_LIBDIR}/${FLEXIBLAS_LIBRARY_DIR} RUNTIME DESTINATION ${CMAKE_INSTALL_FULL_BINDIR}/${FLEXIBLAS_LIBRARY_DIR} )

        BackendSetVars(${VENDOR} "${LIBRARY}" "${LINKER_FLAGS}" "${EXTRA_FLAGS}")
        BackendUpScope(${VENDOR})

        UNSET(LIBNAME CACHE)
        SET(LIBNAME "${CMAKE_SHARED_LIBRARY_PREFIX}flexiblas_${ivendor}${CMAKE_SHARED_LIBRARY_SUFFIX} ")
        FILE(WRITE "${CMAKE_BINARY_DIR}/${FLEXIBLAS_RC_DIR}/${VENDOR}.conf" "[${VENDOR}]\nlibrary = ${LIBNAME}\n\n")
        INSTALL(FILES "${CMAKE_BINARY_DIR}/${FLEXIBLAS_RC_DIR}/${VENDOR}.conf" DESTINATION "${CMAKE_INSTALL_FULL_SYSCONFDIR}/${FLEXIBLAS_RC_DIR}")
    ENDIF()
ENDMACRO()

function(BuildFindPackage VENDOR BACKEND_CODE)
    set(oneValueArgs PACKAGE FUNC SRC)
    cmake_parse_arguments(arg_bfp
        "" "${oneValueArgs}" ""
        ${ARGN}
    )
    if (arg_bfp_PACKAGE)
        set(PACKAGE ${arg_bfp_PACKAGE})
        if (${PACKAGE} STREQUAL BLAS)
            SET(BLA_VENDOR ${VENDOR})
        endif()
    else()
        set(PACKAGE ${VENDOR})
    endif()
    find_package("${PACKAGE}")
    if (${PACKAGE} STREQUAL BLAS)
        SET(library ${${PACKAGE}_LIBRARIES})
    else()
        SET(library ${${PACKAGE}_LIBRARY})
    endif()
    if ( ${PACKAGE}_FOUND AND NOT "${${VENDOR}}" STREQUAL "OFF" )
        message(STATUS "Build BLAS interface: ${VENDOR}")
        message(STATUS "Libs: ${library}")
        message(STATUS "Backend: ${BACKEND_CODE}")
        if (arg_bfp_FUNC)
            if (NOT arg_bfp_SRC)
                MESSAGE(FATAL_ERROR " FUNC but no SRC given.")
            endif()
            SET(__CMAKE_REQUIRED_LIBRARIES ${CMAKE_REQUIRED_LIBRARIES})
            SET(CMAKE_REQUIRED_LIBRARIES ${library})
            check_function_exists(${arg_bfp_FUNC} HAS_FUNC)
            SET(CMAKE_REQUIRED_LIBRARIES ${__CMAKE_REQUIRED_LIBRARIES})
            if (HAS_FUNC)
                set(BACKEND_CODE ${arg_bfp_SRC})
            endif()
        endif()
        BuildBackendBlas(${VENDOR} "${library}" "${${PACKAGE}_LINKER_FLAGS}" ${BACKEND_CODE})
        BackendUpScope(${VENDOR})
    elseif(NOT ${PACKAGE}_FOUND)
        message(STATUS "${VENDOR} not found.")
    else()
        message(STATUS "Found ${VENDOR} but deactivated manually.")
    endif()
endfunction()

#
# Build BLAS interfaces
#
FILE(WRITE "${CMAKE_BINARY_DIR}/${FLEXIBLASRC}" "verbose = 0\n\n[NETLIB]\nlibrary = libflexiblas_netlib${CMAKE_SHARED_LIBRARY_SUFFIX}\n\n")

#
# Build Additional BLAS interfaces
#

SET(DEFAULT_FOUND FALSE)
IF (FLEXIBLAS_DEFAULT_BLAS STREQUAL "NETLIB")
    SET(DEFAULT_FOUND TRUE)
ENDIF()

IF( BLAS_AUTO_DETECT STREQUAL ON)
    IF (NOT FLEXIBLAS_INTEGER8)
        BuildFindPackage(OpenBLASSerial backends/generic/backend.c FUNC openblas_set_xerbla SRC backends/generic/openblas.c)
        BuildFindPackage(OpenBLASPThread backends/generic/backend.c FUNC openblas_set_xerbla SRC backends/generic/openblas.c)
        BuildFindPackage(OpenBLASOpenMP backends/generic/backend.c FUNC openblas_set_xerbla SRC backends/generic/openblas.c)

        BuildFindPackage(BlisSerial backends/generic/backend.c)
        BuildFindPackage(BlisPThread backends/generic/backend.c)
        BuildFindPackage(BlisOpenMP backends/generic/backend.c)

        BuildFindPackage(MklSerial backends/intel_mkl/backend.c)
        BuildFindPackage(MklOpenMP backends/intel_mkl/backend.c)
        BuildFindPackage(MklTBB backends/intel_mkl/backend.c)
    ELSE()
        BuildFindPackage(OpenBLASSerial64 backends/generic/backend.c FUNC openblas_set_xerbla SRC backends/generic/openblas.c)
        BuildFindPackage(OpenBLASPThread64 backends/generic/backend.c FUNC openblas_set_xerbla SRC backends/generic/openblas.c)
        BuildFindPackage(OpenBLASOpenMP64 backends/generic/backend.c FUNC openblas_set_xerbla SRC backends/generic/openblas.c)

        BuildFindPackage(BlisSerial64 backends/generic/backend.c)
        BuildFindPackage(BlisPThread64 backends/generic/backend.c)
        BuildFindPackage(BlisOpenMP64 backends/generic/backend.c)

        BuildFindPackage(MklSerial64 backends/intel_mkl/backend.c)
        BuildFindPackage(MklOpenMP64 backends/intel_mkl/backend.c)
        BuildFindPackage(MklTBB64 backends/intel_mkl/backend.c)
    ENDIF()
    BuildNVPL()

    if(FLEXIBLAS_INTEGER8)
        MESSAGE(STATUS "ATLAS does not support 64-bit integers by default, thus it is not searched. If you need ATLAS with 64-bit integers, please give it as extra argument.")
    else()
        BuildFindPackage(ATLAS  	backends/generic/backend.c)
        BuildFindPackage(TATLAS  	backends/generic/backend.c)
    endif()
    IF ( APPLE AND NOT FLEXIBLAS_INTEGER8)
	MESSAGE(STATUS "On MacOS... search for Accelerate")
	BuildFindPackage(Apple          backends/generic/accelerate.c PACKAGE BLAS)
    ENDIF()
ENDIF()

FOREACH(ADDITIONAL_BLAS ${EXTRA})
    MESSAGE(STATUS "Build additional BLAS backend with ${ADDITIONAL_BLAS}")
    IF (${ADDITIONAL_BLAS}_LIBRARY)
        BuildBackendBlas(${ADDITIONAL_BLAS} ${${ADDITIONAL_BLAS}_LIBRARY} "${${ADDITIONAL_BLAS}_LINKER_FLAGS}" backends/generic/backend.c)
    ELSE()
        MESSAGE(FATAL_ERROR "-- ${ADDITIONAL_BLAS}_LIBRARY is not set.")
    ENDIF()
ENDFOREACH()


IF ( DEFAULT_FOUND )
    FILE(WRITE "${CMAKE_BINARY_DIR}/${FLEXIBLASRC}" "default = ${FLEXIBLAS_DEFAULT_BLAS}\n\n")
ELSE()
    MESSAGE(STATUS "Default BLAS ${FLEXIBLAS_DEFAULT_BLAS} not found. Use NETLIB instead.")
    SET(FLEXIBLAS_DEFAULT_BLAS "NETLIB" PARENT_SCOPE)
    FILE(WRITE "${CMAKE_BINARY_DIR}/${FLEXIBLASRC}" "default = NETLIB\n\n")
ENDIF()

#
# MKL Custom
#
IF ( MKL_BUILDER STREQUAL ON)
    MESSAGE(STATUS "Build custom MKL from MKLROOT = $ENV{MKLROOT}")
    IF(NOT DEFINED ENV{MKLROOT})
        MESSAGE(FATAL_ERROR "MKLROOT must be set when building MKL backends.")
    ENDIF()
    EXECUTE_PROCESS( COMMAND uname -m COMMAND tr -d '\n' OUTPUT_VARIABLE ARCHITECTURE )
    IF(${ARCHITECTURE} STREQUAL "x86_64")
        IF (FLEXIBLAS_INTEGER8)
            SET(MKL_INTERFACE ilp64)
        ELSE()
            SET(MKL_INTERFACE lp64)
        ENDIF()
        SET(MKL_TARGET libintel64)
    ELSE()
        IF (FLEXIBLAS_INTEGER8)
            SET(MKL_INTERFACE ilp64)
        ELSE()
            SET(MKL_INTERFACE lp64)
        ENDIF()
        SET(MKL_TARGET libia32)
    ENDIF()
    SET (MKL_LIST mkl_2018.3.list)
    ADD_CUSTOM_TARGET(mkl_parallel COMMAND make -C "$ENV{MKLROOT}/tools/builder" ${MKL_TARGET} export=${CMAKE_CURRENT_SOURCE_DIR}/backends/intel_mkl/${MKL_LIST} name="${CMAKE_BINARY_DIR}/libflexiblas_mkl_custom_parallel" threading=parallel interface=${MKL_INTERFACE})
    ADD_CUSTOM_TARGET(mkl_sequential COMMAND make -C "$ENV{MKLROOT}/tools/builder" ${MKL_TARGET} export=${CMAKE_CURRENT_SOURCE_DIR}/backends/intel_mkl/${MKL_LIST} name="${CMAKE_BINARY_DIR}/libflexiblas_mkl_custom_sequential" threading=sequential interface=${MKL_INTERFACE})
    SET(MKL_PARALLEL ${CMAKE_BINARY_DIR}/libflexiblas_mkl_custom_parallel.so)
    SET(MKL_SEQUENTIAL ${CMAKE_BINARY_DIR}/libflexiblas_mkl_custom_sequential.so)

    ADD_LIBRARY(flexiblas_intel_mkl SHARED backends/intel_mkl/backend.c)
    ADD_LIBRARY(flexiblas_intel_mkl_seq SHARED backends/intel_mkl/backend.c)

    IF (FLEXIBLAS_INTEGER8 OR BLAS_INTERFACE64)
        SET(EXTRA_FLAGS "-DMKL_BUILDER -DBACKEND_INTEGER8")
    ELSE ()
        SET(EXTRA_FLAGS "-DMKL_BUILDER")
    ENDIF()
    SET(EXTRA_FLAGS "${EXTRA_FLAGS} -DZDOTC_MKL")
    SET_TARGET_PROPERTIES(flexiblas_intel_mkl PROPERTIES COMPILE_FLAGS "${EXTRA_FLAGS}")
    SET_TARGET_PROPERTIES(flexiblas_intel_mkl_seq PROPERTIES COMPILE_FLAGS "${EXTRA_FLAGS}")
    TARGET_LINK_LIBRARIES(flexiblas_intel_mkl ${MKL_PARALLEL})
    TARGET_LINK_LIBRARIES(flexiblas_intel_mkl_seq ${MKL_SEQUENTIAL})
    ADD_DEPENDENCIES(flexiblas_intel_mkl mkl_parallel)
    ADD_DEPENDENCIES(flexiblas_intel_mkl_seq mkl_sequential)

    BackendSetVars("INTEL_MKL" "flexiblas_intel_mkl" "" "")
    BackendUpScope("INTEL_MKL")
    BackendSetVars("INTEL_SEQ" "flexiblas_intel_mkl_seq" "" "")
    BackendUpScope("INTEL_SEQ")

    set_target_properties(flexiblas_intel_mkl PROPERTIES LIBRARY_OUTPUT_DIRECTORY ${PROJECT_BINARY_DIR}/lib/${FLEXIBLAS_LIBRARY_DIR}/)
    set_target_properties(flexiblas_intel_mkl_seq PROPERTIES LIBRARY_OUTPUT_DIRECTORY ${PROJECT_BINARY_DIR}/lib/${FLEXIBLAS_LIBRARY_DIR}/)

    SET(LIBNAME "${CMAKE_SHARED_LIBRARY_PREFIX}flexiblas_intel_mkl${CMAKE_SHARED_LIBRARY_SUFFIX} ")
    FILE(APPEND "${CMAKE_BINARY_DIR}/${FLEXIBLASRC}" "[INTEL_MKL]\nlibrary = ${LIBNAME}\n\n")
    SET(LIBNAME "${CMAKE_SHARED_LIBRARY_PREFIX}flexiblas_intel_mkl_seq${CMAKE_SHARED_LIBRARY_SUFFIX} ")
    FILE(APPEND "${CMAKE_BINARY_DIR}/${FLEXIBLASRC}" "[INTEL_MKL_SEQ]\nlibrary = ${LIBNAME}\n\n")

    INSTALL(TARGETS flexiblas_intel_mkl     LIBRARY DESTINATION ${CMAKE_INSTALL_FULL_LIBDIR}/${FLEXIBLAS_LIBRARY_DIR} RUNTIME DESTINATION ${CMAKE_INSTALL_FULL_BINDIR}/${FLEXIBLAS_LIBRARY_DIR})
    INSTALL(TARGETS flexiblas_intel_mkl_seq LIBRARY DESTINATION ${CMAKE_INSTALL_FULL_LIBDIR}/${FLEXIBLAS_LIBRARY_DIR} RUNTIME DESTINATION ${CMAKE_INSTALL_FULL_BINDIR}/${FLEXIBLAS_LIBRARY_DIR})
    INSTALL(FILES ${MKL_PARALLEL} ${MKL_SEQUENTIAL} DESTINATION ${CMAKE_INSTALL_FULL_LIBDIR})


ENDIF()

# Compile Hooks
IF( EXISTS "${CMAKE_CURRENT_SOURCE_DIR}/hooks" )
    MESSAGE(STATUS "Found hook directory.")
    ADD_SUBDIRECTORY(hooks)
ENDIF()

foreach (EBLAS ${EXTRA_BLAS})
    BackendUpScope(${EBLAS})
endforeach()

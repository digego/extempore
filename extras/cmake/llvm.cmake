# LLVM, as the target llvm-prebuilt::llvm
#
# https://github.com/extemporelang/llvm-prebuilt builds the LLVM libraries
# Extempore links, once for each platform. This downloads the archive for this
# one. Where there is none, or it doesn't link here (an older C library or
# compiler than it was built with), that project is added to this build and
# compiles the same LLVM from source, which takes 10-30 minutes.
# Requires: the DEP_LLVM_PREBUILT_* variables

option(EXTEMPORE_LLVM_FROM_SOURCE "compile LLVM even where a prebuilt one would do" OFF)

string(REGEX MATCH "[0-9.]+" _version ${DEP_LLVM_PREBUILT_TAG})
# CMAKE_OSX_ARCHITECTURES names the target when it's set
if(CMAKE_OSX_ARCHITECTURES)
    set(_processor ${CMAKE_OSX_ARCHITECTURES})
else()
    set(_processor ${CMAKE_SYSTEM_PROCESSOR})
endif()
string(TOLOWER "${CMAKE_SYSTEM_NAME}-${_processor}" _platform)
string(REPLACE darwin macos _platform "${_platform}")
string(REPLACE arm64 aarch64 _platform "${_platform}")
string(REPLACE amd64 x86_64 _platform "${_platform}")
set(_sha256 "${DEP_LLVM_PREBUILT_SHA256_${_platform}}")

set(_use_prebuilt OFF)
if(NOT EXTEMPORE_LLVM_FROM_SOURCE AND _sha256)
    FetchContent_Declare(llvm_prebuilt_archive
        URL https://github.com/extemporelang/llvm-prebuilt/releases/download/${DEP_LLVM_PREBUILT_TAG}/llvm-${_version}-${_platform}.tar.xz
        URL_HASH SHA256=${_sha256})
    FetchContent_MakeAvailable(llvm_prebuilt_archive)

    # The archive's own test, built as Extempore will be: MSVC's Debug runtime,
    # for one, can't link Release libraries.
    try_compile(EXTEMPORE_LLVM_PREBUILT_LINKS
        PROJECT llvm-prebuilt-test
        SOURCE_DIR ${llvm_prebuilt_archive_SOURCE_DIR}/test
        CMAKE_FLAGS
            -DCMAKE_BUILD_TYPE=${CMAKE_BUILD_TYPE}
            -DCMAKE_C_COMPILER=${CMAKE_C_COMPILER}
            -DCMAKE_CXX_COMPILER=${CMAKE_CXX_COMPILER}
            -DCMAKE_OSX_DEPLOYMENT_TARGET=${CMAKE_OSX_DEPLOYMENT_TARGET}
        OUTPUT_VARIABLE _output)
    if(NOT EXTEMPORE_LLVM_PREBUILT_LINKS)
        message(WARNING "The prebuilt LLVM doesn't link here, so LLVM will be "
            "compiled from source (10-30 minutes):\n${_output}")
    endif()
    set(_use_prebuilt ${EXTEMPORE_LLVM_PREBUILT_LINKS})
endif()

if(_use_prebuilt)
    message(STATUS "LLVM: prebuilt ${DEP_LLVM_PREBUILT_TAG} (${_platform})")
    include(${llvm_prebuilt_archive_SOURCE_DIR}/lib/cmake/llvm-prebuilt.cmake)
else()
    message(STATUS "LLVM: from source (${DEP_LLVM_PREBUILT_TAG})")
    FetchContent_Declare(llvm_prebuilt
        URL https://github.com/extemporelang/llvm-prebuilt/archive/refs/tags/${DEP_LLVM_PREBUILT_TAG}.tar.gz
        URL_HASH SHA256=${DEP_LLVM_PREBUILT_SOURCE_SHA256}
        EXCLUDE_FROM_ALL)
    FetchContent_MakeAvailable(llvm_prebuilt)
endif()

## $Id$
## Revised for VS2026 and Intel oneAPI (ifx)
## April 2026 - Don Robinson (ESSA), Google Gemini
## June 2026 - David Diaz (Vibrant Planet), updated to inject version and build metadata
## December 2026 - mFVS SP16: one FVS program and library

cmake_minimum_required(VERSION 4.3)

# Build the single program and library out of source, for example:
#   cmake -S bin -B build
#   cmake --build build --parallel
# bin/ holds the GNU makefile. On case-insensitive file systems (the macOS
# and Windows defaults), the Makefile CMake generates in an in-source build
# directory would replace it, so stop before anything is generated.
get_filename_component(fvsSourceDir "${CMAKE_SOURCE_DIR}" REALPATH)
get_filename_component(fvsBinaryDir "${CMAKE_BINARY_DIR}" REALPATH)
string(TOLOWER "${fvsSourceDir}" fvsSourceDir)
string(TOLOWER "${fvsBinaryDir}" fvsBinaryDir)
if(fvsSourceDir STREQUAL fvsBinaryDir)
    message(FATAL_ERROR "Configure FVS outside bin/, for example: cmake -S bin -B build\n"
        "An in-source build would overwrite bin/makefile. Remove bin/CMakeCache.txt and bin/CMakeFiles.")
endif()

message(STATUS "CMake version: ${CMAKE_VERSION}")

# Set Intel LLVM (ifx) as the preferred Fortran compiler for VS2026
if(CMAKE_GENERATOR MATCHES "Visual Studio 18 2026")
    set(CMAKE_GENERATOR_TOOLSET "fortran=ifx" CACHE STRING "" FORCE)
endif()

project(FVS LANGUAGES C CXX Fortran)

# --- 1. TOOLCHAIN SETUP ---
# Visual Studio projects cannot mix C/C++ and Fortran sources in one target.
if(CMAKE_GENERATOR MATCHES "Visual Studio")
    message(STATUS "Building FVS for Windows (Visual Studio/Intel)")
    set(FVS_SPLIT_LANGUAGES TRUE)
else()
    message(STATUS "Building FVS with ${CMAKE_GENERATOR}")
    set(FVS_SPLIT_LANGUAGES FALSE)
endif()

option(FVS_OPTIMIZE_FORTRAN "Use conservative GNU Fortran optimization by default" ON)
set(FVS_SHARED_GROUPS "sqlite,fofem,nvel" CACHE STRING "Reusable GNU compilation groups; empty disables reuse")
get_filename_component(FVS_ROOT "${CMAKE_CURRENT_SOURCE_DIR}/.." ABSOLUTE)
set(FVS_SHARED_CACHE "${FVS_ROOT}/bin/.shared_build" CACHE PATH "Disposable shared object cache")

# --- 2. VERSION AND BUILD METADATA ---
# Derived from git at cmake configure time. All fields fall back to
# 'unknown' if git is unavailable or the directory is not a git repo.
#
# A -dirty suffix indicates uncommitted changes in the working tree.
# A -dirty binary should not be used in production or deliverable contexts.
find_package(Git)

if(Git_FOUND)
    execute_process(
        COMMAND ${GIT_EXECUTABLE} -C ${FVS_ROOT} remote get-url origin
        OUTPUT_VARIABLE FVS_GIT_REMOTE
        OUTPUT_STRIP_TRAILING_WHITESPACE
        ERROR_QUIET
        RESULT_VARIABLE _fvs_git_rc)
    if(NOT _fvs_git_rc EQUAL 0 OR FVS_GIT_REMOTE STREQUAL "")
        set(FVS_GIT_REMOTE unknown)
    endif()

    string(REGEX REPLACE ".*/([^/]+)/[^/]*(\\.git)?$" "\\1" FVS_GIT_ORG "${FVS_GIT_REMOTE}")
    if(FVS_GIT_ORG STREQUAL "" OR FVS_GIT_ORG STREQUAL FVS_GIT_REMOTE)
        set(FVS_GIT_ORG unknown)
    endif()

    execute_process(
        COMMAND ${GIT_EXECUTABLE} -C ${FVS_ROOT} describe --tags --exact-match
        OUTPUT_VARIABLE FVS_GIT_VERSION
        OUTPUT_STRIP_TRAILING_WHITESPACE
        ERROR_QUIET
        RESULT_VARIABLE _fvs_git_rc)
    if(NOT _fvs_git_rc EQUAL 0 OR FVS_GIT_VERSION STREQUAL "")
        execute_process(
            COMMAND ${GIT_EXECUTABLE} -C ${FVS_ROOT} describe --tags
            OUTPUT_VARIABLE FVS_GIT_VERSION
            OUTPUT_STRIP_TRAILING_WHITESPACE
            ERROR_QUIET
            RESULT_VARIABLE _fvs_git_rc)
    endif()
    if(NOT _fvs_git_rc EQUAL 0 OR FVS_GIT_VERSION STREQUAL "")
        set(FVS_GIT_VERSION unknown)
    endif()

    execute_process(
        COMMAND ${GIT_EXECUTABLE} -C ${FVS_ROOT} rev-parse --short HEAD
        OUTPUT_VARIABLE FVS_GIT_HASH
        OUTPUT_STRIP_TRAILING_WHITESPACE
        ERROR_QUIET
        RESULT_VARIABLE _fvs_git_rc)
    if(NOT _fvs_git_rc EQUAL 0 OR FVS_GIT_HASH STREQUAL "")
        set(FVS_GIT_HASH unknown)
    endif()

    execute_process(
        COMMAND ${GIT_EXECUTABLE} -C ${FVS_ROOT} log -1 --format=%cd --date=format:%Y%m%d
        OUTPUT_VARIABLE FVS_GIT_DATE
        OUTPUT_STRIP_TRAILING_WHITESPACE
        ERROR_QUIET
        RESULT_VARIABLE _fvs_git_rc)
    if(NOT _fvs_git_rc EQUAL 0 OR FVS_GIT_DATE STREQUAL "")
        set(FVS_GIT_DATE unknown)
    endif()

    execute_process(
        COMMAND ${GIT_EXECUTABLE} -C ${FVS_ROOT} rev-parse --abbrev-ref HEAD
        OUTPUT_VARIABLE FVS_GIT_BRANCH
        OUTPUT_STRIP_TRAILING_WHITESPACE
        ERROR_QUIET
        RESULT_VARIABLE _fvs_git_rc)
    if(NOT _fvs_git_rc EQUAL 0 OR FVS_GIT_BRANCH STREQUAL "")
        set(FVS_GIT_BRANCH unknown)
    endif()

    execute_process(
        COMMAND ${GIT_EXECUTABLE} -C ${FVS_ROOT} status --porcelain
        OUTPUT_VARIABLE _fvs_git_dirty
        ERROR_QUIET)
    if(NOT _fvs_git_dirty STREQUAL "")
        set(FVS_GIT_VERSION "${FVS_GIT_VERSION}-dirty")
        set(FVS_GIT_HASH "${FVS_GIT_HASH}-dirty")
        message(WARNING "WARNING: working tree has uncommitted changes.")
        message(WARNING "WARNING: Version will be marked -dirty.")
        message(WARNING "WARNING: Do not use this build in production or deliverable contexts.")
    endif()
else()
    set(FVS_GIT_REMOTE unknown)
    set(FVS_GIT_ORG unknown)
    set(FVS_GIT_VERSION unknown)
    set(FVS_GIT_HASH unknown)
    set(FVS_GIT_DATE unknown)
    set(FVS_GIT_BRANCH unknown)
endif()

message(STATUS "FVS_GIT_REMOTE:  ${FVS_GIT_REMOTE}")
message(STATUS "FVS_GIT_ORG:     ${FVS_GIT_ORG}")
message(STATUS "FVS_GIT_VERSION: ${FVS_GIT_VERSION}")
message(STATUS "FVS_GIT_HASH:    ${FVS_GIT_HASH}")
message(STATUS "FVS_GIT_DATE:    ${FVS_GIT_DATE}")
message(STATUS "FVS_GIT_BRANCH:  ${FVS_GIT_BRANCH}")

# --- 3. COMPILER CONFIGURATION ---
# All selected Fortran sources use free form, recognized by their .f90 suffix.
set(CMAKE_VERBOSE_MAKEFILE ON)

if(MSVC)
    add_compile_definitions(ANSI WINDOWS _WINDLL _CRT_SECURE_NO_WARNINGS)
else()
    # The definitions GNU Make passes: CFLAGS to C and C++, CMPgcc to Fortran.
    # unix (WINDOWS on Windows) selects the FOFEM, CFIM and SQLite wrapper
    # declarations; the SQLite settings need no thread or loader library.
    if(WIN32)
        set(fvsPlatformDefinition WINDOWS)
    else()
        set(fvsPlatformDefinition unix)
    endif()
    add_compile_definitions(CMPgcc
        "$<$<COMPILE_LANGUAGE:C,CXX>:ANSI>"
        "$<$<COMPILE_LANGUAGE:C,CXX>:SQLITE_THREADSAFE=0>"
        "$<$<COMPILE_LANGUAGE:C,CXX>:SQLITE_OMIT_LOAD_EXTENSION>"
        "$<$<COMPILE_LANGUAGE:C,CXX>:${fvsPlatformDefinition}>")
endif()

# --- 4. SOURCE CATEGORIZATION ---
# The program's PRGPRM selection, then the common sources, in link order.
# Entries are relative to bin/.
set(fvsSourceLists "${CMAKE_CURRENT_SOURCE_DIR}/FVS_sourceList.txt"
                   "${CMAKE_CURRENT_SOURCE_DIR}/FVS_common_sources.txt")
set_property(DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS
    ${fvsSourceLists} "${CMAKE_CURRENT_SOURCE_DIR}/fortran_includes.txt")
set(fileList "")
foreach(sourceList ${fvsSourceLists})
    file(STRINGS "${sourceList}" entries)
    list(APPEND fileList ${entries})
endforeach()

set(FortranHeaders "")
set(FsourceFVS "")
set(FsourceMAIN "")
set(CsourceSQL "")
set(CsourceFFE "")
set(includeDirs "")

# Converted include files use .f90 names and remain header-only.
file(STRINGS "${CMAKE_CURRENT_SOURCE_DIR}/fortran_includes.txt" FortranIncludePaths)
set(FortranIncludeFiles "")
foreach(header ${FortranIncludePaths})
    get_filename_component(header_abs "${FVS_ROOT}/${header}" ABSOLUTE)
    list(APPEND FortranIncludeFiles "${header_abs}")
endforeach()

foreach(fn ${fileList})
    string(STRIP "${fn}" fn)
    if(fn STREQUAL "")
        continue()
    endif()
    get_filename_component(fn "${fn}" ABSOLUTE BASE_DIR "${CMAKE_CURRENT_SOURCE_DIR}")
    get_filename_component(pname "${fn}" PATH)
    get_filename_component(fname "${fn}" NAME)
    string(TOLOWER "${fn}" fn_low)

    # Split Headers: Fortran vs C
    if(fn_low MATCHES "\\.(f77|inc)$" OR fn IN_LIST FortranIncludeFiles)
        list(APPEND FortranHeaders "${fn}")
        list(APPEND includeDirs "${pname}")
    # Fortran Source
    elseif(fn_low MATCHES "\\.(f|for|f90)$")
        if(fname STREQUAL "main.f90")
            list(APPEND FsourceMAIN "${fn}")
        else()
            list(APPEND FsourceFVS "${fn}")
        endif()
    # C/C++ Source
    elseif(fn_low MATCHES "\\.(c|cpp)$")
        if(fname MATCHES "^(sqlite3|fvsqlite3|apisubsc)\\.c$")
            list(APPEND CsourceSQL "${fn}")
        else()
            list(APPEND CsourceFFE "${fn}")
        endif()
    endif()
endforeach()

if(includeDirs)
    list(REMOVE_DUPLICATES includeDirs)
    list(REVERSE includeDirs)
endif()

# --- 5. PROPERTY ASSIGNMENT  ---

# Apply Fortran-specific indexing to .f77 and .inc
if(FortranHeaders)
    set_source_files_properties(${FortranHeaders} PROPERTIES
        HEADER_FILE_ONLY TRUE
        LANGUAGE Fortran
    )
    source_group("Include Files" FILES ${FortranHeaders})
endif()

# Match the scoped GNU Make SQLite optimization in unoptimized configurations.
# Release/size configurations keep their existing caller-selected flags.
foreach(sqliteSource ${CsourceSQL})
    get_filename_component(sqliteName ${sqliteSource} NAME)
    if(sqliteName STREQUAL "sqlite3.c" OR sqliteName STREQUAL "fvsqlite3.c")
        set_property(SOURCE "${sqliteSource}" APPEND PROPERTY COMPILE_OPTIONS
            "$<$<AND:$<COMPILE_LANG_AND_ID:C,GNU>,$<OR:$<CONFIG:Debug>,$<CONFIG:>>>:-O2>")
    endif()
endforeach()

# --- 6. TARGET DEFINITIONS ---
# One executable and one shared library, both named FVS. CMake needs distinct
# target names for them: FVS_program and FVS_library.
include_directories(BEFORE ${includeDirs} "${CMAKE_CURRENT_BINARY_DIR}")

if(FVS_SPLIT_LANGUAGES)
    # The library links its C code from two DLLs, and the program links the
    # library. This path has not been qualified (see 48de2325:MODERNIZATION_PLAN.md).
    add_library(FVSsql SHARED ${CsourceSQL})
    add_library(FVSfofem SHARED ${CsourceFFE})
    add_library(FVS_library SHARED ${FsourceFVS} ${FortranHeaders})
    target_link_libraries(FVS_library PRIVATE FVSsql FVSfofem)
    add_executable(FVS_program ${FsourceMAIN} ${FortranHeaders})
    target_link_libraries(FVS_program PRIVATE FVS_library)
    set(fvsFortranTargets FVS_library FVS_program)
    set(fvsCTargets FVSsql FVSfofem)
    set_target_properties(FVS_library PROPERTIES PDB_NAME FVS_library)
else()
    # Compile once. Like GNU Make, link a self-contained program and a
    # self-contained library from the same objects, each with its own state.
    add_library(FVS_objects OBJECT ${FsourceFVS} ${CsourceSQL} ${CsourceFFE} ${FortranHeaders})
    set_target_properties(FVS_objects PROPERTIES POSITION_INDEPENDENT_CODE ON)
    add_library(FVS_library SHARED)
    target_link_libraries(FVS_library PRIVATE FVS_objects)
    add_executable(FVS_program ${FsourceMAIN} ${FortranHeaders})
    target_link_libraries(FVS_program PRIVATE FVS_objects)
    set(fvsFortranTargets FVS_objects FVS_program)
    set(fvsCTargets FVS_objects)
    if(MINGW)
        # The GNU Make link: static runtimes, and every symbol exported
        # although some C wrappers declare __declspec(dllexport).
        target_link_options(FVS_program PRIVATE -static)
        target_link_options(FVS_library PRIVATE -static -Wl,--export-all-symbols)
    endif()
endif()

# The library has the GNU Make name on every platform (FVS.so, FVS.dll), so
# clients such as rFVS load either build the same way.
set_target_properties(FVS_program FVS_library PROPERTIES
    OUTPUT_NAME FVS
    LINKER_LANGUAGE Fortran
)
set_target_properties(FVS_library PROPERTIES
    PREFIX ""
    WINDOWS_EXPORT_ALL_SYMBOLS TRUE
)
if(APPLE)
    set_target_properties(FVS_library PROPERTIES SUFFIX ".so")
endif()
set_target_properties(${fvsFortranTargets} PROPERTIES Fortran_PREPROCESS ON)

# The compilation reuse launcher is bin/fvsbuild.c, compiled here with the
# project's GNU C compiler: reuse needs nothing the original build did not.
# It stays in place with reuse disabled, to remove read-only cached copies
# before compiling. Cross-compiled projects cannot run it, so they compile
# without reuse. Respect an explicitly supplied launcher.
set(fvsLauncher "")
if(CMAKE_C_COMPILER_ID STREQUAL "GNU" AND NOT CMAKE_CROSSCOMPILING)
    set(fvsBuildTool "${CMAKE_CURRENT_BINARY_DIR}/fvsbuild${CMAKE_EXECUTABLE_SUFFIX}")
    set_property(DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS "${FVS_ROOT}/bin/fvsbuild.c")
    execute_process(COMMAND "${CMAKE_C_COMPILER}" -O2 -o "${fvsBuildTool}" "${FVS_ROOT}/bin/fvsbuild.c"
        RESULT_VARIABLE fvsToolResult OUTPUT_VARIABLE fvsToolOutput ERROR_VARIABLE fvsToolOutput)
    if(fvsToolResult EQUAL 0)
        set(fvsLauncher "${fvsBuildTool};compile;--cache-dir;${FVS_SHARED_CACHE};--groups;${FVS_SHARED_GROUPS};--")
    else()
        message(WARNING "Cannot compile bin/fvsbuild.c; building without compilation reuse.\n${fvsToolOutput}")
    endif()
endif()
if(fvsLauncher)
    if(NOT CMAKE_C_COMPILER_LAUNCHER)
        set_property(TARGET ${fvsCTargets} PROPERTY C_COMPILER_LAUNCHER "${fvsLauncher}")
    endif()
    if(CMAKE_Fortran_COMPILER_ID STREQUAL "GNU" AND NOT CMAKE_Fortran_COMPILER_LAUNCHER)
        set_property(TARGET ${fvsFortranTargets} PROPERTY Fortran_COMPILER_LAUNCHER "${fvsLauncher}")
    endif()
endif()

# Match Make in configurations without an optimization choice of their own.
# An explicit -O switch or a Release/size configuration keeps its own flags.
# OFF leaves empty/Debug builds unoptimized for source-level debugging.
if(FVS_OPTIMIZE_FORTRAN AND NOT CMAKE_Fortran_FLAGS MATCHES "(^|[ \t])-O[^ \t]*")
    set(fvsDefaultConfigs "$<CONFIG:>")
    if(NOT CMAKE_Fortran_FLAGS_DEBUG MATCHES "(^|[ \t])-O[^ \t]*")
        set(fvsDefaultConfigs "$<OR:$<CONFIG:>,$<CONFIG:Debug>>")
    endif()
    foreach(fortranTarget ${fvsFortranTargets})
        target_compile_options(${fortranTarget} PRIVATE
            "$<$<AND:$<COMPILE_LANG_AND_ID:Fortran,GNU>,${fvsDefaultConfigs}>:-O2>"
            "$<$<AND:$<COMPILE_LANG_AND_ID:Fortran,GNU>,${fvsDefaultConfigs}>:-ffp-contract=off>")
    endforeach()
endif()

# --- 7. TARGET PROPERTIES & LINKING ---
set_property(DIRECTORY PROPERTY VS_STARTUP_PROJECT FVS_program)

list(GET fvsFortranTargets 0 fvsModelTarget)
target_compile_definitions(${fvsModelTarget} PRIVATE
    "$<$<COMPILE_LANGUAGE:Fortran>:FVS_GIT_ORG=\"${FVS_GIT_ORG}\">"
    "$<$<COMPILE_LANGUAGE:Fortran>:FVS_GIT_VERSION=\"${FVS_GIT_VERSION}\">"
    "$<$<COMPILE_LANGUAGE:Fortran>:FVS_GIT_HASH=\"${FVS_GIT_HASH}\">"
    "$<$<COMPILE_LANGUAGE:Fortran>:FVS_GIT_DATE=\"${FVS_GIT_DATE}\">"
    "$<$<COMPILE_LANGUAGE:Fortran>:FVS_GIT_BRANCH=\"${FVS_GIT_BRANCH}\">"
    "$<$<COMPILE_LANGUAGE:Fortran>:FVS_GIT_REMOTE=\"${FVS_GIT_REMOTE}\">"
)

if(MSVC OR CMAKE_Fortran_COMPILER_ID MATCHES "Intel")
    foreach(fortranTarget ${fvsFortranTargets})
        target_compile_options(${fortranTarget} PRIVATE "/MP")
    endforeach()
endif()

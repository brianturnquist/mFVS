# mFVS: a modern Fortran Forest Vegetation Simulator

mFVS is a modernization of the [Forest Vegetation Simulator](https://www.fs.usda.gov/fvs/index.shtml) (FVS), the USDA Forest Service's individual-tree forest growth model. Its long-term goal is a version of FVS written in modern Fortran that is easier to understand, fix, update and build on, while producing the same results as the official model except where a documented bug fix changes them.

> **mFVS is an independent project** built from the public-domain FVS source code. It is not affiliated with, maintained by, or endorsed by the USDA Forest Service. For the official FVS software, releases, documentation, training and support, see the [USDA Forest Service FVS repository](https://github.com/USDAForestService/ForestVegetationSimulator) and the [FVS website](https://www.fs.usda.gov/fvs/index.shtml).

## About FVS

The Forest Vegetation Simulator is a family of individual-tree, distance-independent forest growth simulation models. Since the first model was developed for northern Idaho in 1973, FVS has grown into a collection of geographic *variants* covering forests across the United States and parts of Canada. It can simulate a wide range of silvicultural treatments for most major tree species, forest types and stand conditions. FVS is maintained by the FVS Staff of the USDA Forest Service [Forest Management Service Center](https://www.fs.usda.gov/forestmanagement/aboutus/fmsc.shtml) in Fort Collins, Colorado, and reflects five decades of work by many scientists and programmers.

## Why modernize FVS

The FVS source code carries its long history with it. It was written in fixed-form FORTRAN 77, and many routines exist as separate per-variant copies that differ only in a few coefficients or lines. Shared data passes through common blocks in include files, and procedures are called without interfaces the compiler can check. Code like this is hard to read and risky to change. A fix has to be repeated in every copy, and mismatched arguments between a call and its routine go undetected; [FOUND_BUGS.md](FOUND_BUGS.md) records several examples that have survived for years.

mFVS aims to make FVS:

- **easier to understand:** one definition of each routine, with variant differences stated where they occur, in readable modern Fortran;
- **easier to fix and update:** a change made once applies to every variant that uses it, and the compiler checks procedure calls;
- **easier to access and modify:** a standard open-source toolchain (gfortran and GNU make), clear build and test instructions, and documented known defects.

## Same answers, cleaner code

The guiding rule is that modernization must not change model results. Restructuring is checked against the program as it was after the latest bug fixes, and against the immediate pre-change version. Until those fixes, the reference was the verified single program SP17 (`3ecc8af7`, NVEL `2503c0de`), which matched the corrected per-variant reference `513a51c5` and the last per-variant programs. The separate historical comparison uses upstream FVS commit [`c2105365`](https://github.com/USDAForestService/ForestVegetationSimulator/commit/c2105365) (the 2027.1.0 release plus one README edit, 28 October 2026), the last commit before modernization began. R04's explicitly authorized rounding-level power rewrite is applied to that original reference too. The [parity guidance](tests/parity/README.md) gives exact identities, masks, restart rules and the intentional Canadian differences.

Defects found along the way were fixed separately in December 2026, because a fix can change results. mFVS therefore no longer matches official FVS in every case. [COMPLETION_PLAN.md](COMPLETION_PLAN.md) lists the results that changed, with examples before and after. [FOUND_BUGS.md](FOUND_BUGS.md) describes each defect and its repair, and [FVS_BUG_REPORT.md](FVS_BUG_REPORT.md) reports those in official FVS to the Forest Service.

## Status

*As of December 2026.*

- **Free-form conversion: done.** All Fortran source compiled by the build has been converted from fixed-form `.f` to free-form `.f90`, including the National Volume Estimator Library (NVEL) submodule.
- **Consolidation: done.** By mid-November, 122 duplicate source files had been merged into single shared routines, removing about 21,000 lines of code. Later merges combined more of the per-variant copies. [COMPLETION_PLAN.md](COMPLETION_PLAN.md) gives the reasons that the remaining copies stay separate.
- **File names: done.** Each file is named after its module, without `_MOD`. [Contributing.md](Contributing.md#how-the-build-works) gives the rule, and [FOUND_BUGS.md](FOUND_BUGS.md#old-file-names) explains how to translate an old name.
- **Module migration and the single program are complete.** One `FVS` program and
  library run all 24 variants as runtime defaults. Internal model calls use
  checked interfaces, and simulation state lives in owner modules. The
  NVEL, ORGANON, SQLite, FOFEM and CFIM library boundaries retain their own
  interfaces. [MOD27 inventory](MODULE_INVENTORY.md#mod27-acceptance-reconciliation)
- **Bug fixes: done.** Every recorded defect is repaired except two outside the model
  code: a compiler limit on one test method (63) and a Windows runtime defect with a
  workaround (85).
- **Verification.** Before the bug fixes, all 24 variants matched SP17, the earlier corrected
  reference and the last per-variant programs on the current decks. The
  bug fixes were verified with GNU Make and CMake on macOS. The initial
  acceptance review also ran both build paths on Linux. The 22 U.S. variants matched
  the historical F77 reference. The original BC and ON builds stop during
  keyword input. The suites exercise stop/restart, multiple stands, the
  extensions, the library API and the IE, BC and ON tree limits. Windows builds
  were last run natively before the shared-state migration; MinGW
  cross-builds still link. See [FOUND_BUGS.md](FOUND_BUGS.md) for repairs and
  remaining coverage limits.

The tasks and their results are in [COMPLETION_PLAN.md](COMPLETION_PLAN.md).

## Variants

| Code | Area | Code | Area |
|---|---|---|---|
| AK | Alaska | NE | Northeast |
| BC | British Columbia (metric) | OC | ORGANON Southwest Oregon |
| BM | Blue Mountains | ON | Ontario (metric) |
| CA | Inland California and Southern Cascades | OP | ORGANON Northwest Oregon |
| CI | Central Idaho | PN | Pacific Northwest Coast |
| CR | Central Rockies | SN | Southern |
| CS | Central States | SO | South Central Oregon and Northeast California |
| EC | East Cascades | TT | Eastern Idaho and Western Wyoming |
| EM | Eastern Montana | UT | Utah |
| IE | Inland Empire | WC | Westside Cascades |
| KT | Kootenai, Kaniksu and Tally Lake | WS | Western Sierra Nevada |
| LS | Lake States | NC | Klamath Mountains |

## Building

You need the GNU Fortran, C and C++ compilers (`gfortran`, `gcc`, `g++`) and GNU `make` with a POSIX shell, as the original FVS build did; nothing else is required. On Windows, install a MinGW-w64 toolchain that provides them, for example [MSYS2](https://www.msys2.org/)'s MinGW-w64 packages.

```sh
git clone --recurse-submodules https://github.com/brianturnquist/mFVS.git
cd mFVS/bin

make all         # FVS and FVS.so, or FVS.exe and FVS.dll on Windows
./FVS --variant=ie --keywordfile=stand.key
make clean
```

The executable and shared library use `bin/FVS_common_sources.txt` and the
one `common/PRGPRM.f90`. GNU Make stages includes and writes objects and
dependencies in `bin/FVS_buildDir`. It marks the version string `-dirty`
when the checkout has uncommitted changes.

Supply a two-letter `--variant=xx` on every executable run, including when
resuming a restart. The code is case-insensitive. Library clients select
before making simulation calls with `fvsSelectVariantC(code, &length, &status)`
from `base/apisubsc.h`, where `length` is 2. Status 0 reports success. A
selection holds for the lifetime of the library. Selecting the same variant
again succeeds and preserves the current simulation state. Use a separate
process to run another variant at the same time.

Add `--component-config=FILE` to print the startup component report and
the selected variant's native species mapping. An empty file reports all
defaults. The option is also available through `fvsSetCmdLineC`, whose
space-delimited command string requires a path without whitespace.
[Selecting donors](COMPONENTS.md#selecting-donors)

Run `FVS --species-crosswalk=IE,BC` to inspect the CSV mapping from
Inland Empire species to British Columbia donor species. The table
includes the native codes, donor index and match method for every row.
For an unresolved row, the query accepts `--surrogate=BASE_INDEX:DONOR_CODE`
or `--surrogate=BASE_INDEX:#DONOR_INDEX`.

For a fresh research run, put `bark-ratio=BM` or `bark-ratio=KT` in the
component configuration file. To resolve an unmapped row, add a
`bark-ratio-surrogate=BASE_INDEX:DONOR_CODE` line. The pilot also accepts
a numeric donor index after the colon.

The same file can select donors for `height-diameter`, `crown-width`,
`fire` and `snags`, for example `crown-width=BM`. Each component takes its
own `COMPONENT-surrogate=BASE_INDEX:DONOR_CODE` lines. The BM, PN, SO and
WC height-diameter equations also need a donor forest code, given as
`height-diameter-location=616`. The other components remain fixed to the
default variant. Donor selection is for research comparisons and rejects
`--stoppoint` and `--restart`.

[COMPONENTS.md](COMPONENTS.md) lists the equations each variant uses, the
donors each base accepts and when a donor is a defensible research choice.

### Migrating existing clients

Replace a per-variant command such as `FVSie --keywordfile=stand.key` with
`FVS --variant=ie --keywordfile=stand.key`. Apply the same variant argument
when resuming a `.stop` file. Stop files from another variant, or from a version
before 7 December 2026, are refused. Run those simulations again to their stop point. Load `FVS.so` on Unix or `FVS.dll` on Windows
and select the legacy filename's two-letter code before using the library.
R clients use `fvsLoad("FVS", bin = "path/to/bin")` followed by
`.C("CfvsSelectVariant", "ie", 2L, 0L)` and check that the third value is zero.
C clients call `fvsSelectVariantC` as shown above.

On Windows, call `Sys.setlocale("LC_ALL", "C")` in R before loading the
library. Under R's default locale, the GNU Fortran runtime linked into
`FVS.dll` can end the R process on the first simulation call
([bug 85](FOUND_BUGS.md#85-the-mingw-libgfortran-can-abort-an-r-process-after-formatted-io)).

GNU Make uses Fortran `-O2 -ffp-contract=off`, keeping debug information and
the existing floating-point traps. For unoptimized debugging, run
`make all FVS_FOPT=-O0`. Compiler settings are
tracked, so switching back to the default flags rebuilds the affected objects.

Dependency preparation and compilation reuse are done by `bin/fvsbuild.c`.
The build first compiles it into `bin/.build_tool/` with the same C compiler,
and it runs no program except the compilers.

Audited SQLite C, FOFEM C and NVEL Fortran compilations are reused through
`bin/.shared_build/`. Each binary still links its own runtime storage, in the
original source-list order. The cache binds the compiler, target, flags,
preprocessed text, headers and module interfaces; it uses atomic publication
and locks across parallel builds. Unsupported extra-output/profile/plugin or
response-file configurations compile normally. Make uses immutable hard links
where supported, with a copy fallback; CMake uses private object copies.

Use `make clean` before measuring a fully uncached build, then build with
`FVS_SHARED_GROUPS=`. `FVS_SHARED_CACHE=/path/to/cache` selects another cache.
`make clean` removes only the project's default cache, the compiled helper and
the build files.
`FVS_NATIVE_SOURCES=0` restores full source staging when diagnosing a build.
For CMake, the corresponding cache settings are `FVS_SHARED_GROUPS` and
`FVS_SHARED_CACHE`; an explicitly supplied compiler launcher is retained.
CMake compiles the helper at configure time with the project's GNU C compiler.
Cross-compiling projects, and projects whose C compiler is not GNU, build
without reuse.

GNU Make is the primary build path on macOS, Linux and Windows with MinGW-w64.
CMake 4.3 or later builds the same program and library from the same source
lists, in a build directory outside `bin/`. From the repository root:

```sh
cmake -S bin -B build
cmake --build build --parallel
```

This writes `build/FVS` and `build/FVS.so` (`FVS.exe` and `FVS.dll` on
Windows), linked from one compilation of the sources. CMake refuses `bin/`
itself as the build directory, because its generated `Makefile` would
replace `bin/makefile` on macOS and Windows file systems. CMake chooses the
platform's default C and C++ compilers (Apple Clang on macOS). Add
`-DCMAKE_C_COMPILER=gcc-15 -DCMAKE_CXX_COMPILER=g++-15`, or your GNU
version, to use the GNU compilers, which compilation reuse requires.
Empty and Debug configurations use the GNU Make Fortran optimization unless
`FVS_OPTIMIZE_FORTRAN=OFF`. On Windows, use the Rtools compilers with a
current CMake (Rtools' own CMake is too old) and add `-G "MSYS Makefiles"`
when configuring, because CMake otherwise chooses Visual Studio where it
is installed. The CMake build is qualified on macOS, Linux and Windows
([SP16 in the earlier plan](https://github.com/brianturnquist/mFVS/blob/48de2325723647ed202e81fb82314ab0682df42c/MODERNIZATION_PLAN.md#phase-7-one-program)).
Visual Studio with Intel Fortran is not supported.

On Windows the makefile relies on the `OS` environment variable. If `make` reports that there is no rule for `FVS.exe`, add `OS=Windows_NT` to the command. If `gfortran` reports that it cannot create a temporary file, make sure `TMP` points to a writable directory.

Optional release copies can be made with
`make package`. The linker writes stripped copies of the program and shared
library to `bin/release/`. `FVS_PACKAGE_DIR`
selects another directory (not `bin/` itself). `FVS_RELEASE_LDFLAGS` replaces
the stripping options, `-Wl,-S -Wl,-x` on macOS and `-Wl,--strip-debug`
elsewhere. Keep the unstripped developer binaries for debugging: separate
symbol files would need tools the original build never used.

## Running the tests

The regression tests need the `sqlite3` command-line program on the `PATH`.

```sh
python3 -B tests/parity/check_suite.py --with-new-decks --cache-dir /private/tmp/mfvs-suite
```

The parity runner uses the keyword decks under `tests/FVSxx` and compares
outputs and exit statuses against the pinned corrected program and the immediate
baseline. Use `--reference sp14` to compare the older per-variant builds.
[Parity guidance](tests/parity/README.md)

## Repository layout

| Folder | Contents |
|---|---|
| `bin/` | Build recipes and model source list |
| `base/`, `common/`, `vbase/` | Core model shared by all variants; `common/PRGPRM.f90` holds the storage sizes |
| `ak/` … `ws/`, `canada/` | Variant-specific code; `canada/` holds BC and ON |
| `metric/` | Metric-unit copies of routines for BC and ON that have not yet been merged |
| `v*/` (e.g. `vestb/`, `vdbsqlite/`) | Versions of shared routines used by a subset of variants |
| `fire/` | Fire and Fuels Extension |
| `estb/`, `strp/` | Regeneration establishment |
| `mistoe/`, `rd/` | Dwarf mistletoe and root disease |
| `covr/`, `clim/`, `econ/` | Cover, Climate-FVS and economic analysis |
| `dbsqlite/` | SQLite database input and output |
| `organon/`, `vorganon/` | ORGANON growth model (OC and OP) |
| `volume/`, `fiavbc/` | Volume, biomass and carbon equations; `volume/NVEL` is a git submodule holding the mFVS fork of the National Volume Estimator Library (see its README) |
| `pg/` | Stop and restart support |
| `dispatch/` | Dispatchers that forward calls to the implementation each variant binds when it is selected |
| `tests/` | Regression tests |

The upstream change notes (2003 to 2025) were removed from the tree on
7 December 2026. They remain in Git history at
[`8b7a9fa0:changeNotes/`](https://github.com/brianturnquist/mFVS/tree/8b7a9fa0/changeNotes).

The unsupported Acadian sources were retired on 16 November 2026; they
remain available in Git history. Separate Acadian development is available
in [fvs-modern](https://github.com/advanced-forestry-systems/fvs-modern).
The retirement decision is recorded under F25 at `411271c1:CLEANUP_FINDINGS.md`.

## Known issues

[FOUND_BUGS.md](FOUND_BUGS.md) lists the defects found during modernization and their repairs. Restart (`.stop`) files from before FIX07 (7 December 2026) are refused.

## Contributing

Contributions are welcome. Please read [Contributing.md](Contributing.md), especially the rule that modernization changes must not change model results. To report a security problem, see [Security.md](Security.md).

## License

FVS is in the public domain in the United States, and mFVS's own changes are dedicated to the public domain worldwide under [CC0 1.0](https://creativecommons.org/publicdomain/zero/1.0/). Some bundled third-party components have their own terms. See [license.txt](license.txt).

## Acknowledgements

mFVS exists because of the FVS Staff at the Forest Management Service Center and the many scientists, biometricians and programmers who have built and maintained FVS since 1973. The current FVS team is listed in the [upstream repository](https://github.com/USDAForestService/ForestVegetationSimulator).

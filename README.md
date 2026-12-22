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
- **easier to access and modify:** a standard open-source toolchain (gfortran and GNU make), and clear build and test instructions.

## Same answers, cleaner code

The guiding rule is that modernization must not change model results. Each restructuring step was compared with the version before it and with the original F77 program. The [comparison guide](tests/parity/README.md) explains how to compare mFVS with an earlier version or with upstream FVS, and how to port upstream changes. mFVS includes upstream changes up to [`5fa2d247`](https://github.com/USDAForestService/ForestVegetationSimulator/commit/5fa2d247) (15 December 2026), with NVEL release 20261210.

Defects found along the way were fixed separately in December 2026, because a fix can change results. mFVS therefore no longer matches official FVS in every case. The [completion plan](https://github.com/brianturnquist/mFVS/blob/d5744975/COMPLETION_PLAN.md) lists the results that changed, with examples before and after. [FOUND_BUGS.md](FOUND_BUGS.md) describes each defect and its repair, and [FVS_BUG_REPORT.md](FVS_BUG_REPORT.md) reports those in official FVS to the Forest Service.

## Status

The modernization is complete as of December 2026. New upstream changes are ported as they appear; the [comparison guide](tests/parity/README.md) gives the steps.

- **Modern Fortran.** All compiled Fortran is free-form `.f90`, including the National Volume Estimator Library (NVEL) submodule.
- **One program.** One `FVS` program and library run all 24 variants. Choose the variant when you start a run.
- **Modules.** Model code outside the bundled libraries (NVEL, ORGANON, SQLite, FOFEM and CFIM) uses modules instead of common blocks, so the compiler checks calls between routines.
- **Shared routines.** Many duplicated per-variant routines are merged into one. The [completion plan](https://github.com/brianturnquist/mFVS/blob/d5744975/COMPLETION_PLAN.md) explains why the others stay separate.
- **Bug fixes.** All but two of the 177 recorded bugs are repaired. The two are in the GNU compiler and its Windows runtime, not in the model. [FOUND_BUGS.md](FOUND_BUGS.md)
- **Testing.** On macOS, all 24 variants give the same results with GNU Make and CMake. On Linux (Ubuntu 24.04, GNU Fortran 13.3) all 24 variants were built with GNU Make and the suite was run on 9 December 2026. The Inland Empire results match upstream F77 apart from the documented report changes, and the two Linux-only defects found then are repaired: source lines over 132 columns, and a crash in the CA, NC and OC fire code ([bug 178](FOUND_BUGS.md#repaired-bugs)). Windows has not been retested since the bug fixes of December 2026; the last native Windows test was before model state moved into modules, earlier that month.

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

### Build options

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
is installed.
Visual Studio with Intel Fortran is not supported.

On Windows the makefile relies on the `OS` environment variable. If `make` reports that there is no rule for `FVS.exe`, add `OS=Windows_NT` to the command. If `gfortran` reports that it cannot create a temporary file, make sure `TMP` points to a writable directory.

Optional release copies can be made with
`make package`. The linker writes stripped copies of the program and shared
library to `bin/release/`. `FVS_PACKAGE_DIR`
selects another directory (not `bin/` itself). `FVS_RELEASE_LDFLAGS` replaces
the stripping options, `-Wl,-S -Wl,-x` on macOS and `-Wl,--strip-debug`
elsewhere. Keep the unstripped developer binaries for debugging: separate
symbol files would need tools the original build never used.

## Running mFVS

mFVS runs keyword files the same way as the official per-variant programs, with one addition: every run
names its variant. `FVS --help` prints the options.

```sh
FVS --variant=ie --keywordfile=stand.key                 # a run
FVS --variant=ie --keywordfile=stand.key --stoppoint=2,2040,stand.stop
FVS --variant=ie --restart=stand.stop                     # resume it
FVS --version                                             # or --build-info, --help
```

| Option | Meaning |
|---|---|
| `--variant=XX` | Two-letter variant code, in any case (see [Variants](#variants)). Required for a run; without a valid one the program stops with exit code 1. |
| `--keywordfile=FILE` | The keyword file to run. Without it, FVS asks for a file name on standard input, as official FVS does. |
| `--stoppoint=CODE,YEAR[,FILE]` | Stop at a stop point and write the stop file `FILE`. |
| `--restart=FILE` | Resume a stop file written by mFVS for the same variant. Stop files from official FVS, from another variant or from mFVS before 8 December 2026 are refused. |
| `--component-config=FILE` | Take equation donors from `FILE` and print the component report ([below](#variants-donors-and-the-library)). |
| `--species-crosswalk=BASE,DONOR` | Print the species mapping from one variant to another and exit. It must be the first argument; `--surrogate=INDEX:DONOR` options may follow. |
| `--version`, `--build-info` | Print the version, or the full build details, and exit. Accepted in any position. |
| `--help`, `-h` | Print the options and exit. |

Options take the form `--name=value`. The program ignores arguments it does not recognize, so a
misspelled option is not an error: check the spelling if FVS asks for a keyword file you gave it.

Run the program outside its build folder. A run without a keyword file leaves the scratch files
`fort.15` and `fort.16` in the current folder, and in `bin/` they would mark the next build `-dirty`.

### Coming from official FVS

Keyword files, tree data and input databases need no change, and the outputs keep their names: the
main listing (`.out`), the summary file (`.sum`), the tree lists and the output database with its
`FVS_*` tables. Exit codes keep their meaning (0 for a normal end, 10 when FVS wrote warnings, 20 and
up for errors). Results are the same as official FVS except where a repaired defect changes them; the
[repaired bugs](FOUND_BUGS.md#repaired-bugs) table names the variants and outputs each repair affects.
Some report listings differ on purpose, for example where missing fire reports were restored, while
the summary tables are unchanged where no repair applies.

| | Official FVS | mFVS |
|---|---|---|
| Program and library | one per variant: `FVSie`, `FVSie.so` | one for all variants: `FVS`, `FVS.so` (`FVS.exe`, `FVS.dll` on Windows) |
| Build | `make FVSie` | `make all`, or CMake |
| Run | `FVSie --keywordfile=stand.key` | `FVS --variant=ie --keywordfile=stand.key` |
| Version string | the release, e.g. `FS2026.3` | from Git, e.g. `2027.1.0-205-g20c747c7e`; the `.out` header names the variant as before |
| Stop files | | official FVS stop files are refused; rerun those simulations to their stop point |
| Library clients | load the variant's library | load `FVS.so` and select the variant first ([below](#migrating-existing-clients)) |
| Optimization | none in the shipped makefile | `-O2 -ffp-contract=off` by default; `FVS_FOPT=-O0` builds without |
| Tree records per stand | 3,000 in the U.S. variants, 4,000 in BC, 6,000 in ON | the same limits, from a storage of 6,000 |

The optimized build and the shared code make runs faster. In one comparison on Linux, Inland Empire
projections used about a quarter of the CPU time of FS2026.3, with identical summary output.

### Variants, donors and the library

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
`bark-ratio-surrogate=BASE_INDEX:DONOR_CODE` line. The line also accepts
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
before 8 December 2026, are refused. Run those simulations again to their stop point. Load `FVS.so` on Unix or `FVS.dll` on Windows
and select the legacy filename's two-letter code before using the library.
R clients use `fvsLoad("FVS", bin = "path/to/bin")` followed by
`.C("CfvsSelectVariant", "ie", 2L, 0L)` and check that the third value is zero.
C clients call `fvsSelectVariantC` as shown above.

On Windows, call `Sys.setlocale("LC_ALL", "C")` in R before loading the
library. Under R's default locale, the GNU Fortran runtime linked into
`FVS.dll` can end the R process on the first simulation call
([bug 85](FOUND_BUGS.md#85-the-mingw-fortran-runtime-can-end-an-r-process)).

## Running the tests

The regression tests need the `sqlite3` command-line program on the `PATH`.

```sh
python3 -B tests/parity/check_suite.py --cache-dir /private/tmp/mfvs-suite
```

This runs the keyword decks under `tests/FVSxx` on the working tree and the
last commit, and compares their outputs and exit codes. Add
`--reference upstream` to compare with upstream F77 instead.
[Comparison guide](tests/parity/README.md)

## Repository layout

| Folder | Contents |
|---|---|
| `bin/` | Build recipes and model source list |
| `base/`, `common/`, `vbase/` | Core model shared by all variants; `common/PRGPRM.f90` holds the storage sizes |
| `ak/` … `ws/`, `canada/` | Variant-specific code; `canada/` holds BC and ON |
| `metric/` | The BC and ON summary table writer, whose tables differ from the U.S. ones |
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

[FOUND_BUGS.md](FOUND_BUGS.md) lists the two open bugs and the repaired ones.

## Contributing

Contributions are welcome. Please read [Contributing.md](Contributing.md), especially the rule that modernization changes must not change model results. To report a security problem, see [Security.md](Security.md).

## License

FVS is in the public domain in the United States, and mFVS's own changes are dedicated to the public domain worldwide under [CC0 1.0](https://creativecommons.org/publicdomain/zero/1.0/). Some bundled third-party components have their own terms. See [license.txt](license.txt).

## Acknowledgements

mFVS exists because of the FVS Staff at the Forest Management Service Center and the many scientists, biometricians and programmers who have built and maintained FVS since 1973. The current FVS team is listed in the [upstream repository](https://github.com/USDAForestService/ForestVegetationSimulator).

# Comparisons with fixed references

These tools check that a change leaves model results identical to the original
fixed-form code: main revision `c210536536d81fd9b46dccb9a571f0de1e55e944` with
NVEL revision `38548071d5aa652bb90c7f111f86b427f798a1c9`. Both must already be
available locally. Use Python 3.12+, GNU Fortran, a GNU C compiler, GNU make,
the `sqlite3` command and Git.

Builds and results are temporary. Keep them outside the repository and do not
commit generated reports, archives, logs or run metadata.

On macOS, prefix a long build or suite command with `caffeinate -i` to prevent
idle sleep while the command runs. The display can still turn off.

On Windows, use Rtools 4.5's GNU toolchain: put
`C:\rtools45\x86_64-w64-mingw32.static.posix\bin` (gfortran, gcc, sqlite3)
and `C:\rtools45\usr\bin` (make) on `PATH`. MSYS make does not hand `TMP` and
`TEMP` to the native compilers and FVS programs it starts, which then cannot
create temporary files, and the makefile chooses its Windows settings from
`OS`. `check_suite.py` passes `OS`, `TMP`, `TEMP` and `GFORTRAN_TMPDIR` to make
as command-line variables, which reach every recipe; do the same for a manual
build, for example `make OS=Windows_NT TMP=%TMP% TEMP=%TMP% FVS.setup -j8`.
Use a cache directory under your temporary folder rather than `/private/tmp`.
For `--build-system cmake`, Rtools' CMake (3.31) is older than the 4.3 the
recipe needs; install a current CMake, for example with `pip install cmake`.
Pass `--cmake-arg=-GMSYS Makefiles` (one argument, quoted for the shell): with
Visual Studio installed, CMake otherwise chooses its Visual Studio generator,
which is not supported.

## Check a change with the whole regression suite

Run this from the repository root to compare all 24 defaults with the
corrected pin and the immediate committed baseline.

```sh
python3 -B tests/parity/check_suite.py --with-new-decks --cache-dir /private/tmp/mfvs-suite
```

The runner builds one `FVS` executable per modern snapshot and runs each
default with `FVS --variant=xx` in its own deck directory. It compares the
generated files and every FVS exit status. The suite includes the SP19
Canadian and near-limit stop/restart decks. It reports each variant and
prints a final status for each reference. Include those status lines in the
commit or pull request.

| Option | Use |
|---|---|
| `--reference corrected` | Default. Compare against the corrected pin and the immediate version. |
| `--immediate REV` | Choose the committed pre-change version for the corrected run. Defaults to HEAD. |
| `--reference sp14` | Use the pinned SP14 per-variant executables at `5d5becbf`. |
| `--reference sp19` | Use corrected `513a51c5` with the frozen bug 73 source patch. |
| `--reference original` | Use original F77 with the documented build accommodations and comparison rules. |
| `--variants ie sn` | Restrict a batch check to affected defaults. Omit this option for a task checkpoint. |
| `--with-new-decks` | Copy current deck folders to each reference. This is useful for added or edited tests. |
| `--workers N`, `--jobs N` | Parallel deck workers and compiler processes per build (default 4 and 4). |
| `--program TEMPLATE` | Override the working-tree command. The default is `FVS --variant={variant}`. Each reference uses the build recipe from its own revision. |
| `--build-system cmake` | Build the working tree in the snapshot's `cmake-build` folder. References use GNU Make. Set CMake options with repeated `--cmake-arg=ARG`. |
| `--keep-trees` | Keep snapshots under the cache's `trees` folder for further checks. Cached runs may have no binaries in the snapshot. The next invocation replaces these folders. |
| `--poison-storage [SIZE ...]` | Poison inactive COMMON slots in one disposable FVS build. With no names, check `MAXSP`, `MAXTRE` and `MAXPLT`. |

The corrected pin is `CORRECTED_REFERENCE` in `prepare_builds.py`, the last
commit of the latest finished FIX task (COMPLETION_PLAN.md). Until FIX02
changed results it was SP17, main `3ecc8af7` with NVEL `2503c0de`, which
matched SP14 and the independent corrected SP19 build. The suite uses exact
comparison rules for all three corrected references. A task's own new decks
can crash the pin, because they reproduce bugs that it still has. In that case
leave out `--with-new-decks`; the new outputs are then listed as present only
in the working tree.

The disposable copies of the older references include the [bug 114](../../FOUND_BUGS.md#114-on-writes-no-fvs_invreference-rows-when-it-uses-nvel-volume-equations)
repair, so that ON's FVS_InvReference table can be compared exactly. Only
`--reference original` permits the documented original restart exceptions.
Original BC and ON stop during keyword input (bug 5). An original comparison
with both yields the expected 22/24 result when those are the only failures.

The cache uses source/build and test identities plus tool versions. Reuse it
between runs with the same settings. Use a new cache after changing ambient
compiler settings. Pass compiler selections explicitly with CMake so those
arguments enter the cache key. A mismatch prints the cached paths for both
runs.

R04 authorizes the mechanical integer-square replacement in the original F77
snapshot and the modern source. The original build also uses its pinned
NVEL and BC/ON link accommodations. See R04 at
`399dfef7:OPTIMIZATION_TASKS.md` and the comparison rules below.

The comparator and launcher controls can run without full model builds.

```sh
python3 -B tests/parity/test_corrected_reference.py
python3 -B tests/parity/test_suite_status.py
```

## What is compared

Build-support changes also have compiled behavioral checks:

```sh
python3 -B tests/parity/check_build_support.py
```

These compile the build's launcher, `bin/fvsbuild.c`, and call it as Make
does. They cover cache identity, concurrent publication, immutable object
reuse, separate library state and Fortran interface restoration/invalidation.
They also check that `prepare` removes the include copies it staged once the
selection drops them, including copies from before its record (bug 89).
Use temporary native builds for dependency/touch, source-list, clean/parallel
and packaging checks. The helper's source participates in the full-suite
cache identity, and the source-list check treats `bin/` as build tooling. These
test tools use Python; the build they check does not.

The comparator checks which files were produced, program stop codes, all text,
and every SQLite schema and typed row. It masks only the version, date and
time fields of recognized header lines and the CaseID identifiers; REAL values
are compared exactly.

Restart files are compared byte for byte after masking run identifiers and the
version headings of stored reports. Two
exceptions cover values that original F77 reads from uninitialized memory, so
that no two runs need agree. The first is one integer in TT restart files
(bug 11 in [FOUND_BUGS.md](../../FOUND_BUGS.md)). Bug 11 is repaired, so
only the original side may differ there; the working tree must store 1. The
second is a tree-file decay code (bug 12). The original takes it from the
previous record's history code, undefined for the first record, so a live tree
can store 3; the repaired working tree must store 0. A working-tree 3 where the
original stores 0 is not accepted. Both exceptions stay as long as comparisons
are made with the unrepaired original.

`check_comparator.py` checks the comparator itself. It copies a stored IE
run from a suite cache and compares the copies with the suite's own
comparison. An unchanged copy and rewritten header metadata must be
accepted. Single changes to a text value, whitespace, a header title,
database values, schema, case links or rows, a missing or extra file, an
exit status and a restart byte must each be rejected. It also checks the
header normalization on the stored IE and ON listings. Stored runs are not
modified.

```sh
python3 -B tests/parity/check_comparator.py --cache-dir /private/tmp/mfvs-suite
```

## Screen output and random callbacks

```sh
python3 -B tests/parity/check_istfnb_pilot.py
python3 -B tests/parity/check_rng_callbacks.py
```

The screen-output driver compares the checked SUMHED and ISTFNB with
the pre-module sources for each variant header. It covers seven titles
and 87,381 string inputs. The callback driver compares the frozen and
module versions of RANN, ESRANN and SVRANN through BACHLO, including
restarts from the saved RNG states. Both drivers check that the compiler
rejects a planted incorrect module call.

## Shared-library interfaces (MOD09)

For SP15, `check_variant_defaults.py --report` generates the variant and
dispatcher table directly from the Fortran source. It also verifies all
the bindings against SP14. With `--build-bin` and `--reference-bin`, the
same checker compares first-call data from an already built `FVS` library
with a built SP17 library or the archived per-variant SP14 libraries.
It checks missing and conflicting
selections, case-insensitive codes and the interactive startup banners.

Run `python3 -B tests/parity/check_component_config.py /path/to/build/bin`
for SP20. This checks the runtime report against the selected library's
native species codes for all 24 defaults. It also checks silent ordinary
startup, rejected configuration files before run I/O, and command setup
through the shared library.

Run `python3 -B tests/parity/check_species_crosswalk.py /path/to/build/bin`
for SP21. It checks each base and donor pair against native species codes
from the library and checks reported surrogate targets against the legacy
`SPCTRN` data rows. It exercises named choices, ambiguous native rows,
Canadian aliases and invalid query arguments.

Run `python3 -B tests/parity/check_bark_ratio_override.py /path/to/build/bin`
for SP22. It compares the dispatcher with each donor's native bark-ratio
equation at mapped species indices and several diameters and heights. It
also checks library setup and reset, named surrogates, checkpoint guards
and volume output in an opt-in multistand projection. Use `--reference-bin`
to read the native equations and the initial base values from a prior build.

Run `python3 -B tests/parity/check_component_donors.py /path/to/build/bin
--reference-bin /path/to/prior/bin` for SP23. It evaluates the bark-ratio,
height-diameter and crown-width dispatchers and the fire and snag table
rows for every qualified donor. It compares each mapped value with the donor in a natively
selected prior library, for every eligible base. It also checks that default
values are unchanged and that the forest-code tables match each donor's
`FORKOD`. The run includes library setup and reset, rejected setups, the
startup report and projections where each override changes output.

Run `python3 -B tests/parity/component_tables.py` for SP24. It regenerates
the tables in `COMPONENTS.md` from the variant table, the `DGF` and `MORTS`
variant guards and the donor lists, and fails if the committed tables
differ. These user tables are the one generated output kept in the
repository; `--write` updates them.

The interface checks below load the single library (`bin/FVS.so`,
`bin/FVS.dll` on Windows, or a CMake build's `FVS.so`) and select a default
first.

```sh
python3 -B tests/parity/check_api_boundary.py /path/to/FVS.so
python3 -B tests/parity/check_api_boundary.py /path/to/FVS.so --variant bc --species-only
python3 -B tests/APImemTables/memtables_ctypes.py /path/to/FVS.so
```

The boundary check opens a built library through its existing C and Fortran
symbols. After `fvsSelectVariantC`, it queries dimensions and species before
setting a command line and compares the limits with the default's row in
`base/variant_defaults_mod.f90`. It then sets and reads species attributes
through the two C entry paths with guards around a native-sized buffer. Use
the same check against a build with padded storage. For IE, it uses the R
client's existing input deck to check tree get/add, native tree limits, the
cut stub, and the calling order of the legacy stop/restart entries. Each
invocation runs in a temporary directory. The memory-table clients (Python
and R) separately compare the in-memory API's typed rows with the SQLite file
output. `tests/APIviaR` runs the same API through the outside rFVS package;
compare its `Rapi.out` with a reference build's rather than with
`Rapi.out.save`, which is from an upstream release. Both R clients set the
C locale before loading the library. On Windows, a reference script without
that line can end R on its first simulation call
([bug 85](../../FOUND_BUGS.md#85-the-mingw-libgfortran-can-abort-an-r-process-after-formatted-io)),
so add it to the reference build's `Rapi.R` as well; it changes no other
transcript line.

## Source inventory and archived checks

```sh
python3 -B tests/parity/module_inventory.py --entries
python3 -B tests/parity/test_module_inventory.py
```

The inventory reads the canonical build selection. It tracks COMMON
layouts, state ownership, ENTRY coupling and checked procedure arguments.
For the earlier collision, per-variant initialization, wrapper and
whole-file migration audits, use the original tooling and records at
`3ecc8af7`. Fixtures that require native-size per-variant includes or
executables can be run from their historical checkpoints.

## Dormant code (DOR01)

```sh
python3 -B tests/parity/dormant_code.py
python3 -B tests/parity/dormant_code.py --family MOD12:equations
python3 -B tests/parity/dormant_code.py --json
```

Run from an mFVS checkout with NVEL initialized. The report uses the
source index and the common build selection. It shows unreached routines
and their callers, unreferenced ENTRY names, commented-code candidates,
tracked orphan sources, and unused module variables and COMMON members by
inventory family.
`--family` includes the candidate comment line numbers for one family,
and `--json` includes them for every family. Review the comment matches
in context before using them for DOR05.

The lexical reachability rule allows an executable identifier to reach
every matching definition. The report includes both preprocessor
alternatives and every ENTRY path in a reached body. The unreached set is
a lower bound under the listed roots. Orphan counts cover Fortran and
C/C++ translation units and C/C++ headers outside the model selection.
The report identifies the separately built helper. No build is needed.

A module variable is unused if no executable statement names it. Its
module's PUBLIC and PRIVATE lists and its initial value do not count as
uses. DATA implied-DO indices and EQUIVALENCE members are never reported.

## Code the decks never run (DOR08)

```sh
python3 -B tests/parity/branch_coverage.py --work /private/tmp/mfvs-coverage
python3 -B tests/parity/branch_coverage.py --work /private/tmp/mfvs-coverage --family MOD14:fire
```

The first command builds the working tree as usual and again at `-O0` with
gcov, then runs every `tests/FVSxx` deck with both. It takes about two minutes
with 12 workers. The outputs must match. Later commands reuse the finished run in
`--work`; use a new directory after a source change. `--family` lists the
routines and lines of one family, and `--json FILE` writes all of them.

The counts combine all variants. The columns are:

| Column | Meaning |
|---|---|
| routines, not run, no path | Fortran procedures, those that no deck ran, and those of them that `dormant_code.py` cannot reach |
| ENTRYs, not called | ENTRY points, and those that no deck called |
| statements, in unrun, in run | Executable statements, those in routines that never ran, and those not run in routines that did |
| debug | The part of "in run" inside a block that tests a debug switch |
| no code | Statements in run routines for which GNU Fortran emitted nothing, because nothing can reach them or they have no effect |
| outcomes, missed | Outcomes of the IF, SELECT CASE, DO WHILE and computed GO TO statements that ran, and those never taken |

Code that the decks do not run is not necessarily unreachable. Only the "no
code" column shows that. C and C++ sources are not measured.

## Variant similarity (MRG01)

```sh
python3 -B tests/parity/variant_similarity.py
python3 -B tests/parity/variant_similarity.py --family ecocls
python3 -B tests/parity/test_variant_similarity.py
```

The report groups per-variant implementations into families and gives,
for each family, how much logic its implementations lack relative to their
closest siblings once comments, layout, variant tags and numeric literals
are ignored. Its tier decides whether follow-on C considers a merge. The
script's docstring states the masking rules and how variant use is
derived; `--family` lists the statements that differ and `--json` prints
everything. It reads the source tree only and needs no build.

## Merged variant families (MRG02 onward)

```sh
python3 -B tests/parity/check_merged_families.py
python3 -B tests/parity/check_merged_families.py --family ECOCLS --static-only
```

The script checks each merged family (`vbase/*_family_mod.f90`) against
the per-variant implementations it replaced, read from git at the
family's pre-merge revision. It compares every table with the original
values and literal text, checks the variant mapping against the pre-merge
and current callers, and checks that the routine's statements are the
original's. It then builds one probe program from the originals and the
family module and compares every row, call result and state element bit
for bit at `-O2 -ffp-contract=off`, at `-O0` with bounds checking and under
gcov, which must show every executable line of the merged module run.
Report probes compare file bytes. The close and open retry probes use
fixtures to inject I/O failures and measure the requested delay. The
full program suite exercises the live I/O routines. The checker needs
GNU Fortran and its matching `gcov`. Add a family to `FAMILIES` with its
reference revision and add the SP15 fields it replaces to
`DISPATCH_FIELDS` when they apply. After a model fix in a merged routine, add
the same fix for its frozen originals to `REPAIRS`, so that the check still
compares everything else.

INITRE's direct probe links the original and shared keyword readers to the
same GNU Make library and gives both the decks in `initre_decks.py`:

```sh
python3 -B tests/parity/check_initre_family.py /path/to/build/bin
python3 -B tests/parity/check_initre_family.py /path/to/build/bin --packet input --setting O2 --variants ie bc
```

The decks form three packets: `input` (MRG03a), `management` (MRG03b) and
`extensions` (MRG03c). Most also run with NOECHO. The exit status, output
files, return codes and library storage after each reader call must match.
The storage check hashes each module variable and saved local that the
symbol table lists. It leaves out symbols that change between runs of the
original reader, such as procedure pointers. Decks for bugs 106 and 108
expect both readers to stop with the same error.

A full gcov run also requires every executable line of the four readers to
run, or to be unreachable for a reason that the script prints. It works out
the branches for other variants from the source and lists the remaining
reasons in `UNREACHABLE`. The full check takes about three minutes. The
static check projects the entire shared parser onto each original,
including all keyword handlers and report formats.

FMIN and DBSSTANDIN (MRG03v and MRG03x) are checked in the same way. Generated
fire keyword decks and SQLite stand tables go to the original and merged
routines, which take turns in the library's dispatcher. Mistletoe keyword
decks do the same for MISIN and MISIN0 (MRG04c):

```sh
python3 -B tests/parity/check_reader_families.py /path/to/build/bin
```

## State images (MOD25, FIX01)

```sh
python3 -B tests/parity/check_state_images.py --work /private/tmp/mfvs-state --reference 3ecc8af7 --with-bug-92
python3 -B tests/parity/check_state_images.py --work /private/tmp/mfvs-state --reference HEAD
python3 -B tests/parity/check_state_images.py --owners
```

The second command compares the working tree with a commit whose state is
already in modules. Use it once model fixes have moved the results away from
SP17. It adds a reporting procedure to each state module in both disposable
trees, so it covers every variable of those modules, private ones included.
Variables that only one version declares are listed as not compared. The
tool chooses the method from the reference's sources.

The first command compares the storage of every former COMMON member with
SP17. It extracts SP17 and copies the working tree into `--work`, builds a
layout probe into each and runs every FVS invocation of the 24 deck
makefiles through a traced process. The trace hashes each member when the
library loads, after variant selection, after the command line is set and
after every return from FVS. Invocations without restart options stop at
every stop point. SP17 runs twice, and members that differ between those two
runs are masked and listed; at present that is only the run's CASEID. The two
unused members that DOR07 removed are left out (`RETIRED_MEMBERS`). The
static checks require each member to be declared by its owner in
`module_inventory.STATE_OWNERS`, with the SP17 size, no new address overlap
and no other exported COMMON block. `--variants` restricts a batch check, and
`--reference-tree`/`--candidate-tree` reuse disposable snapshots that are
already built. `--report FILE` writes each member's owner and the first
checkpoint at which it is nonzero.

`--with-bug-92` applies the FIAVBC substring guard only to the disposable
reference. Without the guard, `IEDiag` has one expected `PLTCHR.DBCN`
difference from the former out-of-bounds write. Both comparisons include
DBCN in the exact check. [Bug 92](../../FOUND_BUGS.md#92-fiavbc-writes-before-an-ecodivision-field-that-contains-no-digits)

`--owners` prints, without a build, the table of initialization owners in
the [MOD25 inventory](../../MODULE_INVENTORY.md#mod25-initialization-owners):
load-time DATA, the routines that variant selection runs, stand
initializers, restart readers and the count of other writers. It reports any
member that has both module DATA and a selection-time assignment.

## Poisoned storage (SP03 and SP17)

```sh
python3 -B tests/parity/check_poison_storage.py
```

`poison_storage.py` prepares a disposable tree for
`check_suite.py --poison-storage`. It generates POISON_INACTIVE from the
inventory's COMMON layouts and the selected modules' public arrays, and
calls it after GRINIT in INITRE. The routine
fills each covered array's tail beyond the active size with signalling
NaNs (reals), `-HUGE`
(integers) or `ACHAR(127)` (characters); logical arrays and derived extents
are listed as not poisoned. It works at run time, because `-finit-*` flags
skip locals of procedures with ENTRY (bug 63) and crash on `vbase/morts.f90`
(bug 58). Since MOD18 the state blocks move into modules with the same
storage sizes, so public module arrays are covered as COMMON arrays are.
Private module variables, parameters, SAVE locals and procedure-local COMMON
are not covered, and restarted runs are not re-poisoned.

`check_poison_storage.py` proves the mechanism on a planted fixture compiled
with the makefile's trap flags: code within the active extent gives the
unpoisoned output, a real read of an inactive species slot stops with a
floating-point exception (reported as SIGILL on Apple silicon) and an
integer read changes the output. The same holds for a public module array,
including one dimensioned by a separate DIMENSION statement. The module's
private and parameter arrays, its interface dummies and a second
EQUIVALENCE view of the same storage are left alone. Its module directories are named apart
from its programs, so it also runs where programs have no `.exe` suffix.
The runtime fixture uses the same executable at two active species counts
and traps only when the read reaches the padded tail.

To check all five storage dimensions, use:

```sh
python3 -B tests/parity/check_suite.py --with-new-decks \
  --poison-storage MAXSP MAXTRE MAXPLT NSPSPE MXFRCDS --cache-dir /private/tmp/mfvs-suite
```

The combined build uses the common PRGPRM capacities and the selected default's
`CFG_*` bounds. The tree-limit decks exercise near-limit projections and
stop/restart in IE, BC and ON. The SP17 and Phase 7 results list the covered
storage families and restart comparisons.

## Canadian decks and repairs (SP19)

BC and ON gained focused decks in their test makefiles: `BCRestart` and
`ONRestart` (a straight run, then a stop and restart; the summaries are
diffed and must match), `ONFocused` (two
stands; fire, fuel, snag, down-wood, carbon, burn and mortality reports;
MCDEFECT; VOLEQNUM), `ONLimit` (the Hardwood stand repeated to 5,828 tree
records, generated by sqlite3, against ON's 6,000-record storage),
`BCVolume` (VOLEQNUM, MCDEFECT, merchantability standards) and one deck per
repair: `BCVoleqnumInvalid` (bug 47), `BCBiocontrol` (bug 28) and
`ONCrnmult` (bug 44). The suite compares all their outputs.

```sh
python3 -B tests/parity/check_canadian_repairs.py
python3 -B tests/parity/check_canadian_repairs.py --component decks --build-tree /path/to/built/tree
```

The default `formats` component needs only Git: each FORMAT repaired for bug
22 must print what the original F77 FORMAT at `c2105365` printed, and no
quote-joined split may remain. `decks` runs the three repair decks with the
FVS executable from an already built tree and checks the repaired
behavior directly: a printable equation table with BC's `---` defaults
(bug 47), the DMBCI species-code echo and DMBCA's application (bug 28), and
a first-cycle CRNMULT for MH that changes MH crowns only (bug 44). On a
pre-repair build all four deck checks fail.

## Repairs that no deck can show

```sh
python3 -B tests/parity/check_bug_repairs.py /path/to/built/tree
```

These direct checks cover bugs 2, 3, 8, 14, 66, 82, 90, 96, 97, 105, 122, 127 and 137, which
depend on unset or neighbouring memory or which no known deck shows. The tree needs a finished Make build. The check uses GNU
Fortran and AddressSanitizer (Apple's `clang` on macOS, otherwise `gcc`).

## Restart checks

```sh
python3 -B tests/parity/check_restarts.py /path/to/built/tree
python3 -B tests/parity/check_restarts.py /path/to/built/tree --points 2 6 --decks 'bc-|on-'
```

Each deck runs straight through, then stops and resumes in a new process. Both runs
must write the same lines and database rows. The full check covers seven stop points
and takes about four minutes. If stored fields change, also raise `STOP_FORMAT` in
`base/fvs_control_mod.f90`.

## Stand-order check

```sh
python3 -B tests/parity/check_stand_order.py /path/to/built/tree
```

Each deck runs alone, and then after every other deck of its variant in one keyword
file. Its summary and database rows must not change. If they do, some state needs a
reset in `vbase/newstand_mod.f90` or where its owner starts a stand. `--variants` limits
the check.

## Focused NVEL correctness repairs

```sh
python3 -B tests/parity/check_nvel_repairs.py
```

This uses temporary builds to check the R9HT underflow repair and independent
R8PREPCOEF records. R9HT heights must match pinned original F77 exactly, with
underflow allowed only in the fixture's original oracle and enabled for the
repaired calls. R9DIB diameters are checked the same way. The `inputs` check
covers species codes below 10 (bug 52) and R1KEMP's sawlog volume (bug 53).
R8 checks cover repeated and alternating records, preserved
geometry, aliases and errors, under default settings and static-local storage.
The VOLINITNVB check (bug 51) fills the stack with blank, `P`, digit, NUL and
255 bytes before each of 120 default-equation calls. The repaired routine
must return identical bits for every fill, and they must equal the frozen
pre-repair routine's results with a blank. A `P` fill must change the
pre-repair results, which shows that the fill reaches the undefined byte.
These checks do not relax the full-suite comparator or establish Canadian
simulation parity. `--component` selects one of `r9ht`, `r9dib`, `inputs`,
`r8prep` or `nvbeqn`.

## Focused NVEL parsing checks

```sh
python3 -B tests/parity/check_nvel_parsing.py
```

`digits` compares NVEL's `DIGITREAD` and `DIGITWRITE` helpers, through the
call-site pattern that falls back to the original formatted READ or WRITE,
with that statement alone. DIGITREAD must take exactly the fields of digits
and blanks, following the READ's `BLANK='NULL'` rule. The cases cover every
all-digit field up to five characters, sampled wider fields, every one- and
two-character field, three- and four-character fields mixing digits with
blanks, signs and other characters, and narrower reads of 4-character
records. DIGITWRITE is compared over widths 1–9, record lengths, signs,
powers of ten and overflow. Values, IOSTAT codes, records and declined
calls must match exactly, under default and `-fcheck=all` builds.

`nsvb` and `volinit` build NVEL twice, at a frozen revision and from the
working tree, and link one compiled driver with each. All case outputs,
including mutated arguments, must match byte for byte, and invalid fields
must stop both builds with the same runtime error.
- `nsvb` (`nsvb_cases.f90`, NVEL `d0e634fa`, before O06) covers SPEQCOEF,
  CALC_EQVW and NVBC.
- `volinit` (`volinit_cases.f90`, NVEL `9655442`, before O09) covers
  NVB_EcoProv, GetRegnWF, NVB_DefaultEq, VOLINIT and VOLINITNVB. It uses every
  district, forest, region and regional weight-factor row, the default
  equations of 23 variant/region pairs, FIA, Hann, blank and NSVB equations,
  and cruise types F, I, C and B.

Both builds receive one test-only control: R1KEMP's unassigned NONSAW is set
to 0 (bug 53), so that `VOL(5)` can be compared. Inputs that reach bug 52's
undefined species data or bug 6's R9DIB underflow in the old build are avoided.

`natcrs` compares O12's NATCRS statements with the originals. It uses every
FIA and alpha species code in the variants' block data and forest numbers
from -150 to 1200. `--component` selects one of `digits`, `nsvb`, `volinit`
or `natcrs`.

## Focused database transaction checks

```sh
python3 -B tests/parity/check_db_transactions.py
```

The decks only reach DBSREFERENCE with no transaction open and every
statement succeeding. This check builds the common includes and the
database state and transaction modules with the repository's SQLite and
wrapper, under the Makefile's SQLite settings. It runs the batched routine
and the frozen pre-batching routine through nine cases:

- two stands written to one database;
- inside a transaction opened by the caller, then rolled back;
- a species code whose INSERT fails to prepare part-way through the loop;
- a commit refused because another connection holds a read lock;
- DBSFMCANPR failing after its BEGIN at the INSERT's prepare (a quoted
  case ID) and, separately, at CREATE TABLE (a query-only connection),
  then reference rows (bug 66);
- that INSERT failure and then a successful DBSFMCANPR inside a caller's
  transaction, which the caller rolls back;
- DBSFMCANPR's COMMIT refused by a reader, then reference rows;
- DBSECHARV_open failing at its prepare, then its close and reference rows.

For each case, the autocommit state, outstanding statements (bug 65), rows
each connection sees, close codes and final typed rows must match exactly.
Expected facts are also asserted, so each case is known to reach its path:
the caller's rollback removes the stand's rows, rows written before the
failure persist, and a refused commit leaves no transaction open. A failed
writer leaves no transaction or canopy-profile table, and a caller's
transaction survives a writer's failure. DBSCASE is a stub because the
cases preset CASEID. Since MOD11 it is also built as the DBSCASE_MOD that
the moved DBSREFERENCE, DBSFMCANPR and DBSECHARV import, while the frozen
routine still calls the external stub. Since MOD19 the frozen routine
imports the connection index and CASEID from DB_STATE_MOD, as the current
routines do. The lock cases remove the wrapper's busy handler, so each
refusal is immediate rather than after its 20-second retry limit. The full
suite and the IE file/memory API runs cover integrated output.

## Single decks

Build `FVS` and run a deck target in its test directory.

```sh
make -C bin
make -C tests/FVSie DBReportTest
```

For parity on all decks of one default, use `check_suite.py --variants ie`.
The earlier per-variant build and result-receipt tools are at `3ecc8af7`.

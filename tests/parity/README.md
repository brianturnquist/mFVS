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
build, for example `make OS=Windows_NT TMP=%TMP% TEMP=%TMP% FVSie.setup -j8`.
Use a cache directory under your temporary folder rather than `/private/tmp`.
For `--build-system cmake`, Rtools' CMake (3.31) is older than the 4.3 the
recipe needs; install a current CMake, for example with `pip install cmake`.
Pass `--cmake-arg=-GMSYS Makefiles` (one argument, quoted for the shell): with
Visual Studio installed, CMake otherwise chooses its Visual Studio generator,
which is not supported.

## Check a change: the whole regression suite

Run this from the repository root when a task calls for original-F77 parity.
The [modernization plan](../../MODERNIZATION_PLAN.md#rules-for-every-task)
sets the scope of batch and task checks.

```sh
python3 -B tests/parity/check_suite.py --with-new-decks --cache-dir /private/tmp/mfvs-suite
```

It does four things:

1. **Checks the source lists** without compiling: every entry exists, no list
   names two files with the same name, every `bin/fortran_includes.txt` entry
   exists, and every new source file is in at least one source list.
2. **Builds two versions** of each variant: original F77 with the R04 square
   rewrites described below, and your working tree (including uncommitted and
   untracked files).
3. **Runs each variant's current `tests/FVSxx` makefile** in both versions,
   including the stop/restart, database, climate, economics and fire tests.
   It records the status of every FVS invocation and flags any process
   terminated by a signal or a Windows exception.
4. **Compares every generated file**, including the binary restart (`.stop`)
   files, under the documented original-F77 comparison rules.

It prints one line per variant and ends with `PASS` or `FAIL` and the commits
compared. Put that last line in the commit message. The exit status is 0 only
on `PASS`.

Options:

| Option | Use |
|---|---|
| `--baseline REV` | The commit before the change, used only to find new source files for the source-list check. The default `HEAD` suits uncommitted work; use `HEAD~1` to check the last commit. |
| `--variants ie sn` | Select variants that cover the affected paths in a batch. Omit this option for the all-variant task checkpoint. |
| `--static-only` | Check only the source lists; takes about a second. |
| `--workers N`, `--jobs N` | Variants built at once, and compiler processes per build (default 4 and 4). |
| `--with-new-decks` | Run the working tree's `tests/FVSxx` folders on the references too. Use it when a change adds or edits decks the reference commits do not have; otherwise their outputs appear only in the working tree. |
| `--program TEMPLATE` | Run each variant's decks with the chosen working-tree command. Use `FVS --variant={variant}` for the single program. The runner builds `FVS` once and runs the decks in separate processes. The default `FVS{variant}` is for historical per-variant builds. |
| `--build-system cmake` | Build the working tree's single program with `bin/CMakeLists.txt` (in the snapshot's `cmake-build` folder) instead of GNU Make; requires `--program 'FVS --variant={variant}'`. References are still built with Make. Pass configure settings with `--cmake-arg=`, once per argument, for example `--cmake-arg=-DCMAKE_C_COMPILER=gcc-15`. The run key includes these arguments, the CMake version and `bin/CMakeLists.txt`, but not the compilers CMake chooses by default. |
| `--keep-trees` | Keep each snapshot, with the programs and libraries built in it, under the cache's `trees` folder instead of deleting it, for checks against those builds (for example `check_variant_defaults.py --reference-bin` with the immediate per-variant libraries). A snapshot whose runs were all cached has no builds. The next run replaces the folders. |
| `--poison-storage [SIZE ...]` | Poison inactive COMMON slots (see below). The single program uses its existing capacities and the active variant's limits. The historical per-variant mode raises the selected sizes. With no names, check `MAXSP`, `MAXTRE` and `MAXPLT`. |

Results are cached in `--cache-dir` by each variant's source list, selected
files, test folder, tool versions and the result format. Run the original and
corrected modes sequentially in one disposable cache with the same build
settings so they can reuse matching candidate results. Use a separate cache
when ambient compiler or Make settings change, since the run key tracks only
some of those settings.

When a variant fails, the output names the files that differ and the cached
folders that hold each version's outputs, so you can `diff` them directly.

## Corrected reference and immediate pre-change version

Use this at the modernization task checkpoint. Replace `PRE_TASK_REV` with
the commit from before the task began. For a focused batch check, pass the
pre-batch revision and add `--variants` with the variants selected for the
affected paths.

```sh
python3 -B tests/parity/check_suite.py --reference corrected --with-new-decks \
  --immediate PRE_TASK_REV --cache-dir /private/tmp/mfvs-suite
```

The fixed corrected source is main
`513a51c53ab74d14cbd5bd0b5aaf257c9a5687e2` (Phase 4, re-pinned by SP19 on 19 November 2026; previously
`d31a9ff0`), with NVEL
`2503c0de71cb07b7d04c4d2edba38a3ff27237fc`. Both identities are pinned in
`prepare_builds.py`. For bug 73 the suite applies the frozen
`corrected-bug73.patch` to that source snapshot before compiling it. The
suite also checks HEAD as the immediate pre-change
commit; `--immediate REV` selects another committed immediate version without
changing that fixed reference. It derives each commit's own NVEL gitlink.
No F77 source accommodations are applied to corrected/immediate snapshots.
`--baseline` continues to control only the new-source membership check.

Corrected/immediate text and database comparisons keep the existing exact
rules. Restart bytes are exact after run-identifier normalization: neither
the original TT location allowance nor the original decay-code allowance
applies.

SP19 re-pinned the reference to include the BC/ON repairs for bugs 22, 28,
44 and 47 and the new Canadian decks; against the previous `d31a9ff0` that
commit matched the 22 U.S. variants exactly, with every BC/ON difference
traced to a repair (see the plan). Phase 1 passed 24/24 against both corrected
and immediate `d31a9ff0`, and
reproduced the separate original-F77 22/24 result. As a negative control,
`--immediate 3f456123 --variants bc on` kept the corrected comparison at 2/2
but rejected both older immediate runs because they precede the selected
expression/summary repairs. A changed year in actual IE output was also
rejected. These controls used disposable copies of sources and outputs.

The small comparator controls include text, missing files, SQLite one-ULP
changes, restart changes in both formerly allowed fields, and unchanged
run-identifier normalization:

```sh
python3 -B tests/parity/test_corrected_reference.py
python3 -B tests/parity/test_suite_status.py
```

The status control runs a small compiled program through the test makefile.
It verifies that a crash after writing the expected output still fails the
run and that an ordinary nonzero exit is recorded for comparison.

The [module inventory](../../MODULE_INVENTORY.md) records the supported scope,
known defects, restart/Canadian coverage limits and the first pilot.

Original BC/ON stop during keyword input (bug 5). Both variants now have
separately verified keyword, volume, expression and summary repairs, so their
pristine-original comparisons differ. BC StandStructure now completes without
its expression-related STOP 20. The original-F77 command returns status 1 for
the documented BC and ON differences. When those are the only differences in
the full suite, record the expected 22/24 result and require BC and ON to pass
the corrected and immediate comparisons. Investigate any new difference.
The focused checks below cover the repaired paths that the original decks
cannot reach.

R04 authorizes integer `**2` in place of real-literal square exponents. The
reference preparation applies that same mechanical rewrite to its 174 selected
sites, in addition to the BC/ON link inputs. Their bases are all real and their
exponents are default real, so each result keeps its kind, including double
precision in SF_TAPER. No other reference arithmetic is changed. The comparison
remains exact, with the existing masks and no numerical tolerance; it now tests
against this explicitly adjusted reference rather than pristine arithmetic.
See R04 at `399dfef7:OPTIMIZATION_TASKS.md` for the separately verified stages and
the output changes caused by the authorized rounding change.

## What is compared

Build-support changes also have compiled behavioral checks:

```sh
python3 -B tests/parity/check_build_support.py
```

These compile the build's launcher, `bin/fvsbuild.c`, and call it as Make
does. They cover cache identity, concurrent publication, immutable object
reuse, separate library state and Fortran interface restoration/invalidation.
Use temporary native builds for dependency/touch, source-list, clean/parallel
and packaging checks. The helper's source participates in the full-suite
cache identity, and the source-list check treats `bin/` as build tooling. These
test tools use Python; the build they check does not.

The comparator checks which files were produced, program stop codes, all text,
and every SQLite schema and typed row. It masks only the version, date and
time fields of recognized header lines and the CaseID identifiers; REAL values
are compared exactly.

Restart files are compared byte for byte after masking run identifiers. Two
exceptions cover values that original F77 reads from uninitialized memory, so
that no two runs need agree. The first is one integer in TT restart files
(bug 11 in [FOUND_BUGS.md](../../FOUND_BUGS.md)). Bug 11 is repaired, so
only the original side may differ there; the working tree must store 1. The
second is a tree-file decay code (bug 12). The original takes it from the
previous record's history code, undefined for the first record, so a live tree
can store 3; the repaired working tree must store 0. A working-tree 3 where the
original stores 0 is not accepted. Both exceptions stay as long as comparisons
are made with the unrepaired original.

`check_comparator.py` checks the comparator itself against deliberately
changed IE outputs.

## Module pilot (MOD07)

```sh
python3 -B tests/parity/check_istfnb_pilot.py
```

ISTFNB moved into ISTFNB_MOD, with `base/istfnb.f90` kept as the external
wrapper, and SUMHED, its only internal caller, imports the module function.
The suite does not compare screen output, so this check builds one driver per
variant twice, with that variant's includes: with the frozen pre-pilot ISTFNB
and SUMHED (`--frozen`, default `0cf347e4`, the commit before MOD07) and with
the working tree. Both must
print the same bytes for SUMHED's header under seven titles (blank, leading
blanks, a full 72 characters, a final character only, tab and NUL) and with
screen output off, and for ISTFNB on all 87,381 strings of length 0–8 over
blank, `a`, tab and NUL, which are also checked against `VERIFY`. The working
tree's module function and wrapper must agree on every string. A call passing
an INTEGER to the module function must be rejected by the compiler, while the
same call to the legacy external still compiles. REVISE is the only stub.
Since MOD10a and MOD11c the working-tree build compiles ISTLNB_MOD and
SUMHED_MOD as well, and gets the stub as REVISE_MOD, which SUMHED imports.

## Random-number callbacks (MOD08a)

```sh
python3 -B tests/parity/check_rng_callbacks.py
```

RANN, ESRANN and SVRANN moved intact, with their ENTRY points, into RANN_MOD,
ESRANN_MOD and SVRANN_MOD; BACHLO moved into BACHLO_MOD, whose RANGEN dummy
has the interface UNIFORM_DRAW; the legacy files keep external wrappers. One
driver runs a fixed order against the three streams: reseeding with odd and
even seeds, restarting from the stored seed, 20,000 draws of each stream
interleaved, saving the state mid-stream and restoring it, and 2,000 BACHLO
calls per generator for each of five means and standard deviations (zero and
negative included). It prints every value and the stream's state after every
call as bit patterns. It is built with the frozen sources (`--frozen`, default
`ae45f35a`, the commit before MOD08a) and with the working tree, where the
order runs once through the module procedures and once through the legacy
names; all three passes must print the same bytes. Five compiler controls
require the module interfaces to reject an INTEGER draw, a REAL argument to
RANNGET, a constant seed to RANSED, and RANSED or RANNGET passed to BACHLO,
while the same statements against the legacy externals still compile. The
streams' COMMON includes do not depend on the variant, so it runs once.
`--root DIR` builds the current side from another tree; planted changes to
RANN_MOD's even-seed rule and to the RANNPUT wrapper are both reported.

## Shared-library interfaces (MOD09)

For SP15, `check_variant_defaults.py --report` generates the variant and
dispatcher table directly from the Fortran source. It also verifies all
the bindings against SP14. With `--build-bin` and `--reference-bin`, the
same checker compares first-call data from an already built `FVS` library
and the per-variant SP14 libraries. It checks missing and conflicting
selections, case-insensitive codes and the interactive startup banners.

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

## Module moves (MOD10, MOD11)

```sh
python3 -B tests/parity/check_module_moves.py
python3 -B tests/parity/check_module_moves.py --build-tree /path/to/built/tree --batch MOD11d
```

MOD10 and MOD11 moved whole source files into modules: `dir/name.f90`'s
procedures, ENTRY points and internal procedures now live in module
`NAME_MOD` in `dir/name_mod.f90`, the legacy file holds one external wrapper
per procedure or ENTRY, and every caller imports what it uses. The check
compares every Fortran source changed by the commit that completed MOD10
and MOD11 (`--candidate`, default `a30adfc4`) with the commit before MOD10
(`--frozen`, default `d61b2400`); later changes are checked by their own
tasks' tools, such as `check_equation_dispatch.py` below. A module must hold the frozen units
indented by two columns, with a bare `end` completed as `end subroutine
NAME` or `end function NAME`. Any other source may differ only by inserted
`use X_MOD, only: ...` lines naming migrated procedures and by declaration
lines that lost only migrated names. A wrapper must have the frozen name,
dummy arguments and dummy declarations and do nothing but forward every
dummy, in order, to `<NAME>_CHECKED`. The few hand edits, MOD09's boundary
interfaces for UPCASE, RDPSRT and DBSCLOSE, are listed in the tool, and so
are the callers left on a legacy external because the checked interface
rejects their call (`DEFERRED`: ESUCKR's DBSSPRT calls, bug 77). So no
executable statement, FORMAT, DATA, COMMON or SAVE line can change
unnoticed, whether or not a deck reaches it. `--root` reads the sources from
a copy; planted changes to a module body, a caller statement, a wrapper's
argument order and a wrapper's declaration, and an import of a name the
module does not own, are all reported.

The compiler controls use the `.mod` files of a built tree (the needed
variants are built in a temporary copy unless `--build-tree` names one).
For every migrated procedure and ENTRY, a call with one argument too many
must fail with gfortran's "More actual than formal arguments" and a call of
the right length with every argument of the wrong type or rank with
"Type mismatch" or "Rank mismatch", while both compile against the legacy
external. A probe that fails for another reason, such as a missing module,
is a failure.

The IE deck `IEDiag` covers MOD11's diagnostic paths that no other deck
reaches: keyword, OPEN, COMPUTE, IF and SQL errors, expression functions,
the FIAVBC database tables and their warnings, and a fatal COMPUTE name. It
reads its trees from `FVS_Data.db`, because tree-file input would show bug
12's repaired decay codes in the FIAVBC tree list, a difference from original
F77 that the restart and tree-file allowance does not cover. Its `fort.15` and
`fort.16` outputs are bug 76 in [FOUND_BUGS.md](../../FOUND_BUGS.md); the
references produce them too.

## Per-variant dispatchers and whole-file moves (MOD12 + SP10, SP11 + MOD14, SP08 + MOD14, SP09 + MOD14, MOD14, SP12, MOD13)

```sh
python3 -B tests/parity/check_equation_dispatch.py                      # MOD13 as committed
python3 -B tests/parity/check_equation_dispatch.py --task SP12          # SP12 as committed
python3 -B tests/parity/check_equation_dispatch.py --task MOD14         # MOD14 as committed
python3 -B tests/parity/check_equation_dispatch.py --task MOD12         # MOD12 + SP10 as committed
python3 -B tests/parity/check_equation_dispatch.py --task SP11          # SP11 + MOD14 as committed
python3 -B tests/parity/check_equation_dispatch.py --task SP08          # SP08 + MOD14 as committed
python3 -B tests/parity/check_equation_dispatch.py --task SP09          # SP09 + MOD14 as committed
python3 -B tests/parity/check_equation_dispatch.py --build-tree /path/to/built/tree --task SP09 --batch SP09c MOD14h
```

MOD12 + SP10 (equations) and SP11 + MOD14 (fire) moved each implementation
of a colliding family into module `NAME_TAG_MOD` (`dir/name_tag_mod.f90`),
with the procedure and its ENTRY points renamed to SP02's `NAME_TAG`.
Callers reach it through the family's dispatcher `HOST_MOD`
(`dispatch/host_mod.f90`), which calls the implementation that the
variant's `BINDIMPL_XX` bound at load; `dispatch/host_ext.f90` keeps the
legacy externals. An ENTRY point of a dispatched unit that does not
collide (SP11's NIFMHAB, CIPVG, CIS9B, ECMOIST and EMMD) keeps its name in
the implementation module, and the legacy file keeps its external wrapper.
The family's files without a collision moved whole, by MOD10's method:
MOD12f for equations, MOD14a (the FMCBLK initializers) and MOD14b (shared
fire) for fire, MOD14c–g for the stubbed extensions, MOD14h (the shared
establishment routines and the two ESBLKD initializers) for establishment,
and MOD14i for the six stub-only extensions that have no real
implementation (EXBGC, EXBRUS, EXBUDL, EXDFB, EXDFTM and EXMPB). MOD14 is a
task of its own with no dispatcher: `--task MOD14` checks only its
whole-file moves.

SP08 + MOD14 (stubbed extensions) dispatches each extension's names through
one dispatcher named after its stub's host routine (`EXCLIM_MOD`,
`EXRD_MOD`, ..., and `HTDBH_MOD`). The stub is one more implementation: its
host keeps its name in `HOST_STUB_MOD` (`base/exclim_stub_mod.f90`) and its
ENTRY points become `NAME_STUB`. A variant that links an extension binds its
real routines, one that linked the stub binds the stubs. Each stub is
compared with its frozen text plus the reviewed edits in `SP08_REVIEWED`,
which give each ENTRY the real routine's argument declarations (bug 81).

SP09 + MOD14 (establishment) follows the MOD12 + SP10 layout for the 29
establishment names of `estb`, `strp`, `vestb`, `vstrp` and the AK, CI, EM,
IE and KT copies. Twelve of them have different argument lists (AK's against
the other full establishment variants, ESSPRT's between `vestb` and `vstrp`,
and ESSUBH's three lists), so they are generic interfaces with no legacy
external symbol, as MOD12b's are.

SP12 (remaining collisions) has three dispatchers. `NATCRS_MOD` dispatches
the volume ENTRY points of ON's VARVOL and the U.S. FVSVOL, whose hosts keep
their names in `VARVOL_ON_MOD` and `FVSVOL_VVOLUME_MOD` as SP08's stub hosts
do; ON's thirteen-argument NATCRS is bound to its own name, `NATCRS_ARGS13`
(`SP12_OWN_NAMES`), which has no legacy external. `VOLS_MOD` dispatches
VOLS. `VOLEQDEF_MOD` dispatches VOLEQDEF with no legacy external, since NVEL
owns that symbol: BC binds `VOLEQDEF_BC` from its renamed copy of NVEL's
`voleqdef.f90`, whose other 15 routines are only renamed
(`SP12_RENAMED_ONLY`), and the other variants bind the adapter
`VOLEQDEF_NVEL`, which must only forward its frozen arguments to NVEL's
VOLEQDEF. Inside `VOLEQDEF_BC_MOD` the calls among the renamed routines must
use the new names and no call may use an old one, which would reach NVEL's
routine. The manifests may also drop the two `DGCONS_ENTRY` includes, add
the adapter where NVEL's `voleqdef.f90` was linked, and give BC the NVEL
block every other variant links. The repairs and reviewed edits of SP12a
(bug 75) and SP12b (DGCONS) are in `SP12_REVIEWED`.

`--task` selects the tables. Each task checks the commit that completed it
against the pre-task commit. `MOD13` (the default) compares `37d09c95` with
`b2d02d82`. Use `--candidate REV` for another commit or `--root PATH` for
a working tree. An implementation module must hold the frozen units indented
by two columns, changed only on the renamed SUBROUTINE, FUNCTION, ENTRY and END
lines (a renamed function keeps its result variable through `result`).
Other changes allowed there are imports and removed declarations or
interface blocks of moved names. A dispatcher may only forward every dummy,
in order, to its bound pointer, and its external wrappers must keep the
frozen names, arguments and types; undeclared dummies are typed by the
unit's IMPLICIT statements (FMPOFL_NPROB's are DOUBLE PRECISION). Each
variant's binder must bind exactly the implementations its frozen manifest
selected. The manifests may differ only by the moves, no other definition
of a dispatched name may remain, and every other changed source may hold
only imports, removed declarations and the edits listed in `REVIEWED`. For
SP11, the three FMBIOGRP includes must have become `FMBIOGRP_BC`, `_IE` and
`_KT` in their own modules, each holding the include's assignment
unchanged and called by its variant's BLKINIT right after FMCBLK_BASE.
`NOT_DISPATCHED`, `DEFERRED` (bugs 78–80, 82 and 83) and `LEFT_EXTERNAL` record
the names and calls left out, with their reasons; the inventory test
requires every other caller to import what it calls.

The compiler controls use the `.mod` files of a built tree. A whole-file
probe uses IE if its frozen source list contains the original file, or the
first variant in alphabetical order that contains it. The checker builds
the required variants in a temporary tree. To reuse a build for all of
MOD13, pass `--build-tree` with AK, BM, CA and IE already built.
For every dispatched name,
generic or not, and every whole-file procedure, a call with one argument
too many and a call with every argument of the wrong type must be rejected
through the module, while names with a legacy external still accept both.
Binding a procedure with another interface must be rejected, and a
dispatcher called before anything is bound must stop with its message.
`--root` reads the tree from a copy, which also checks the copy's own
changed files; planted changes to an implementation statement, a
dispatcher's argument order, a binder target, a caller statement, an
import of a name the module does not own, a wrapper's argument order, a
moved body and a manifest line are all reported, and for SP11 also an
FMBIOGRP value and a kept ENTRY point's wrapper type. For SP12, ten planted
changes are each reported once: a moved body line, a renamed ENTRY point, a
module's public list, a dispatcher's argument order, a binder target, a
foreign import, a manifest line, a call in `VOLEQDEF_BC_MOD` reverted to
NVEL's name, the bug 75 repair and the NVEL adapter's body.

MOD13 (core orchestration and restart) dispatches nothing: its seven
batches (MOD13a–g) move 154 files whole by MOD10's method. Its tables add
`MOD13_LEFT_EXTERNAL` for calls kept external by structure (the CMDLINE_MOD
and MCNVRT/OPLIST module cycles, and callees that not every variant of the
caller links), `MOD13_KEPT_INTERFACES` for the five boundary interfaces
FVS_API_LINKS_MOD keeps for CMDLINE_MOD, and `MOD13_DEC_MOVES`: the `!DEC$`
export attributes of FVS, fvsGetICCode and GENRPT moved from the module
bodies to the external wrappers, and the check requires each wrapper to
hold exactly its own lines and no module body any. Undeclared dummies that
only a DIMENSION statement bounds (SSTGHP's) keep those bounds, and a CRLF
frozen source (`base/main.f90`) is compared without carriage returns.
Eleven planted changes are each reported: a moved body line, a renamed
ENTRY point, a module's public list, a wrapper's argument order and a
declaration, a caller statement, a foreign import, a manifest line, a
`!DEC$` line kept in a module or dropped from a wrapper, and a reverted
reviewed edit. An import that closes a module cycle is an allowed import
shape here; the inventory test reports it, since the call is then missing
from `LEFT_EXTERNAL`'s callers.

For the current external call sites and GNU interface diagnostics, see the
[MOD15 inventory](../../MODULE_INVENTORY.md#mod15-procedure-interface-closure-and-sp18a-handoff).

## Poisoned storage (SP03 and SP17)

```sh
python3 -B tests/parity/check_poison_storage.py
```

`poison_storage.py` prepares a disposable tree for
`check_suite.py --poison-storage`. It generates POISON_INACTIVE from the
inventory's COMMON layouts and calls it after GRINIT in INITRE. The routine
fills each covered array's tail beyond the active size with signalling
NaNs (reals), `-HUGE`
(integers) or `ACHAR(127)` (characters); logical arrays and derived extents
are listed as not poisoned. It works at run time, because `-finit-*` flags
skip locals of procedures with ENTRY (bug 63) and crash on `vbase/morts.f90`
(bug 58). Module variables, SAVE locals and procedure-local COMMON are not
covered, and restarted runs are not re-poisoned.

`check_poison_storage.py` proves the mechanism on a planted fixture compiled
with the makefile's trap flags: code within the active extent gives the
unpoisoned output, a real read of an inactive species slot stops with a
floating-point exception (reported as SIGILL on Apple silicon) and an
integer read changes the output. Its module directories are named apart
from its programs, so it also runs where programs have no `.exe` suffix.
The runtime fixture uses the same executable at two active species counts
and traps only when the read reaches the padded tail.

To check the single program against both SP17 references, use:

```sh
python3 -B tests/parity/check_suite.py --reference corrected --immediate 5d5becbf \
  --with-new-decks --program 'FVS --variant={variant}' \
  --poison-storage MAXSP MAXTRE MAXPLT NSPSPE MXFRCDS --cache-dir /private/tmp/mfvs-suite
```

The combined build uses the capacities already in the common PRGPRM and
generates one routine that reads the selected default's `CFG_*` bounds.
Omit the size names to limit the check to species, tree-record and plot
storage. Both reference executables run with their usual initialization.

Before SP15, the per-variant mode raised the sizes to the union capacities
and generated a routine for each variant's native bounds. SP05 first ran
the species check on real variants:

```sh
python3 -B tests/parity/check_suite.py --reference corrected --with-new-decks --poison-storage MAXSP --cache-dir /private/tmp/mfvs-suite
```

It sets MAXSP to 108, which is also the shared storage capacity since SP14.
It poisons the slots after `MAXSP_NATIVE`, leaves `CFG_MAXSP` at each
variant's own count, and compares every output, including restart files,
with the unpoisoned references.

Since SP06 the tree-record and plot limits are active values too
(`CFG_MAXTRE`, `CFG_MAXTP1`, `CFG_MAXPLT`), so the default raises all three
sizes:

```sh
python3 -B tests/parity/check_suite.py --reference corrected --with-new-decks --poison-storage --cache-dir /private/tmp/mfvs-suite
```

MAXTRE goes to 6,000 and MAXPLT to 500, with `MAXTRE_NATIVE` and
`MAXPLT_NATIVE` left native. ON's tree storage and NE's species storage are
already the largest, so those sizes are not exercised there. Earlier ON
poisoned builds exposed a layout-dependent snag-class read in both restart
files. The bug 73 correction initializes those classes and is included in
the corrected reference. [Bug 73](../../FOUND_BUGS.md#73-ons-fire-initialization-leaves-four-species-snag-classes-undefined)

For SP14a, name the two establishment sizes to poison the padding in
`ISPSPE`, `IFORCD`, `IFORST` and `OCURNF`. IE and NE exercise different
active sprouting lengths and both have inactive forest-code rows.

```sh
python3 -B tests/parity/check_suite.py --reference corrected --with-new-decks \
  --variants ie ne --poison-storage NSPSPE MXFRCDS --cache-dir /private/tmp/mfvs-suite
```

The tree-limit decks `IELimit` (IE, 3,000 records), `BCLimit` (BC, 4,000)
and the extended `ONLimit` (ON, 6,000) each run a stand close to the limit
and stop and restart it, so a near-limit `.stop` file is compared. In IE and
BC the establishment room checks compress that stand (IE's regeneration
tally above 70% of the limit; BC's aspen sprouts), and a second stand sits
between one third of the active limit and one third of the largest storage,
where tripling would start if the storage size were used. The decks'
databases are generated by the test makefiles with sqlite3.

## Block-data initialization (SP07)

Run this historical load-time initializer check from the SP14 checkout
(`5d5becbf`). The SP15 first-call check uses `check_variant_defaults.py`.

```sh
python3 -B tests/parity/check_block_data_init.py
```

SP07 turned the per-variant BLOCK DATA units into routines that each
variant's `BLKINIT` runs from the load-time constructor in `base/blkinit.c`.
This check builds every variant from the frozen pre-SP07 commit
(`--frozen`, default `89f36161`) and from the working tree, and replaces the
program's MAIN with a generated dumper that writes every member of every
COMMON block in the variant's includes before anything else runs. The two
dumps must be identical byte for byte; a difference is reported by block and
member. A C driver also loads each variant's shared library and, as its
first call, reads every species' alpha, FIA and PLANTS codes through
`fvsSpeciesCodeC`; both libraries must return the same codes, which shows the
constructor runs when the library is loaded. Controls: each old image must
contain non-zero bytes, and a planted change to one value of IE's BLKDAT must
be reported as a difference in that member alone. `--variants ie bc`
limits the run.

The suite does not use this; it compares model outputs. Run it, with
`--frozen` set to the commit before the change, whenever a change touches the
initializers or BLKINIT. The two builds must have the same COMMON layouts.

## Canadian decks and repairs (SP19)

BC and ON gained focused decks in their test makefiles: `BCRestart` and
`ONRestart` (a straight run, then a stop and restart; the summaries are
diffed, and bug 70 records that they currently differ), `ONFocused` (two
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
FVSbc and FVSon programs of an already built tree and checks the repaired
behavior directly: a printable equation table with BC's `---` defaults
(bug 47), the DMBCI species-code echo and DMBCA's application (bug 28), and
a first-cycle CRNMULT for MH that changes MH crowns only (bug 44). On a
pre-repair build all four deck checks fail.

## Focused pre-module bug repairs

Run `check_focused_bugs.py` from the SP14 checkout (`5d5becbf`) for the
per-variant driver with compile-time variant constants.

```sh
python3 -B tests/parity/check_focused_bugs.py
```

This builds BC, ON, EM and IE in a temporary snapshot. The direct driver links
the selected real model objects and rebuilds affected routines with bounds
checks and signaling-NaN locals (subject to bug 63's ENTRY limit). It covers
all expression constants, fresh and legacy metric summary schemas, ON live
top-kill and cruise snag volumes, EM's missing-crown transition and consecutive
FIA writers. Native BC/ON decks check summary indexing across cycles. A SQLite
check also verifies that the memory-table helper detects changed row values.
`--build-tree /path/to/built/snapshot` explicitly reuses prepared objects.

These are correctness checks against defined inputs and product contracts,
not claims of pristine-original Canadian parity. Sections 9, 20, 30, 31, 38,
54, 55, 57 and 68 of [FOUND_BUGS.md](../../FOUND_BUGS.md) record the repairs.

## Focused NVEL correctness repairs

```sh
python3 -B tests/parity/check_nvel_repairs.py
```

This uses temporary builds to check the R9HT underflow repair and independent
R8PREPCOEF records. R9HT heights must match pinned original F77 exactly, with
underflow allowed only in the fixture's original oracle and enabled for the
repaired calls. R8 checks cover repeated and alternating records, preserved
geometry, aliases and errors, under default settings and static-local storage.
The VOLINITNVB check (bug 51) fills the stack with blank, `P`, digit, NUL and
255 bytes before each of 120 default-equation calls. The repaired routine
must return identical bits for every fill, and they must equal the frozen
pre-repair routine's results with a blank. A `P` fill must change the
pre-repair results, which shows that the fill reaches the undefined byte.
These checks do not relax the full-suite comparator or establish Canadian
simulation parity. `--component r9ht`, `--component r8prep` or
`--component nvbeqn` selects one repair.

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
undefined species data or bug 6's unrepaired R9DIB underflow are avoided.

`natcrs` compares O12's NATCRS statements with the originals. It uses every
FIA and alpha species code in the variants' block data and forest numbers
from -150 to 1200. `--component` selects one of `digits`, `nsvb`, `volinit`
or `natcrs`.

## Focused stocking checks

```sh
python3 -B tests/parity/check_stkval.py
```

This runs 60 direct cases with each variant's selected includes and COMMON
dimensions, with bounds checking. Result bits, stocking/size classes and debug
output must match the frozen pre-optimization routine at `d4341283`, with only
the documented zero-coefficient-row repair applied to that reference. Separate
cases check the existing unknown-species fallback. This is a controlled
corrected-baseline comparison, not pristine-original simulation parity.
Use `--variants pn ca sn` for a focused run; the default covers all 24 variants.

## Focused Canadian snag-volume repairs

```sh
python3 -B tests/parity/check_snag_volumes.py
```

This uses native BC/ON COMMON dimensions, the actual CFTOPK/Behre routines
and small providers with the Canadian total/merchantable return contracts.
Both FMSVOL entries, truncation/negative-height argument behavior and merchant
selection are checked exactly. ON's below-minimum positive placeholder must
not enter merchantable taper integration, and neither provider supplies SCF.
Bounds checks, floating-point traps and a second signaling-NaN build catch
undefined result reads. Native snag/debug/restart decks and the full suite
provide separate integration coverage; this fixture does not establish
pristine-original Canadian simulation parity.

## Focused CWD-pair reuse checks

```sh
python3 -B tests/parity/check_cwd_reuse.py
```

This compares the current paired entries with frozen pre-reuse FMCWD in every
variant's native COMMON dimensions. Debris arrays must match bit for bit, with
the expected volume-call counts for positive/zero fall and breakage, a valid
zero volume, hard/soft mixtures, FVS/NVEL debug modes, unaudited equation
families and ON's unsupported NATCRS path. Independent CWD1/CWD2 and CWD3 calls
must always calculate their own volumes. The driver uses a counting volume
provider; the actual providers, RNG state and restart bytes are checked by
the full suite and exercising model decks separately. FVSVOL debug-only I1
remains undefined (bug 56); extended comparisons control it in both temporary
builds, while native uncontrolled FVSVOL debug text remains unverified.

## Focused database transaction checks

```sh
python3 -B tests/parity/check_db_transactions.py
```

The decks only reach DBSREFERENCE with no transaction open and every
statement succeeding. This check builds IE's selected includes with the
repository's SQLite and wrapper under the Makefile's SQLite settings. It then
runs the batched routine and the frozen pre-batching routine through five
cases:

- two stands written to one database;
- inside a transaction opened by the caller, then rolled back;
- after a failed DBSFMCANPR left its transaction open (bug 66);
- a species code whose INSERT fails to prepare part-way through the loop;
- a commit refused because another connection holds a read lock.

For each case, the autocommit state, outstanding statements (bug 65), rows
each connection sees, close codes and final typed rows must match exactly.
Expected facts are also asserted, so each case is known to reach its path:
the caller's rollback removes the stand's rows, rows written before the
failure persist, and a refused commit leaves no transaction open. DBSCASE is a
stub because the cases preset CASEID; since MOD11 it is also built as the
DBSCASE_MOD that the moved DBSREFERENCE and DBSFMCANPR import, while the frozen
routine still calls the external stub. The lock case removes the wrapper's
busy handler, so each refusal is immediate rather than after its 20-second
retry limit. The full suite and the IE file/memory API runs cover integrated
output.

## Single decks

For a focused case that the suite does not reach, the older tools run one
deck at a time in three versions:

```sh
python3 tests/parity/prepare_builds.py \
  --work-dir /private/tmp/mfvs-check-build \
  --evidence-dir /private/tmp/mfvs-check-results \
  --current-revision PRE_CHANGE_COMMIT --variants ie --jobs 4

python3 tests/parity/run_cases.py \
  --evidence-dir /private/tmp/mfvs-check-results --cases ie-iet01

python3 tests/parity/compare_outputs.py \
  --runs /private/tmp/mfvs-check-results/runs.json \
  --left original --right candidate --case ie-iet01 \
  --report /private/tmp/mfvs-check-results/comparison.json
```

Discard both temporary directories when finished. Leave model bug fixes for
separate work, and record newly found bugs in
[FOUND_BUGS.md](../../FOUND_BUGS.md).

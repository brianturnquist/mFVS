# Contributing to mFVS

Thank you for your interest in mFVS. Its goal is a modern Fortran version of the Forest Vegetation Simulator (FVS) that is easier to understand, fix and update, while producing the same results as the official model except where a documented bug fix changes them. Contributions of any size are welcome, from fixing a comment to merging a family of duplicated routines. If you are unsure about anything, open an issue and ask.

Please read the [README](README.md) first. It explains the project's goals, its current status and how to build and test the code.

## Ground rules

**1. Modernization must not change results.** A change that restructures or cleans up code must leave model output unchanged for every variant. Show this by running the regression tests and comparing the output with a reference build (see [Verifying a change](#verifying-a-change)). A difference in output means the change is not yet correct, even if the new code looks right.

**2. Keep model changes separate.** Bug fixes and other changes that alter results are welcome, but each should be its own commit and pull request. It should explain what changes and why, and show the before and after results for the affected tests. Never combine one with restructuring, or the regression comparison can no longer separate the two.

One rounding-level exception was authorized: real squares are written `X**2` rather than the F77 `X**2.`. The comparison tool makes the same change to its copy of F77.

**3. Record bugs instead of fixing them in passing.** If you find a defect while modernizing, add it to [FOUND_BUGS.md](FOUND_BUGS.md) rather than fixing it in the same change. Give its location, the affected variants, its effect, how you confirmed it and a suggested fix. Fix it in its own commit, with a test that fails before the fix. If official FVS has the defect too, add it to [FVS_BUG_REPORT.md](FVS_BUG_REPORT.md).

**4. One definition per routine.** Do not add per-variant copies of a routine. When variants differ, express the difference inside one shared routine (see [Variant-specific code](#variant-specific-code)), or put the differing values in data.

## Verifying a change

The `.save` files in `tests/` contain results from upstream FVS releases, and some tests differ from them or stop with a non-zero code even in unmodified code. They therefore cannot show whether *your* change altered results. Compare the working tree with the last commit instead:

```sh
python3 -B tests/parity/check_suite.py --cache-dir /private/tmp/mfvs-suite
```

This runs the current decks on both versions and compares exit codes and every generated file, including restart files. Include its last line in the commit or pull request.

Add `--reference upstream` to compare with the upstream F77 program. Some decks differ from it on purpose, because mFVS repairs defects that upstream FVS still has. The [comparison guide](tests/parity/README.md) explains this, and how to port upstream changes.

Keep builds and results outside the repository. Record newly found bugs in [FOUND_BUGS.md](FOUND_BUGS.md).

## How the build works

Make uses the common source list and `common/PRGPRM.f90` to build `FVS`
once. It compiles original source paths and stages selected includes and
headers in `bin/FVS_buildDir`. The runtime configuration is selected before
opening a keyword or restart file. CMake (`bin/CMakeLists.txt`) reads the
same lists and `bin/fortran_includes.txt`, so a source added to them is
built by both. Its `FVS_program` and `FVS_library` targets both produce
files named `FVS`; with any generator except Visual Studio they link one
set of objects, as Make does. The Visual Studio branch, for Intel Fortran,
is kept but not built or supported.

- **File names.** Name a file after its module, without `_MOD`: `HTGF_IE_MOD` is in `ie/htgf_ie.f90`. Module names keep `_MOD`, because a module and a procedure inside it cannot share a name. An external wrapper for a module's procedures goes in `name_ext.f90`. Every file selected for a build needs a unique name, ignoring case and including NVEL, and the build helper rejects duplicates. For that reason `VOLEQDEF_MOD` is in `dispatch/voleqdef_dispatch.f90`.
- Add new model sources to `bin/FVS_common_sources.txt`. Classify new Fortran includes in `bin/fortran_includes.txt` as well.
- **Shared state.** Declare simulation state in its owner module. Includes outside NVEL hold named constants only (`PRGPRM`, `FMPARM`, `RDPARM`). No named COMMON block remains outside NVEL.
- **Build helper.** `bin/fvsbuild.c` prepares dependencies (`prepare`) and
  reuses audited compilations (`compile`). Make and CMake compile it with the C
  compiler they already require. It must keep running nothing but the
  compilers: the build may need nothing the original F77 build did not.
- **Include changes.** GNU compiler `.d` files record active direct/transitive
  dependencies. `fvsbuild prepare` bootstraps USE ordering, including USEs in
  Fortran INCLUDEs, and rejects changed native include lookup. Local `.o.stamp`
  receipts track compilation completion even when object bytes are shared;
  each compile recipe rewrites its receipt, so one `make` also relinks.
- **Modules.** Module declarations identify producers regardless of filename.
  A missing `.mod` is restored/recompiled
  before consumers run; removed producers cannot leave an owned stale interface.
- **Reusable objects.** Only audited SQLite/FOFEM C and NVEL units use
  `fvsbuild compile`; every other source, including the Fortran database
  routines, is compiled in each build. Keep compiler/ABI,
  preprocessed/header and module identities complete when changing the helper;
  never pool runtime state or drop initialization-only objects from a link.

After changing the build helper, test clean, incremental and parallel builds and run the full suite.

## Coding conventions

Write new and changed code in the style of the converted source:

- free-form `.f90` source, with `implicit none` in every program unit;
- declarations using `::`, one statement per line;
- Fortran keywords in lower case; variable and routine names in upper case, kept from the legacy code for now;
- two-space indentation and `!` comments;
- a banner comment at the top of each file naming the routine and saying what it does.

Prefer modules and explicit interfaces for new code, so that the compiler can check calls. Several bugs in [FOUND_BUGS.md](FOUND_BUGS.md) exist only because it could not.

## Variant-specific code

Shared routines select variant-specific behavior with three values:

| Value | Where it is defined | When to use it |
|---|---|---|
| `VARACD` | `CONTRL_MOD`, set by `SET_VARIANT_CONFIG` and restored by `CHGET` | Most variant-specific branches, e.g. `if (VARACD .eq. 'OC') ...` or `select case (VARACD)` |
| `CFG_VARIANTCD` | `VARCFG_MOD`, set once when the variant is selected | Code that can run before `GRINIT`, such as the first output header or file opening |
| `CFG_LMETRICVAR` | `VARCFG_MOD`; `.true.` only for BC and ON | Choosing between metric and imperial units, instead of keeping a separate copy in `metric/` |

Active species, tree and plot limits are runtime values in `VARCFG_MOD`
(`CFG_MAXSP`, `CFG_MAXTRE`, `CFG_MAXPLT`); the `PRGPRM` parameters are the
storage capacities, sized for the largest default. Some routines still have
one implementation per variant or variant group. Each is a module procedure
(`NAME_TAG` in `NAME_TAG_MOD`), and the dispatcher module in `dispatch/`
forwards the checked call to the implementation that the selected variant
bound when it was selected; `base/variant_defaults.f90` lists the
bindings. Callers import the dispatcher. Change an implementation in its
module, and do not add another external routine with the same name. A
routine with one implementation for all 24 defaults has no dispatcher, and
callers import its module (`SUMOUT_MOD`) directly.
After changing a binding, a donor list or a variant guard in the shared
`DGF` or `MORTS` code, update the tables in [COMPONENTS.md](COMPONENTS.md).

Some families have been merged into one routine with a table per variant
(`vbase/ecocls_shared.f90`, `vbase/cubrds.f90`). Change a
variant's values in its table, not in a new copy of the routine. A merged
routine is named `NAME_SHARED` (`ECOCLS_SHARED`) if it has a dispatcher, and
plain `NAME` (`CUBRDS`) if callers use it directly. The
module's header lists the upstream USFS files that each table came from and
the upstream commit last reconciled; a ported upstream change is a model
change. After editing a merged module, run the regression suite for every
variant that the module serves.

## Commits and pull requests

Keep commits small and focused, with messages that say what changed and why. In a pull request, describe the change, list the variants it affects and report how you verified it. Say which variants you compared against the reference and whether any output differed. For a model-changing fix, link the [FOUND_BUGS.md](FOUND_BUGS.md) entry it resolves, summarize how results change, and update or remove that entry.

## Reporting problems

Report bugs, questions and suggestions as GitHub issues. Include the commit or version, the variant, and a keyword file and input data that reproduce the problem where possible. To report a security problem, follow [Security.md](Security.md) instead of opening a public issue. If the problem also exists in official FVS, consider reporting it to the FVS Staff as described in the [upstream repository](https://github.com/USDAForestService/ForestVegetationSimulator).

## Conduct

Be respectful, patient and constructive in issues, reviews and discussions. Assume good intent, and focus criticism on the code rather than on people.

## Public domain

mFVS is in the public domain within the United States, and copyright and related rights in the work are waived worldwide through the [CC0 1.0 Universal public domain dedication](https://creativecommons.org/publicdomain/zero/1.0/). All contributions are released under the same dedication. By submitting a pull request, you agree to waive your copyright interest in your contribution on these terms. See [license.txt](license.txt).

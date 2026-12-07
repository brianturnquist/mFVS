# mFVS modernization plan: checked modules and one program

Combined 19 November 2026 from the module and simulation-state plan (created
16 November) and the single-program plan (created 17 November). Both originals
are in Git at `28fb3ad9` as `MODULE_MODERNIZATION_PLAN.md` and
`SINGLE_PROGRAM_PLAN.md`. Task identifiers are unchanged: `MODnn` tasks come
from the module plan and `SPnn` tasks from the single-program plan, so
references in [FOUND_BUGS.md](FOUND_BUGS.md), the inventory and commit messages
still resolve. Where the two plans covered the same code, the tasks are now one
combined task. The original tasks in Phases 1 and 3–5 are complete. MOD06a's
build qualification closed with SP16. In Phase 6, MOD08 completed the ENTRY
review and callback migration, MOD09 established the checked API
boundaries, and MOD10 and MOD11 moved the leaf helpers and the input,
expression, report and database procedures into modules. MOD12 + SP10
moved the equation families into per-variant modules behind dispatchers
that each variant binds at load, SP11 + MOD14 did the same for the fire
families and moved the rest of the fire code into modules, SP08 + MOD14
did the same for the stubbed extensions, with each stub as one more
implementation, and SP09 + MOD14 did the same for the establishment
families. MOD14 then moved the stub-only extensions into modules, leaving
EXBM to bug 13 and newmist's BLOCK DATA to MOD20. SP12 closed the remaining
name collisions (ON's and the U.S. volume entries, VOLS, BC's copy of NVEL's
default-equation routine with NVEL now linked into BC, and EM's DGCONS
entry), leaving only BLKINIT, each variant's load-time root, to SP15.
MOD13 moved core orchestration and restart into checked modules. MOD15
closed the procedure-interface inventory and recorded the remaining calls
for SP18a. SP13 measured the per-variant programs before the common link
and identified the volume dispatch paths for the SP17 recheck. SP14a and
SP14 converged the manifests, SP15 made one program that selects its
variant at run time, and SP16 qualified its Make and CMake builds and
converted the API clients. SP17 verified the single program. SP18 retired
the separate builds, and SP18a removed unused internal wrappers. In Phase 8,
MOD17–MOD24 moved the internal COMMON blocks into owner modules, MOD25
verified their initialization and storage against SP17, and MOD26 retired
the last unused declaration includes. MOD27 reviewed acceptance and the
subsequent repairs closed its remaining internal interface and storage items.
Phase 2 records the Stage A decisions, including retirement of the 24
separate builds and their `FVSxx` names.

## Objectives

The plan has two goals that share most of their work. The first is to make
procedure calls compiler-checked and to give shared simulation data clear
definitions, ownership and initialization rules. The principal work is moving
procedures into modules and replacing internal COMMON declarations and
declaration includes with module-owned data. The second is to turn the 24
separately built variant programs into one program in which each variant is a
**default configuration**. Running a variant's default must reproduce that
variant's current results exactly.

Neither goal changes model results. Expected benefits are easier debugging,
fewer argument-contract mistakes, clearer data flow and an end to per-variant
duplication. The plan makes no execution-time or memory-saving claim. Moving
COMMON data into modules does not by itself allow independent simulations or
concurrent execution; that is the conditional MOD28–MOD34 follow-on.

The single-program goal has two stages of different kinds. **Stage A** is one
program with 24 fixed defaults and bit-identical results; it is mostly
mechanical work, lower-risk than the semantic merges already done. **Stage B**
lets a user replace individual components with an alternative taken from
another variant. That is science rather than refactoring: equations index
coefficient arrays by native species number, and many components read
variant-specific location, habitat or site codes. Stage B is therefore
conditional, component by component, and comes after state ownership.

Read [Contributing.md](Contributing.md), [FOUND_BUGS.md](FOUND_BUGS.md),
[the parity guidance](tests/parity/README.md) and
[the migration inventory](MODULE_INVENTORY.md) before starting work. This plan
refines the modernization steps in [README.md](README.md); it does not change
the scientific or product contract. The optimization checklist was retired in
`3f456123`; its decisions remain in Git at `399dfef7:OPTIMIZATION_TASKS.md`.

## How the two strands fit together

The module plan was written for compile-time, per-variant configuration. The
single-program plan makes the variant a runtime value. Followed separately,
several module tasks would build structures the single-program tasks then
undo, or would edit the same lines twice. This plan therefore orders the work
around four principles.

First, variant identity, species and tree extents, and BLOCK DATA become
runtime configuration **while the 24 separate builds still exist** (SP04–SP07),
so the existing suite can compare each default during the migration. This
replaces MOD16's proposed per-variant configuration modules.

Second, each procedure family is touched once. When an equation family is
moved into a module, its implementations receive their unique per-variant
names and dispatcher in the same batch (MOD12 with SP10). Extension stubs are
turned into runtime switches as their families are migrated, rather than
being moved into modules and then deleted (MOD14 with SP08, SP09 and SP11).

Third, BC and ON go through every phase with the U.S. variants rather than
being joined at the end (SP00(b), decided 19 November 2026). Their metric twins,
Canadian fire, mistletoe and volume code, and the larger tree limit are
handled by the same tasks that handle every other variant difference. A
Canadian readiness pass (SP19) first strengthens their weak test coverage and
repairs the few Canadian defects that would make those batches unverifiable.

Fourth, shared-state ownership (MOD17–MOD26) is done after the single program
exists, so each COMMON block is migrated once, in one source set, with storage
already separated from active extents. Restart compatibility (MOD17) is
designed after SP05/SP06 have changed which extents PUTSTD/GETSTD write.

| Original task | Change in this plan |
|---|---|
| MOD16 configuration modules | Superseded by SP04–SP07 |
| MOD12 equation families | Combined with SP10's rename-and-dispatch |
| MOD14 extension families | Per-variant fire with SP11, establishment with SP09, stubbed extensions with SP08; the rest stays MOD14 |
| MOD08 ENTRY groups | Done inside each family batch that contains them, as well as standalone |
| MOD09 API adapters | Existing symbols only; the variant-selection call belongs to SP15/SP16, and the `FVSxx` names are retired in SP18. Needs SP00(c)/(d) first |
| MOD17 restart design | After SP05/SP06 |
| MOD21 "do not pad layouts" | Species storage is padded to the maximum by design (SP05); native counts stay the active extents |
| MOD22 "preserve MAXTRE" | Preserve the active tree limit; storage is sized for the largest configuration. Still no allocatable storage |
| MOD25 BLOCK DATA reconciliation | Verification of SP07's initialization routines |
| SP19 BC and ON (last task of the one-program phase) | Moved before SP04 as the Canadian readiness pass; the Canadian conversion itself is spread across SP04–SP16 |

MOD06, MOD07, MOD10, MOD11 and MOD13 are unchanged in substance.

## Current starting points

- Shared simulation state lives in owner modules (MOD18–MOD24).
  `STATE_OWNERS` in `tests/parity/module_inventory.py` names the owner of
  each former COMMON block, and `tests/parity/check_state_images.py`
  compares that storage with SP17 (MOD25).
- `base/fvs_mod.f90` owns the simulation driver. The external adapter in
  `base/fvs.f90` preserves the library entry point.
- `pg/putstd_mod.f90` and `pg/getstd_mod.f90` connect simulation state to
  the restart files and pack storage using EQUIVALENCE.
- `base/variant_defaults_mod.f90` records the active extents, initialization
  and procedure bindings of the 24 runtime defaults.
- GNU Make and CMake use `bin/FVS_sourceList.txt` and
  `bin/FVS_common_sources.txt`. GNU Make uses `fvsbuild.c` for staged
  includes, dependency tracking and USE ordering in `bin/FVS_buildDir`.
- The parity suite defaults to the pinned SP17 program (`3ecc8af7`) and
  the immediate committed version. Use `--reference original`,
  `--reference sp14` or `--reference sp19` for the earlier comparisons.
- The [MOD27 reconciliation](MODULE_INVENTORY.md#mod27-acceptance-reconciliation)
  lists every remaining external procedure and implicit model call. Update
  it with any change that adds or removes one.

## Rules for every task

1. **Model results must not change.** Preserve equations, coefficients,
   species mappings, units, defaults, kinds, dimensions, expression and
   accumulation order, random draws, argument mutations, diagnostics, output
   formats, database content and restart data. Require exact parity under the
   existing comparison rules for the variants exercised at each checkpoint.
   Preserve the documented original-F77 differences and BC/ON limits. Keep
   the existing comparison masks and exact numerical comparisons.
2. **Work in bounded batches.** Expand a family task into named routine or
   COMMON-block batches before editing. For a mechanical move, build the
   selected sources, run the applicable structural checks, and compare representative
   variants against the corrected reference and the preceding batch before
   starting the next. If a migration fails, correct or undo only that migration.
3. **Historical sequencing for SP04–SP14.** The 24 programs remained until
   their source sets converged. Current checks use the single program to
   exercise each default.
4. **Keep model corrections separate.** If a checked interface or a layout
   change exposes an invalid legacy call or undefined state, record it in
   `FOUND_BUGS.md` and defer that migration until a separate correctness change
   defines the intended behavior. Do not conceal a mismatch with casts,
   permissive interfaces, blanket initialization or compiler flags.
5. **A rename-and-dispatch batch keeps implementations as they are.** Merging
   implementations is not part of any batch before SP18; it is the
   conditional follow-on C (MRG01–MRG04).
6. **Preserve the documented MOD09 API.** Keep its `fvs*` entry points,
   C bindings, calling conventions and executable/shared-library behavior.
   Inspect external callers, callbacks and exported COMMON symbols before
   moving or renaming their definitions.
7. **Preserve the existing commentary and formatting.** Use the repository's
   free-form style, `implicit none`, two-space indentation and banner comments.
   Explain dependencies, initialization, aliases and compatibility adapters
   where those details will help future debugging. Avoid unrelated
   reformatting.
8. **Exercise what changed.** Choose representative variants from the
   affected runtime defaults and cover the relevant implementations, unit systems
   and entry paths. Broaden parity to every affected variant in a batch that
   changes calculations, shared state layout, restart data or dispatch. Use
   the full suite for that batch if the affected scope cannot be bounded.
   At the end of each parity-preserving implementation task, compare all 24
   defaults once against the corrected and pre-task references. Reuse a final
   batch result when it already covers that comparison. Apply any additional
   checks specified by the task. Supplement existing decks only where they
   miss a behavior the change could alter, including initialization, multiple
   stands, callbacks, error paths and stop/restart.
9. **Keep the build honest.** The build may use nothing the original F77 build
   did not; Python remains allowed for test tools only. Run `git diff --check`.
   When module dependencies change, use a build that exercises the affected
   dependencies to verify clean and incremental compilation.
10. **Keep evidence out of the repository.** Builds and raw outputs go in
    disposable temporary directories. For each completed task or bounded
    subtask, add a short dated result beneath its entry: affected
    families/variants, comparison outcome, relevant build/API checks, coverage
    limits and any linked bug. Leave unverified work unchecked.

## Verification commands

For a mechanical batch, replace `PRE_BATCH_REV` with the committed pre-batch
revision and adjust the example variant list to cover the affected paths.

```sh
python3 -B tests/parity/check_suite.py --reference corrected --with-new-decks \
  --immediate PRE_BATCH_REV --variants ie bc on --cache-dir /private/tmp/mfvs-suite
```

For the task checkpoint, use the revision from before the task began in
`PRE_TASK_REV` and run all 24 defaults.

```sh
python3 -B tests/parity/check_suite.py --reference corrected --with-new-decks \
  --immediate PRE_TASK_REV --cache-dir /private/tmp/mfvs-suite
```

Run the original-F77 comparison at the milestones that require it and when
a change affects a documented difference from original F77.

```sh
python3 -B tests/parity/check_suite.py --reference original --with-new-decks \
  --cache-dir /private/tmp/mfvs-suite
```

The original-F77 command returns status 1 for the documented BC and ON
keyword-input differences. Record the 22/24 result when those are the only
differences, and require both variants to pass against corrected and
immediate. Investigate any new difference.

These commands run the current decks on every selected build. The suite
records each FVS invocation's exit status, including ordinary nonzero STOP
codes. A signal or other abnormal termination fails verification even if
output files match. Run `python3 -B tests/parity/test_suite_status.py` after
changing that capture. `--immediate REV` selects a committed baseline
(default HEAD). If a baseline includes uncommitted work, make its source
state reproducible before starting the batch.

Run the commands sequentially against one temporary cache when build settings
match. Identical candidate inputs can then be reused across reference modes.
Use a separate cache for different compiler or Make settings that the run key
does not capture. Use a fresh build to verify new dependencies or flags.
After layout changes, repeat a differing run before calling it a regression
(see the next section).

## Known bugs and the tasks they affect

No recorded bug needed fixing before Phase 3 or SP01–SP03. The corrected
reference was `513a51c5`, re-pinned by SP19 after its Canadian repairs,
until SP18 re-pinned it to the SP17 program `3ecc8af7`. The following bugs
constrain particular tasks and should be checked when a batch reaches them.

| Task | Bugs | Consequence |
|---|---|---|
| SP03 | 58, 63 | Poisoned storage must fill inactive tails at run time. `-finit-*` flags skip locals in the 146 files with ENTRY and `-finit-real=snan` crashes the compiler on `vbase/morts.f90`. |
| SP04 | 3, 10 | `IDF` in `estb/esaddt.f90` and `LTPAINV` in `estb/esfltr.f90` are among the parameter expressions to convert. Convert them unchanged; do not fix them in the same batch. |
| SP05, SP07, SP10/SP12, MRG03 for `MISINT` | 4 | Renaming is safe. Do not rewrite the mislabelled CA/OC/WS DATA blocks as assignments until the fix is decided: assignment makes the last value win, which would change `ADGP`. |
| SP06, SP17, MOD17 | 60, 70 and the root-disease restart limit | Compare restarted runs with restarted runs. IE restarted and continuous runs already differ in six tables, and BC and ON restarted projections diverge from the straight run (bug 70, recorded by the SP19 restart decks). |
| MOD17, SP17 | 72 | The economics restart moves the first `ITRN*MAX_LOGS` words of each `(MAXTRE,MAX_LOGS)` log array, not every log of the live trees. SP06's PUTGETTR_MOD keeps those words at any storage size; fixing it changes the restart layout. |
| Poisoned-storage runs (SP06 on) | 73 | ON's four species beyond LS's 68 read undefined snag-class locals in FMVINIT_LS (`fire/ls/fmvinit_ls_mod.f90` since SP11 + MOD14, which moved it unchanged); `ONRestart.stop` and `ONLimitRestart.stop` differ in TFALL under poisoned storage. A science fix, to be made as its own change. |
| SP05–SP07, SP15 | 53, 56, 63 | Undefined values that depend on memory layout. None reaches standard outputs, but debug output and direct NVEL checks can change. Repeat runs before calling a difference a regression. |
| MOD08, MOD12 batches that contain them | 8, 13, 17–19, 36–39, 45, 56 | Undefined or debug-only reads. Review in the batch; do not force an interface through with casts or blanket initialization. |
| IE BFVOL's RXDIBS call (MOD12f) | 79 | IE's BFVOL declares RXDIBS's integer log count REAL. It stays on RXDIBS's legacy external until a separate model correction, with a deck for board-foot methods 3 and 4. |
| CUTQFA's CLSSTK calls (MOD12a) | 78 | CUTQFA passes the integer `0` for CLSSTK's real lower height limit. It stays on CLSSTK's legacy external, listed as deferred, until a separate fix passes `0.`. |
| OPINCR's OPCYCL call (MOD13b) | 83 | OPINCR declares its cycle-year dummy `IY(1)` and passes its first element to `OPCYCL`, which declares 41 elements. Every caller supplies all 41 years. The call stays on the legacy external until the dummy declaration is fixed separately. |
| ESUCKR's DBSSPRT calls (MOD11g) | 77 | The two U.S. ESUCKR copies (ESUCKR_ESTB and ESUCKR_STRP since SP09 + MOD14, which moved them unchanged) pass a two-character label that DBSSPRT reads as three. They stay on DBSSPRT's legacy external, listed as deferred, until a separate fix lengthens the label. |
| BC's VOLS ECVOL call (SP08c) | 80 | BC's VOLS passes ECVOL the older five-argument list its economics stub declared. It stays on ECVOL's legacy external, listed as deferred, until a separate fix passes the real routine's four arguments. SP12d moved the call, unchanged, into VOLS_BC_MOD. |
| FMCROWW's NATCRS call (SP12c) | 82 | FMCROWW passes NATCRS a LOGICAL for its one-character live/dead code (and its crown species group as the species index). It stays on NATCRS's legacy external, listed as deferred, until a separate fix passes `'L'`; the species index needs its own model decision. |
| Extension stubs (SP08) | 81 | Repaired by SP08 + MOD14: each stub ENTRY now declares its arguments as the real routine does. Declarations only; the stub variants' results are unchanged. |
| IEDiag deck (MOD11) | 76 | After the fatal FVS39, ALGEXP reads the closed keyword file; IEDiag's `fort.15` and `fort.16` record that. Fixing it changes those outputs, so make it a separate change. |
| MOD11 (EVTACT), MOD14 (EXBM) | 74, 13 | ENTRY groups that name a dummy their entry does not receive (MOD08). Each group stays blocked until its bug is fixed as a separate change. ON's VARVOL (bug 75) was the third; SP12a repaired it and SP12c moved the group. |
| R clients on Windows (SP17, SP18) | 85 | The statically linked MinGW libgfortran can end an R process after formatted I/O, on the first simulation call, unless R uses the C locale. Run R API clients with `Sys.setlocale("LC_ALL", "C")`, and include it in SP18's note for outside clients. |
| NVEL boundary | 6 (R9DIB), 52, 53 | Preserve the documented direct-test controls and limits. |
| BC SEILTDG (SP18a) | 86 | DGF passes native 15-element output arrays. The checked callee declares 108 elements. Both calls stay on the legacy external pending a separate contract repair. |
| MOD19 (repaired 4 December 2026) | 66 | Repaired before the database state moved: each batched writer ends only the transaction it began. Stand IDs are still copied into SQL unescaped. |
| SP19 (repaired 19 November 2026) | 22, 28, 44, 47 | Repaired before Phase 5: 44 and 47 were undefined, layout-dependent reads (44 also wrote out of bounds); 28's biocontrol handlers read an unassigned flag and stopped on a type mismatch; 22 was introduced by the free-form conversion. Their decks are now part of the BC/ON suites. |
| SP04–SP17 (frozen) | 2 (decay code), 17, 21, 23–27, 32, 34, 43, 48 | Deterministic Canadian defects. Keep them through rename-and-dispatch; fix later as separate model changes. 24 and 25 suppress two fire reports, so those paths stay coverage gaps until fixed. |

## Phase 1. Scope, references and dependencies (complete)

- [x] **MOD01 — Confirm the entry conditions and implementation scope.**
  Review the completed optimization work and selected bug fixes. Identify any
  remaining defects that prevent meaningful module verification. Define the
  supported variants, build paths and external interfaces in scope, including
  the treatment of NVEL and other bundled components. Do not require unrelated
  bugs to be fixed or dormant code to be modernized as a prerequisite.
  Acceptance: a concise scope and prerequisite list; no unfinished correctness
  change is mixed into a modernization batch.

  Result, 17 November 2026: optimization completion/defer decisions reviewed
  from Git, followed by the committed focused bug repairs at `d31a9ff0`.
  [MODULE_INVENTORY.md](MODULE_INVENTORY.md) defines all 24 live variants,
  GNU Make/CMake and the executable/library/API boundaries. NVEL/ORGANON
  internals and the foreign C/C++ libraries remain named compatibility
  boundaries; mFVS-side adapters remain in scope. Bugs 6/8/13/17–19/36–39/
  45–47/52–53/56/63/66 and the root-disease restart limit are assigned to
  affected later batches, not made prerequisites for the state-free pilot.
  Native Windows/Intel execution remains unverified. No model repair is
  mixed into this phase.

- [x] **MOD02 — Establish corrected-reference comparisons.**
  Identify exact main and NVEL revisions and any necessary source changes
  defining the corrected reference. Use or minimally extend the existing
  comparison tools to compare candidate output with that reference as well as
  the immediate baseline. Acceptance: repeatable corrected comparisons,
  original-reference results and explicit BC/ON coverage limits. Matching
  early failures must never be described as simulation parity.

  Result, 17 November 2026: fixed main
  `d31a9ff0d0a51e1f0622d0a9b8d431dd310b54c4` and NVEL
  `2503c0de71cb07b7d04c4d2edba38a3ff27237fc` are pinned in
  `tests/parity/prepare_builds.py`. The existing suite accepts
  `--reference corrected` and `--immediate REV`; corrected and immediate
  restarts use exact bytes after run-identifier normalization, with neither
  original-side undefined-value allowance. Both comparisons pass **24/24**;
  original F77 with the existing R04 accommodation remains **22/24**, with
  BC/ON's documented intentional differences. Seven comparator controls
  pass, and a changed year in actual IE output is rejected. The separate
  older-immediate negative control is documented with the comparison guidance.
  Identical source inputs reuse the existing temporary cache; these results
  do not claim three independent builds of identical sources. BC/ON normal
  projections are compared to the corrected source, not the failing original;
  unexercised Canadian restart/option paths still need focused cases when an
  affected batch reaches them. Raw builds/results remain disposable.

- [x] **MOD03 — Inventory live procedure contracts.**
  Map definitions, callers, functions, ENTRY groups, procedure arguments,
  callbacks, exports and existing modules across all current variant
  manifests and auxiliary targets. Acceptance: every in-scope procedure
  belongs to a migration family or a named compatibility boundary; apparent
  duplicate names and incompatible signatures are investigated.

  Result, 17 November 2026: the regenerable source index covers all 1,541
  selected paths and 1,355 Fortran compilation sources: 2,123 scoped units,
  366 ENTRY declarations and 31 statement functions. Every definition has a
  family or explicit library boundary, native selection and a source/scope
  identity. Signatures, known function/direct calls, callbacks, interfaces,
  USEs and ABI directives are indexed. DGCONS's EM argument and the other
  native signature splits remain distinct; arrays/statement functions are
  distinguished from same-named externals. All indexed call targets resolve
  to definitions or named callback/foreign/runtime boundaries. See the
  inventory for API clients and the legacy-wrapper policy. The seven source
  inventory controls pass. This is a conservative source index; each batch
  still owes semantic/alias/branch checks before introducing interfaces.

- [x] **MOD04 — Inventory state, initialization and storage associations.**
  Map every live COMMON block, declaration include, BLOCK DATA initializer,
  SAVE variable, DATA-initialized local, EQUIVALENCE and persistent module
  variable, with readers/writers, variant layouts, reset points, file/database
  handles and restart serialization. Acceptance: proposed owners and
  lifetimes are identified, with unresolved aliasing, initialization and
  external-storage contracts called out explicitly.

  Result, 17 November 2026: 99 named COMMON blocks have 103 source/scope
  layouts, with ordered members, types, native include views and proposed
  owners. DMMIST's fourteen fragments remain one layout. The index maps
  consumers, references, direct assignments, possible call/I/O mutations,
  873 persistent scopes, 38 EQUIVALENCE scopes, 87 BLOCK DATA units and the
  three mutable NVEL module owners. The inventory records initialization/
  reset owners, file/database resources, serializers, seed/workspace overlays
  and exported-storage boundaries. Member-level reset/alias proofs and the
  single-backing-store compatibility method remain explicit MOD17–MOD25 work;
  no default initialization, synchronized copies or restart change is selected.

- [x] **MOD05 — Choose module boundaries and the first pilot.**
  Establish dependency layers and choose one small routine family with few
  callers, adequate coverage and no unresolved interface or state defect.
  Acceptance: an acyclic proposed dependency graph and a bounded pilot; no
  single module imports the entire model merely to avoid choosing boundaries.

  Result, 17 November 2026: the inventory gives an acyclic target layering
  for configuration, state/callback contracts, helpers, foreign adapters,
  equations/extensions, orchestration and external adapters. The first pilot
  is **ISTFNB only**, with one internal SUMHED caller and no shared/persistent
  state. Its future ISTFNB_MOD will have private defaults and only ISTFNB
  public; preserve the external function through an assumed-length character
  wrapper, and import the checked procedure only in SUMHED. The existing
  function passes 87,381 direct string cases and five focused SUMHED title
  cases for every variant. Keep a focused screen-output check because the
  suite does not compare that output.

## Phase 2. Decisions

- [x] **SP00 — Settle scope, sequencing and interfaces.**
  The Stage A decisions needed for MOD09 and SP15–SP18 are recorded below.

  - (a) Stage A only, or Stage A followed by Stage B. *Decided 19 November
    2026:* Stage A first, with a decision on Stage B after SP17.
    *4 December 2026:* Start Stage B with SP20. Donor selection depends on
    the crosswalk and qualification of the individual component.
  - (b) Whether BC/ON join the single program or remain separate builds.
    *Decided 19 November 2026:* BC and ON join, and are converted alongside
    the U.S. variants in every phase so that the result is one cohesive
    program. SP19 is moved ahead of SP04 to prepare them.
  - (c) *Decided 30 November 2026, revised 1 December 2026:* The executable
    `FVS` requires `--variant=xx`; there are no per-variant executable
    names. Resolve the two-letter code case-insensitively. Reject absent,
    unknown or repeated conflicting selections before
    configuration-dependent initialization, keyword input or restart. The
    option makes the variant part of the command recorded for a batch run or
    restart. Read the input, including any `FVS_StandInit.Variant` field,
    after the variant has been fixed. The executable and library were
    named `FVSall` while the plan kept the `FVSxx` names beside them; with
    those retired, the executable and library are both named `FVS`, with
    the platform suffixes and prefixes each build path uses for the
    per-variant programs today.
    Where prose could mean either the model or the binary, write
    `FVS --variant=xx` or `bin/FVS`.
  - (d) *Decided 30 November 2026, revised 1 December 2026:* Retire the
    `FVSxx` executable names and the `FVSxx.so`/`FVSxx.dll` library names
    with the per-variant builds; do not package them from the single
    program.

    **Executables.** Callers run `FVS --variant=xx`. Each invocation
    starts a process with its own configuration and simulation state.

    **Shared library.** Clients load the one `FVS` library and call the
    checked variant-selection API before any configuration-dependent API
    call; such a call made before selection returns an error rather than
    choosing a default. Selection is fixed for the lifetime of the loaded
    library. Repeating the same selection succeeds, and a conflicting
    selection returns an error. A client that needs two variants at once
    uses two processes. Today a client can load, for example, `FVSie` and
    `FVSne` into one process because they are different files; that
    capability is given up until the conditional MOD28–MOD34 instance work.
    The [R test client](tests/APIviaR/Rapi.R) and the
    [memory-table clients](tests/APImemTables/) currently load `FVSie` and
    query dimensions immediately; they gain one selection call.

    **Why the revision.** The 30 November version kept the legacy names
    permanently: executables as links to `FVSall`, and each legacy library
    as a separate copy of the `FVSall` library that found its own filename
    through the platform loader (`dladdr`, or module lookup by address on
    Windows) and selected its variant on load. Copies were needed because a
    loader can return one shared image for linked filenames. That machinery
    exists only for compatibility and would have to be built, tested on
    every platform and maintained indefinitely. The test harness already
    runs decks through a program template (SP03), so verification does not
    need the names either. In-repository consumers are converted in
    SP16/SP18. Outside clients (rFVS, the FVS interface, user scripts) are
    told of the change in the README; the conversion is the variant option
    or one API call. The 30 November text is in Git at `2f874ab7`.
  - (e) The module-plan amendments and their ordering. *Resolved* by this
    combined plan (see "How the two strands fit together").
  - (f) *Decided 30 November 2026:* Retire the 24 per-variant builds in SP18
    after the single program passes SP17. Keep the SP14 revision as a
    reproducible comparison baseline. The supported build produces one
    program and one library implementation, with the 24 variants expressed
    as runtime defaults. No per-variant names are packaged (see (d)).

  Result, 30 November 2026: all Stage A decisions are recorded. SP00(a)
  records the 4 December decision to start Stage B with SP20.

## Phase 3. Module builds and the pilot

- [x] **MOD06 — Support the required module dependency ordering.**
  Depends on MOD05. Recheck build improvements already made under the
  optimization plan. Address only the remaining dependency gaps in Make and
  the supported CMake path. Account for actual module names, modules using
  other modules, includes, preprocessing and the existing version module.
  Modules that include a variant's `PRGPRM` must stay in that variant's build
  directory until SP15; the end state is one build directory, so do not add
  per-variant machinery beyond what the existing `FVSxx_buildDir` layout
  provides. Preserve unique source basenames and executable/shared-library
  targets. Acceptance: fresh serial and parallel builds succeed, and edits to
  a module or nested dependency rebuild the necessary consumers without stale
  `.mod` files, cycles or simultaneous compiler writes to the same module
  output.

  Result, 19 November 2026 (Windows 11, Rtools 4.5: GNU Fortran 14.3.0, GNU
  Make 4.4.1, CMake 3.31.8): the Make path needed no dependency change.
  `fvsbuild.c prepare` already orders every consumer after the `.mod` files
  it uses, restores a missing `.mod` from its object, prunes the `.mod` of a
  renamed or removed module and rejects two producers of one module. A
  disposable five-file variant built through the real makefile and helper
  (module A re-exported through B to C, a leaf user of A, a USE inside `#if`,
  and a main program that prints the values) confirmed each case: a fresh
  `-j1` build; a no-op rebuild; an implementation-only edit recompiling only A;
  an interface edit recompiling A, B, the leaf and C but not main, whose
  view was unchanged; a deleted `.mod` restored; a renamed module's stale
  `.mod` removed; a duplicate producer rejected; and `make clean` followed
  by a fresh `-j8` build. The program printed the expected values after every
  step. `check_build_support.py` passes (cache identity, concurrent
  publication, Fortran interface invalidation). A real fresh `-j1` FVSpn
  build succeeded, and the suite's 24 candidate builds are fresh parallel builds.

  One defect was repaired (bug 69, inherited from upstream): exported
  recursive variables re-ran `$(shell cat)` for every recipe, so `-j` builds
  ran one compile at a time on Windows. They are now `:=`, with identical
  values. A variant builds in about 3 minutes at `-j12` instead of about 20.

  CMake: the recipe requires CMake 4.3, which is not installed here, so a
  scratch copy with the minimum lowered to 3.31 was used. Through CMake's own
  generated rules, all 683 Fortran objects of FVSie compiled at `-j12`, with
  ISTFNB_MOD before its consumers. Incremental rebuilds were exact: nothing on
  a no-op, the module and both consumers after an interface edit, and only
  the module after an implementation-only edit. The CMake recipe cannot link
  with MinGW (`libFVSsql.dll` has unresolved references from `apisubsc.c` to
  Fortran symbols in the other library), independently of modules; linking
  remains unverified for Visual Studio/Intel and was not rerun on Linux.

  Test tools now run on Windows: `check_suite.py` passes `OS`, `TMP`, `TEMP`
  and `GFORTRAN_TMPDIR` to make, the inventory uses POSIX relative paths, the
  comparator closes its SQLite connections, and `check_build_support.py`
  tolerates DLLs that ctypes still holds. The seven comparator controls and
  the seven inventory tests pass on Windows.

- [x] **MOD06a — Qualify the supported build and load paths.**
  GNU Make with GNU Fortran, C and C++ is the primary build path on
  macOS, Linux and Windows (MinGW-w64/Rtools). The 30 November macOS
  Make comparisons covered all 24 variants. The first-call library
  check matched initialized species codes for IE, BC and ON. Windows
  Make passed through SP05 and needs a current clean build and first-call
  check after SP07. Obtain current Linux evidence as well.

  *Narrowed 1 December 2026.* Before SP16, keep only Windows Make
  qualified, since it is the path the suite runs on: a current clean
  build and first-call check after SP07, repeated at SP14. The other paths
  are qualified once, on the single-program recipe, in SP16, rather than
  on the per-variant recipes SP18 removes. Known gaps to close there: the
  default macOS BC build under GNU CMake fails at Windows-only
  `__declspec` declarations on both the pre-migration source and HEAD, and
  adding the Unix define reaches unresolved Fortran references in
  `FVSsql`. The MinGW split-library link gap from MOD06 belongs to the
  per-variant `FVS_${varName}` library structure and is re-examined
  against the new recipe. Preserve the exposed C and Fortran entry points
  when resolving library ownership or linkage. Visual Studio/MSVC with
  Intel Fortran remains a compatibility boundary; SP15 removes its
  explicit compiler error in SP07's constructor, but the path still needs
  its own qualification before support is claimed.
  Acceptance (Windows Make): clean and incremental builds, and a
  shared-library client reading initialized data on its first call, for BC
  (CFIM/C++) and at least one U.S. variant. From SP15 on, "first call"
  means the first call after selection.

  *SP16, 3 December 2026:* macOS and Linux Make and CMake are qualified on
  the single-program recipe, and the CMake recipe no longer has the
  `__declspec` and `FVSsql` gaps above. The MinGW link was checked only by
  cross-compilation; the Windows Make acceptance above is still open.

  Result, 4 December 2026. The Windows Make acceptance is met on the
  single-program recipe (SP16 records the details). Clean, no-op and
  incremental builds behaved as on macOS and Linux, and the `FVS.dll`
  first-call check passed for IE, BC (with its CFIM C++ code linked in) and
  ON, as did `check_variant_defaults.py` for all 24 defaults against the
  SP14 libraries. The MinGW split-library gap is gone with the per-variant
  library structure, since one library now holds the SQLite, FOFEM, CFIM and
  API sources. Visual Studio/MSVC with Intel Fortran is not supported: the
  CMake recipe keeps that generator's `FVSsql`/`FVSfofem` split, but it has
  not been built or qualified, and support is not claimed until it is.
  Supported paths are GNU Make and GNU CMake (with the `Unix Makefiles` or
  `MSYS Makefiles` generators) on macOS, Linux and Windows.

- [x] **MOD07 — Migrate and verify the procedure pilot.**
  Depends on MOD06. Move ISTFNB into `base/istfnb_mod.f90` (ISTFNB_MOD) and
  update SUMHED to import it, as planned in the inventory. Retain existing
  COMMON includes. Use explicit argument declarations; add `intent` only after
  checking mutations and aliasing. Preserve explicit-shape and legacy
  argument behavior. Acceptance: all callers use the checked definition, a
  disposable incompatible-call example is rejected by the compiler, the
  focused SUMHED screen-output check passes and corrected/immediate
  comparisons show no new differences. Record the small set of conventions
  reused below, including module procedure naming for SP10.

  Result, 19 November 2026: ISTFNB is in ISTFNB_MOD (`base/istfnb_mod.f90`,
  added to all 24 manifests before `base/istfnb.f90`). Its argument is
  `intent(in)`, since the function only reads it; the body is otherwise
  unchanged. `base/istfnb.f90` is now the external wrapper and SUMHED, the
  only internal caller, imports the module function. The full suite passes
  **24/24** against corrected `d31a9ff0` and **24/24** against immediate
  `0cf347e4` (Windows; reference runs built with each commit's own sources).
  `tests/parity/check_istfnb_pilot.py` passes for all 24 variants: SUMHED's
  screen output for seven titles and with screen output off, and ISTFNB on
  all 87,381 strings of length 0–8 against VERIFY, are byte-identical to
  `0cf347e4`, with the CR and metric header branches exercised; the module
  and wrapper agree on every string. A planted mutation (tab treated as
  blank) is detected. An INTEGER argument to the module function is rejected
  by the compiler (`Type mismatch in argument 'string'`), while the same call
  to the legacy external still compiles. The inventory test now asserts this
  shape. The original-F77 comparison was not rerun; the change touches no
  model arithmetic and the corrected reference already carries that
  relationship. Coverage limit: the index lists SUMHED's call against both
  definitions, because its call resolution does not follow USE.

  Conventions for later batches:

  1. A module lives in `<name>_mod.f90` as module `<NAME>_MOD`, with a basename
     unique in the tree. Add it to every manifest that selects a consumer,
     immediately before the file it came from.
  2. Modules use `implicit none`, `private` by default and an explicit
     `public ::` list. Move procedure bodies verbatim, including comments,
     labels and layout; add `intent` only after checking writes and aliasing.
  3. Callers write `use <NAME>_MOD, only: <NAME>` before `implicit none` and
     remove their own type declaration of that name.
  4. A procedure that may have external users keeps its legacy file as a
     wrapper with the same name, result, arguments and implicit-interface ABI,
     importing the module procedure as `<NAME>_CHECKED`. Wrappers stay until
     MOD09 accounts for their consumers.
  5. Each batch adds a compiler control (a wrong call rejected) and, for paths
     the suite does not compare, a focused check against a pinned pre-change
     commit, and updates the inventory test.
  6. For SP10/SP11, each implementation of a colliding family becomes a module
     procedure `<NAME>_<XX>` (variant) or `<NAME>_<FAMILY>` (a file several
     variants share, as in `vbase/htgf_ls.f90`), in module `<NAME>_<XX>_MOD`
     and file `<name>_<xx>_mod.f90` next to its source. ENTRY points are renamed
     the same way. The dispatcher keeps the original external name and
     interface. SP02 confirms or adjusts these names before the first batch.

## Phase 4. Inventories and verification support

- [x] **SP01 — Configuration inventory.**
  Classify every compile-time variant input at the current HEAD as a storage
  dimension, active extent, identity test, initializer (BLOCK DATA or DATA),
  link-time selection (manifest-only files, stubs, alternate implementations)
  or per-variant include (`PRGPRM`, `FMBIOGRP`, `DGCONS_ENTRY`). Include
  `VARIANTCD`/`LMETRICVAR` inside `parameter` expressions, the `DATA` repeat
  counts, the PUTSTD/GETSTD extents and the API arrays. Build this as a report
  from `tests/parity/module_inventory.py`, which already indexes PRGPRM views,
  DATA/SAVE locals and BLOCK DATA units, rather than as a separate tool.
  Acceptance: every site classified, and totals reconciled with the audit
  appendix.

  Result, 19 November 2026: `module_inventory.py --configuration` (summary;
  `--detail` for every site). All 4,729 statements outside `PRGPRM` that name
  a variant input have one kind and a use: 2,059 active extents, 1,374
  identity tests, 978 storage dimensions and 318 initializers. Seven `PRGPRM`
  values differ by variant; `NSPSPE` and `MXFRCDS`, not in the audit, are
  extents like `MAXSP`. The report also lists the three per-variant includes,
  87 BLOCK DATA units under 10 names, the link-time selection groups and the
  restart (MAXSP 210, MAXPLT 12, MAXTRE 4) and API sites. Totals reconcile
  with the appendix once its 24 `PRGPRM` files are added back: `VARIANTCD`
  932 lines in 60 files, `LMETRICVAR` 402 in 86 and `VARACD` 589 in 123
  exactly, `do …,MAXSP` 974 lines in 310 files (audit 972) and DATA using
  MAXSP 316 statements (audit 309 lines). Details are in
  [MODULE_INVENTORY.md](MODULE_INVENTORY.md); the inventory tests check that
  every site has a kind and pin the six files whose parameter expressions
  SP04 must convert.

- [x] **SP02 — Name-collision inventory.**
  For each of the 211 colliding names, list the implementations, consuming
  variants, ENTRY points, argument lists, SAVE/DATA locals and callers.
  Compare signatures across the implementations of a family; a dispatcher
  needs one interface, so record every mismatch. Confirm the six apparent
  same-variant duplicates. Propose implementation names: `NAME_xx`, or
  `NAME_family` for files several variants share, as in `vbase/htgf_ls.f90`.
  Produce it as a collisions report from the existing inventory index, which
  already records each definition's variants, signature and ENTRY group.
  Acceptance: a family table with an ordered batch list (leaf routines first)
  and mismatches recorded.

  Result, 19 November 2026: `module_inventory.py --collisions`. 211 names
  with 746 extra definitions and 957 implementations, as the audit
  estimated; per task SP10 72 names, SP11 22, SP08 84, SP09 30, SP12 3. None
  of the six apparent same-variant duplicates is real: all are explicit
  `interface` bodies. The batch order is leaf-first over the collision call
  graph, which has no cycles. 41 names have signature mismatches (29 argument
  count, 8 rank, 4 type), among them BALMOD, DUBSCR, HTCALC, SMHTGF and ON's
  NATCRS; each is listed in the inventory with the variants on each side.
  Proposed names follow MOD07's convention, except that NVEL already defines
  `FORMCL_BM` and five similar names, so those FVS implementations fall back
  to `FORMCL_FVS_XX`. 622 implementations keep SAVE/DATA locals. The
  inventory tests check that names are unique and new, that no variant
  defines a name twice, and that every dependency sits at a lower level.

- [x] **SP03 — Make the harness ready for a combined program.**
  Make the smallest extension to `check_suite.py` that can run any
  `tests/FVSxx` deck against a program in a chosen default configuration. Add
  a poisoned-storage mode: build with storage dimensions larger than the
  active extents, fill the inactive tail at run time with signalling NaNs and
  integer sentinels, and run with the existing traps. Do not rely on
  `-finit-*` flags (bugs 58 and 63). Acceptance: a planted output change is
  detected, and a planted read of an inactive species slot traps.

  Result, 19 November 2026: `check_suite.py --program TEMPLATE` runs a
  variant's decks against the command the template names (`{variant}`
  substituted), building its first word and pointing the test makefile at
  it; the template enters the run key. Until SP15/SP16 provide a combined
  target the program must be one of the `FVSxx` programs. Planted change:
  IE's decks run on the KT program fail 43 of 43 files against corrected IE.
  `--poison-storage` uses `tests/parity/poison_storage.py`: it raises the
  candidate's `PRGPRM` storage sizes to MAXSP 108, MAXTRE 6000 and MAXPLT 500,
  generates one POISON_INACTIVE routine per variant from the inventory's
  COMMON layouts (signalling NaN, `-HUGE` or `ACHAR(127)` in every tail; 20
  logical and derived-extent arrays are listed as not poisoned for IE) and
  calls it after GRINIT in the three INITRE sources.
  `check_poison_storage.py` passes 5/5 on a planted fixture: storage is
  raised once per size, unpoisonable arrays are reported, active-extent code
  gives the unpoisoned output, a planted real read of an inactive species slot
  stops with a floating-point exception, and a planted integer read changes
  the output. Real variants cannot use the mode until SP05/SP06: IE's
  generated routine compiles against its real includes, but 74 MAXSP-shaped
  DATA statements in 17 files fail, which is SP05's DATA list for IE.
  `--with-new-decks` (added for SP19) runs the working tree's test folders on
  the references too.

  Follow-up, 30 November 2026: the runner records each FVS invocation's
  exit status and rejects crashes or missing statuses before comparing files.
  Its new cache format forces fresh runs. The status controls cover a
  crash after writing the expected output, an ordinary nonzero exit and
  a recipe that never runs the model. On macOS, the current decks and exit
  statuses match for all 24 variants against both corrected `513a51c5`
  and immediate `eab2aee3`. All 22 U.S. variants also match the original F77
  reference, with the documented keyword-input differences in BC and ON.

- [x] **SP19 — Canadian readiness** (moved from the end of the one-program
  phase).
  Depends on SP03. BC and ON have three standard decks between them
  (StandStructure, YSM-SkyRanch, Hardwood) and no pristine-original
  simulation parity, so most batches would otherwise verify them weakly.
  First add focused BC/ON decks for the paths later batches change and the
  standard decks miss: stop/restart with byte-identical `.stop` files,
  multi-stand runs, BC mistletoe, the Canadian fire and snag reports, Canadian
  volume (including VOLEQNUM and MCDEFECT), CRNMULT, and a stand near ON's
  6,000-tree limit. Record their outputs from the current corrected source.
  Then make one separate correctness pass for the Canadian defects that would
  make batch comparisons unreliable: 44 (CRNMULT's unset species index and
  out-of-bounds writes), 47 (undefined equation codes after an invalid
  VOLEQNUM), 28 (biocontrol diagnostic type mismatch, wrong activity code and
  unassigned IPRMPT) and 22 (the thirteen remaining split FORMATs the
  free-form conversion broke). Each repair follows the usual bug-fix rules
  and is recorded in FOUND_BUGS. Re-pin the corrected reference once, after
  the whole pass. Acceptance: the new decks are repeatable across builds and
  under poisoned storage, the four repairs are verified individually, the
  U.S. variants are unchanged, and the corrected reference is re-pinned.
  The deterministic Canadian defects listed in the bug table stay frozen.

  Result, 19 November 2026: eight decks were added to
  the BC and ON test makefiles: `BCRestart`, `ONRestart`, `ONFocused` (two
  stands; fire, fuel, snag, down-wood, carbon, burn and mortality reports;
  MCDEFECT; VOLEQNUM), `ONLimit` (5,828 tree records against ON's 6,000),
  `BCVolume`, and one deck per model repair: `BCVoleqnumInvalid` (47),
  `BCBiocontrol` (28) and `ONCrnmult` (44). BC multi-stand runs and BC
  mistletoe were already covered by YSM-SkyRanch. The restart decks found
  that BC and ON restarted projections diverge from the straight run,
  deterministically; this is recorded as bug 70 and left frozen. Bugs 22,
  28, 44 and 47 are repaired and recorded in FOUND_BUGS.
  `check_canadian_repairs.py` verifies each one individually: the 13 FORMATs
  print as their F77 originals (all 13 differed before), and on built
  programs the equation table, the DMBCI echo, DMBCA's application and
  CRNMULT's species all behave as intended; all four deck checks fail on a
  pre-repair build. `check_suite.py --reference corrected --with-new-decks`
  then ran the new decks on the corrected, immediate (`f17ff270`) and
  working-tree builds. The 22 U.S. variants match both references (22/22).
  For BC and ON, every difference is attributable to a repair: the three
  repair decks' outputs, BC's suite status (the bug 28 stop), and bug 22's
  apostrophe in the snag-list and mortality-report headers of StandStructure
  and ONFocused. Every other new deck, restart files included, is
  identical across the three builds. Poisoned-storage repeatability waits for
  SP05/SP06, since real variants cannot build in that mode yet. Two build
  defects found on the way are repaired: bug 69 (serial `-j` builds on
  Windows) and bug 71 (the build helper failing when Windows briefly locks a
  fresh object). The pass was committed as `513a51c5` and pinned as the
  corrected reference (NVEL `2503c0de` unchanged) in
  `tests/parity/prepare_builds.py` and the parity guidance.

## Phase 5. Runtime configuration (still 24 programs)

- [x] **SP04 — Make variant identity a runtime value** (supersedes MOD16).
  Depends on SP19. Add a configuration owner module, set before anything
  reads it: earlier than GRINIT and earlier than `filopn`, which already reads
  `LMETRICVAR`. Initially each program copies its `PRGPRM` constants into it,
  including the metric flag, which becomes a runtime value for BC and ON.
  Convert the `VARIANTCD` and `LMETRICVAR` uses inside `parameter`
  expressions to runtime values; at the time of writing these are in
  `vbase/dgf.f90`, `estb/esaddt.f90`, `estb/esfltr.f90`,
  `fire/base/fmcba.f90`, `fire/base/fmsnft.f90` and `vbase/crown_pn.f90`.
  Reconcile `VARACD` with the new owner without changing anything printed or
  stored. The `METRIC` unit-system selector the inventory assigned to MOD16
  moves to this owner. Acceptance: no constant-expression use of `VARIANTCD`
  remains, and all suites are identical.

  *MOD16* (move configuration and constants into per-variant modules) is
  retired by this task. Its requirement survives: routines that may run
  before GRINIT must read identity from the configuration owner, never from
  runtime `VARACD`.

  Result, 20 November 2026: the owner is VARCFG_MOD (`base/varcfg_mod.f90`,
  added to all 24 manifests after `PRGPRM`). It includes the variant's
  `PRGPRM` and holds `CFG_VARIANTCD` and `CFG_LMETRICVAR`, initialized from
  `VARIANTCD` and `LMETRICVAR` when the program is loaded, so they are set
  before GRINIT, `filopn` and the library entry points. The inventory's
  list of six files was incomplete: there were 11 `VARIANTCD` and 5
  `LMETRICVAR` parameter statements in nine files, the extra three being
  `base/evldx.f90` (the BC/ON SPMCDBH, DBHDIST and SUMSTAT limits),
  `base/stats.f90` (`NSTAT`) and `dbsqlite/dbsin.f90` (`KWUSED`). Each
  became a local variable assigned from the owner at its routine's first
  executable statement; the dependent constants `KRWGS`, `KWO` (DGFPAC) and
  `KHWEL` (DGFTU) moved with it. Two uses were constant contexts: ESADDT's
  `case (IDF)` is now `case default` testing `ISP(I).eq.IDF` (3 or 5,
  disjoint from the other case values), and FMSNFT's
  `case (IPINE1:IPINE2)` is the equivalent inclusive range test. FMCBA,
  CROWN and DBSIN have ENTRY points; none of them reads a converted value,
  so the assignment at the top of the main entry suffices. The
  configuration report now has no `VARIANTCD`/`LMETRICVAR` parameter
  expression (4,715 sites; 1,360 identity tests), and the inventory test
  asserts that set is empty.

  The full suite passes **24/24** against corrected `513a51c5` and **24/24**
  against immediate `b7431731` (Windows, Rtools 4.5 gfortran 14.3.0; fresh
  cache). The source-list check, the inventory tests and
  `check_build_support.py` pass, and `git diff --check` is clean. The
  original-F77 comparison was not rerun: no arithmetic changed. Coverage
  limit: the suite does not report which of the edited branches its decks
  reach (ESADDT's add-trees output and FMSNFT's SN/CS forest-type path in
  particular); their equivalence rests on the review above.

  Two items are deferred rather than done. The METRIC selector `LMTRIC`
  is COMMON storage initialized only by the `rd/rdblk1bc.f90` BLOCK DATA;
  moving it now would mean a second copy or an early BLOCK DATA change, so
  it moves with SP07's conversion of that unit. `VARACD` is unchanged:
  GRINIT still sets it from `VARIANTCD`, which equals `CFG_VARIANTCD`, so
  nothing printed or stored differs, and moving it is COMMON-ownership work
  for MOD23.

- [x] **SP05 — Separate species storage from the active species count.**
  Introduce the active count, defaulting to the variant's native `MAXSP`. Move
  loop bounds, array sections, restart extents and API extents to it, in
  batches by subsystem. Remove the `DATA` repeat counts tied to `MAXSP` (bug 4
  applies to `MISINT`). Acceptance per batch: identical results when storage
  equals the active count, and identical results under poisoned storage with
  `MAXSP` = 108.

  Result, 20 November 2026: each `PRGPRM` gains `MAXSP_NATIVE`, the
  variant's own species count, with the same literal as `MAXSP` (the
  inventory test checks they agree). `MAXSP` now means storage only. The
  active count is `CFG_MAXSP` in VARCFG_MOD, `protected` and initialized
  from `MAXSP_NATIVE`. All 1,735 active-extent statements were moved:
  1,674 substitutions (loop bounds, bound checks, sections, print and
  "last species" uses, the root-disease `3*MAXSP` caps, the API's
  `fvsDimSizes` result), plus 48 restart transfers of species-leading arrays,
  which now go through the new PUTGETSP_MOD (`pg/putgetsp_mod.f90`). Its
  helpers move the first `CFG_MAXSP` words of each column in the old order,
  so the word stream is unchanged when storage equals the active count. The
  remaining 13 stay on storage deliberately: SSTGHP's own dummy `MAXSP`, the
  STATS EQUIVALENCE offsets, the metric FMSOUT allocations, FMSCUT's
  leading dimension and NVEL's local `MAXSP` in `r8init.f90`.

  `DATA` statements: implied-do bounds and native-length lists now use
  `MAXSP_NATIVE` (177 statements). A further 1,187 objects naming a whole
  `MAXSP`-shaped array with a native-length value list became the constant
  section `X(1:MAXSP_NATIVE)` (`:` elsewhere), which keeps element order;
  these were invisible to the inventory because they never name `MAXSP`.
  They include the three `FMBIOGRP` includes and the CA/OC/WS `MISINT`
  blocks, which stay `DATA` as bug 4 requires. Storage-wide fills
  (`X/MAXSP*v/`, 139 statements) are kept, since they give the same active
  values at any storage size. `NOFSPE/MAXSP/` in the four `estab` copies,
  a species count, became `MAXSP_NATIVE`; SP07's routines can make it
  `CFG_MAXSP`.

  The poisoned runs found storage dependencies that never name `MAXSP`:
  - `NOFSPE` above.
  - COMP's sort and percentile over all `3*MAXSP` work entries, now
    `3*CFG_MAXSP`.
  - The economics restart's harvest lists, whose capacity `MAX_HARVESTS` is
    derived from `MAXSP`. ECNPUT and ECNGET now transfer the same formula on
    `CFG_MAXSP`. Nothing checks that capacity at run time, before or after.
  - BC's local coefficient types (`BCPLOT.f90`, `becset`, `crown`, `htgf`),
    whose components are now sized `MAXSP_NATIVE`. Native coefficient
    tables, not shared storage. VARPUT and VARGET copy them through native
    sections.

  A scope-aware scan for whole-array uses of `MAXSP`-shaped arrays then
  sectioned 118 statements to `(1:CFG_MAXSP)`:
  - the keyword readers (`READCORD`-style `read ... COR2`, `JSP`), which
    would otherwise read storage-many values;
  - the IE/EM `RCON`, DGDRIV, BADIST and SDICAL reports;
  - debug listings;
  - the climate establishment sums.
  In both species-attribute API routines, `attr` and their whole-array
  copies are now `CFG_MAXSP`-sized, so a caller's buffer sized from
  `fvsDimSizes` is never overrun. Its 55 whole-array scalar fills only write
  the inactive tail and are left.

  `check_suite.py --poison-storage` now takes optional sizes;
  `--poison-storage MAXSP` raises only MAXSP (to 108), and leaves
  `MAXSP_NATIVE`, and so `CFG_MAXSP`, native. The full suite passes **24/24**
  against corrected `513a51c5` and **24/24** against immediate `fd83cfd6`,
  both normally and under MAXSP-only poisoned storage. Every output matched,
  restart files byte for byte included. NE is natively 108, so poisoning
  does not exercise it. The inventory tests, `check_poison_storage.py`,
  `check_build_support.py` and `git diff --check` pass. The configuration
  report now has no MAXSP restart or API flags.

  Coverage limits and decisions:
  - The work was verified as one change set, not per subsystem. A
    substitution leaves normal-mode results unchanged by construction, and
    the poisoned run cannot pass until every subsystem is converted, so
    per-batch poisoned runs could not show progress.
  - Poisoning covers COMMON arrays in includes only. Local and SAVE arrays,
    logical arrays and derived extents (370 listed) are not poisoned.
  - The 611 whole-array call arguments were not reviewed one by one. Those
    the decks reach are covered by the poisoned run.
  - Debug-only paths and the API species routines are not run by the suite.
    Their changes rest on the scan and review.
  - The `MXSP1 = MAXSP + 1` totals slots in DBSFMMORT and FMFOUT stay
    storage-relative. Their reports skip zero rows and passed poisoned.
  - `NSPSPE` and `MXFRCDS`, extents like `MAXSP` (SP01), retain their
    native sizes in every current mode. SP14a owns their conversion.
  - The METRIC selector (`LMTRIC`) remains deferred to SP07, as recorded
    under SP04.

  One environment fault occurred and was repaired by the user's choice:
  Rtools' `gfortran.exe` disappeared mid-run (14:19). Defender showed no
  detection. It was restored by copying the prefixed driver in the same
  folder (same GNU Fortran 14.3.0, so the suite cache stayed valid).

  Follow-up, 30 November 2026: the two standalone checks affected by the
  new configuration dependency now build `VARCFG_MOD` from the selected
  manifest. STKVAL passes 60 cases for each of the 24 variants, and the
  SQLite transaction check passes all six cases.

- [x] **SP06 — Do the same for trees and plots.**
  Give `MAXTRE` an active limit, including the `IREC2..MAXTRE` dead-record
  region, compression thresholds and API limits. Treat `MAXPLT` the same way.
  Storage is sized for the largest configuration: 6,000 trees (ON) and 500
  plots. Acceptance: identical results and byte-identical `.stop` files under
  both modes, including the SP19 deck near ON's tree limit and decks near the
  3,000 and 4,000 limits.

  Result, 29 November 2026 (macOS arm64, Homebrew GNU Fortran 15.2.0): each
  `PRGPRM` gains `MAXTRE_NATIVE` and `MAXPLT_NATIVE`, with the same literals
  as `MAXTRE` and `MAXPLT` (the inventory test checks they agree). `MAXTRE`,
  `MAXTP1` and `MAXPLT` now mean storage only. The active limits are
  `CFG_MAXTRE`, `CFG_MAXTP1` (always `CFG_MAXTRE+1`, IREC2's "no dead
  records" value) and `CFG_MAXPLT` in VARCFG_MOD, `protected` and
  initialized from the native values.

  Of the 298 tree and plot active-extent statements, 287 were moved:
  - loops over records and plots, and the dead-record region
    `IREC2..CFG_MAXTRE` with its starting value;
  - bound checks, the tripling limit (`CFG_MAXTRE/3`), ESNUTR's room checks
    (70% of the limit, and room for sprouts), ESTUMP's stump cap and
    RDESCP's establishment limit;
  - the COMPRESS keyword's default target, the root-disease `IRINIT` default,
    EVLDX's loop over cut records and FMSADD's initial snag pass;
  - restart counts: PHT and the plot arrays in PUTSTD/GETSTD, and the fire,
    root-disease, mistletoe and VARPUT/VARGET transfers;
  - the API's `fvsDimSizes` results and tree-count checks.

  ESNUTR's compression target `NCLAS` (40% of the limit) was a parameter on
  `MAXTRE` in `estb` and `strp`; it is now assigned from `CFG_MAXTRE` at
  entry (IELimit's COMPRESS to 1,200 shows the same value). Restart
  transfers that moved a run of words through a `(MAXTRE,...)` array,
  CROWNWC's six columns (two more of the 298) and the economics extension's
  four log arrays, now go through the new PUTGETTR_MOD (`pg/putgettr_mod.f90`). It moves the same
  words as the native layout, column by column on `CFG_MAXTRE`, at any
  storage size. Which words the economics transfer moves is itself wrong;
  that is bug 72, kept as it was.

  Nine statements stay on storage deliberately: the SSTAGE helpers'
  dimension dummies with their six call arguments, and the STATS
  EQUIVALENCE offsets. A scope-aware scan for whole-array uses of tree- and
  plot-shaped arrays found 12 scalar fills (left: they only write the
  inactive tail), CMRANG's indexed argument and no whole-array I/O,
  reduction or expression. The configuration report now has 2,477 sites, no
  MAXPLT restart or API flags, and MAXTRE restart flags only on RDTREE's
  storage declaration. The inventory test pins the nine.

  New decks (outputs recorded by running them on both references):
  - `IELimit`: stand IELIM1 has 2,945 records against IE's 3,000; a
    regeneration tally above 70% of the limit compresses it to 1,200
    classes. IELIM2 has 1,092 live records, between one third of the active
    limit and one third of the largest storage, where tripling would start if
    the storage size were used. IELIM1 is also stopped and restarted with
    the fire and economics extensions.
  - `BCLimit`: BCLIM1 has 3,920 records against 4,000; aspen sprouts after
    a partial thinning compress it to 2,880 and 2,800. BCLIM2 has 1,650 live
    records (BC's tripling window). BCLIM1 is also stopped and restarted.
  - `ONLimit` now also stops and restarts its 5,828-record stand.

  Verification:
  - The full suite with `--with-new-decks` passes **24/24** against
    corrected `513a51c5` and **24/24** against immediate `91bcf632`.
  - Under poisoned storage with all three sizes raised (MAXSP 108, MAXTRE
    6,000, MAXPLT 500), 23 variants match both references in every file,
    restart files byte for byte included. ON differs only in its two
    fire-model restart files, `ONRestart.stop` and the new
    `ONLimitRestart.stop`, 16 bytes each: TFALL for two of the four ON
    species that LS's fire initialization never assigns (bug 73, an
    undefined local read that depends on memory layout). With those two
    locals zeroed in a disposable copy, ON's poisoned run matched both
    references in all 27 files, both runs repeated. This is the one
    exception to the acceptance, and it is not an SP06 change.
  - Negative controls, in disposable copies: unconverted HEAD with the new
    decks under MAXTRE/MAXPLT poisoning fails IE, BC and ON (IE hangs in a
    climate restart; ON's restart files grow because plot arrays are written
    at storage size). With only the 70% room check, the tripling limit and
    BC's sprout check put back, IE fails in its 8 IELimit outputs alone. With
    only BC's sprout check put back, BC fails in its 6 BCLimit outputs alone.
    Existing decks do not catch the IE thresholds or the BC sprout check.
  - The inventory tests, `check_poison_storage.py` (5/5) and
    `check_build_support.py` pass. `git diff --check` reports only the CR
    line endings of the three CRLF test makefiles, as SP19's commit did.

  Two macOS problems in `check_poison_storage.py` (SP03 was verified on
  Windows) were repaired: its module directories and programs had the same
  names, and Apple silicon reports a floating-point trap as SIGILL rather
  than SIGFPE. Its inventory test now reads the PRGPRM files the manifests
  select, so stale copies in build directories are ignored.

  Coverage limits and decisions:
  - ON's tree storage and NE's species storage are already the largest, so
    poisoning does not exercise them. Only TT, BC and ON have plot storage
    raised.
  - As in SP05, poisoning covers COMMON arrays in includes only, and
    restarted runs are not re-poisoned. The API tree routines and debug
    paths are not run by the suite.
  - The original-F77 comparison was not rerun: no arithmetic changed, and
    original BC/ON stop at keyword input (bug 5).
  - Verified on macOS only; Windows was not rerun for this task.

- [x] **SP07 — Convert BLOCK DATA to initialization routines.**
  Turn each per-variant BLOCK DATA into a uniquely named routine that assigns
  the same values, run once per process at the point where BLOCK DATA values
  took effect. Keep their process lifetime: some values are changed during a
  run without being reset per stand. Shared BLOCK DATA (e.g.
  `base/keywds.f90`, `dbsqlite/dbsblkd.f90`) may remain. Acceptance: a COMMON
  memory image taken right after initialization matches the old one byte for
  byte (shadow recipe), and multi-stand decks are identical.

  Result, 29 November 2026 (macOS arm64, Homebrew GNU Fortran 15.2.0): the 82
  per-variant BLOCK DATA units are now subroutines with the names SP02
  proposed: `BLKDAT_xx` (24), `FMCBLK_xx` (21; `FMCBLK_BASE` serves BC, IE
  and KT, `FMCBLK_CA` CA and OC), `CUBRDS_xx` (20; `CUBRDS_CA` serves CA and
  OC, `CUBRDS_WC` OP, PN and WC), `RDBLK1_xx` (15), and `ESBLKD_ESTB` and
  `ESBLKD_STRP`. Their 1,270 DATA statements, and the DATA statement in each
  of the three `FMBIOGRP` includes that `FMCBLK_BASE` includes, became
  assignments of the same values:
  - a scalar, an element, or a list that is one repeat item:
    `X = v` (`data COR2 /MAXSP*1./` became `COR2 = 1.`);
  - other lists: an array constructor with the declared type, so each value
    is converted as DATA converted it (`XMIN(1:MAXSP_NATIVE) = [real :: ...]`),
    wrapped in `reshape(..., shape(X))` for higher ranks; repeat counts became
    `spread(v,1,n)`;
  - the 476 implied-do lists, all in array element order, became the
    equivalent sections (`((OCURHT(I,J),I=1,16),J=1,2)` is `OCURHT(1:16,1:2)`).

  Value lists keep their line layout. Thirteen lines that `spread` pushed past
  132 characters were re-broken between items, and 49 implied-do index
  declarations left unused were removed. Each unit now begins with a
  two-line note naming the BLOCK DATA it replaces.

  How they run: each variant's `blkdat.f90` defines `BLKINIT` (bound to the
  name `fvsBlockDataInit`), which calls that variant's four or five
  initializers once per process. The new `base/blkinit.c`, in every
  manifest, calls it from a load-time constructor. BLOCK DATA values were in
  place when an FVS program or shared library was loaded, and any exported
  routine (the FVS API, the NVEL volume entries, GENRPT) can be a caller's
  first, so load time is the only point that matches. Nothing resets the
  values per stand. The file uses the GCC/Clang constructor attribute and
  stops any other C compiler with `#error`; MSVC was never verified. The
  CMake recipe builds it into the variant's Fortran library, not the separate
  FFE C library, so the constructor loads with the routines it calls.
  `BLKINIT` is one colliding name per variant until SP15 selects the list by
  configured variant; the collision report now has 207 names (the five BLOCK
  DATA families are gone). KEYWDS, DBSBLKD, SVBLKD, SETGLBLCNTL and BC's
  DMBLKD, each a single copy, remain BLOCK DATA.

  Verification:
  - New `tests/parity/check_block_data_init.py`. For all 24 variants it
    links a dumper in place of MAIN that writes every member of every COMMON
    block in the variant's includes. The pre-SP07 (`89f36161`) and new images
    match byte for byte: 1,297 to 1,732 members, 5.3 to 9.4 MB per variant. A
    C driver loads each shared library and, as its first call, reads every
    species' codes through `fvsSpeciesCodeC`; the old and new libraries agree.
    A planted change to one `XMIN` value in IE's BLKDAT is reported as that
    one member.
  - The full suite with `--with-new-decks` passes **24/24** against
    corrected `513a51c5` and **24/24** against immediate `89f36161`,
    multi-stand decks included. With all three storage sizes poisoned, 23
    match both; ON differs only in the two bug 73 restart files, at the same
    offsets as in SP06.
  - CMake (4.4.3, Apple clang for C): an IE build through the recipe puts
    `blkinit.c` in `libFVS_ie`, and its program reproduces all 50 outputs of
    IE's decks from the Make build.
  - The inventory tests pass, with a new SP07 test: only the five shared
    BLOCK DATA units remain, each variant's BLKINIT calls exactly the
    initializers its manifest selects, and none of them has DATA left.
    `check_focused_bugs.py`, `check_nvel_parsing.py --component natcrs`,
    `check_canadian_repairs.py`, `check_poison_storage.py` and
    `check_build_support.py` pass. `git diff --check` reports only the CR
    endings of the four lines added to the CRLF part of `bin/CMakeLists.txt`.

  Decisions and findings:
  - `LMTRIC`, the METRIC selector SP04 deferred here, stays where it is.
    RDINIT sets it from `VARACD` for every stand and the root-disease restart
    saves and restores it, so it is root-disease state, not a configuration
    value; its BLOCK DATA value only matters before RDINIT runs. The
    inventory now lists METRIC with the root-disease blocks.
  - The MISINT tables (bug 4) are local DATA in ordinary routines, not BLOCK
    DATA, and are untouched.
  - Two test tools broken by earlier edits are repaired.
    `check_nvel_parsing.py` read species codes with a `data JSP /` pattern
    that SP05's sections no longer matched; it now reads the assignments, and
    its 249 FIA and 226 alpha codes equal the pre-SP05 extraction.
    `check_canadian_repairs.py` found its 13 FORMATs by line numbers that the
    `use` lines added in SP04–SP06 had shifted; it now takes the nearest
    FORMAT with the label.
  - Coverage limits: the image check covers COMMON declared in includes (no
    BLOCK DATA declared COMMON inline) at program start; the library check
    reads only BLKDAT's species codes. Windows and MSVC were not verified.

## Phase 6. Checked interfaces and per-variant dispatch (still 24 programs)

Each task here is a family to expand into small named batches from MOD03 and
SP02, ordered by actual dependencies. MOD08 and MOD09 must precede any batch
that encounters their contracts. SP05–SP07 provide the active extents and
initializers that these batches use. Apply SP14a when a batch needs to compile
several native implementations against the same configuration.

- [x] **MOD08 — Handle ENTRY groups and procedure arguments.**
  Depends on MOD07. Review one coupled ENTRY group or callback family at a
  time. Decide whether it can move intact into a module or needs a carefully
  separated implementation. Preserve shared locals, saved state,
  entry-specific arguments and alternate call paths. Define checked interfaces
  for passed procedures and callbacks (RANN, ESRANN, SVRANN; BACHLO's RANGEN).
  ENTRY groups inside an equation or fire family are handled within that
  family's MOD12/SP10 or SP11 batch, and their ENTRY points are renamed with
  it. Acceptance: each migrated entry and callback has a checked contract,
  with focused invocation-order coverage; unresolved legacy defects remain
  separate blocked batches. Eliminating all ENTRY statements is not a
  prerequisite.

  Batches, expanded 29 November 2026:
  - **MOD08a**, the callback family: BACHLO and the three generators passed
    to it (RANN, ESRANN and SVRANN with their ENTRY points). Done.
  - Every other ENTRY group moves with the batch that migrates its family.
    `module_inventory.py --entries` names that batch and the group's
    treatment; the batch follows the method in
    [the inventory](MODULE_INVENTORY.md) and owes the same invocation-order
    check. Three groups are blocked until a bug is fixed: EVTACT (bug 74),
    ON's VARVOL (bug 75) and EXBM (bug 13).

  Result, 29 November 2026 (macOS arm64, Homebrew GNU Fortran 15.2.0).

  *Review.* The new `--entries` report covers all 148 procedures with ENTRY
  statements (366 ENTRY points). It follows each entry's fall-through and
  branches statement by statement:
  - 69 groups are coupled (entries run each other's code or share SAVE/DATA
    locals) and must move intact;
  - 78 are independent, but move intact too, which keeps their bodies
    verbatim;
  - none needs a separated implementation, since ENTRY is valid in a module
    procedure and each name gets its own explicit interface;
  - SP08–SP12 own 107 groups, MOD12 4, MOD13 15, MOD11 7, MOD09 2 and MOD14's
    stub-only extensions 7; NVEL's 3 are preserved.

  Six groups named a dummy argument on a path from an entry that does not
  receive it, and each was reviewed:
  - EVTACT: new **bug 74**. ALSOTRY's EVALSO jumps into EVTHEN's code and
    reads `LKECHO`. An IF/THEN/ALSOTRY/ENDIF deck stops IE with a
    segmentation fault, and the same deck without ALSOTRY completes.
  - ON's VARVOL: new **bug 75**. With volume method 5, OCFVOL and OBFVOL
    pass GVRVOL the flag they do not receive. It is latent: GVRVOL only reads
    the flags in dead stores, which `-O2` removes, and a method-5 ON run
    completes with changed volumes.
  - EXBM: bug 13.
  - SSTAGE and FMCWD: guarded by FMFLAG and LPAIR, which only the receiving
    entry sets.
  - SO's SNGCOE: its reads need FFE activities that cannot exist when it is
    called.

  Separately, EXMIST's stub MSCHPUT and MSCHGET name `CBUFF(1)` in dead
  code, which makes their CBUFF a dummy function; SP08 must correct that
  declaration. The decisions are recorded in the indexer's `ENTRY_REVIEWS`.
  The only procedure arguments in the source are the 98 sites passing RANN
  (80), SVRANN (11) or ESRANN (7) to BACHLO.

  *MOD08a.* The three generator groups moved intact, with their ENTRY points
  and comments, into RANN_MOD (`base/rann_mod.f90`), ESRANN_MOD
  (`estb/esrann_mod.f90`) and SVRANN_MOD (`base/svrann_mod.f90`). BACHLO
  moved into BACHLO_MOD (`base/bachlo_mod.f90`), whose abstract interface
  UNIFORM_DRAW (one default REAL, `intent(out)`) types the RANGEN dummy.
  Intents follow each dummy's use:
  - `SEL` is `out`, `LSET` `in` and `SEED` `inout`;
  - BACHLO's `XBAR` and `STDEV` are `in`;
  - `PASSS0` has none, since RANNGET writes it and RANNPUT reads it.

  The legacy files now hold eleven external wrappers, one per name, each
  importing `<NAME>_CHECKED`. The four modules are in all 24 manifests,
  before their sources. The 101 calling scopes in 82 files import exactly
  the names they use, and their own `external` and `real :: BACHLO`
  declarations were removed. Seven files that declared these names without
  using them lost those declarations too: the three ESUCKR copies, BM and SO
  SMHTGF, WS DGBND and a routine in `vbase/dgf.f90`. ESRANN's ending `end`
  became `end subroutine ESRANN`, as a module procedure requires.

  Verification:
  - The full suite with `--with-new-decks` passes **24/24** against
    corrected `513a51c5` and **24/24** against immediate `ae45f35a`, restart
    files included.
  - New `tests/parity/check_rng_callbacks.py` passes 6/6. Its fixed order
    covers reseeding with odd and even seeds, restarting from the stored
    seed, 20,000 interleaved draws per stream, saving and restoring state,
    and 10,000 BACHLO calls per generator, zero and negative deviations
    included. The frozen `ae45f35a` sources, the module procedures and the
    wrappers print the same 3,482,554 bytes. The module interfaces reject an
    INTEGER draw, a REAL argument to RANNGET, a constant RANSED seed, and
    RANSED or RANNGET passed to BACHLO; the legacy externals accept all five.
    Planted changes to the even-seed rule and to the RANNPUT wrapper are
    both reported.
  - Make, in a scratch copy: a no-op rebuild compiles nothing. An
    implementation-only edit to BACHLO_MOD recompiles only it. An interface
    edit recompiles the module and exactly its 13 IE consumers.
  - CMake (4.4.3): an IE build through the recipe compiles the four modules
    ahead of their consumers, and its program reproduces all 50 outputs of
    IE's decks from the Make build.
  - The source-list check and the inventory tests pass. Two inventory tests
    are new: no ENTRY group is left for review, and every callback site and
    caller imports the checked procedures. The indexer now resolves a
    wrapper's renamed import. `check_istfnb_pilot.py` (IE, BC, ON),
    `check_focused_bugs.py`, `check_nvel_parsing.py --component natcrs`,
    `check_canadian_repairs.py`, `check_poison_storage.py` and
    `check_build_support.py` pass, and `git diff --check` is clean.

  Coverage limits:
  - Only MOD08a's 7 ENTRY points are migrated; the other groups are decided
    but not moved.
  - The suite never runs ALSOTRY or a method-5 ON volume, which is why
    bugs 74 and 75 went unnoticed.
  - The review is lexical; its six flags were checked by hand, but a path
    through a computed GO TO or a flag guard it cannot see would be missed.
  - Not rerun: the original-F77 comparison (no arithmetic changed), poisoned
    storage (no COMMON layout changed) and Windows.

- [x] **MOD09 — Preserve external APIs and library boundaries.**
  Depends on MOD07 and SP00(c)/(d). Identify external consumers of FVS, other
  exported procedures and any data symbols. Where module procedure names would
  change linkage, retain small external adapters with the existing symbols and
  ABI. Use authoritative interfaces for C and external libraries without
  changing their calling conventions incidentally. The variant-selection call
  and the `FVSxx` compatibility names are added later in SP15/SP16; design the
  adapters here so those additions do not require redesigning them.
  Acceptance: existing clients can still call the executable/shared-library
  entry paths, including before setting a command line. Check dimensions,
  species get/set with a native-sized buffer at padded storage, and tree
  get/add and limit handling. Preserve the existing status of the
  `fvsCutTrees` stub. Internal adapter calls are checked, and exported
  symbol and calling-convention changes are accounted for.

  Result, 30 November 2026 (macOS arm64, GNU Fortran 15.2.0):
  `CMDLINE_MOD` holds ten command-line and restart procedures, including
  the two original ENTRY groups. `APISUBS_MOD` holds the seven implementations
  called through both the legacy Fortran and GNU C adapters. The old
  external procedures keep their names, arguments and DEC directives.
  `base/apisubsc.h` declares the existing direct C and `Cfvs*` signatures.
  `FVS_API_LINKS_MOD` provides checked interfaces to the remaining external
  model routines used by the adapters, including FVS, FVSGETICCODE and
  DBSCLOSE. MAIN, the C bridges and the stop/restart callers use the checked
  interfaces. See the [API inventory](MODULE_INVENTORY.md#mod09-api-and-library-boundaries)
  for the remaining family ownership.

  - The full suite with the current decks passes **24/24** against
    corrected `513a51c5` and **24/24** against immediate `6b2d7649`, including
    restart comparisons. All 22 U.S. variants match original F77, with the
    documented BC and ON keyword-input differences. All 24 libraries retain
    every earlier exported symbol name and kind, including COMMON data.
    GNU Fortran exposes 19 additional module-procedure symbols per build.
  - `check_api_boundary.py` passes first-call dimensions and guarded species
    buffers for IE, BC and ON against both `6b2d7649` and the new build.
    On IE, tree get/add, tree limits, the cut stub and both stop/restart
    ENTRY pairs also pass with storage raised to 108 species, 6,000 trees
    and 500 plots. Compiled C and legacy Fortran clients and a base-R
    `.Fortran`/`.C` smoke test pass. The existing ctypes memory-table client
    matches SQLite file output before and after.
  - The API sources and MAIN pass `-Werror=implicit-interface`. Planted
    wrong arguments to the checked species, stop-point and FVS interfaces
    are rejected. The 13 inventory tests and build-support checks pass.
    A Make no-op rebuild compiles nothing, and touching the new header
    recompiles only the C shim before relinking IE.
  - CMake 4.4.3 IE matches all 51 Make outputs under the Darwin build flags
    `CFLAGS=-Dunix CXXFLAGS=-Dunix LDFLAGS=-Wl,-undefined,dynamic_lookup`.
    Native Windows and Linux qualification remains in MOD06a. The base-R
    check uses the existing symbols directly. The full R clients require
    the rFVS and RSQLite packages, which are absent here.

- [x] **MOD10 — Migrate low-dependency shared helpers.**
  Depends on MOD07 and MOD08–MOD09 where applicable. Start with utilities and
  small computational helpers identified by the inventory. Reuse existing
  modules instead of introducing competing definitions or broad utility
  modules. Acceptance for each batch: all selected callers are updated, local
  state lifetime is unchanged, dependencies remain acyclic and output matches.

  Batches, expanded 30 November 2026. The inventory's helper family held
  ISTFNB (MOD07's pilot), ISTLNB, ALGSLP and ALGEXP. ALGEXP reads
  expressions from the keyword file and reports through ERRGRO, so it moved
  with MOD11a. MOD10 added the other leaf procedures that MOD11 calls or that
  have the same shape: linked by all 24 variants, with no COMMON, include or
  ENTRY and no callee outside the batch.
  - **MOD10a**, text, keyword-table and file helpers: ISTLNB, UPCASE, UPKEY,
    UNBLNK, CH2NUM, LB1MEM, FNDKEY, GRDTIM, MYOPEN and REVISE. Done.
  - **MOD10b**, interpolation, statistics, sort and search helpers: ALGSLP,
    PCTILE, MEANSD, CMRANG, COVOLP, RDPSRT, IAPSRT, IQRSRT, OPSORT, OPBISR,
    CH4SRT and CH4BSR. Done.

  Leaf procedures of other families stay with them (RCDSET, the
  stand-visualization geometry helpers, SSTGHTPA, and the equation helpers
  DGFJUN, DGFCOA, DGFCOB and RXDIBS); the
  [inventory](MODULE_INVENTORY.md#mod10-and-mod11-whole-file-module-moves)
  lists them.

  Result, 30 November 2026 (macOS arm64, GNU Fortran 15.2.0). Each of the
  22 files moved whole into `<name>_mod.f90` as module `<NAME>_MOD`, one
  module per file, by the method recorded in the inventory; its legacy file
  keeps one forwarding wrapper. Callers import what they use: 68 scopes in
  65 files for MOD10a and 112 scopes in 107 files for MOD10b, and 68
  declaration lines lost their ISTLNB, ALGSLP or CMRANG. Local state is
  unchanged: UPCASE's DATA tables stay procedure locals and no helper has
  SAVE. The only import between the new modules is UPKEY's of UPCASE, so the
  graph is acyclic. MOD09's boundary interfaces for UPCASE and RDPSRT are
  gone; the API sources import the modules.
  - The full suite passes **24/24** against corrected `513a51c5` and
    **24/24** against immediate `d61b2400` after each batch, restart files
    included.
  - New `tests/parity/check_module_moves.py` passes: every changed source
    differs from `d61b2400` only by the moves, imports, removed declarations
    and the reviewed API edits, and every wrapper only forwards. Planted
    changes to a module body, a caller, a wrapper's argument order and
    declarations, and an import of a name the module does not own are
    reported. Its compiler controls (44 probes for MOD10) reject a call with
    one argument too many and a call with every argument of the wrong type
    through each module, while both compile against the legacy external.
  - `check_istfnb_pilot.py` (IE, BC, ON) passes with the current build
    compiling ISTLNB_MOD and a REVISE_MOD stub; the inventory tests pass,
    with a new test that every caller of a moved name imports it.

  Coverage limits: no `intent` was added, so the compiler checks type, kind,
  rank, argument count and character length but not argument mutation.
  Screen output that the suite does not compare is covered only by the
  pilot's SUMHED check and the move check's proof that no statement changed.

- [x] **MOD11 — Migrate input, reporting and database procedures.**
  Depends on the needed MOD10 batches. Cover keyword readers, initialization
  helpers, reports, SQLite bindings and database input/output in small
  groups. Preserve fixed field widths, units, error handling, transaction
  ownership and argument mutations. Acceptance: real keyword/database paths
  and relevant diagnostic paths exercise the checked calls, with identical
  report content and SQLite schemas and typed rows.

  Batches, expanded 30 November 2026, leaf-first over the family's call
  graph, which has no cycles:
  - **MOD11a**, expression reader, compiler and evaluator: ALGEXP, ALGPTG,
    ALGSPP, ALGKEY, ALGCMP and ALGEVL. Done.
  - **MOD11b**, event monitor: EVKEY, EVMKV, EVLDX, EVAGE, EVALNK, EVPOST,
    EVPRED with FISHER, EVCOMP, EVIF, EVUSRV, EVTSTV with EVSET4, EVUST4
    and EVGET4, and EVMON. Done.
  - **MOD11c**, keyword and tree input, statistics and the summary header:
    KEYDMP, KEYRDR with KEYFN, KEYOPN, INTREE, STATS (with its internal
    PTSTAT) and SUMHED. Done.
  - **MOD11d**, database connection, case, command input and restart:
    DBSCLOSE, DBSOPEN, UUIDGEN, DBSCASE with DBSVKFN and DBSWW2,
    REMOVEQUOTES, DBSPRS, DBSPRSSQL, DBSEXECSQL, DBSERROR, DBSINIT with
    DBSACTV, DBSIN with DBSKEY and DBSWW, DBSIN_GETCMD, DBSEVM,
    DBSREFERENCE, and DBSPPGET/DBSCHGET and DBSPPPUT/DBSCHPUT. Done.
  - **MOD11e**, fire and fuels writers: DBSFMBURN, DBSFMCANPR, DBSFMCRPT,
    DBSFMDSNAG, DBSFMDWCOV, DBSFMDWVOL, DBSFMFUEL, DBSFMHRPT, DBSFMLINK,
    DBSFMMORT, DBSFMSSNAG, DBSFUELS and DBSFMPFC. Done.
  - **MOD11f**, tree, stand and calibration writers: DBS_FIAVBC_BINDTREE,
    DBS_FIAVBC_ATRTLS, DBS_FIAVBC_CUTLST, DBS_FIAVBC_TRLS, DBSATRTLS,
    DBSCUTS, DBSTRLS, DBSCALIB, DBSSTATS, DBSSTRCLASS, DBSCMPU with
    INSERTCMPU, and DBSCARBBIOSUMRY. Done.
  - **MOD11g**, extension writers and database readers: DBSCLSUM, the three
    DBSECHARV routines, DBSECSUM with GETDBSECONSTATUS, DBSMIS1–3, DBSRD1–3,
    DBSSPRT, DBSTALLY, DBSSITEPREP, DBSPLOTHAB, DBSINGROW and DBSTREESIN.
    Done.

  Not moved: the eight SP10 metric twins in the family (INITRE, DISPLY,
  FVSSTD, SUMOUT, DBSSUMRY/DBSSUMRY2, DBSFMPF, DBSSTANDIN), which SP10
  renames and dispatches; EVTACT (bug 74); and the BLOCK DATA units KEYWDS
  and DBSBLKD. The seven MOD11 modules that already existed needed no change.

  Result, 30 November 2026 (macOS arm64, GNU Fortran 15.2.0). The 74 files
  moved by MOD10's method into 74 modules; their 96 procedures and ENTRY
  points keep forwarding wrappers. Six of the family's seven ENTRY groups
  (KEYRDR, EVPRED, EVTSTV, DBSCASE, DBSIN and DBSECSUM) moved intact, with
  their shared locals and DBSIN's saved TABLEME. Importing scopes per batch:
  10, 23, 34, 69, 11, 12 and 13 (MOD11a–g), including the SP10 twins,
  EVTACT and the fire, extension and API callers. MOD09's DBSCLOSE
  boundary interface gave way to DBSCLOSE_MOD, which `fvsSetMemoryTables`
  imports. Field widths, units, error handling, transaction calls and
  argument mutations are unchanged because every body is: the move check
  shows that no statement outside the imports and declarations changed.

  The checked interfaces rejected one call: the two U.S. ESUCKR copies pass
  DBSSPRT a two-character species label that it declares and reads as three
  characters (new **bug 77**; no species code makes the overread matter).
  Following rule 4, those two callers stay on DBSSPRT's legacy external and
  the inventory test lists them as deferred; BC and ON's copy, whose label
  has three characters, imports the module.

  New deck `tests/FVSie/IEDiag.key` covers MOD11's diagnostic paths that no
  other deck reached: a COMMENT block, invalid keywords inside and outside
  the DataBase block, OPEN with bad fields and missing files (FVS04, FVS31),
  COMPUTE comments, continuation, a shortened name, a malformed expression
  and a reserved name (FVS12, FVS15), many expression functions, malformed
  and continued IF expressions, SQLOUT/SQLIN statements that cannot be
  prepared, the FVS_Error table, the FIAVBC summary, tree, cut and
  after-treatment tables with their missing-code warnings (FVS43, FVS44),
  and a fatal COMPUTE name (FVS39). Its trees come from `FVS_Data.db`: read
  from a tree file, two dead trees' FIAVBC decay codes differ from original
  F77 because of bug 12's repair, which the original comparison's
  tree-file allowance does not cover. Writing the deck found
  **bug 76**: after FVS39, ALGEXP reads the keyword file that the error
  already closed, leaving stray `fort.15` and `fort.16` files. Both suite
  references produce them too, and the deck records them as outputs.

  Verification:
  - The full suite passes **24/24** against corrected `513a51c5` and
    **24/24** against immediate `d61b2400` after each batch, restart files
    included; IE's 57 files include IEDiag's outputs from MOD11e on. All 22
    U.S. variants also match original F77, with BC and ON's documented
    keyword-input differences.
  - `check_module_moves.py` passes for all nine MOD10/MOD11 batches: 96
    modules, 202 other changed sources with only imports, removed
    declarations and the reviewed API edits, and 224 compiler probes (180
    for MOD11).
  - A gcov build of IE run on IE's decks reached every MOD11 procedure IE
    links except DBSACTV, DBSWW and DBSWW2 (no internal callers), EVPRED's
    host entry, EVGET4, UUIDGEN's LCG fallback (used only without
    `/dev/urandom`) and EVTACT's ALSOTRY entry (bug 74). IEDiag then added
    the FIAVBC writers and DBSCARBBIOSUMRY, which no deck had reached.
  - `check_db_transactions.py` passes 6/6 with DBSREFERENCE and DBSFMCANPR
    in their modules (DBSCASE's stub is now also built as DBSCASE_MOD).
    `check_focused_bugs.py` passes with EVLDX and the FIA writers rebuilt
    from their modules under its bounds and NaN checks.
  - `check_api_boundary.py` passes for IE (tree, limits, cut stub,
    stop/restart) and BC/ON (first-call species), and the memory-table
    client matches the SQLite file output. All 24 libraries keep every
    symbol they exported at `d61b2400`, with its kind, and add 109–118
    module-procedure symbols each.
  - Make: a no-op rebuild compiles nothing; an implementation-only edit to
    KEYRDR_MOD recompiles only it; an interface edit to DBSFMLINK_MOD
    recompiles the module and exactly its two IE importers.
  - CMake 4.4.3 (the Darwin flags of MOD09) builds IE with the modules
    ahead of their consumers, and its program reproduces all 56 generated
    IE outputs of the Make program.
  - `check_istfnb_pilot.py` (24/24 and control), `check_rng_callbacks.py`,
    the 14 inventory tests, `check_build_support.py`,
    `check_canadian_repairs.py`, `check_nvel_parsing.py --component natcrs`,
    `check_poison_storage.py`, `test_corrected_reference.py` and
    `test_suite_status.py` pass. `git diff --check` reports only the CR
    endings of the lines changed in the CRLF IE test makefile.

  Coverage limits: no `intent` was added, so argument mutation is not
  checked. Coverage was measured for IE only; the other variants' decks
  were compared but not measured. EVTACT (bug 74) and the SP10 twins still
  call through implicit interfaces where they are callees. The SQLite
  `fsql3_*` C calls remain implicit foreign calls for MOD19. Windows and
  Linux were not run (MOD06a).

- [x] **MOD12 + SP10 — Move the variant equation families into modules behind
  per-family dispatchers.**
  Depends on SP02's batch order, SP04–SP07 and the relevant MOD08–MOD10
  batches. Covers the 72 colliding equation-family names (about 113k lines),
  the 21 BC/ON metric twins (about 33k lines) and the rest of the inventory's
  equation family: diameter/height growth, crown, mortality, regeneration and
  volume, including regional and Canadian implementations and their
  NVEL/ORGANON boundary adapters. A metric twin is renamed and dispatched on
  the runtime metric flag like any other implementation (for example
  `NAME_metric`); folding it into runtime metric branches of the imperial
  routine is optional later merging under rule 5. In each batch,
  give each implementation and its ENTRY points a unique module-procedure
  name (`NAME_xx` or `NAME_family`); one dispatcher keeps the original name
  and selects on the runtime configuration. Keep implementation bodies
  unchanged. Preserve native species indices, coefficient extents, precision
  and variant selection. Acceptance per batch: 24/24 identical; no definition
  of the family's name remains outside its dispatcher; an incompatible call
  to the dispatcher is rejected by the compiler; unexercised branches remain
  explicit coverage gaps rather than being inferred safe from another
  variant's results.

  *Dispatch decision, 30 November 2026.* A shared dispatcher that selects
  among all implementations needs every implementation in every build. A
  compile of each implementation file in every other variant's build
  failed for 169 of the 371 files (3,751 of 8,030 pairs): native-length
  species tables, BLKDAT assignments into smaller COMMON storage, and
  variant-only includes and callees. That work belongs to SP14a/SP14. The
  user chose dispatch bound per variant instead. Each family has one
  dispatcher module, `dispatch/<host>_mod.f90`, with the original names and
  checked interfaces; `dispatch/<host>_ext.f90` keeps the legacy externals. It calls through a procedure pointer that the
  variant's `BINDIMPL_XX` (`<variant dir>/bindimpl_xx_mod.f90`) binds to its
  own implementation. BLKINIT calls BINDIMPL_XX first, when base/blkinit.c
  runs it at load, so every dispatcher is bound before any model code runs.
  A dispatcher called while unbound stops through DISPATCH_UNBOUND
  (`dispatch/dispatch_mod.f90`). Each build still links only its own
  implementations, and bodies and storage are unchanged. SP15's per-default
  initialization takes over the binding; BLKINIT itself stays per variant
  until then. A metric twin is bound like any other implementation: BC and
  ON bind the metric one.

  Batches, expanded 30 November 2026, leaf-first over SP02's levels:
  - **MOD12a**, level 0, one argument list: BADIST, BRATIO, CFTOPK,
    CUTSTK with AUTSTK and CLSSTK, CWCALC, DBSFMPF, DGBND, DUNN with
    GETDUNN, ECOCLS, FORKOD, FORMCL, GRINIT, MAICAL, NBOLT, R6CRWD, SMDGF and
    SPCTRN (122 implementation files). Done.
  - **MOD12b**, level 0, different argument lists: BALMOD, DBSSUMRY with
    DBSSUMRY2, DUBSCR, FNDAG, HTCALC, LOGS, PVREF1, PVREF4, SICHG and VARMRT
    (64 files). Done.
  - **MOD12c**, level 1: BFVOL, CCFCAL, CFVOL, CROWN with CRCONS, FINDAG,
    FVSSTD, HABTYP, MORTS with MORCON, and SUMOUT (95 files). Done.
  - **MOD12d**, level 2: DBSSTANDIN, DISPLY, HTGF with HTCONS, SITSET and
    SMHTGF (57 files). Done.
  - **MOD12e**, level 3: INITRE and RCON (5 files). Done.
  - **MOD12f**, the equation-family files without a name collision: 63
    files moved whole by MOD10's method, including the per-variant CUBRDS
    initializers and the BECSET, HTONT, VOLONT and FVSHANNBARE ENTRY groups,
    plus the shared helper files `base/rxdibs.f90` and `vbase/dgfeqs.f90`
    (DGFJUN, DGFCOA, DGFCOB and three more) that MOD10 left for MOD12. Done.

  Not dispatched: 21 of SP02's 71 SP10 names. BLKINIT is the binding point
  itself. VOLEQDEF, GETVARIANT, FIAVOLEQDEF and the thirteen R*_EQN names are
  NVEL's: the U.S. variants link NVEL's `voleqdef.f90` and BC an older copy,
  `volume/voleqdef.f90`, so they wait for SP12 to link NVEL into BC. NATCRS,
  OCFVOL, OBFVOL and GETEQN are ENTRY points of ON's VARVOL, blocked by bug
  75, and SP12 gives ON's 13-argument NATCRS its own name.
  `check_equation_dispatch.py` lists them with their reasons as
  `NOT_DISPATCHED`.

  Result, 30 November 2026 (macOS arm64, GNU Fortran 15.2.0). The 50
  dispatched names had 343 implementation files. Each became module
  `NAME_TAG_MOD` in `<dir>/name_tag_mod.f90`, with the procedure and its
  ENTRY points renamed to SP02's proposals (FORMCL's six NVEL clashes take
  `FORMCL_FVS_XX`). Only the SUBROUTINE, FUNCTION, ENTRY and END lines
  changed. BRATIO, the one function family, keeps its body's result
  variable through `result(BRATIO)`. Three BC helpers that share a file
  with a dispatched routine (CRNMD, LOCASE and V3HTG) keep their names. Each
  keeps an external wrapper in the old file, and BC's DUBSCR imports CRNMD.
  Modules whose units use implicit typing (ON's DGBND and DUNN, BC's
  HABTYP, BC's Kozak LOG and MIN) have no module-level IMPLICIT NONE.
  - 39 names have one argument list. Their dispatcher's `_ext.f90` file
    keeps an external wrapper with the legacy name and argument types. It is
    a separate file because gfortran lists a module's own `.mod` among the
    prerequisites of a file that both defines and uses it. Make then drops
    that edge as circular and rebuilt importers one run late; found by the
    incremental check below.
  - HABTYP's implementations differ only in KARD2's length (10, or 20 in
    BC). Its dispatcher takes `character(len=*)` and calls whichever is
    bound.
  - Eleven names have different argument lists: BALMOD, DBSSUMRY, DUBSCR,
    FNDAG, HTCALC, LOGS, PVREF1, PVREF4, SICHG, SMHTGF and VARMRT. Each is a
    generic interface with one specific per argument list (for example
    `DUBSCR_ARGS6`, `DUBSCR_ARGS8_BC`), and a variant binds only the
    specific its implementation has. A single program cannot export one
    name with several ABIs, so these eleven lose their legacy external
    symbols. MOD09's API inventory lists no outside consumer of them.

  Callers import the dispatchers: 102, 78, 41, 12 and 3 caller files in
  MOD12a–e. The 24 local interface blocks that kept the native argument
  lists apart (18 in `vbase/regent.f90`, two in `vbase/htgf_ls.f90`, and
  one each in MORON, BC's and ON's VOLS, and BC's FMSVOL) gave way to the
  generic interfaces. So did CWCALC's MOD09 boundary interface in
  FVS_API_LINKS_MOD. Two comments that described the removed blocks were
  reworded. HTGF_BC's local `real :: V3HTG` was removed so that its calls
  use the module function. MOD12f's 65 modules have 88 importing caller
  files. 21 calls in shared files (`vbase/cratet.f90`, `dgdriv.f90`,
  `dgf.f90`, `morts_vbase_mod.f90` and `regent.f90`) stay on legacy
  externals. They sit in branches guarded by the compile-time variant code,
  and the helpers they call (BMTMRT, DGFASP, DGFCOA, HTONT, SEILTDG...) are
  linked only by some of the file's variants, so an import would need their
  modules in every build. They are listed as `LEFT_EXTERNAL` until SP14.

  The checked interfaces rejected two calls, both present in original F77.
  CUTQFA passes CLSSTK the integer `0` for its real lower height limit HL
  (new **bug 78**; harmless, because both zeros have the same bits). IE's
  BFVOL declares RXDIBS's integer log count REAL (new **bug 79**, on the
  board-foot methods 3 and 4 that IE's default and decks never select).
  Under rule 4 both callers stay on the legacy externals, listed as
  `DEFERRED`.

  Verification:
  - The full suite passes **24/24** against corrected `513a51c5` and
    **24/24** against immediate `a30adfc4` for MOD12a and for MOD12b, each
    on its own, restart files included. MOD12c and MOD12d were verified by
    one run (both 24/24), as were MOD12e with the 63 MOD12f files, the two
    helper files, and the final tree after the `_ext.f90` split. All 22
    U.S. variants also match original F77, with BC and ON's documented
    keyword-input differences.
  - Under poisoned storage, IE, BC, NE, SN, WS and AK match corrected
    and immediate (this exercises INITRE's poisoning hook in all three
    INITRE modules). ON differs only by the 16 bytes of `ONRestart.stop`
    and `ONLimitRestart.stop` that bug 73 explains, as since SP06.
  - New `tests/parity/check_equation_dispatch.py` passes. It shows that
    each implementation module holds its frozen `a30adfc4` units with only
    the renamed lines, imports and removed declarations or interface blocks.
    It checks that each dispatcher only forwards every dummy in order and
    keeps its legacy external, that each variant's BINDIMPL binds exactly
    the implementations its frozen manifest selected, and that the
    manifests differ only by the moves. No other definition of a dispatched
    name remains, and every other changed source holds only imports,
    removed declarations and the reviewed edits. Its compiler probes
    reject a call with one argument too many and a call with every argument
    of the wrong type, through every dispatcher, generic and MOD12f module,
    while the legacy externals accept both (268 probes in all). Binding a procedure with
    another interface is rejected, and a dispatcher called unbound stops
    with its message. Eight planted changes are all reported: an
    implementation statement, a dispatcher's argument order, a binder
    target, a caller statement, a foreign import, a wrapper's argument
    order, a MOD12f body and a manifest line.
  - Every variant's binding compiles: gfortran checks each implementation
    against its dispatcher's abstract interface in all 24 builds. No build
    shows a new argument-mismatch warning.
  - The 15 inventory tests pass. The indexer now resolves generic
    interfaces to their specifics, treats calls through a dispatcher's
    pointer as a boundary, and reports BINDIMPL's bindings apart from
    callbacks. A new test requires that the dispatched names are no longer
    collision families, that the SP10 families left are exactly
    `NOT_DISPATCHED`, and that every caller imports what it calls, except
    `DEFERRED` and `LEFT_EXTERNAL`. The collision report falls from 207 to
    157 names.
  - All 24 libraries keep every symbol they exported at `a30adfc4`, with
    its kind, except the eleven generic names, and add 201–219 module
    symbols each.
  - Make (IE): a no-op rebuild compiles nothing; an implementation-only
    edit to HTGF_IE_MOD recompiles only it; an interface edit to BADIST_MOD
    recompiles the module and exactly its three IE importers (its `_ext.f90`
    file, the binder and `vbase/dgf.f90`). Make reports no circular module
    dependency except DBSTABLES_MOD's, which predates this task.
  - CMake 4.4.3 (MOD09's Darwin flags) builds IE, and its program
    reproduces all 56 generated IE outputs of the Make program.
  - `check_module_moves.py` now checks MOD10/MOD11 as committed in
    `a30adfc4` (`--candidate`). It passes, with 224 probes, as do
    `check_istfnb_pilot.py` (25/25), `check_rng_callbacks.py`,
    `check_build_support.py`, `check_canadian_repairs.py` (14/14 FORMATs,
    4/4 decks; three FORMAT lines moved), `check_nvel_parsing.py`,
    `check_nvel_repairs.py`, `check_poison_storage.py` (INITRE's hook now
    targets the INITRE modules), `check_focused_bugs.py` (its driver calls
    DBSSUMRY through the generic; the metric module is rebuilt with
    checks), `check_db_transactions.py`, `check_block_data_init.py` (24
    variants), `check_snag_volumes.py` (the fixture binds its stub
    providers and the real CFTOPK_IE), `check_stkval.py`,
    `check_cwd_reuse.py`, `check_api_boundary.py` (IE, BC, ON), the
    memory-table client, `test_corrected_reference.py` and
    `test_suite_status.py`.

  Coverage limits: no `intent` was added, so argument mutation is not
  checked. The suite shows that each variant's bound implementations give
  identical results where its decks reach them; it does not show that
  every implementation is reached. Implementations shared by several
  variants are exercised only in variants whose decks reach them, and no
  result is inferred from another variant. The 19 `LEFT_EXTERNAL` calls and
  CUTQFA's call stay unchecked. Windows and Linux were not run (MOD06a).

- [x] **SP11 + MOD14 (fire) — Fire per-variant families.**
  Apply the MOD12/SP10 pattern to 13 names in about 46k lines, including the
  Canadian fire code under `canada/fire` and the metric fire twins. `FMCBLK`
  follows SP07, and the three `FMBIOGRP` versions (BC, IE and KT) become
  per-variant data. Acceptance: identical results, including fire, snag and
  carbon outputs and the SP19 Canadian fire decks.

  Scope, 30 November 2026. SP02's 13-name estimate became 21 names once ENTRY
  points and the FMPOFL and FMIN helper units were counted: FMCBA with SNGCOE,
  PNFGS and PNWET; FMCFMD; FMCONS; FMCROW; FMCROWW; FMFOUT; FMIN with FMKEY,
  FMKEYDMP and FMKEYRDR; FMPOFL with FMPOFL_FMPTRH and FMPOFL_NPROB; FMSFALL;
  FMSOUT; FMSVOL with FMSVL2; and FMVINIT. All have one argument list. The
  task also covers the fire family's files without a collision, as MOD12f did
  for equations, so the fire tree is now modules except the SP08 stub pairs.
  Batches, leaf-first over SP02's levels:
  - **SP11a**, level 0: FMCBA (with SNGCOE, PNFGS and PNWET), FMCONS, FMFOUT,
    FMSFALL and FMVINIT (51 implementation files). Done.
  - **SP11b**, levels 1–3: FMCROWW, FMSVOL with FMSVL2, FMCFMD, FMCROW, FMIN
    with FMKEY, FMKEYDMP and FMKEYRDR, FMSOUT, and FMPOFL with FMPOFL_FMPTRH
    and FMPOFL_NPROB (42 files). Done.
  - **MOD14a**, the 21 FMCBLK initializers that SP07 made from BLOCK DATA,
    moved whole, and the three FMBIOGRP includes made per-variant
    initializers. Done.
  - **MOD14b**, the other 59 fire files without a collision, moved whole by
    MOD10's method, including the shared ENTRY groups FMCWD, FMEVMON and
    FMINIT. Done.

  Not moved: the SP08 stub/real pairs in the fire tree
  (`fire/base/excfim.f90` with BC's `fmcanc.f90` and `fmcfim.f90`, and
  `fire/base/exhtdbh.f90`), which SP08 turns into runtime switches, and the
  FOFEM and CFIM C/C++ boundaries.

  Result, 30 November 2026 (macOS arm64, GNU Fortran 15.2.0). The 93
  implementation files became `NAME_TAG_MOD` modules with SP02's names
  (`FMCBA_AK`, `FMCBA_BASE` for BC/IE/KT, `FMSVOL_BC`, `FMIN_METRIC`...),
  behind 12 dispatchers in `dispatch/`, each with its `_ext.f90` legacy
  externals; every variant's binder now binds its fire implementations as
  well. Only the SUBROUTINE, ENTRY and END lines changed. Three details
  differ from MOD12:
  - Calls between dispatched names of one file (FMIN to FMKEYRDR and
    FMKEYDMP, FMPOFL to FMPOFL_FMPTRH, FMPOFL_FMPTRH to FMPOFL_NPROB) import
    the dispatcher like any other caller, so the bodies stay unchanged.
  - FMCBA's ENTRY points that do not collide keep their names in the
    implementation module (NIFMHAB in BC/IE/KT, CIPVG and CIS9B in CI,
    ECMOIST in EC, EMMD in EM). Each variant's FMCFMD imports them, and the
    legacy `fmcba.f90` keeps their external wrappers.
  - FMPOFL_NPROB types its dummies only through `implicit double precision
    (A-H,O-Z)`; its dispatcher declares them DOUBLE PRECISION, and the check
    now reads IMPLICIT statements (and function types given in the header,
    such as `logical function FMCHKFWT`).

  FMBIOGRP: FMCBLK_BASE, shared by BC, IE and KT, took BIOGRP from whichever
  `FMBIOGRP.f90` include the manifest selected. Each include's assignment is
  now `FMBIOGRP_BC`, `FMBIOGRP_IE` or `FMBIOGRP_KT` in its own module
  (`<fire dir>/fmbiogrp_xx_mod.f90`), unchanged, and the variant's BLKINIT
  calls it right after FMCBLK_BASE. FMCBLK_BASE therefore no longer depends
  on the manifest; BIOGRP is written by nothing else, so the order of the two
  initializers does not change the stored values. The includes and their
  `fortran_includes.txt` entries are gone, and BLKINIT's comment now says
  that BINDIMPL binds the fire implementations too.

  Callers import what they use: 14, 43, 24 and 98 caller files in SP11a,
  SP11b, MOD14a and MOD14b, including `vbase/svstart.f90`, the INITRE
  modules, `base/evldx_mod.f90`, `fire/base/fminkeys_mod.f90`, the database
  standin modules, `pg/putstd.f90` and `pg/getstd.f90`, and every BLKINIT.
  Every caller's variants link the module it imports, so no call was left
  external, and the checked interfaces rejected none: no new bug was found.
  Bug 73 (FMVINIT_LS) moved unchanged and stays a separate fix.

  Verification:
  - The full suite passes **24/24** against corrected `513a51c5` and
    **24/24** against immediate `e6e1b61f` for SP11a on its own, for SP11a
    with SP11b, and for the final tree with MOD14a and MOD14b, restart files
    included. Every variant has at least one FFE deck; IE's 57 files include
    its fire, snag, carbon and FIAVBC outputs, and BC's 35 and ON's 27 the
    SP19 Canadian fire decks. All 22 U.S. variants also match original F77,
    with BC and ON's documented keyword-input differences.
  - Under poisoned storage, IE, BC, NE, SN, WS and AK match corrected and
    immediate. ON differs only by the 16 bytes of `ONRestart.stop` and
    `ONLimitRestart.stop` that bug 73 explains, as since SP06.
  - `check_block_data_init.py` passes for all 24 variants with MOD14a in
    place: every COMMON member after BLKINIT, BIOGRP included, is identical
    byte for byte to frozen `89f36161`, the libraries give the same species
    codes at load, and the planted control is reported.
  - `check_equation_dispatch.py --task SP11` (new task tables, frozen
    `e6e1b61f`) passes: 12 dispatchers, 93 implementation modules, 80
    whole-file modules, the FMBIOGRP initializers, and 50 other changed
    sources holding only imports, removed declarations and the reviewed
    edits. Its 237 compiler probes behave as expected through every
    dispatcher and whole-file module, and the unbound control stops with its
    message. Ten planted changes are all reported: an implementation
    statement, a dispatcher's argument order, a binder target, a caller
    statement, a foreign import, a wrapper's argument order, a MOD14 body, a
    manifest line, an FMBIOGRP value and a kept ENTRY point's wrapper type.
    `--task MOD12` still passes for MOD12 as committed (`--candidate
    e6e1b61f`).
  - The 15 inventory tests pass; the dispatch test now covers both tasks,
    and the collision report falls from 157 to 136 names, none of them fire.
  - Every build compiles every binding, with no argument-mismatch warning
    and no new circular module dependency.
  - All 24 libraries keep every symbol they exported at `e6e1b61f`, with
    its kind, and add 141–146 each: module procedures, plus the legacy
    externals of `_ext.f90` files that every manifest now selects (PNFGS
    and PNWET outside OP, PN and WC; FMCROWW in CS, LS, NE, ON and SN).
  - Make (IE): a no-op rebuild compiles nothing; an implementation-only edit
    to FMCBA_BASE_MOD recompiles only it; an interface edit to FMVINIT_MOD
    recompiles the module and exactly its three IE importers (its `_ext.f90`
    file, the binder and FMINIT_MOD).
  - CMake 4.4.3 (MOD09's Darwin flags) builds IE, and its program
    reproduces all 56 generated IE outputs of the Make program.
  - Adapted tools: `check_cwd_reuse.py` compiles FMCWD's module and wrapper
    and binds the FMSVOL dispatcher to its counting stub (24/24);
    `check_snag_volumes.py` binds BC's FMSVOL_BC and ON's FMSVOL_BASE
    (both builds); `check_canadian_repairs.py` follows the three moved
    metric FORMATs (14/14 FORMATs, 4/4 decks). Also passing:
    `check_module_moves.py`, `check_istfnb_pilot.py` (25/25),
    `check_rng_callbacks.py`, `check_build_support.py`,
    `check_nvel_parsing.py`, `check_nvel_repairs.py`,
    `check_focused_bugs.py`, `check_db_transactions.py`, `check_stkval.py`,
    `check_poison_storage.py`, `check_api_boundary.py` (IE, BC, ON), the
    memory-table client, `test_corrected_reference.py` and
    `test_suite_status.py`. `git diff --check` is clean.

  Coverage limits: no `intent` was added, so argument mutation is not
  checked. The suite shows identical results where each variant's decks
  reach its fire implementations; branch coverage was not measured, so paths
  such as PNFGS/PNWET (only through FMCFMD_BASE's fuel-model selection),
  FMKEY (OPLIST's activity listing) and FMKEYDMP's echo are covered only
  where the decks happen to reach them. Windows and Linux were not run
  (MOD06a).

- [x] **SP08 + MOD14 (stubbed extensions) — Turn extension stubs into
  runtime switches.**
  Link the real implementations everywhere and guard them with configuration
  flags, moving each extension into its modules in the same batch. Reproduce
  each stub's behavior exactly, including messages and keyword rejection. Do
  one extension per batch: climate, cover, mistletoe, root disease, ORGANON,
  economics, fertilization, the `exhtdbh` stub, and others found in SP02. ON
  links the climate, cover, mistletoe and root-disease stubs, and BC uses its
  own mistletoe implementation (`canada/newmist`, `metric/newmist`), which is
  dispatched as an alternate implementation alongside `mistoe`.
  Acceptance: identical results with the extension disabled and enabled;
  extension keyword decks run in variants that previously linked the stub;
  internal calls in the migrated extension are checked.

  *Dispatch decision, 1 December 2026.* Linking the real code everywhere
  was probed first: the generic climate, cover, economics, fertilization,
  ORGANON, mistletoe, newmist and root-disease files compile in every
  variant that linked their stubs. Per-variant data does not (MISINT_XX,
  BC's DMINIT in `canada/newmist/dminitbc.f90`, RDBLK1_XX, HTDBH_XX), and
  BC's FMCFIM needs the C++ CFIM (`fire/cfim`), which would add libstdc++ to
  the 22 U.S. builds. The user chose dispatch bound per variant, as in MOD12
  + SP10: each stub becomes an implementation (`NAME_STUB`), each variant's
  BINDIMPL binds the stub or the real routines it already linked, and the
  manifests change only by the moves. Linking every extension everywhere and
  selecting it with a configuration flag moves to SP14/SP15, which compile
  every implementation into one program and bind each default's set.

  Batches, expanded 1 December 2026, one extension each, with its files
  without a collision moved whole in the same batch:
  - **SP08a**, climate: 12 names; **MOD14c**, BC's CLCWD and CLHAB. Done.
  - **SP08b**, cover: 9 names; **MOD14d**, 9 cover files. Done.
  - **SP08c**, economics: 11 names. Done.
  - **SP08d**, fertilization: FFIN and FFERT. Done.
  - **SP08e**, ORGANON: ORIN, ORGTRIP, ORGTAB and GETORGV; **MOD14e**,
    `vorganon/org_intree.f90`. Done.
  - **SP08f**, root disease: 21 names; **MOD14f**, 68 root-disease files,
    the RDBLK1_XX initializers among them. Done.
  - **SP08g**, mistletoe: 22 names, with BC's newmist and metric
    implementations; **MOD14g**, 29 newmist files. Done.
  - **SP08h**, Canadian crown fire: FMCANC and FMCFIM. Done.
  - **SP08i**, HTDBH with the `exhtdbh` stub. Done.

  Result, 1 December 2026 (macOS arm64, GNU Fortran 15.2.0). The 84 names
  had 113 implementation files, 9 of them stubs. Each became a module, with
  SP02's names; SP08 refined SP02's file-name tag rule so that
  `clim/base/clputget.f90` and `mistoe/misputz.f90` give `CLPUT_BASE` and
  `MISPUT_MISTOE`, not `CLPUT_GET` and `MISPUT_Z`. There is one dispatcher
  per extension, named after its stub's host routine: `dispatch/exclim_mod.f90`,
  `excov`, `execon`, `exfert`, `exorganon`, `exrd`, `exmist`, `excfim` and
  `htdbh`. Each has its `_ext.f90` legacy externals, since every name has one
  argument list. Every variant's binder binds its extensions too (its long
  `use` lists are wrapped at 100 columns).
  - A stub's host routine is not dispatched: EXCLIM keeps its name in
    `EXCLIM_STUB_MOD` (`base/exclim_stub_mod.f90`), its ENTRY points become
    `CLINIT_STUB` and so on, and `base/exclim.f90` keeps the host's wrapper,
    as do the other stubs (and the cover stub's CVACTV, which nothing
    calls). HTDBH's stub, a plain routine, is `HTDBH_STUB`.
  - gfortran compares type, rank, shape and intent when it binds a
    procedure, so each stub ENTRY now declares its arguments as the real
    routine does (new **bug 81**, repaired here): FFIN, ORIN, ORGTAB, MISINF
    and ECVOL took other argument counts than their callers pass; ECHARV,
    ECIN, MISCPF, MSCHPUT, MSCHGET, RDESTB, RDPPPT and RDPPGT other ranks;
    CLPUT, CLGET, CVGET, CVPUT and RDCMPR other shapes; the econ entries no
    INTENT; FMCFIM's flame length was INTEGER. Only declarations, ENTRY dummy
    lists and dead "argument not used" lines change, plus two live
    statements that keep their effect: MISCPF zeroes the same elements as
    `PRFCUT(I,1)`, and FMCFIM copies FLAME into the REAL scratch variable.
    The econ stub renames a dummy where two entries need different
    declarations for one name.
  - The checked ECVOL interface rejects BC's VOLS, which passes the older
    five-argument list the stub had declared (new **bug 80**). Under rule 4
    it stays on ECVOL's legacy external, listed as `DEFERRED`.
  - The econ dispatcher includes ECNCOM (for MAX_LOGS) only in ECVOL's
    interface body and forwarder, because the include declares COMMON
    blocks; its interfaces carry the real routines' INTENTs.
  - MISPUTZ's MOD09 boundary interface in FVS_API_LINKS_MOD gave way to its
    dispatcher, as CWCALC's did in MOD12a.
  - MOD14c–g moved 109 files whole by MOD10's method; BLKINIT imports the
    moved RDBLK1_XX initializers, and newmist's DMRANN group moved intact.

  Callers import what they use: 81 changed sources outside the moved files
  hold only imports, removed declarations and the reviewed edits. Every
  caller's variants link the module it imports, so no call was left
  external except BC's ECVOL call. Not moved: `canada/newmist/dmblkd.f90`,
  still BLOCK DATA; the ORGANON library in `organon/` (a boundary; only its
  FVS-side GETORGV and ORGTRIP are dispatched) and `organon/vols.f90`
  (SP12's VOLS); and the stub-only extensions (EXBM, EXBGC, EXBRUS, EXBUDL,
  EXDFB, EXDFTM, EXMPB), which have no real implementation and stay with
  MOD14.

  Verification:
  - New decks `AKExtStubs`, `BCExtStubs`, `CAExtStubs`, `CSExtStubs` and
    `ONExtStubs` give every stubbed extension's keyword in variants that
    linked its stub (AK: climate, root disease, ORGANON; BC: cover,
    economics, fertilization, ORGANON; CA: root disease, ORGANON; CS:
    climate, cover, mistletoe, root disease, ORGANON; ON: all seven). Each
    keyword is rejected as before (FVS11, or ORGANON's notice), each deck
    writes its own database, and the stand is projected.
  - The full suite passes **24/24** against corrected `513a51c5` and
    **24/24** against immediate `dca1cc91`, restart files included: for
    SP08a on its own; for SP08a with SP08b–e, h and i and the new decks;
    with SP08f added; and for the final tree with SP08g. All 22 U.S.
    variants also match original F77, with BC and ON's documented
    keyword-input differences.
  - Under poisoned storage, IE, BC, NE, SN, WS and AK match corrected and
    immediate, the new stub decks included. ON differs only by the 16 bytes
    of `ONRestart.stop` and `ONLimitRestart.stop` that bug 73 explains, as
    since SP06.
  - `check_block_data_init.py` passes for all 24 variants with the RDBLK1_XX
    initializers moved: every COMMON member after BLKINIT is identical byte
    for byte to frozen `89f36161`, the libraries give the same species codes
    at load, and the planted control is reported.
  - `check_equation_dispatch.py --task SP08` (new task tables, frozen
    `dca1cc91`) passes: 9 dispatchers, 113 implementation modules (the
    stubs compared with their frozen text plus the reviewed declaration
    edits), 109 whole-file modules, and 81 other changed sources. Its 328
    compiler probes behave as expected through every dispatcher and
    whole-file module, and the unbound control stops with its message.
    Twelve planted changes are all reported: an implementation statement, a
    dispatcher's argument order, two binder targets (another variant's
    MISINT, and a stub bound where the real routine belongs), a caller
    statement, a foreign import, a whole-file wrapper's argument order, a
    MOD14 body, a manifest line, a stub's reviewed edit, a stub's live
    statement and a kept ENTRY point's wrapper type. `--task MOD12` and
    `--task SP11` (now checked as committed, `--candidate dca1cc91`) still
    pass.
  - The 15 inventory tests pass. The dispatch test covers all three tasks,
    and the collision report falls from 136 to 52 names, none of them
    SP08's. `--entries` reports the moved groups as `SP08 + MOD14
    (stubbed extensions)`, and EXMIST's review is gone: its CBUFF is now an
    array, so nothing is flagged.
  - Every build compiles every binding, with no argument-mismatch warning.
  - All 24 libraries keep every symbol they exported at `dca1cc91`, with
    its kind, and add 260–346 each: module procedures, plus HTDBH's legacy
    external in KT, which links no HTDBH (nothing there calls it).
  - Make (IE): a no-op rebuild compiles nothing; an implementation-only edit
    to CLIN_BASE_MOD recompiles only it; an interface edit to RDSUM_MOD
    recompiles the module and exactly its 13 IE importers (12 root-disease
    modules and its legacy wrapper). Wrapping the binders' `use` lines
    recompiled only the 24 binders.
  - CMake 4.4.3 (MOD09's Darwin flags) builds IE, and its program
    reproduces all 56 generated IE outputs of the Make program.
  - Adapted tools: `check_canadian_repairs.py` follows the two moved
    FORMATs, CLIN's and BC's MISPRT (18/18 with its decks);
    `check_module_moves.py`'s `dummy_types` reads DIMENSION attributes;
    the configuration report counts an interface body's IMPORT as a
    storage use. Also passing: `check_module_moves.py`,
    `check_istfnb_pilot.py` (25/25), `check_rng_callbacks.py`,
    `check_build_support.py`, `check_nvel_parsing.py`,
    `check_nvel_repairs.py`, `check_focused_bugs.py`,
    `check_db_transactions.py`, `check_stkval.py`,
    `check_poison_storage.py`, `check_api_boundary.py` (IE; BC and ON
    species), the memory-table client, `check_cwd_reuse.py`,
    `check_snag_volumes.py`, `test_corrected_reference.py` and
    `test_suite_status.py`. `git diff --check` reports only the CRLF line
    endings of the five test makefiles' new lines (as in SP06 and SP19) and
    ten trailing spaces that `canada/newmist/dbsmisdm.f90`'s `!DEC$` lines
    carried into its module verbatim.

  Coverage limits: apart from the econ interfaces, no `intent` was added,
  so argument mutation is not checked. LS, NE, SN, OC and OP bind the same
  stub modules as the variants with keyword decks and exercise their
  every-cycle stub calls, but run no keyword deck. The CFIM stubs cannot be
  reached in the U.S. variants (only BC and ON's metric FMIN sets
  `CFIM_ON`), and the HTDBH stub only where FMCROW calls FMCROWE for three
  species; branch coverage was not measured. Each variant still links only
  the extensions it linked before, so an extension cannot yet be enabled in
  a variant that linked its stub (SP14/SP15). Windows and Linux were not run
  (MOD06a).

- [x] **SP09 + MOD14 (establishment) — Establishment alternates.**
  Bring `estb` and `strp`, plus the AK/CI/EM/IE/KT copies, under the SP08/SP10
  pattern, with module migration in the same batches. Acceptance: identical
  regeneration output in both groups.

  Batches, expanded 1 December 2026, leaf-first over SP02's levels. Dispatch
  is bound per variant, as in MOD12 + SP10 and SP08 + MOD14: each variant
  still links only the establishment model it linked before. SP02 counted
  30 names; ESBLKD stopped colliding when SP07 named its two initializers
  ESBLKD_ESTB and ESBLKD_STRP, which leaves 29.
  - **SP09a**, level 0, one argument list: ESDLAY, ESINIT with ESEZCR,
    ESFIXH, ESGENT, ESMSGS and ESOUT (15 implementation files). Done.
  - **SP09b**, level 0, different argument lists: ESSPRT with its ENTRY
    points ESASID, NSPREC, ASSPTN and SPRTHT, ESNSPE, ESPADV, ESPREP,
    ESPSUB, ESPXCS, ESTIME, ESTOCK, ESTPP and ESXCSH (29 files). Done.
  - **SP09c**, levels 1–3: ESADVH, ESIN with ESNOAU and ESKEY, ESSUBH,
    ESUCKR, ESTAB and ESNUTR (36 files). Done.
  - **MOD14h**, the 10 establishment files without a collision, moved whole
    by MOD10's method: ESADDT, ESCPRS, ESETPR, ESFLTR, ESPLT1, ESPLT2,
    ESPRIN and ESTUMP, and the initializers ESBLKD_ESTB and ESBLKD_STRP.
    Done.

  Result, 1 December 2026 (macOS arm64, GNU Fortran 15.2.0). The 80
  implementation files became `NAME_TAG_MOD` modules with SP02's names
  (`ESTAB_AK`, `ESTAB_ESTB` for CI/EM/IE/KT, `ESTAB_LS` for CS/LS/NE,
  `ESTAB_STRP`, `ESUCKR_METRIC` for BC/ON, `ESSPRT_VESTB`...) behind 22
  dispatchers in `dispatch/`, one per file group, and every variant's
  binder binds its establishment implementations too. Only the SUBROUTINE,
  ENTRY and END lines changed. The seven ENTRY groups (ESIN, ESINIT and
  ESSPRT in their copies) moved intact.
  - Twelve names have different argument lists, so, as in MOD12b, each is a
    generic interface with one specific per list and no legacy external
    symbol: ESADVH, ESNSPE, ESPADV, ESPREP, ESPSUB, ESPXCS, ESTIME, ESTOCK,
    ESTPP and ESXCSH, where AK's routines take other arguments than CI, EM,
    IE and KT's; ESSPRT (`vestb` 5 arguments, `vstrp` 4); and ESSUBH (AK 7;
    CS, LS and NE 11; the others 9). ESNSPE's two five-argument lists are
    `ESNSPE_ARGS5` and `ESNSPE_ARGS5_AK`. Every caller is an implementation
    of the matching variant, so each call resolves to its own list. MOD09's
    API inventory lists no outside consumer of these names.
  - The other 17 names have one argument list and keep their legacy
    externals in 11 `_ext.f90` files.
  - MOD14h's initializers are imported by each variant's BLKINIT, as
    SP08 + MOD14 did for RDBLK1_XX.

  Callers import what they use: 36 changed sources outside the moved files
  hold only imports, among them `base/fvs.f90` (ESOUT, ESFLTR),
  `base/gradd.f90` (ESNUTR), `base/oplist.f90` (ESKEY), the three INITRE
  modules, `clim/base/clin_base_mod.f90` (ESNOAU), `estb/essize_mod.f90`
  (SPRTHT), `fire/base/fmkill_mod.f90` and `vbase/cuts.f90` (ESTUMP),
  `base/intree_mod.f90` and `vorganon/org_intree_mod.f90` (ESPLT1), and the
  24 BLKINITs (ESBLKD_ESTB or ESBLKD_STRP). Every caller's variants
  link the module it imports, so no call was left external, and the checked
  interfaces rejected none: no new bug was found. The two U.S. ESUCKR
  copies keep their DBSSPRT calls on its legacy external (bug 77, deferred
  since MOD11g), and bugs 29 and 77 moved unchanged with them.

  Verification:
  - Coverage of the existing decks was measured first (gcov on all 24
    variants built with `--coverage`). Every variant ran an ESTAB deck, but
    natural regeneration in the full model ran only in IE, so ESADVH,
    ESXCSH, ESDLAY, ESNSPE, ESTOCK and ESTPP in AK, CI, EM and KT, and CI's
    ESFIXH, were never called; sprouting ran in only eight variants, since
    most decks set NOAUTOES; and no deck reached ESMSGS (HABGROUP) or
    ESPRIN (BURNPREP, MECHPREP). New decks `AKRegen`, `CIRegen`, `EMRegen`
    and `KTRegen` (full model) and `BMRegen`, `CARegen`, `CSRegen`,
    `ECRegen`, `LSRegen`, `NCRegen`, `NERegen`, `OCRegen`, `OPRegen`,
    `PNRegen`, `WCRegen` and `WSRegen` (partial model) take each variant's
    standard stand, thin it in the first cycle with automatic sprouting
    left on, print the habitat groups, schedule burn and mechanical site
    preparation, and then tally (full model; with STOCKADJ 1, since CI's
    ESINIT starts with no natural regeneration, and a planting of species
    11, which CI gives a fixed height) or plant and add natural
    regeneration (partial model). With them every single-variant
    establishment implementation is called in its variant.
  - The full suite passes **24/24** against corrected `513a51c5` and
    **24/24** against immediate `2f874ab7`, restart files included: for
    SP09a on its own, for the final tree with SP09b, SP09c and MOD14h, and
    again with the new decks. All 22 U.S. variants also match original F77,
    with BC and ON's documented keyword-input differences.
  - Under poisoned storage, IE, BC, NE, SN, WS and AK match corrected and
    immediate, AK's, NE's and WS's new decks included. ON differs only by
    the 16 bytes of `ONRestart.stop` and `ONLimitRestart.stop` that bug 73
    explains, as since SP06.
  - `check_block_data_init.py` passes for all 24 variants with the ESBLKD
    initializers moved: every COMMON member after BLKINIT is identical byte
    for byte to frozen `89f36161`, the libraries give the same species
    codes at load, and the planted control is reported.
  - `check_equation_dispatch.py` (task `SP09`, the new default; frozen
    `2f874ab7`) passes: 22 dispatchers, 80 implementation modules, 10
    whole-file modules and 36 other changed sources. Its 93 compiler probes
    behave as expected through every dispatcher and whole-file module, and
    the unbound control stops with its message. The check now also
    requires each generic specific to forward every dummy, in order, and to
    declare a frozen argument list; before, two arguments of one type
    swapped in a generic forwarder would have passed it and the compiler.
    MOD12's eleven generics pass the new check. Ten planted changes are all
    reported, and nothing else: an implementation statement, a
    dispatcher's argument order, a generic specific's argument order and
    its declaration, a binder target, a caller statement, a foreign import,
    a whole-file wrapper's argument order, a MOD14 body and a manifest
    line. `--task MOD12`, `--task SP11` and `--task SP08` (now checked as
    committed, `--candidate 2f874ab7`) still pass.
  - ESIN's ENTRY group shares its keyword `TABLE`, which ESKEY reads, and
    ESNOAU clears ESHAP's automatic-tally, ingrowth and sprouting flags. A
    disposable driver retrieved all 29 keywords and ran ESNOAU through the
    dispatcher, the legacy wrapper and the frozen sources in IE and BM; all
    three agree, and a planted ESNOAU change is reported. The ESINIT and
    ESSPRT groups share no state between entries.
  - The 15 inventory tests pass. The collision report falls from 52 to 23
    names, none of them SP09's, and `--entries` reports the 7 moved groups
    as `SP09 + MOD14 (establishment)`. The bug 77 test follows the deferred
    DBSSPRT calls into the ESUCKR modules.
  - Every build compiles every binding, with no argument-mismatch warning.
  - All 24 libraries keep every symbol they exported at `2f874ab7`, with
    its kind, except the generic names each linked (all twelve in AK, CI,
    EM, IE and KT; ESPREP, ESSPRT, ESSUBH and ESTIME in the others), and
    add 114–122 module procedure symbols each.
  - Make (IE): a no-op rebuild compiles nothing; an implementation-only
    edit to ESTAB_ESTB_MOD recompiles only it; an interface edit to
    ESGENT_MOD recompiles the module and exactly its three IE importers
    (its `_ext.f90` file, the binder and ESTAB_ESTB_MOD). Make reports no
    circular module dependency except DBSTABLES_MOD's, which predates this
    task.
  - CMake 4.4.3 (MOD09's Darwin flags) builds IE, and its program
    reproduces all 56 generated IE outputs of the Make program.
  - Also passing: `check_module_moves.py`, `check_istfnb_pilot.py`
    (25/25), `check_rng_callbacks.py`, `check_build_support.py`,
    `check_nvel_parsing.py`, `check_nvel_repairs.py`,
    `check_canadian_repairs.py` (18/18 with its decks),
    `check_focused_bugs.py`, `check_db_transactions.py`, `check_stkval.py`,
    `check_poison_storage.py`, `check_cwd_reuse.py`,
    `check_snag_volumes.py`, `check_api_boundary.py` (IE; BC and ON
    species), the memory-table client, `test_corrected_reference.py` and
    `test_suite_status.py`. `git diff --check` reports only the CRLF line
    endings of the 16 test makefiles' new lines, as in SP08.

  Coverage limits: no `intent` was added, so argument mutation is not
  checked. With the new decks, measured coverage calls all 49
  single-variant establishment implementations in their variants, and every
  shared one in at least one variant except ASSPTN_VESTB (aspen sprouting
  in the full model), which no deck reaches. Shared implementations are not
  reached in every variant that binds them. Sprouting (ESUCKR and ESSPRT's
  group) runs in IE among the full-model variants and in BC, CR, CS, LS,
  NE, ON, SN, SO, TT and UT among the others: the other standard stands are
  all conifers. ESCPRS's compression runs only in BC, IE, ON and TT, and
  ESMSGS and ESPRIN only in the variants with a new deck. ON plants
  nothing, so it never calls ESGENT_STRP, ESPREP_STRP or ESSUBH_STRP (the
  last shared only with BC).
  No result is inferred from another variant. Windows and Linux were not
  run (MOD06a).

- [x] **MOD14 — Migrate the remaining extension procedure families.**
  Depends on their supporting MOD08–MOD12 batches. Covers shared extension
  code not already handled with SP08, SP09 or SP11, such as sprouting and the
  ORGANON adapters. SP11 + MOD14, SP08 + MOD14 and SP09 + MOD14 already
  moved all fire, fuels, stubbed-extension and establishment code, sprouting
  included; the stub-only extensions (EXBM, EXBGC, EXBRUS, EXBUDL, EXDFB,
  EXDFTM, EXMPB) and newmist's DMBLKD BLOCK DATA remain. Split callers and callees to avoid
  cycles with core orchestration. Acceptance: each in-scope family has checked
  internal calls, relevant enabled/disabled paths are exercised and all
  variant selections remain represented in the manifests.

  Scope, 1 December 2026. After SP11, SP08 and SP09 + MOD14, the extension
  code outside modules was the seven stub-only extensions in `base/` (each a
  host routine whose ENTRY points stand in for an extension that has no
  implementation here, so there is nothing to dispatch) and newmist's DMBLKD
  BLOCK DATA. The FVS-side ORGANON adapters in `vorganon/` were already
  modules (SP08e, MOD14e); the ORGANON library in `organon/` is the
  boundary SP08 left external; and `base/extree.f90` (example trees for
  output) is core, not an extension. The stubs are leaves, so no cycle with
  core orchestration arises.
  - **MOD14i**, six stub-only extensions moved whole by MOD10's method:
    EXBGC (linked only by ON), EXBRUS, EXBUDL, EXDFB, EXDFTM and EXMPB, with
    their ENTRY groups intact. Done.

  Not moved:
  - EXBM (`base/exbm.f90`), whose ENTRY group stays blocked by bug 13 (MOD08):
    BMIN writes with BMPPIN's dummies. Its callers (DAMPRO's BMDAM, OPLIST's
    BMKEY, TRIPLE's BMTRIP, CUTS's BMSLSH, the INITREs' BMIN and DBSIN's
    BMLNKD) stay on its externals until a separate fix.
  - DMBLKD (`canada/newmist/dmblkd.f90`), BC's newmist BLOCK DATA. BLOCK
    DATA cannot be a module procedure; MOD11 left KEYWDS and DBSBLKD as they
    were, and SP07 kept the single-copy units as BLOCK DATA. Its values
    initialize newmist's DMCOM, so they move with that state in MOD20.

  Result, 1 December 2026 (macOS arm64, GNU Fortran 15.2.0). The six files
  became EXBGC_MOD, EXBRUS_MOD, EXBUDL_MOD, EXDFB_MOD, EXDFTM_MOD and
  EXMPB_MOD (`base/exbgc_mod.f90`, ...). Each holds its host and ENTRY
  points (52 names) unchanged, and each legacy file keeps one forwarding
  wrapper per name. 16 caller files import what they call: `base/fvs.f90`,
  `gradd.f90`, `grincr.f90`, `dampro.f90`, `oplist.f90`, `comprs.f90`,
  `tredel.f90`, `tresor.f90` and `triple.f90`, the three INITRE modules, and
  the four ESTAB modules (BRESTB). Every caller's variants link the module
  it imports; EXBGC_MOD is imported only by ON's INITRE. The checked
  interfaces rejected no call: no new bug was found. MOD14 dispatches
  nothing, so `check_equation_dispatch.py` gained a task `MOD14` that has
  whole-file moves only.

  Verification:
  - Coverage first: no deck gave any of the six extensions' keywords, so
    their keyword entries (MPBIN, DFTMIN, BWEIN, BRIN, DFBIN) had never run.
    New decks `IEStubOnly`, `BCStubOnly` and `ONStubOnly` give MPB, DFTM,
    WSBW, BRUST and DFB through each INITRE implementation (U.S., BC and
    ON): MPB, DFTM, BRUST and DFB are rejected with FVS11 and WSBW is
    ignored, as before, and the stand is projected. BGC's keyword is no
    longer in the keyword table (slot 114 is blank), so ON's BGCIN option
    cannot be reached; ON's INITRE still calls BGCINT for every stand.
  - The full suite passes **24/24** against corrected `513a51c5` and
    **24/24** against immediate `8fbe63f0`, restart files included, with
    the new decks. All 22 U.S. variants also match original F77, with BC
    and ON's documented keyword-input differences.
  - Under poisoned storage, IE, BC, NE, SN, WS and AK match corrected and
    immediate, IE's and BC's new decks included. ON differs only by the 16
    bytes of `ONRestart.stop` and `ONLimitRestart.stop` that bug 73
    explains, as since SP06.
  - `check_equation_dispatch.py --task MOD14` (the new default; frozen
    `8fbe63f0`) passes: 6 whole-file modules and 16 other changed sources
    holding only imports. Its 85 compiler probes reject a call with one
    argument too many and a call with every argument of the wrong type
    through every module, while the legacy externals accept both. Eight
    planted changes are all reported, and nothing else: a moved body, a
    renamed ENTRY point, a module's public list, a wrapper's argument list
    and its declaration, a caller statement, a foreign import and a
    manifest line. `--task SP09` (now checked as committed, `--candidate
    8fbe63f0`), `--task MOD12`, `--task SP11` and `--task SP08` still pass.
  - Measured coverage in IE, BC and ON (gcov): 38 of the 58 names are
    called, among them every keyword entry above and the per-cycle entries
    (DFBGO, TMDAM and the others in every cycle). The other 20 cannot be
    reached while the extensions are stubs: the six host routines; BGC's
    BGCGO, BGCGRO and BGCFVS, which nothing calls, and BGCIN (above); the
    five OPLIST key-listing entries, which need a scheduled activity of the
    extension; and BWECUP, DFBDRV, MPBCUP, TMCOUP and TMBMAS, which GRADD
    and GRINCR call only when the stub's GO entry reports the extension
    active, which it never does.
  - The 15 inventory tests pass, and `--entries` reports the six moved
    groups as `MOD14 (stub-only extensions)`, with EXBM still blocked
    (bug 13).
  - Every build compiles, with no argument-mismatch warning.
  - All 24 libraries keep every symbol they exported at `8fbe63f0`, with
    its kind, and add 52 module procedure symbols each (58 in ON, which
    also links EXBGC).
  - Make (IE): a no-op rebuild compiles nothing; an implementation-only
    edit to EXDFB_MOD recompiles only it; an interface edit to EXDFB_MOD
    recompiles the module and exactly its seven IE importers (its legacy
    wrapper, `base/dampro.f90`, `fvs.f90`, `gradd.f90`, `grincr.f90`,
    `oplist.f90` and INITRE_VBASE). Make reports no circular module
    dependency except DBSTABLES_MOD's, which predates this task.
  - CMake 4.4.3 (MOD09's Darwin flags) builds IE, and its program
    reproduces all 58 generated IE outputs of the Make program.
  - Also passing: `check_module_moves.py`, `check_istfnb_pilot.py`
    (25/25), `check_rng_callbacks.py`, `check_build_support.py`,
    `check_nvel_parsing.py`, `check_nvel_repairs.py`,
    `check_canadian_repairs.py` (18/18 with its decks),
    `check_focused_bugs.py`, `check_db_transactions.py`, `check_stkval.py`,
    `check_poison_storage.py`, `check_cwd_reuse.py`,
    `check_snag_volumes.py`, `check_api_boundary.py` (IE; BC and ON
    species), the memory-table client, `test_corrected_reference.py` and
    `test_suite_status.py`. `git diff --check` reports only the CRLF line
    endings of the three test makefiles' new lines.

  Coverage limits: no `intent` was added, so argument mutation is not
  checked. The keyword entries are exercised in IE, BC and ON only; the
  other 21 variants run the stubs' per-cycle entries in every deck but give
  no extension keyword. Windows and Linux were not run (MOD06a).

- [x] **SP12 — Remaining collisions.**
  Cover `RDBLK1`, `VOLS`, `DGCONS_ENTRY` (EM), the inline COMMON blocks, and
  anything else SP02 lists. This includes the Canadian volume code (BC and ON
  use 3 volume files instead of NVEL's 152) and the apparent same-variant
  duplicates CFTOPK (BC, ON) and R9CLARK (ON). ON's thirteen-argument NATCRS
  has a different contract from the U.S. twenty-one-argument NATCRS, so it
  cannot share a dispatcher: give it its own name and keep it reached only
  through the ON adapter added for bug 55. NVEL is linked into the single
  program, but the BC/ON defaults never call it. This also covers the SP10
  names MOD12 + SP10 left: VOLEQDEF, GETVARIANT, FIAVOLEQDEF and the R*_EQN
  routines, which BC takes from an older copy of NVEL's `voleqdef.f90`, and
  ON's VARVOL entry points once bug 75 is fixed. Acceptance: the SP02 table
  has no open rows.

  Scope, 1 December 2026, at `d3de4dd3`. `module_inventory.py --collisions`
  listed 23 names. RDBLK1 stopped colliding at SP07 and SP08 + MOD14 moved
  its initializers, and CFTOPK and R9CLARK were never real duplicates (SP02:
  explicit interface bodies; MOD12a dispatched CFTOPK). Left were VOLS; EM's
  DGCONS; ON's VARVOL group (NATCRS, OCFVOL, OBFVOL, GETEQN) against the
  U.S. FVSVOL group; BC's copy of NVEL's `voleqdef.f90` (VOLEQDEF and 15
  helpers); and BLKINIT. The 11 COMMON blocks written inline in sources were
  checked rather than changed. Batches, leaf first:
  - **SP12a**, bug 75's repair, a separate correctness change: ON's VARVOL
    passes GVRVOL a local logical for the flag OCFVOL and OBFVOL do not
    receive. Done.
  - **SP12b**, DGCONS: one `vbase/dgf.f90` for all 24 variants, with
    `entry DGCONS` (23 variants) and `entry DGCONS_EM(IDTYPE)` (EM's RCON);
    the two per-variant `DGCONS_ENTRY` includes are deleted. Done.
  - **SP12c**, the volume ENTRY groups of ON's VARVOL and the U.S. FVSVOL,
    with ON's NATCRS under its own name. Done.
  - **SP12d**, VOLS (4 implementations). Done.
  - **SP12e**, BC's `voleqdef.f90` renamed `_BC`, VOLEQDEF dispatched, and
    NVEL linked into BC. Done.

  Not changed: BLKINIT, each variant's load-time root (bound to the C name
  `fvsBlockDataInit`, which `base/blkinit.c` calls when the program or
  library loads). MOD12 + SP10 left it per variant until SP15's per-default
  initialization takes over, and SP12 keeps that decision; the collision
  report now assigns it to SP15 (kind `load-time root`). It is the only
  remaining row.

  Result, 1 December 2026 (macOS arm64, GNU Fortran 15.2.0).

  *SP12a, bug 75.* VARVOL declares `LNOFLG`, sets it `.false.` before each
  GVRVOL call, and passes it in place of BTKFLG (OCFVOL) and CTKFLG (OBFVOL).
  New ON deck `ONGevorkiantz` selects method 5 for cubic and board-foot
  volume, with a thinning, a cut list and the snag reports, so both entries
  reach GVRVOL (ON's default methods are 8, and no deck selected 5). With
  `-O0`, the pre-repair ON program stops on it with a segmentation fault at
  `gvrvol_mod.f90:48` (`LDANUW = BTKFLG`, address 0); the repaired program
  completes, with the summary tables of the `-O2` build. At `-O2` ON's 37
  suite files, the new deck's included, match corrected `513a51c5` and
  immediate `d3de4dd3`, verified on their own before the next batch:
  GVRVOL ignores both flags. FOUND_BUGS records the repair.

  *SP12b, DGCONS.* EM's RCON calls `DGCONS_EM(IDTYPE)`; the others call
  DGCONS as before. Only EM's coefficient bank reads IDTYPE (`DGFIE`,
  `IB = 2`, after `if (LCONS)`), so no other entry path reaches the dummy.
  `PRGPRM` is now the only include that differs by variant. DGF's ENTRY
  group is an ordinary coupled group, owned by MOD13 with the rest of DGF.

  *SP12c, volume entries.* VARVOL_ON_MOD (`canada/on/varvol_on_mod.f90`) and
  FVSVOL_VVOLUME_MOD (`vvolume/fvsvol_vvolume_mod.f90`) hold the two groups
  intact. The hosts keep their names and a legacy wrapper, as SP08's stub
  hosts do; their entries became NATCRS_ON, OCFVOL_ON, OBFVOL_ON, GETEQN_ON
  and NATCRS_VVOLUME, OCFVOL_VVOLUME, OBFVOL_VVOLUME, GETEQN_VVOLUME.
  NATCRS_MOD (`dispatch/natcrs_mod.f90`) dispatches:
  - NATCRS, with the U.S. twenty-one-argument contract, bound in the 22 U.S.
    variants;
  - NATCRS_ARGS13, ON's thirteen-argument NATCRS under its own name, bound
    only in ON. ON's VOLS and the bug 55 adapter in FMSVOL_BASE (whose local
    interface gave way to the import) call it, and nothing else does; a
    thirteen-argument call to NATCRS is rejected. It has no legacy external;
  - OCFVOL and OBFVOL, one contract each;
  - GETEQN, whose implementations declare its two strings with 10 (ON) and
    11 (U.S.) characters, dispatched as HABTYP is, with assumed-length
    dummies. Nothing in the model calls it.
  BC links neither group. `dispatch/natcrs_ext.f90` keeps the legacy
  externals NATCRS, OCFVOL, OBFVOL and GETEQN. In ON the legacy NATCRS now
  has the U.S. contract and nothing bound to it; MOD09's API inventory lists
  no outside consumer of it, and the one test driver that called it
  (`check_focused_bugs.py`'s ON NATCRS case) now imports NATCRS_ARGS13. No ON
  deck reached ON's NATCRS (its default methods are 8), so new deck
  `ONNatcrs` selects method 6 for cubic and board-foot volume, with a
  thinning, a cut list and the snag reports.

  The checked interface rejected one call, present in original F77:
  FMCROWW passes NATCRS the LOGICAL `LDDUM` for its one-character live/dead
  code, and its crown species group as the species index (new **bug 82**;
  NVEL treats the zero byte as live and writes `'L'` into it). Under rule 4
  it stays on NATCRS's legacy external, listed as `DEFERRED`.

  *SP12d, VOLS.* VOLS_BC, VOLS_ON, VOLS_IE (20 variants) and VOLS_ORGANON
  (OC, OP) in their own modules; VOLS_MOD dispatches VOLS, and FVS and
  UPDATE import it. BC's ECVOL call (bug 80) moved with BC's VOLS and stays
  deferred.

  *SP12e, BC's voleqdef.* BC's `volume/voleqdef.f90` is a copy of an older
  NVEL `voleqdef.f90` whose default equations differ from NVEL's in about
  400 lines, and BC's results depend on it (SITSET and the VOLEQNUM keyword
  call it), so it stays BC's. VOLEQDEF_BC_MOD (`volume/voleqdef_bc_mod.f90`)
  holds its 16 routines renamed `_BC`, and the 14 calls among them use the
  new names: under the old names they would reach NVEL's newer routines once
  NVEL is linked. VOLEQDEF_MOD dispatches VOLEQDEF with no legacy external,
  because NVEL owns that symbol and its own routines call it directly; FVS's
  25 callers (the 24 SITSET routines and INVVOLEQNUM) import it. BC binds
  VOLEQDEF_BC; the other 23 variants bind VOLEQDEF_NVEL
  (`volume/voleqdef_nvel_mod.f90`), an adapter that passes its arguments to
  NVEL's VOLEQDEF unchanged. The other 15 names are only renamed: nothing
  outside the module calls them. BC's manifest now has the same 146 NVEL
  entries as every other variant, so BC links NVEL; its model calls never
  reach it. BC's library therefore exports NVEL's VOLEQDEF family where it
  exported its copy's (an outside caller of `voleqdef_` in BC now gets
  NVEL's equations, as in every other variant).

  *Inline COMMON blocks.* QFACOM, FFCOM, GENRCM, INTREECOM, CKEYFN, BECREF,
  TAPER, VOLMET, INFO, SITEFPRM and FVSVOLCOM each belong to one file set,
  and NVEL declares no COMMON. A new inventory test requires every named
  COMMON in the union to have one storage layout. TAPER's two declarations
  (BC's LOG and VLM) and SITEFPRM's four (ORGANON) differ only in member
  names, and SITEFPRM's H1 (INTEGER*4 in `start2.f90`, REAL*4 in
  `whphg.f90`) has the same storage.

  Verification:
  - SP12a on its own: ON 37/37 files against corrected and immediate (above).
  - SP12b–e together: the full suite passes **24/24** against corrected
    `513a51c5` and **24/24** against immediate `d3de4dd3`, restart files
    included. All 22 U.S. variants also match original F77, with BC and ON's
    documented keyword-input differences. After `ONNatcrs` was added, ON's 41
    files match both references again.
  - Under poisoned storage, IE, BC, EM, OC, NE, SN, WS and AK match corrected
    and immediate. ON differs only by the 16 bytes of `ONRestart.stop` and
    `ONLimitRestart.stop` that bug 73 explains, as since SP06; the two new
    ON decks match.
  - `check_equation_dispatch.py --task SP12` (the default) passes: 3
    dispatchers, 7 implementation modules, and 30 other changed sources
    holding only imports and the reviewed edits. New SP12 checks: no call in
    VOLEQDEF_BC_MOD may use an NVEL name, and VOLEQDEF_NVEL may only forward
    its frozen arguments to NVEL's VOLEQDEF. Its 16 compiler probes (13 calls
    through NATCRS, NATCRS_ARGS13, OCFVOL, OBFVOL, GETEQN, VOLS and VOLEQDEF,
    and 3 bindings) behave as expected, and the unbound control stops with
    its message. Ten planted changes are each reported once: a moved body
    line, a renamed ENTRY point, a module's public list, a dispatcher's
    argument order, a binder target, a foreign import, a manifest line, a
    call in VOLEQDEF_BC_MOD reverted to NVEL's name, the bug 75 repair and
    the adapter's body. `--task MOD14` now checks MOD14 as committed
    (`--candidate d3de4dd3`); it and `--task MOD12`, `SP11`, `SP08` and
    `SP09` still pass.
  - The 16 inventory tests pass, the new COMMON-layout test among them. The
    collision report lists one name, BLKINIT (SP15); `--entries` reports
    VARVOL's and FVSVOL's groups as `SP12`, intact, and only EVTACT and EXBM
    as blocked.
  - All 24 libraries keep every symbol they exported at `d3de4dd3`, with
    its kind. The 23 other than BC each add 22 module procedure symbols and
    `dgcons_em_`. BC adds 61 module procedure symbols and 406 others, every
    one an export the other variants already have: NVEL's entry points and
    the legacy externals NATCRS, OCFVOL, OBFVOL, GETEQN and DGCONS_EM. BC's
    `voleqdef_`, `getvariant_` and R*_EQN exports now come from NVEL, not
    from its old copy (see SP12e).
  - Make (IE): a no-op rebuild compiles nothing; an implementation-only
    edit to VOLS_IE_MOD recompiles only it; an interface edit to NATCRS_MOD
    recompiles the module and exactly its four IE importers (its
    `_ext.f90` file, the binder, FMSVOL_BASE_MOD and VOLS_IE_MOD). Make
    reports no circular module dependency except DBSTABLES_MOD's, which
    predates this task.
  - CMake 4.4.3 (MOD09's Darwin flags) builds IE, and its program
    reproduces all 58 generated IE outputs of the Make program. BC's CMake
    build stops in CFIM's C++ (`fire/cfim/cfim.cpp`, narrowing errors) before
    any Fortran; SP12 does not touch it (MOD06a).
  - Also passing: `check_module_moves.py` (224 probes),
    `check_istfnb_pilot.py` (25/25), `check_rng_callbacks.py`,
    `check_build_support.py`, `check_nvel_parsing.py`,
    `check_nvel_repairs.py`, `check_canadian_repairs.py` (18/18 with its
    decks, bug 47's through VOLEQDEF_BC), `check_focused_bugs.py` (ON's
    NATCRS case through NATCRS_ARGS13), `check_db_transactions.py`,
    `check_stkval.py`, `check_poison_storage.py` (5/5),
    `check_cwd_reuse.py`, `check_snag_volumes.py` (its fixture now compiles
    NATCRS_MOD and binds its OCFVOL stub), `check_block_data_init.py`
    (24 variants; BC's COMMON image is unchanged with NVEL linked),
    `check_api_boundary.py` (IE; BC and ON species), the memory-table
    client, `test_corrected_reference.py` and `test_suite_status.py`.
  - Measured coverage (gcov) in IE, EM, OC, ON and BC: every VOLS
    implementation runs in every deck; NATCRS_VVOLUME runs in IE, EM and OC;
    VOLEQDEF_NVEL in IE, EM, OC and ON; VOLEQDEF_BC (with R1_EQN_BC) in BC;
    DGCONS in IE, ON and BC and DGCONS_EM in EM; OCFVOL_ON and OBFVOL_ON in
    ON (method 8, its default, and 5 in `ONGevorkiantz`); and NATCRS_ON,
    through NATCRS_ARGS13 from VOLS_ON and from the FMSVOL adapter, in
    `ONNatcrs`.
  - Every build compiles with no argument-mismatch warning. `git diff
    --check` reports only the CRLF line endings of the ON test makefile's
    new lines.

  Coverage limits: no `intent` was added, so argument mutation is not
  checked. Not reached: GETEQN, which nothing in the model calls; the U.S.
  OCFVOL_VVOLUME and OBFVOL_VVOLUME (method 8, which no U.S. deck selects;
  they only write debug output); the VARVOL and FVSVOL host entries, which
  nothing calls; and 14 of BC's 16 voleqdef routines (other regions and the
  FIA routine). They are coverage gaps, not inferred safe from another
  variant. FMCROWW's NATCRS call (bug 82) stays unchecked. Windows and Linux
  were not run (MOD06a).

- [x] **MOD13 — Migrate core simulation orchestration.**
  Depends on its callee batches above. Work through initialization, cycle
  control, tree updates, treatments and stand completion in dependency order.
  Keep the FVS external adapter stable. Acceptance: full projections,
  multi-stand execution and stop/resume preserve call order, side effects and
  output; public entry paths remain compatible.

  Scope, 2 December 2026. The inventory's MOD13 families (core and
  restart) still had 163 files outside modules. Nine are not moved: the
  legacy files of the seven SP08 stub hosts (EXCLIM, EXCOV, EXECON, EXFERT,
  EXMIST, EXORGANON, EXRD), which already hold only wrappers; EXBM, blocked
  by bug 13 (MOD14); and SVBLKD, BLOCK DATA left for MOD25. The other 154
  files have one implementation each, so nothing is dispatched: they move
  whole by MOD10's method, with all 16 ENTRY groups intact (the inventory's
  15 MOD13 groups plus DGF). The seven batches put callees first so each
  batch's callers can import what it moved:
  - **MOD13a**, debugging controls, errors, files and reports, and numeric
    leaves (14): DBINIT, DBADD, DBSCAN, DBALL, DBCHK, DBPRSE, ERRGRO,
    RCDSET, GENRPT, FILOPN, GETSED, EIGEN, TVALUE, AUTCOR.
  - **MOD13b**, activity scheduling and stand/activity labels (32): the
    OP* option processor (OPINIT ... OPRDAT, OPLIST with MCNVRT), LNKINT,
    LNKCHN, the LB* label-set routines and ECOPLS.
  - **MOD13c**, decoders, initialization, site and stand-definition input
    (33): SPDECD, SGDECD, PTGDECD, HBDECD, SETUP, NOTRE, the INTR* tree
    readers, SPESRT, PVREF6, SITERANGE, SETCUBICDFLTS, MORTALLOC, FORTYP,
    GHEADS, GROHED, SDICAL, SDICHK, STKVAL, PTBAL, MBACAL, BEHPRM, BEHRE,
    TRNASP, TRNSLO, DAMCDS, DAMPRO, BASDAM, VOLKEY, RESAGE, SDEFET, SDEFLN.
  - **MOD13d**, stand visualization (30): the SV* files in `base/` and
    SVOUT and SVSTART in `vbase/`.
  - **MOD13e**, tree records, statistics, damage and structural stage (26):
    TREDEL, TREMOV, TRESOR, TRIPLE, REASS, COMPRS, COMCUP, UPDATE, DENSE,
    COMP, DIST, DGSCOR, EXTREE, ISSTAG, KSSTAG, SSTAGE, CWIDTH, SCALEF,
    BFTOPK, MSBMRT, CUTQFA, ECVOLS, MULTS, HTGSTP, PRTEXM, PRTRLS.
  - **MOD13f**, growth and the cycle driver (8): DGF, DGDRIV, REGENT,
    CRATET, CUTS, GRADD, GRINCR, TREGRO.
  - **MOD13g**, restart and the stand loop (11): STASH, PUTGETSUBS,
    VARGET, VARPUT, CHGET, CHPUT, FMPPGET, FMPPPUT, GETSTD, PUTSTD and
    FVS itself.

  Two module cycles would follow from importing every call, and each is
  broken where the call is simplest:
  - CMDLINE_MOD (MOD09) calls FILOPN, FILCLOSE, GENRPT, GETSTD and PUTSTD,
    whose modules import CMDLINE_MOD's accessors (fvsSetRtnCode,
    fvsGetRestartCode...). CMDLINE_MOD keeps calling them through
    FVS_API_LINKS_MOD's boundary interfaces (none has arguments).
  - OPLIST calls MCNVRT, and MCNVRT calls OPLIST's entry OPKEY (the
    recursion OPLIST declares). MCNVRT's one-argument OPKEY call stays on the
    legacy external.
  Two calls in shared files stay external because not every variant of the
  caller links the callee (MOD12's reason): REGENT's SITERANGE (5
  variants) and MORTS_VBASE's MSBMRT (19). FVS, fvsGetICCode and GENRPT
  carry `!DEC$` export attributes; those move to the external wrappers,
  which are the exported symbols, and each module procedure has none.
  `base/main.f90` and `base/apisubs.f90` import FVS, fvsGetICCode, SPESRT,
  OPADD and OPINCR from their modules, and FVS_API_LINKS_MOD keeps only the
  five cycle interfaces.

  Result, 2 December 2026 (macOS arm64, GNU Fortran 15.2.0). MOD13a–g
  moved 154 files and 212 procedures and ENTRY points. The legacy files
  forward from the original symbols. The [inventory](MODULE_INVENTORY.md#mod13-core-orchestration-and-restart)
  records the external calls kept for module ordering, variant-specific
  linking and deferred bugs 78 and 83.

  - All seven batch inventories of cached suite runs were rechecked against
    the preceding batch and corrected `513a51c5`, 24/24 for every batch with
    the pre-existing decks. The completed migration with `IECoreOptions`
    passes 24/24 against corrected `513a51c5` and immediate `b2d02d82`,
    including full projections, multiple stands, exit status and restart
    files. Against original F77, 22/24 match with the documented comparison
    rules. BC and ON still stop at keyword input in original F77.
  - The whole-file check accounts for the moved bodies and wrappers, all
    24 source lists, and 491 other changed Fortran sources. All 373 compiler
    probes pass from clean AK, BM, CA and IE builds and from an existing
    build tree. The 16 inventory tests pass, and BLKINIT is the only
    remaining name collision. `git diff --check` passes with the existing
    CRLF line endings recognized.
  - All 24 variants build cleanly with Make. In IE a no-op compiles
    nothing, a body comment recompiles only OPADD_MOD, and an interface
    change recompiles OPADD_MOD and exactly its 15 direct importers.
    The COMMON startup images for declarations in includes and the
    species codes read at library load match `b2d02d82` in all 24 variants.
  - `IECoreOptions` exercises DEBUG parsing and scans, stand and activity
    labels, CHEAPO records, SVS processing and a THINQFA treatment completed
    in cycle 2. A disposable IE run with SVS writing enabled matched all
    seven visualization files against `b2d02d82`.
  - GNU coverage from the 24 variant decks and `IECoreOptions` reached
    185 of 212 entry points. MOD13a–g reached 20/23, 39/46, 34/41, 23/30,
    35/38, 11/11 and 23/23 respectively. The coverage includes every moved
    growth-driver and restart entry point. It measures entry, with branch
    coverage and argument mutation outside that count.
  - The Make API checks pass for IE, BC and ON, including stops and tree
    edits in IE. The IE memory-table client matches file output across nine
    stands. All 24 Make libraries preserve the symbol names and kinds that
    `b2d02d82` exported and add 206–212 module symbols per variant. Focused
    checks pass for CWD reuse, stocking, snag volumes, the EM REGENT case
    and the Canadian repairs.
  - CMake 4.4.3 with the MOD09 Darwin flags reproduces all 62 IE Make
    outputs. The IE CMake library passes the API smoke test with global
    loading. The candidate and `b2d02d82` both require global loading for
    the split C shim under these flags. Windows and Linux qualification is
    tracked in MOD06a.

- [x] **MOD15 — Close the procedure-interface inventory.**
  Depends on MOD08–MOD14. Reconcile definitions and callers with MOD03,
  including functions, indirect calls and preprocessor-selected paths.
  Investigate remaining implicit internal calls with compiler diagnostics and
  source inspection. List every internal call still made through a legacy
  external wrapper, with its reason, as the input to SP18a. Acceptance: all
  in-scope internal contracts are checked; any external interfaces or
  deferred defects are individually identified. A clean build using
  permissive argument-mismatch flags alone is insufficient.

  Result, 2 December 2026 (macOS arm64, GNU Fortran 15.2.0). All 24 Make
  manifests built with `-Wimplicit-interface`. The review closed 277 distinct
  implicit call sites by importing the existing CMDLINE accessors in 61
  scopes, giving the 24 load roots a checked call to `BLKDAT_XX`, and giving
  MCNVRT a local explicit interface to OPKEY. The
  [MOD15 inventory](MODULE_INVENTORY.md#mod15-procedure-interface-closure-and-sp18a-handoff)
  records all 72 remaining internal wrapper call sites for SP18a, the two
  deferred ENTRY groups, foreign interfaces, and the BACHLO and dispatch
  procedure contracts. Both preprocessor selections of the 27 model CPP
  sources passed GNU syntax checks. Native Intel and Windows qualification
  remains with MOD06a.

  Focused IE, BC and ON comparisons passed, followed by the task checkpoint.
  All 24 variants match corrected `513a51c5` and pre-task `51ac1297`,
  including restart files and exit status. The 24 diagnostic libraries
  retain their exported symbol names and kinds. The 17 inventory tests, the
  committed MOD13 structural check, and the shared-library API checks for
  IE, BC and ON pass.

- [x] **SP13 — Performance check.**
  Time a representative set against the O34 baseline before the final link.
  Dispatch and loop bounds are now runtime values; with `-ffp-contract=off`
  and no fast-math, results should not change, but accept only bit-identical
  results. Acceptance: an agreed bound, or the hot dispatch points named for a
  decision.

  Result, 2 December 2026. Rebuilt O34's final tree `399dfef7` and the
  pre-common-link candidate `0cbf738a` with native Make on the same Apple M5
  Pro (macOS 27.2.1, GNU Fortran 15.2.0, GNU C 16.2.0, GNU Make 3.81 and SQLite
  3.54.0). Both used NVEL `2503c0de` and `-O2 -ffp-contract=off`. The two
  Canadian workloads use corrected SP19 `513a51c5` as their reference because
  their tested paths depend on repairs made after O34.

  Each workload used identical input bytes, one warmup per build and eight
  unprofiled pairs with balanced, shuffled reference/candidate order (seed
  1602). Each run used a fresh case directory. A stop and its resume shared
  that directory. Timing excludes input copying, compilation
  and output comparison. Every pair matched generated files and exit
  status under the existing exact comparator, including restart bytes
  after run-identifier normalization. `iet02` returned 20 then 0, and `sn`
  returned 10, as in O34.

  | Local workload | Reference | Median wall s, reference → candidate | Median CPU s, reference → candidate | Median paired wall change |
  |---|---|---:|---:|---:|
  | IE `ie` | O34 | 0.374 → 0.353 | 0.340 → 0.341 | +0.24% |
  | IE `DBReportTest` (nine stands) | O34 | 3.794 → 3.824 | 3.755 → 3.782 | +0.63% |
  | IE `iet02` stop/restart | O34 | 0.266 → 0.266 | 0.240 → 0.241 | −0.67% |
  | PN `pnt01` | O34 | 0.131 → 0.133 | 0.115 → 0.117 | +1.56% |
  | CA `cat01` | O34 | 0.185 → 0.186 | 0.130 → 0.132 | +0.36% |
  | SN `sn` | O34 | 0.186 → 0.187 | 0.138 → 0.140 | +0.50% |
  | OC `oct01` | O34 | 0.133 → 0.131 | 0.082 → 0.083 | −1.40% |
  | BC `BCVolume` | SP19 | 0.042 → 0.042 | 0.029 → 0.029 | −0.10% |
  | ON `ONRestart` stop/restart | SP19 | 0.064 → 0.064 | 0.030 → 0.030 | +0.33% |

  The wall-change column uses the median of the eight within-pair ratios.
  Individual short runs varied more (one CA pair was +40.9%). The nine-stand
  IE workload ranged from −0.04% to +1.79% across pairs. These are local
  measurements of the separate native executables. Timing the combined
  program belongs to SP17.

  GNU Fortran's `-finstrument-functions` on disposable dispatcher objects
  identified **NATCRS, FMSVL2 and VOLS** as the first paths to recheck in
  SP17. In `DBReportTest`, NATCRS
  executed 309,099 times (3.38 s inclusive), FMSVL2 226,026 times (2.51 s)
  and VOLS 108 times (0.59 s). They also led the inclusive dispatch times
  in PN, SN and OC. These times include the called implementations and
  overlap on nested paths. BRATIO was called 862,129 times in IE but
  accounted for about 11 ms inclusive. The four instrumented workloads
  matched their unprofiled outputs. ON's instrumented restart reproduced
  a 34-byte difference. A disposable control initializing the two locals
  identified in [bug 73](FOUND_BUGS.md#73-ons-fire-initialization-leaves-four-species-snag-classes-undefined)
  restored exact parity. The ON profile is excluded from the hotspot
  results. All eight uninstrumented ON pairs matched SP19.

- [x] **SP14a — Separate the remaining native extents from common storage.**
  Start with the establishment families in SP09, before compiling all
  implementations into every variant. Give `NSPSPE` and `MXFRCDS`
  storage maxima of 87 and 23, and preserve each default's active sprouting
  and forest-code extents in its loops, lookups and initializers. Check the
  shapes and ordering of `ISPSPE`, `IFORCD`, `IFORST` and `OCURNF`
  in `ESCOMN`. Keep the native length of each variant-specific coefficient
  list with that implementation, including former BLOCK DATA tables. Shared
  initializers select the applicable native length. IE and NE need
  different species-list lengths in the same build.
  Record compile-time identity reads that must switch in SP15, including
  `FILOPN`'s metric banner and pre-GRINIT identity consumers.
  Acceptance: common-storage builds compile all initializers, exercise the
  active establishment extents and preserve native outputs and restart
  bytes. Test padded tails on defaults with smaller tables.

  Result, 2 December 2026. The establishment storage is 87 sprouting
  species and 23 forest codes in
  every build. `CFG_NSPSPE` and `CFG_MXFRCDS` preserve the native extents.
  `ESCOMN` keeps its member order and `OCURNF` keeps forest code as the
  first index. CR initializes all 23 forest-code rows. Its STRP lookup keeps
  the historical 20-row search. The variant coefficient banks and former
  BLOCK DATA assignments import their own table lengths from
  `NATIVE_EXTENTS_MOD`.

  Exact GNU Make parity passed for 24/24 defaults against corrected
  `513a51c5` and pre-task `a7cb4fb3`, including the SP19 Canadian decks
  and normalized restart bytes. The IE and NE decks also passed with
  `NSPSPE` and `MXFRCDS` tails poisoned. IE's initialization image
  matched `a7cb4fb3` across 1,732 COMMON members with the native table
  sections compared. First-call library dimensions and species checks
  passed for IE, BC and ON. The common-source prototype compiled all
  initializers together, with the ON restart limitation in SP14 below.

  SP15 identity audit, 2 December 2026. The live index reports 859 direct
  reads of `VARIANTCD` or `LMETRICVAR` in 92 files, excluding `PRGPRM`
  definitions. Regenerate the file and line list with
  `python3 -B tests/parity/module_inventory.py --configuration --detail`
  and filter `sites` to those names. The largest variant branches are in
  `CRATET`, `MORTS_VBASE` and `REGENT`. The metric reads also cover input,
  establishment, fire and database/report output.

  `fvsSetCmdLine` reaches `FILOPN` before `GRINIT`. The interactive banner
  reads the compile-time metric flag and `VARACD` from `CONTRL`. At that
  point the selected configuration must already supply the banner identity
  and the initialized I/O defaults. Before `GRINIT`, a client can also
  call `FVSDIMSIZES` or `fvsSpeciesCodeC`, and `fvsRestart` can reach
  `GETSTD` and `VARGET` (including `VARGET`'s compile-time restart-layout
  selection). Bind and initialize the selected default before these paths.
  Set `VARACD` during `GRINIT` as the per-variant implementations do, and
  preserve the established restart record layouts when replacing
  `VARGET` and `VARPUT`'s identity tests.

- [x] **SP14 — Converge the manifests (checkpoint).**
  Depends on SP14a.
  Give all 24 variants one common source list plus their own `PRGPRM`, and
  build all 24 programs from it. Acceptance: 24/24 identical, including the
  SP19 Canadian decks. Record the revision as the per-variant comparison
  baseline for SP17.

  Result, 3 December 2026. The native correction for
  [bug 73](FOUND_BUGS.md#73-ons-fire-initialization-leaves-four-species-snag-classes-undefined)
  initializes ON's four plantation indices using their natural counterparts'
  fire coefficients and softwood flags. It changed 126 normalized bytes in
  each of ON's two restart files. All changed bytes were traced to those
  species' fire state. The focused fire and snag regression detects the
  missing initialization on the unfixed build.

  Make and CMake now read `bin/FVS_common_sources.txt` after the native
  `PRGPRM` selection. The list contains 2,252 paths. `MAXSP` is 108 in
  every build. The active species, tree-record and plot limits are still
  native to each variant. Distinct filenames preserve the legacy wrappers
  in Make's flat staging layout. The existing `fvsBlockDataInit` C symbol
  selects one native `BLKINIT_XX`, which keeps that default's original
  initializer order and procedure bindings. BC's `LV2HTCP` is assigned by
  `BLKDAT_BC` at load. This preserves BC's once-per-process default and
  prevents the linked BC routine from initializing that COMMON flag in
  other variants.

  All 24 GNU Make executables and shared libraries built on macOS arm64.
  All 24 suites matched `513a51c5` with the frozen bug 73 source patch and
  `4ce21c56` with only the native bug 73 change applied. Both comparisons
  include the SP19 decks, exit statuses and exact normalized restart bytes.
  First-call library checks passed for IE, BC and ON. The active startup
  images matched native `0cbf738a` for 1,732 IE and 1,776 BC COMMON members.
  The IE planted-control edit was detected, and a no-op Make build compiled
  and linked nothing. CMake generated the
  combined source selections for these three defaults. With the MOD09
  Darwin flags, the IE CMake fire library built with CFIM. The explicit
  conversions in CFIM produce the same GNU Make object bytes. Windows
  Make qualification is tracked in MOD06a.

  **SP17 per-variant baseline.** Use the revision introducing
  `bin/FVS_common_sources.txt`, with NVEL `2503c0de`. The GNU Make input
  fingerprint is
  `a7e058ecc9765cd72d5b9322d73d2e87685e485332419548c5d6099b1ab663e2`,
  the SHA-256 of the sorted JSON map of `prepare_builds.selected_inputs`
  keyed by the 24 variant codes.

## Phase 7. One program

- [x] **SP15 — Single program with a configuration table.**
  Depends on SP14 and its extent/initializer work. Use one `PRGPRM` holding
  the storage maxima and a table of the 24 defaults with identity, active
  extents, metric flag, extension flags and initialization routines.
  Implement the command-line and library selection from SP00(c)/(d),
  including the variant-selection API call, and fail clearly when no
  variant is selected. Route remaining behavioral identity reads through the
  runtime configuration before their first use.

  The table is the one record of which implementation each default uses.
  Binding the dispatchers' procedure pointers from it replaces the 24
  `BINDIMPL_XX` modules, which are deleted. Keep the procedure pointers and
  DISPATCH_UNBOUND: they are the mechanism Stage B's overrides would use.
  Generate a report from the table listing, for each default, the
  implementation bound to every dispatched family, and keep it in the
  parity tests so that it cannot drift from the code.

  Initialize at selection, not at load. The variant is unknown when the
  single library is loaded, so `base/blkinit.c`'s load-time constructor
  cannot run the right BLKINIT routines. Under SP00(d) every client selects
  before any configuration-dependent call, so the selection call (or the
  command-line parse) runs the default's initialization routines once.
  Delete the constructor, and with it its `#error` for compilers without
  one (the MOD06a block on Visual Studio/Intel Fortran).

  Fold `VARACD` into the configuration owner: set it from
  `CFG_VARIANTCD` at selection, so the program has one identity source.
  The value already equals `CFG_VARIANTCD` (SP04), so nothing printed or
  stored changes; the rest of its COMMON block stays for MOD23. SP15 also
  removes the `VARIANTCD`, `LMETRICVAR` and `MAXSP_NATIVE` constants with
  the per-variant `PRGPRM` files.

  Acceptance: every default selects and initializes correctly, including
  the metric startup header, and incompatible selections fail before
  altering state. No `BINDIMPL_XX` module or load-time constructor remains.
  Each default binds the same implementations as its SP14 program, as the
  table report shows, and initialized data read through the API after
  selection matches the SP14 library's first-call values.

  Result, 3 December 2026. The GNU Make `FVS` executable and shared library
  select and initialize one default per process. The executable requires
  `--variant=xx` for model runs, and clients call `fvsSelectVariantC` before
  using the model API. `tests/parity/check_variant_defaults.py --report`
  generates a CSV from the runtime table. All 24 defaults matched the
  SP14 extents, metric and extension flags, and all 4,066 bindings to the
  228 typed dispatch entries matched `5d5becbf`.

  On macOS arm64 with GNU Make and gfortran, initial API dimensions,
  species codes and `baimult` values matched the native SP14 libraries
  for all 24 defaults. The selection checks exercised rejected CLI and
  API calls, idempotent selection, and the BC and ON metric startup headers.
  One executable passed 24/24 variants against the corrected reference
  (`513a51c5` with bug 73 corrected) and 24/24 against SP14 (`5d5becbf`),
  including the SP19 Canadian decks and restart files.

- [x] **SP16 — Build the single program and convert the API clients.**
  Depends on MOD06a's Windows Make qualification.
  Qualify the GNU Make targets introduced by SP15 and add canonical CMake
  targets that compile and link the `FVS` executable and library once.
  CMake needs distinct target names for the two, each with `OUTPUT_NAME FVS`,
  as the per-variant `FVS_${varName}` library target does now. Audit `FVS*`
  globs in the build, harness and test scripts for accidental matches with
  the single-program outputs. BC's CFIM C++ code is linked into the one
  program, so the link step needs the C++ runtime for every configuration.
  Use the SP15 `check_suite.py` template `--program "FVS --variant={variant}"`
  to exercise the existing deck makefiles through the new targets.
  Convert the in-repository API clients (`tests/APIviaR`,
  `tests/APImemTables`) to load `FVS` and select their variant first.
  Qualify the other build paths here, on the single-program recipe, rather
  than on the per-variant recipes SP18 removes (see MOD06a): GNU CMake
  on macOS, Linux and Windows, including the open `FVSsql` and `__declspec`
  gaps, Linux Make, and Visual Studio/MSVC with Intel Fortran if it is to
  be supported.
  Acceptance: fresh, incremental and parallel builds succeed on each
  supported path. The converted clients pass on each supported platform. A
  configuration-dependent API call before selection, and a conflicting
  second selection, return errors without altering state.

  Result, 4 December 2026: done on macOS and Linux (3 December) and on
  Windows (4 December), which also closes MOD06a. The supported build paths
  are GNU Make and GNU CMake. Visual Studio with Intel Fortran is not
  supported for now: its generator branch is kept but has not been built
  (MOD06a). The Linux suite with `--build-system cmake` was not run (see
  the Linux paragraph).

  `bin/CMakeLists.txt` is now one project, configured outside `bin/`
  (`cmake -S bin -B build`). It reads Make's two source lists and defines
  `FVS_program` and `FVS_library`, both with `OUTPUT_NAME FVS`. The library
  has Make's file name (`FVS.so`, `FVS.dll`), so rFVS and the test clients
  load either build. Except under Visual Studio, both link one object
  library compiled once, as Make does. The SQLite, FOFEM, CFIM and API C
  sources are in that library, so `apisubsc.c`'s Fortran references
  resolve. C and C++ compiles receive Make's definitions (`unix` or
  `WINDOWS`, `ANSI`, `SQLITE_THREADSAFE=0`, `SQLITE_OMIT_LOAD_EXTENSION`).
  This closes the macOS `__declspec` gap and removes the need for the
  `-pthread -ldl` link flags. MinGW links use Make's `-static` and
  `--export-all-symbols`. CMake adds the C++ runtime to both links. CFIM
  references no C++ runtime symbol, so Make's `gfortran` link needs no
  change. Visual Studio cannot mix C and Fortran sources in one target, so
  that generator keeps the earlier `FVSsql`/`FVSfofem` split, unqualified.
  Configuring with `bin/` as the build directory now stops before any
  makefile is generated ([bug 84](FOUND_BUGS.md#84-configuring-cmake-in-bin-replaces-the-gnu-makefile)).
  The per-variant CMake generator is removed. Since SP15 every per-variant
  list selects the single program, so this does SP18's CMake part early.

  Glob audit. `prepare_builds.py` read `FVS*_sourceList.txt`, which also
  matches `FVS_sourceList.txt` and offered a variant `_s`; it now reads
  `FVS??`. `.gitignore` did not cover `bin/FVS`, `FVS.so`, `FVS.exe`,
  `FVS.dll` or `FVS_buildDir`, so `copy_working_tree` would have copied an
  in-place build into suite snapshots. They are now ignored, as is
  `/build/`. The makefile's `FVS*_sourceList.txt` is intended (it defines
  the `FVS` targets, and `make clean` removes their outputs).
  `tests/makefile`'s `FVS*` matches only test folders, and the other
  scripts use `FVS??` or explicit names.

  `check_suite.py --build-system cmake` builds the candidate program with
  the CMake targets; references still use Make. The in-repository clients
  now load `FVS` and select IE first: `tests/APIviaR/Rapi.R` (through
  rFVS, with `.C("CfvsSelectVariant", ...)`), both `tests/APImemTables`
  clients, and `check_api_boundary.py`, whose expected limits now come
  from the runtime table (`check_variant_defaults.active_limits`).

  macOS arm64 (gfortran 15.2, GCC 16.2 as Make's C compiler, GNU Make 3.81,
  CMake 4.4.3). Make: a fresh `make all -j8` took 36 s and, after
  `make clean`, a fresh `-j1` 196 s. A no-op compiled and linked nothing.
  An implementation-only edit to ISTFNB_MOD recompiled that object; an
  interface edit also recompiled SUMHED_MOD and the ISTFNB wrapper. Both
  outputs relinked each time, and `make package` wrote both release
  copies. CMake with `gcc-15` and `g++-15` built in 37 s at
  `--parallel 8`, and serially without compilation reuse in 251 s, with
  the same incremental results as Make. With the default Apple Clang 21 C
  and C++ compilers it built in 36 s. The suite
  passed 24/24 against `513a51c5` + bug 73 and 24/24 against `5d5becbf`
  with each of the three builds. Each library passed
  `check_variant_defaults.py` (24/24 first-call images against the SP14
  libraries, rejected and conflicting selections, metric banners), the
  converted boundary check (IE; BC and ON species) and both memory-table
  clients. The Make and GNU CMake libraries export the same 4,653 symbols;
  the Clang library lacks only g++'s `std::pow<int,double>`. The `Rapi.R`
  transcripts match the SP14 library's except for the converted lines, run
  UUIDs and the build-date string, and match each other.

  Linux aarch64 (Debian 13 container, GCC 15.3, GNU Make 4.4.1, CMake
  4.5.1). Make: fresh `-j6` 26 s, fresh `-j1` after `make clean` 113 s,
  the same no-op and incremental results, and `make package`. CMake: fresh
  `--parallel 6` 37 s, serial without reuse 99 s, the same incremental
  results; configuring in `bin/` stopped with `bin/makefile` unchanged.
  Both libraries passed `check_variant_defaults.py` against SP14 libraries
  built there, the boundary check and both memory-table clients, and the
  `Rapi.R` transcripts matched as on macOS. With the Make build, the suite
  passed 24/24 against `513a51c5` + bug 73 and 24/24 against `5d5becbf`,
  both built there. The suite with `--build-system cmake` was stopped
  before it finished and was not rerun. The CMake recipe passed the suite
  on macOS and Windows, and the Linux CMake library passed the same client
  checks as the Make library.

  Before the native Windows run, a cross-compile with MinGW-w64 GCC 14.2 on
  Linux (link only) showed that HEAD's recipe stopped at `libFVSsql.dll` on
  the eight Fortran C-binding API functions that `apisubsc.c` calls (the
  MOD06 gap). The SP16 CMake and Make recipes both linked an `FVS.exe` and
  `FVS.dll` that import only `KERNEL32.dll` and `msvcrt.dll` and export the
  same 5,301 symbols, including `fvsSelectVariantC` and `CfvsSelectVariant`.

  Windows 11 x64, 16 logical processors (Rtools45: GCC 14.3.0
  `x86_64-w64-mingw32.static.posix`, GNU Make 4.4.1; CMake 4.5.1 from pip,
  because Rtools' CMake 3.31 is older than the recipe requires; Python
  3.14, R 4.6.1). Make: a fresh `make all -j16` took 591 s and, after
  `make clean`, a fresh `-j1` 1,782 s. A no-op compiled and linked nothing,
  although MSYS make took 137 s to decide that. The implementation-only
  edit to ISTFNB_MOD recompiled that object, and the interface edit also
  recompiled SUMHED_MOD and the ISTFNB wrapper. Both outputs relinked each
  time. After the edit was reverted, the rebuilt executable differed from
  the fresh one only in its PE time stamps and checksum. Incremental runs
  print Make's harmless "Circular dbstables_mod.mod <- dbstables.o
  dependency dropped" notes. `make package` wrote both release copies.
  CMake chooses its Visual Studio generator when Visual Studio is
  installed, so Windows builds pass `-G "MSYS Makefiles"`. A fresh
  `--parallel 8` build took 1,025 s, and a serial build without compilation
  reuse (`-DFVS_SHARED_GROUPS=`) 3,247 s. A no-op compiled and linked
  nothing in 15 s. The two ISTFNB edits recompiled the same one and three
  objects as Make, in 31 s and 35 s, and relinked both outputs; the
  reverted rebuild again differed only in time stamps and checksum.
  Configuring in `bin/` stopped with `bin/makefile` unchanged. Every Make
  and CMake executable and library imports only `KERNEL32.dll` and the
  Universal C Runtime's `api-ms-win-crt-*` DLLs.

  The Make and CMake builds each passed the suite 24/24 against
  `513a51c5` + bug 73 and 24/24 against `5d5becbf`, both references built
  there with Make. Each library passed `check_variant_defaults.py` (24/24
  first-call images against the SP14 libraries, rejected and conflicting
  selections, metric banners), the boundary check (IE; BC and ON species)
  and both memory-table clients. The two builds' `Rapi.R` transcripts were
  identical, and matched the SP14 `FVSie.dll`'s except for the converted
  lines and run UUIDs. Three test changes were needed on Windows. The
  Python clients close their SQLite connections before removing temporary
  directories. The boundary check tolerates deck files that the loaded
  library still holds open. The R clients set the C locale before loading
  the library, because the MinGW GNU Fortran runtime otherwise ended
  about one R process in three on the first simulation call
  ([bug 85](FOUND_BUGS.md#85-the-mingw-libgfortran-can-abort-an-r-process-after-formatted-io),
  also present with the SP14 library). `check_suite.py` gained
  `--keep-trees`, which keeps the built snapshots for checks such as
  `check_variant_defaults.py --reference-bin`. It also now retries, on
  Windows, the rename that stores a finished run, because a process
  briefly held a freshly written run directory and stopped the first
  CMake suite.

- [x] **SP17 — Verify the single program.**
  Run the full suite for each default, as `FVS --variant=xx` through the
  harness template, against original F77, the corrected reference and the
  SP14 per-variant programs, including the SP19 Canadian decks. Also run
  poisoned storage, multi-stand decks, stop/restart (byte-identical `.stop`
  files), API clients (`fvsDimSizes`, species attributes, tree add/cut),
  timing and memory.
  Acceptance: bit-identical results; coverage limits recorded honestly.

  Result, 4 December 2026 (macOS arm64, GNU Make 3.81, GNU Fortran 15.2).
  `check_suite.py --with-new-decks --program 'FVS --variant={variant}'`
  matched 24/24 against corrected `513a51c5` with the frozen bug 73 patch
  and 24/24 against SP14 `5d5becbf`. The SP14 build inputs matched the
  recorded fingerprint. The comparison covered 355 output and status
  files from 138 model invocations. All 29 `.stop` files matched byte for
  byte after run-ID normalization. The decks include IE `DBReportTest`
  (nine stands), BC `YSM-SkyRanch` (15 stands), ON `ONFocused` (two stands),
  and the IE, BC and ON near-limit restarts. The comparison pairs restarts
  with restarts, preserving the known differences from continuous runs
  (bugs 60 and 70). Original F77 `c2105365` with the recorded R04 and link
  accommodations matched 22/24 under its historical comparison rules.
  BC and ON still stop during original keyword input (bug 5).

  The poisoned `FVS` build also matched 24/24 against each corrected and
  SP14 reference, including all 29 normalized restart files. The harness
  uses the selected default's runtime limits for `MAXSP`, `MAXTRE`,
  `MAXPLT`, `NSPSPE` and `MXFRCDS` in one disposable build. A planted
  inactive real read traps in the runtime fixture. It passes at full
  capacity with the same executable. Poisoning covers supported arrays
  declared in COMMON includes after GRINIT. The generator skipped 11
  logical arrays and nine derived extents. Module state, local storage and
  re-poisoning on resume are outside this check.

  All 24 defaults matched SP14's first-call dimensions, species codes
  and `baimult`, and all 4,066 procedure bindings matched. The selection
  checks covered absent, invalid, repeated and conflicting selections and
  the BC and ON metric banners. The guarded API checks exercised species
  get/set in IE, BC and ON, and tree addition, the existing cut stub and
  the stop/restart entries in IE. `Rapi.R` matched SP14 after accounting for
  the client's initialization lines and generated case IDs. The R and
  Python memory-table clients each verified file and in-memory SQLite
  results across nine IE stands.

  Timing and peak resident memory compare the nine SP13 workloads against
  SP14 on the same macOS host. Both Make builds used `-O2 -ffp-contract=off`.
  Each deck had one warmup per build and eight pairs with balanced, shuffled
  order and fresh case directories. All 72 timed pairs matched the exact
  output comparisons and exit statuses. Measurements cover the model
  processes, excluding input copies and comparisons. For stop/restart,
  wall and CPU times sum both processes and RSS is the larger of the two
  process peaks. The wall-change column is the median within-pair change.

  | Workload | Median wall s, SP14 → FVS | Median CPU s, SP14 → FVS | Median peak RSS MiB, SP14 → FVS | Paired wall change |
  |---|---:|---:|---:|---:|
  | IE `ie` | 0.344 → 0.348 | 0.342 → 0.345 | 16.29 → 18.59 | +0.73% |
  | IE `DBReportTest` (nine stands) | 3.824 → 3.794 | 3.812 → 3.788 | 33.49 → 35.98 | −0.75% |
  | IE `iet02` stop/restart | 0.243 → 0.244 | 0.240 → 0.241 | 16.32 → 18.59 | +0.43% |
  | PN `pnt01` | 0.117 → 0.117 | 0.115 → 0.116 | 15.20 → 17.39 | +0.37% |
  | CA `cat01` | 0.131 → 0.131 | 0.130 → 0.130 | 13.81 → 15.99 | +0.41% |
  | SN `sn` | 0.141 → 0.141 | 0.140 → 0.139 | 14.30 → 16.49 | −0.02% |
  | OC `oct01` | 0.083 → 0.084 | 0.082 → 0.083 | 14.25 → 16.25 | +1.30% |
  | BC `BCVolume` | 0.030 → 0.030 | 0.029 → 0.029 | 14.41 → 15.95 | +0.73% |
  | ON `ONRestart` stop/restart | 0.031 → 0.031 | 0.029 → 0.029 | 11.09 → 11.45 | +0.78% |

  Peak RSS medians increased by 0.35–2.48 MiB. Individual short runs varied
  more than the paired medians, with `BCVolume` pairs ranging from −20.27%
  to +5.26%. A separate GNU `-finstrument-functions` probe of NATCRS,
  FMSVL2 and VOLS matched unprofiled outputs for IE `DBReportTest`, PN
  `pnt01`, SN `sn` and OC `oct01`. The three entry counts agreed in both
  builds across all four decks. In IE they were 309,099, 226,026 and 108,
  with inclusive times of 3.337 → 3.331 s, 2.481 → 2.476 s and
  0.581 → 0.580 s. These inclusive times overlap on nested calls.

  SP17's runs and measurements cover native macOS GNU Make. SP16 records
  the other platform and generator checks. Bugs 24 and 25 still suppress
  the all-fuels and metric burn-conditions reports in the Canadian suite.

- [x] **SP18 — Retire the per-variant builds and names.**
  Depends on SP17. Remove the remaining per-variant source lists,
  build recipes and `FVSxx` targets. Convert the test makefiles,
  `tests/check_test_results_US.sh` and the harness default
  (`DEFAULT_PROGRAM`) to `FVS --variant=xx`; the harness keeps
  building the SP14 revision's `FVSxx` programs as its parity reference.
  Update the README, Contributing.md and parity guidance, with a note for
  outside clients giving the command-line and API replacements for the
  retired names.

  Re-pin the corrected reference to the SP17 revision, which SP17 proves
  identical to both the corrected reference and the SP14 programs, so that
  Phase 8 compares one current build with one reference build rather than
  rebuilding 24 per-variant programs on a cache miss. Keep `513a51c5` and
  original F77 reachable for the separate comparisons MOD27 reports.

  Retire or collapse the tooling that exists only for per-variant
  manifests: the source-list membership checks, the SP02 collision report,
  the inventory assertions about per-variant definitions, the per-library
  symbol comparisons and the 24-image checks such as
  `check_block_data_init.py`. Keep a check only if it still tests the one
  program. Mark rule 3 as historical and drop rule 9's source-list check.

  Acceptance: Make and CMake build one executable and one library, no
  `FVSxx` executable or library is built or installed, and all 24 defaults
  run through the same build and pass the suite against the re-pinned
  reference.

  Result, 4 December 2026. GNU Make uses one explicit `FVS.setup` and one
  package recipe. The 24 transitional source lists and the legacy build
  targets are retired. The deck makefiles select their variant on the FVS
  command line, and the U.S. result script reads the resulting deck outputs.
  The suite defaults to the SP17 program (`3ecc8af7`, NVEL `2503c0de`).
  The SP14, SP19 and original F77 recipes remain accessible in their
  corresponding reference modes. The old per-variant and whole-file audits
  are available at their archived checkpoints.

  All 24 defaults matched SP17 on macOS arm64 before the wrapper retirement.
  The final Make package wrote only `FVS` and `FVS.so`, the old
  `FVSie.setup` target was rejected, and a no-op build compiled and linked
  nothing. The README gives the command-line and library migration paths.

- [x] **SP18a — Retire the internal legacy external wrappers.**
  Depends on SP18 and MOD15. Use the
  [MOD15 call-site inventory](MODULE_INVENTORY.md#mod15-procedure-interface-closure-and-sp18a-handoff)
  for the wrappers in `dispatch/` and the old files MOD10–MOD14 kept for
  legacy callers. Import the callees in variant-guarded branches once the
  shared source set links their modules. Resolve the CMDLINE and OPLIST
  module cycles before removing those checked wrappers. Keep wrappers for
  deferred defects and documented MOD09 consumers until their contracts
  permit removal. Remove the remaining unused wrappers. Narrow rule 6 to
  the documented API boundary in MOD09's
  inventory (the `fvs*` entry points and their C bindings), and replace
  the per-library check that every previously exported symbol survives
  with a check of that boundary.
  Acceptance: every remaining wrapper is listed with its reason; the
  documented API boundary is unchanged; all 24 defaults pass the suite.

  Result, 4 December 2026. Moved 52 guarded call sites to their checked
  modules and closed the eight CMDLINE and OPLIST cycle calls. The command
  and restart operations now import checked I/O and serializers. FILCLOSE
  owns file cleanup independently of FILOPN, and OPLIST and MCNVRT share
  the same OPKEY translation tables. Removed 884 forwarding wrappers.
  The [current wrapper inventory](MODULE_INVENTORY.md#sp18a-retained-external-wrappers)
  records the public API adapters and all seven wrappers retained for 12
  deferred sites, including the two BC SEILTDG calls (bug 86).

  Make, CMake and the five-dimension poisoned Make build each matched
  SP17 for all 24 defaults, including the 29 UUID-normalized restart
  files. The GNU library checks covered the 68 pinned API symbols,
  first-call data for every default, selection guards, guarded species
  operations and IE tree/restart calls. The R API transcript and both
  memory-table clients passed with each build. Focused IE, BC and ON
  comparisons matched SP14 and SP19. Original F77 matched IE and
  reproduced the two Canadian keyword-input failures. Platform
  verification for this task used macOS arm64. SP16 records the earlier
  platform qualification. A disposable interface edit verified recompilation
  of FILCLOSE and its checked command and file dependents. The current source
  inventory, screen-output, RNG, database and Canadian repair checks passed.

## Phase 8. State ownership in the single source set

MOD17 defines the storage and restart method. MOD18 applies it to the
pilot, MOD19 to the report, visualization and database blocks, and MOD20
to the extension blocks. Expand MOD21–MOD26 into block-by-block tasks.
The poisoned-storage mode covers public module arrays as well as COMMON
arrays, so arrays keep their coverage when they move. Each COMMON block is
migrated once, with storage already sized to the maxima and native counts
held as active extents. Refresh the state inventory as dependencies
become clearer, and audit initialization and serializer changes in every
batch. If a family needs another family's state first, migrate the
prerequisite batch without introducing a module dependency cycle.

- [x] **MOD17 — Define the storage and restart migration method.**
  Depends on MOD04, SP05 and SP06. Resolve each affected EQUIVALENCE and
  COMMON alias before moving its declarations. Inspect GETSTD/PUTSTD and
  extension serializers, including seed packing, workspace overlays, record
  order and the `IOSUM`/`ROSUM` 22/20-row alias. If legacy and module users
  must coexist, keep one backing store rather than synchronized copies.
  Acceptance: the first state migration has a concrete single-storage design
  and restart checks. Unsupported storage associations are deferred
  explicitly; restart format changes and new serialization frameworks are
  outside scope.

  Result, 4 December 2026. The [MOD17 method](MODULE_INVENTORY.md#mod17-storage-and-restart-migration)
  records one backing store per block, the numeric and character restart
  sequence, the legacy word views and the deferred associations. MOD18's
  pilot is `/SCREEN/`, with the existing BLKDAT assignments, SCREEN and
  NOSCREEN behavior, and LSCRN at logical slot 40. A fresh resume keeps
  the default output unit from variant initialization.

  On macOS arm64 with GNU Fortran 15.2, all 24 defaults matched SP17 and
  immediate `cbbd63f6`, including 29 UUID-normalized `.stop` files. Both
  mixed-build directions passed on the screen, IE tree-file and climate
  decks and the IE, BC and ON near-limit restarts. Disposable controls
  checked shared SCREEN storage and the 20-word IOSUM prefix mapping.

- [x] **MOD18 — Migrate a small state-block pilot.**
  Depends on MOD17. Select a low-coupling block from MOD04, with understood
  initialization and no unresolved overlay. Move its declarations into one
  owner module and update all consumers and initializers. Preserve types,
  dimensions, visibility, initialization timing and lifetime. Acceptance: no
  duplicate storage/declarations remain for that block, two successive stands
  preserve reset behavior, and relevant restarts and outputs match.

  Result, 4 December 2026. [SCREEN_MOD](MODULE_INVENTORY.md#mod18-pilot-design)
  owns JOSCRN and LSCRN. The 32 scopes that use the state import it from
  the module. All 24 BLKDAT assignments and the logical restart slot
  are preserved. The unused includes and the legacy `screen_` data
  symbol were removed.

  GNU Make and CMake each matched SP17 and immediate `0d01370d` for all
  24 defaults on macOS arm64 with GNU Fortran 15.2, including 29
  UUID-normalized restart files per build. The six focused restart
  cases passed in both directions with each reference. In the
  three-stand screen test, the first and third stands used unit 76 and
  a fresh resume routed their screen output to unit 6. The frozen
  SUMHED fixture, 68 API symbols, first-call data for all defaults,
  IE/BC/ON API checks, normalized R API transcript and both
  memory-table clients passed.

- [x] **MOD19 — Migrate reporting and database state.**
  Depends on MOD18; bug 66 first. Cover output controls, summaries and
  database state in separate groups. Preserve handle ownership,
  prepared-statement lifetime, output-unit sharing and summary accumulation
  order. Acceptance: report and database content, cleanup/error paths and
  multi-stand resets match; no connection or statement acquires a different
  lifetime incidentally.

  Result, 4 December 2026. [Bug 66](FOUND_BUGS.md#66-batched-database-writers-leave-their-transaction-open-after-a-failure)
  was repaired first. Each of the 12 batched writers now ends only a
  transaction that its own BEGIN opened. The state then moved in three
  groups to the owners in the [MOD19 design](MODULE_INVENTORY.md#mod19-report-visualization-and-database-state).
  The report group covers OUTCOM/OUTCHR, SUMTAB, FVSSTDCM and GENRCM. The
  visualization group covers SVDATA, SVDEAD and SVRCOM. The database group
  covers DBSCOM/DBSCHR and DBSTK/DBCHR. Each module declares the original
  members with the same types and dimensions. 226 scopes import them, and
  87 unused includes were removed. The IOSUM and SVS seed views moved with
  their storage, and the DBSBLKD and SVBLKD values became module DATA. The
  restart transfers, connection indices and C-owned statements are
  unchanged. The exported COMMON data symbols were removed; no documented
  API or in-tree client uses them.

  The bug 66 repair alone matched SP17 and immediate `e8edf359` for all 24
  defaults. With the full migration, GNU Make and CMake each matched both
  references, including the 29 UUID-normalized restart files. These runs
  used macOS arm64 with GNU Fortran 15.2. The transaction check passed
  nine cases, which cover failures inside and outside a caller's
  transaction and a refused COMMIT.

  No regression deck writes FVSSTAND output, so a two-stand IE fixture added
  FVSSTAND, SVS files, ECHOSUM and first-stand database output. Its
  continuous run matched across the `e8edf359`, bug 66, Make and CMake
  builds. Both stands wrote FVSSTAND records, and only the first wrote
  its requested database reports. That fixture and the IE tree-file,
  climate and IE/BC/ON near-limit restarts each passed three same-build
  controls. Mixed-build resumes between `e8edf359` and both new builds
  passed in both directions. Beyond the suite comparator's rules, these comparisons
  masked only the FVSSTAND run date and time. They also ignored the
  denormal warning that only the Make build prints on stderr.

  A disposable probe checked all 41 IOSUM prefix lengths, both SVS seed
  views and the load-time defaults; its planted row-stride change failed.
  The screen and RNG fixtures, inventory tests, first-call data for every
  default, 68 API symbols and IE/BC/ON API checks passed. The normalized R
  API transcript and both memory-table clients also passed with each
  build.

  Bug 87 is pre-existing: after a fresh resume, FVSSTAND output goes to
  `fort.27`. The poisoned-storage mode was not run. Eight SVS arrays sized
  by MAXSP, MAXTRE or MAXPLT are now module variables, which that mode does
  not cover.

- [x] **MOD20 — Migrate extension state.**
  Depends on MOD18 and needed core/configuration modules. Work separately
  through fire/fuels, regeneration, disease, cover, climate, economics and the
  other live extensions identified in MOD04. Acceptance: each selected layout
  and initializer is represented, enabled/disabled extension state remains
  consistent and extension stop/restart data is unchanged.

  Result, 4 December 2026. First, the poisoned-storage mode was extended to
  public module arrays. Before MOD20, MOD19's eight SVS arrays had dropped
  out of it. With the extension, the `e04c9d7b` tree passed the
  five-dimension poisoned suite against SP17 and itself for all 24 defaults.

  The extension blocks then moved in eight groups: fire/fuels,
  establishment, mistletoe/NISI, root disease, climate, cover, economics
  and the other extensions. The [MOD20 design](MODULE_INVENTORY.md#mod20-extension-state)
  lists 27 owner modules, one per include file, and FFERT_BASE_MOD's
  variables for the inline FFCOM. 958 scopes import their members, and 223
  unused includes were removed. MOD24's DMRNCM and RRANN stay in COMMON, in
  two new includes. DMBLKD's values became module DATA. ESHAP2_MOD owns the
  integer views that five establishment routines declared through local
  EQUIVALENCE. FMOPCM and HVDNCM have no consumer and were left unchanged.
  All 926 restart transfers of the moved members stay within each member's
  own storage. The serializers keep their order.

  GNU Make, CMake and the five-dimension poisoned Make build each matched
  SP17 and immediate `e04c9d7b` for all 24 defaults, including the 29
  UUID-normalized restart files. These runs used macOS arm64 with GNU
  Fortran 15.2. The poisoned build covers the same 364 arrays as before;
  143 of them are now in MOD20 modules.

  No regression deck restarts cover, root disease, NISI biocontrol or
  fertilizer. Four focused decks did: IE `DBReportTest` (root disease
  with fire, mistletoe, economics and carbon reports), a two-stand IE cover
  deck, BC `BCBiocontrol` and an AK fertilizer deck. The suite's AK, SN, EM,
  IE tree-file, IE climate, BC and ON restart decks ran as well. Each of
  these eleven cases passed three same-build controls. Mixed-build
  resumes between `e04c9d7b` and each new build passed in both directions.
  Continuous runs of the new cover, biocontrol and fertilizer decks also
  matched. First-call data for every default, the IE/BC/ON API checks,
  the normalized R API transcript and both memory-table clients passed
  with each build. The inventory, transaction, screen and RNG fixtures
  also passed.

  A first fertilizer deck read no tree records and found bug 88. FERTILIZ
  on a stand without trees divides zero by zero, and this build traps it,
  as `e04c9d7b` and original F77 do. FFCOM is not in the restart data,
  as in original F77.

- [x] **MOD21 — Migrate variant-specific state and tables.**
  Depends on MOD18 and the relevant extension batches. Cover native layouts,
  regional COMMON definitions and ORGANON state one family at a time.
  Acceptance: matching variable names do not conceal different types, species
  orders or dimensions; each configuration preserves its own state and
  initialization. Species storage is padded to the maximum by SP05; do not
  pad or unify any other incompatible layout without evidence.

  Result, 4 December 2026. Moved 28 COMMON blocks for growth and calibration,
  regional tables, BC site and volume, AK crown ratios and the FVS-side OC/OP
  ORGANON adapter. The [MOD21 inventory](MODULE_INVENTORY.md#mod21-variant-specific-state-and-tables)
  lists each owner. The move preserved BC's 15-species derived-type fields,
  ORGANON's 2,000-tree arrays, AK's load-time coefficients and the existing
  stand initialization and restart transfers.

  GNU Make, CMake and the five-dimension poisoned Make build each matched
  SP17 and immediate `2c85aaf6` for all 24 defaults, including 29
  UUID-normalized restart files. These runs used macOS arm64 with GNU
  Fortran 15.2. Poisoning still covers 364 arrays, of which 121 now live
  in MOD21 modules. Thirteen focused restart cases passed in both
  directions between `2c85aaf6` and each of the Make and CMake builds,
  with three same-build controls per case. The cases cover all variant
  restart payloads, including BC near the tree limit and AK with active
  CRNMULT settings. Multi-stand continuous runs matched for those AK
  settings and for OP with western hemlock.

  All 68 documented API symbols resolved. First-call data for all 24
  defaults, the IE/BC/ON API checks, the normalized R API transcript and
  both memory-table clients passed with all three builds. The inventory,
  database transaction, RNG and screen-output fixtures passed. An incremental
  BCPLOT_MOD interface edit rebuilt its BC and restart dependents, and
  restoring the interface rebuilt them again.

  The ORGANON library keeps INFO and SITEFPRM. The latter's incompatible
  H1 views and shared coefficient cache are recorded as
  [bug 90](FOUND_BUGS.md#90-organons-western-hemlock-curves-overwrite-each-others-cached-coefficients).
  AK's fresh resume loses previously applied CRNMULT settings in both
  versions ([bug 91](FOUND_BUGS.md#91-an-ak-restart-loses-active-crown-ratio-multipliers)).

- [x] **MOD22 — Migrate tree arrays and shared workspaces.**
  Depends on MOD17–MOD18 and the required preceding state batches. Treat
  ARRAYS and workspace blocks as separate high-coupling migrations. Preserve
  the active tree limit from SP06, tree ordering, compression/tripling
  behavior and intentional storage reuse. Acceptance: all readers, writers,
  aliases and serializers use the same storage; boundary tree counts and
  relevant compression/restart paths match. Do not introduce allocatable tree
  storage in this step.

  Result, 4 December 2026. Migrated WORKCM first and checked all 24
  defaults before moving ARRAYS. The [MOD22 inventory](MODULE_INVENTORY.md#mod22-tree-arrays-and-shared-workspaces)
  lists the new owners and each shared view. The tree records keep their
  fixed capacities, and the active limits and record order follow the
  existing variant logic. GETSTD and PUTSTD still transfer IDTREE twice,
  using its integer and real views. The workspace views share their
  original offsets, including the mixed-type views of WK6 and WORK1.

  GNU Make, CMake and the five-dimension poisoned Make build each matched
  SP17 and immediate `7d8ba7e6` for all 24 defaults on macOS arm64 with GNU
  Fortran 15.2. All 29 UUID-normalized restart files matched. The IE, BC
  and ON near-limit decks also resumed in both directions between
  `7d8ba7e6` and each of the new Make and CMake builds. The poison run
  still covers 364 arrays. The focused IE deck produced matching SVS
  files across two stands and exercised thinning, compression and HTGSTOP.

  The API filled IE, BC and ON to 3,000, 4,000 and 6,000 tree records,
  respectively. It preserved the IDs and attributes and rejected one more
  record. The 68 documented symbols, first-call data for all 24 defaults,
  IE/BC/ON API checks, normalized R transcript and both memory-table
  clients passed. The inventory, poison, screen, RNG and database
  transaction fixtures passed. Incremental Make rebuilt compression,
  both serializers and the SVS consumers after interface edits to their
  owners and after restoring those interfaces.

- [x] **MOD23 — Migrate stand and cycle control state.**
  Depends on the supporting MOD19–MOD22 batches. Split CONTRL, PLOT, operation
  scheduling and remaining core blocks by actual declaration/storage units.
  Preserve GRINIT defaults, keyword overrides, treatment sequencing and
  stand/cycle reset boundaries. `VARACD` is already set from the
  configuration owner (SP15); move its declaration with the rest of its
  block, or replace its reads with `CFG_VARIANTCD` if that leaves nothing
  printed or stored changed. Acceptance: successive stands, repeated
  library entry and interrupted/resumed projections preserve control flow and
  results, with no accidental default initialization from the new modules.

  Result, 4 December 2026. Moved command controls and the keyword table
  first, followed by operation scheduling, plot state and stand controls.
  The [MOD23 inventory](MODULE_INVENTORY.md#mod23-stand-and-cycle-control)
  records the module owners, load-time initializers and the `WKSTR3`
  character alias. `VARACD` still comes from SET_VARIANT_CONFIG or CHGET,
  and all six restart serializers retain their transfer order. The sole
  PLTCHR backing store is in PLOT_MOD to preserve the character layout
  affected by an existing FIAVBC write before ECOREG.
  [Bug 92](FOUND_BUGS.md#92-fiavbc-writes-before-an-ecodivision-field-that-contains-no-digits)

  Make, CMake and the five-dimension poisoned Make build matched SP17 and
  immediate `af612a14` across all 24 variants on macOS arm64 with GNU
  Fortran 15.2. All 29 UUID-normalized restart files matched. The two-stand
  IE deck exercised a continued event expression and conditional thinning,
  keyword overrides, and the next stand's defaults and screen routing.
  Its two stop years and the IE, BC and ON near-limit decks resumed in
  both directions between `af612a14` and each of the new Make and CMake
  builds. The poison run still covers 364 arrays.

  All 68 documented API symbols, first-call data for all 24 variants,
  repeated R library entry and both memory-table clients passed. The
  inventory, screen, RNG, database transaction and poison fixtures passed.
  An incremental Make build rebuilt the operation readers and both main
  restart serializers after an OPCOM_MOD interface edit and after its
  restoration. The next Make build did no work.

- [x] **MOD24 — Migrate RNG and persistent helper state.**
  Depends on MOD08, MOD17–MOD18 and the relevant model batches. Cover model
  and extension RNGs plus SAVE/DATA locals identified in MOD04. Leave locals
  local where appropriate; module scope must not silently extend their
  lifetime. Preserve seed representation, draw order and entry behavior.
  Acceptance: fixed-seed runs, reseeding, successive stands and stop/resume
  reproduce the corrected reference exactly; no reset or stream is shared
  differently. An undefined-state repair requires a separate bug-fix task.

  Result, 4 December 2026. RANCOM, ESRNCM, DMRNCM and RRANN became
  variables of the modules that already held their generators: RANN_MOD,
  ESRANN_MOD, DMRANN_MOD and RDRANN_MOD. Each stream keeps separate state.
  The two-real restart views `RSEED`, `ESSEED`, `SEED0` and `SEED1` are
  EQUIVALENCE overlays in those modules, so PUTSTD, GETSTD, RDPPPT and
  RDPPGT transfer the same words in the same order. The initialization and
  reseed sites are unchanged. No procedure-local SAVE or DATA object moved:
  the live index lists the same 870 procedure scopes before and after. The
  [MOD24 inventory](MODULE_INVENTORY.md#mod24-random-number-streams-and-saved-helpers)
  records the owners.

  Make, CMake and the five-dimension poisoned Make build matched SP17 and
  immediate `9d390e17` across all 24 variants on macOS arm64 with GNU
  Fortran 15.2. The poisoned build covers the same arrays as `9d390e17`. A
  library probe made 80,000 interleaved draws from the base, establishment,
  NISI and root-disease streams, with reseeds and resets, and matched both
  references in every draw and seed. Focused decks ran two IE stands with
  RANNSEED, ESRANSD and RSEED reseeds, establishment, root disease and SVS,
  and a BC NISI deck with DMSED. Their continuous runs matched both
  references. Resumes at 2000, 2010 and 2024 matched in both directions
  between each new build and each reference, and the restart files were
  identical apart from run identifiers.

  All 68 documented API symbols, first-call data for all 24 variants, the
  IE, BC and ON API checks, the normalized R API transcript and both
  memory-table clients passed. The inventory, screen, RNG callback, database
  transaction, poison and build-support fixtures passed. After an interface
  edit to RANN_MOD, an incremental Make build recompiled the module and
  exactly its 87 direct importers and relinked. Restoring the edit did the
  same, and the next Make build did no work.

  The restart checks found two defects that are present in corrected
  `3ecc8af7`. The original F77 restart routines have the same omissions. A
  BC restart loses all NISI model state, not only its stream, and this
  accounts for BC's part of bug 70.
  [Bug 93](FOUND_BUGS.md#93-a-bc-restart-loses-the-nisi-dwarf-mistletoe-model-state)
  A fresh resume of an SVS stand without the fire model divides by zero in
  FMSFALL.
  [Bug 94](FOUND_BUGS.md#94-a-resumed-svs-stand-without-the-fire-model-divides-by-zero-in-fmsfall)
  Both remain for separate repair tasks.

- [x] **MOD25 — Reconcile initialization.**
  Depends on MOD19–MOD24 and SP07. SP07 has already replaced the per-variant
  BLOCK DATA units; verify the initialization owner for every migrated object
  and the distinction between process, stand, cycle and call lifetime. Remove
  any remaining obsolete BLOCK DATA unit only after its initialization has a
  proven replacement and its source-list/archive linkage is checked.
  Acceptance: no lost initializer, conflicting initializer or duplicate
  storage; fresh-process, repeated-stand and restart paths all match.

  Result, 4 December 2026. No BLOCK DATA unit remains. SP07 turned the
  per-variant units into the routines that variant selection calls, and
  MOD19, MOD20 and MOD23 replaced the five shared units with module DATA.
  Make links objects and CMake links one OBJECT library, so no archive
  selection can drop an initializer. A CMake build's 18 members with module
  DATA held the same bytes at load as the Make build's. The
  [MOD25 table](MODULE_INVENTORY.md#mod25-initialization-owners) gives each
  of the 71 owner modules' load-time DATA, selection routines, stand
  initializers and restart readers. No member has both module DATA and a
  selection-time assignment.

  The new `tests/parity/check_state_images.py` compares the storage of all
  1,817 members of the 95 SP17 COMMON blocks with SP17. It hashes each
  member when the library loads, after variant selection, after the command
  line and after every return from FVS, in all 138 FVS invocations of the
  24 deck makefiles. Invocations without restart options stop at every stop
  point, so the trace covers each stand's initialization, every cycle and the
  next stand. Restart writes and resumes run as the program runs them. On
  macOS arm64 with GNU Fortran 15.2, all 14,585 checkpoints matched. Only
  CASEID, which differs between two SP17 runs, was masked. Every member has
  one declaration in its owner, with the SP17 size and no new overlap, and
  the library exports no COMMON block besides PLTCHR, INFO and SITEFPRM.
  Planted changes to an AK DATA value, an IE BLKDAT value, an IE GRINIT
  default and a GETSTD restore failed at load, at selection, at the first
  stand return and in the resumed invocations only. A planted second
  declaration of JOSCRN failed the static check.

- [x] **MOD26 — Retire superseded declaration includes and bridges.**
  Depends on MOD25. Reconcile MOD04 with every live manifest and auxiliary
  target. Remove replaced declarations and temporary adapters only when all
  consumers have migrated. Keep executable include fragments and independent
  third-party headers unless a separate task covers them. Acceptance: all
  in-scope internal state has one authoritative module definition; any named
  COMMON required by an external boundary is explicitly documented. No live
  caller depends on a removed include, and no dormant code is deleted merely
  because it is outside this migration.

  Result, 4 December 2026. MOD18–MOD24 had already deleted each declaration
  include as its block moved. The last three were FMOPCM, HVDNCM and FMSNGL,
  declarations for the Parallel Processing Extension, which is not in this
  repository. No scope included them and neither library had their storage,
  so MOD26 removed them from the source and include lists and deleted them.
  The selected Fortran includes outside NVEL are now PRGPRM, FMPARM and
  RDPARM, which hold named constants only. The
  [MOD26 inventory](MODULE_INVENTORY.md#mod26-retired-includes-and-remaining-common)
  documents the remaining named COMMON: PLOT_MOD's PLTCHR, kept while bug 92
  depends on its layout, and ORGANON's INFO and SITEFPRM at the library
  boundary. No state bridge or adapter remains. The inventory now records
  each former block's owner, and its tests fail on a new COMMON block, a
  variable in an include or an owner without state. Its owner groups, the
  build lists, the CMake project, the README, Contributing.md and the parity
  guide agree with the live selection. The API clients read no COMMON
  symbol.

  GNU Make, CMake and the five-dimension poisoned Make build each matched
  SP17 and immediate `f67e2423` for all 24 defaults, including the 29
  UUID-normalized restart files, on macOS arm64 with GNU Fortran 15.2. The
  poisoned build covers the same 364 arrays as before. The state-image check
  also passed on this tree, with the same counts as in MOD25. An incremental
  Make build after the removal compiled and
  linked nothing, removed the three staged copies and left the next build
  with no work. First-call data for all 24 defaults, the IE, BC and ON API
  checks, the R API transcript (identical to SP17's apart from UUIDs) and both
  memory-table clients passed. The inventory, build-support, screen, RNG
  callback, poisoned-storage, database transaction, Canadian and NVEL
  fixtures passed.

## Phase 9. Acceptance

- [x] **MOD27 — Complete the module and shared-data acceptance review.**
  Depends on MOD15, MOD26, SP18 and SP18a. Reconcile both inventories, run the full
  corrected-reference suite for every default configuration and report the
  separate SP19 and original-F77 results. Exercise the supported build paths, public
  library calls, relevant extensions, multi-stand execution and stop/restart.
  Refresh focused cases where standard decks do not reach a migrated path.
  Acceptance: checked internal interfaces, authoritative state declarations,
  reliable dependency builds, one program for all 24 variants and no new
  output differences. Record unresolved variant/platform coverage honestly;
  deferred in-scope work prevents claiming full completion. Update the
  current-facing build/contribution guidance and add concise outcomes here.

  Result, 4 December 2026, at `53d883ae` (NVEL `2503c0de`). The acceptance
  criteria hold for all in-scope code except the deferred items listed at
  the end of this result. The source changes since Phase 8 are confined to
  test tools and documentation.

  *Inventories.* The [MOD27 reconciliation](MODULE_INVENTORY.md#mod27-acceptance-reconciliation)
  accounts for the 111 external procedures outside NVEL and ORGANON: the
  MOD09 API, the 24 load roots, the `fvs*` symbol family, seven wrappers
  for deferred bugs and the EXBM and EVTACT ENTRY groups. A diagnostic build
  with `-Wimplicit-interface` found 52 implicit model call sites. All are
  listed: 12 deferred wrapper calls, 25 ENTRY calls and 15 foreign-library
  calls. The other sites are inside NVEL and ORGANON or call the SQLite
  wrapper. Object references agree, and no model object calls an API
  wrapper. The index had filed VOLS_ORGANON, GETORGV_ORGANON and
  ORGTRIP_ORGANON with the ORGANON library, which hid two foreign calls
  from MOD15's table. `module_inventory.py` now classifies them as
  FVS-side adapters. The state inventory is unchanged from MOD26.

  *Full suites (macOS arm64, GNU Fortran 15.2, GNU Make 3.81).* With GNU
  Make, all 24 defaults matched corrected SP17 `3ecc8af7` and a fresh build
  of the immediate `53d883ae`, covering 355 output and status files from
  138 invocations and 29 UUID-normalized restart files. The separate
  comparisons also passed: 24/24 against SP19 (`513a51c5` with the bug 73
  patch) and 24/24 against the SP14 per-variant programs. Original F77
  `c2105365` matched 22/24; BC and ON still stop during original keyword
  input (bug 5). The CMake build (Apple Clang C and C++) and the
  five-dimension poisoned Make build each matched SP17 and the immediate
  build for all 24 defaults. The poisoned build excludes the same 20 logical
  and derived-extent arrays as before. `check_state_images.py` matched
  SP17 for all 1,817 members of the 95 former COMMON blocks at 14,585
  checkpoints in 138 invocations. Only CASEID was masked, as in MOD25.

  *Focused cases.* The decks from MOD18–MOD24 were run again where the
  standard decks do not exercise the migrated path. They cover three-stand
  screen routing, two stands with FVSSTAND, SVS, ECHOSUM and database
  reports, IE cover, AK fertilizer, IE `DBReportTest` and BC biocontrol, the
  restart payload of every variant, the IE, BC and ON near-limit restarts,
  and the base, establishment, root-disease and NISI random streams with
  reseeds. Apart from the three resumes described next, each continuous run
  and each stop/resume matched SP17 with the Make and CMake builds, including resumes from SP17 by each build and
  resumes by SP17 from each build: 29 cases and 44 modes. Only the run date
  and time in FVSSTAND records were masked, as in MOD19. Three RNG resumes
  reach [bug 94](FOUND_BUGS.md#94-a-resumed-svs-stand-without-the-fire-model-divides-by-zero-in-fmsfall).
  Every pairing with the Make build stopped with the same trap as SP17,
  with identical output before it. The CMake build has no floating-point
  traps, so its resumes continued, as bug 94 records.

  *Build paths.* macOS: Make built fresh with `-j8` and with `-j1` after
  `make clean`. CMake built at `--parallel 8` and serially without
  compilation reuse. A no-op compiled and linked nothing on either path, and
  `make package` wrote both release copies. On each path, an
  implementation-only ISTFNB_MOD edit recompiled that module and relinked;
  an interface edit also recompiled SUMHED_MOD. A SCREEN_MOD interface edit
  recompiled the module and its 32 importing files, and each restoration did
  the same. Configuring CMake in `bin/` stopped and left `bin/makefile`
  unchanged. GNU Make 3.81 compares whole seconds. A restoration made in
  the same second as the previous build therefore went unnoticed in a first,
  scripted pass; the results above used a one-second gap. Linux aarch64
  (Debian container, GCC 15.3, GNU Make 4.4.1, CMake 4.5.1): Make and CMake
  each passed the suite 24/24 against SP17 and the immediate build, both
  built there. The Make clean, no-op, package and SCREEN_MOD checks matched
  macOS, as did the CMake no-op and SCREEN_MOD checks. Windows was not run
  natively after Phase 8. A MinGW-w64 GCC 14 cross-build on Linux, link
  only, built `FVS.exe` and `FVS.dll` with both recipes. They import only
  `KERNEL32.dll` and `msvcrt.dll`, and both DLLs export the same 6,149
  symbols, including the variant-selection entries. SP16's native Windows
  qualification predates Phase 8.

  *Library calls.* On macOS and on Linux, the Make and CMake libraries each
  matched SP17's first-call data for all 24 defaults and passed the
  selection guards. They also passed the IE, BC and ON API checks
  (including the 68 documented symbols and IE's tree and restart entries)
  and both memory-table clients. The `Rapi.R` transcript matched SP17's
  after UUID masking. On macOS the Clang CMake library lacks only g++'s
  `std::pow<int,double>` among the Make library's exports, as in SP16.

  *Fixtures.* The inventory, corrected-reference, suite-status,
  build-support, ISTFNB, RNG callback, poisoned-storage, database
  transaction, Canadian (formats and decks), NVEL repair and NVEL parsing
  checks passed. `check_comparator.py` had needed the retired evidence
  format. It now reads the suite's stored runs and uses the suite's own
  comparison. An unchanged copy and rewritten header metadata are accepted;
  13 single changes to text, database values, schema, case links, rows,
  files, an exit status and a restart byte are rejected. The header
  normalization passed on every header line of the IE and ON listings.

  *Deferred at the initial review.* EXBM and EVTACT remained external ENTRY
  groups (bugs 13 and 74). Twelve calls used the seven legacy wrappers for
  bugs 77–80, 82, 83 and 86. PLTCHR remained a named COMMON for bug 92. The
  library boundaries (NVEL, ORGANON with INFO and SITEFPRM, SQLite, FOFEM and
  CFIM) are outside this plan's scope. Coverage limits: no native Windows
  run since Phase 8, and Intel/Visual Studio is unsupported. Bugs 24 and 25
  still suppress two Canadian fire reports. Restart defects 60, 70, 87 and
  91–94 are preserved as recorded. Make and CMake builds differ on
  floating-point exceptions.

  *Closure, 4 December 2026.* Repaired bugs 13, 74, 77–80, 82, 83, 86 and 92.
  EXBM and EVTACT now use checked module interfaces, the seven deferred
  wrappers were retired, and PLOT_MOD owns the former PLTCHR members as
  ordinary module variables. The diagnostic build found only the original
  15 foreign call sites outside the NVEL, ORGANON and SQLite library code.
  [Updated reconciliation](MODULE_INVENTORY.md#mod27-acceptance-reconciliation)

  Make, CMake and the five-dimension poisoned Make build matched SP17
  and `3ae58670` for all 24 defaults on macOS arm64, including the 29
  UUID-normalized restart files. SP14 and SP19 each matched 24/24. The
  original F77 result remains 22/24, with BC and ON stopping during keyword
  input. Both current libraries passed the first-call, public API, R reentry
  and memory-table checks. An EVTACT_MOD interface edit rebuilt all four
  importing files after the edit and again after restoration. The next Make
  and CMake builds did no work. Linux and Windows coverage is as reported above.

  Focused checks exercised BMIN and ALSOTRY with echo on and off in IE, BC
  and ON, including a continued ALSOTRY expression. Both BC large-tree
  growth call paths matched in the V2 calibration and projection deck.
  IE's explicit Region 6 board-foot methods 3 and 4 change as documented in
  bug 79. A bounds-checked FIAVBC probe verified that the invalid-division
  warning survives without altering the neighboring plot fields. The
  previously recorded fire-report and restart defects remain separately
  tracked in FOUND_BUGS.md.

  The state audit matched all 1,817 former COMMON members at 14,585
  checkpoints in 138 invocations, masking only CASEID. The untouched SP17
  audit found the expected `PLTCHR.DBCN` difference in `IEDiag`. The matching
  audit used `--with-bug-92`, which applies only the substring guard to the
  disposable SP17 reference and includes DBCN in the exact comparison.

The principal effort is complete after MOD27. Its acceptance does not require
derived-type conversion, an independent-instance API, concurrent execution,
user-selectable components or merged variant implementations.

## Conditional follow-on A: configurable components (Stage B)

Stage B starts with SP20 after SP17 and the state-ownership work in
MOD17–MOD26 (SP00(a)). Treat component substitutions, especially diameter
and height growth, as documented research use.

- [x] **SP20 — Configuration model and report.**
  Define a configuration as a default variant plus per-component overrides.
  Specify the selection syntax (a keyword or file). Print a report at the
  start of each run listing every component, the variant it comes from, and
  the species mapping. Database schema additions need explicit authorization.
  Acceptance: a design is agreed, and output is unchanged when there is no
  override.

  The base is the variant already selected by `--variant=xx` or
  `fvsSelectVariantC`. It supplies the native species order, dimensions,
  initialization and default dispatch bindings. An omitted component
  inherits the base. A component entry selects its own donor. Setting an
  entry to the base is an explicit identity selection. A different donor
  requires an SP21 mapping and qualification of that component in SP22 or
  SP23 before it can be selected. Check the complete file before opening
  model input or resetting the run's command state.

  Use `FVS --variant=ie --component-config=components.txt --keywordfile=stand.key`.
  The text file takes one `component=variant` entry per line, with a limit
  of 255 characters per line. It accepts blank lines, `#` comments and
  case-insensitive two-letter variant codes. Use the component names shown
  in the report (`bark-ratio`, `crown-width`, `height-diameter`, `crown`,
  `mortality`, `establishment`, `fire`, `snags`, `diameter-growth` and
  `height-growth`). Volume selection continues through the existing
  keywords and NVEL. Duplicate entries, unknown names or codes, and donor
  requests that lack a qualified mapping are configuration errors. Library
  clients can supply the same option in `fvsSetCmdLineC` after selecting the
  base. Use a path without whitespace in the library command string.
  Invalid configurations return status 8 to a library caller and exit 1
  from the executable, with a diagnostic on standard error.

  With this option, FVS prints one report on standard output during run
  setup, before keyword or restart input. It identifies the source
  configuration of each component and prints the base and source species
  indices and FVS, FIA and PLANTS codes for the identity mapping.
  The variant column identifies the configuration supplying the component.
  SP15's dispatch table identifies the actual routines, including shared
  implementations used by several defaults. An empty file requests a
  report of the defaults. An ordinary command omits the option and the
  report. To request the report on restart, pass the option again.

  Result, 4 December 2026. On macOS arm64, Make and CMake each matched
  corrected SP17 (`3ecc8af7`) and `4ce53fe6` for all 24 variants, including
  database and restart outputs, with ordinary commands and with an empty
  component file. The startup check matched every native species row to
  the library API for all 24 defaults. It also exercised invalid files
  before run input, explicit identity selections, and library setup and
  retry. The SP15 binding check and module inventory passed.

- [x] **SP21 — Species crosswalk.**
  Map the configuration's species to a donor variant's species through FIA and
  PLANTS codes plus the donor's own surrogate rules. An unmapped species is
  either an error or requires a surrogate the user names; it is never silent.
  Acceptance: crosswalk tables for every donor variant, with tests.

  `NATIVE_SPECIES_MOD` supplies the original FVS, FIA and PLANTS tables
  to all 24 initializers and the crosswalk. The crosswalk works with the
  base and donor catalogs before or after selecting a run variant. It
  returns the donor index and how it was resolved for every base index.
  Equal variants preserve native indices. For different variants, paired
  FIA and PLANTS codes identify a unique donor row. One code can suffice
  when the other is absent on either side. Tied or contradictory matches
  require an explicit selection. BC's other-conifer and other-hardwood
  rows have FIA values shared with named taxa, so those two values are
  excluded from the crosswalk's taxonomic lookups.

  When the donor has no direct match, the VIE and VLS `SPCTRN` tables
  can supply a recorded FIA or PLANTS surrogate. The matched rules must
  resolve to one donor-native index. The BC and ON translation routines
  use local alpha codes. A user may name a BC alias explicitly and ON's
  duplicate `WI` code can be resolved by naming a donor index. Several
  base rows may map to one donor row when they share a taxon and the
  donor offers one model row. Component qualification must account for
  distinctions such as plantation and natural stock.

  Run `FVS --species-crosswalk=BASE,DONOR` to print a CSV table for any
  ordered pair. An index of zero identifies an unused or unresolved row.
  Callers must resolve a requested species before using its donor index.
  For an unresolved row, pass `--surrogate=BASE_INDEX:DONOR_CODE` or use
  `#DONOR_INDEX` in place of the code. Repeat the option for different
  base indices. For example, `FVS --species-crosswalk=LS,ON --surrogate=5:WP`
  explicitly maps Lake States white pine to Ontario's planted white pine
  row (70). The query prints the selected index and provenance before
  exiting. Component execution is gated by SP22 and SP23.

  Result, 4 December 2026. Make and CMake on macOS arm64 passed all
  576 ordered crosswalks and 23,496 native index rows against first-call
  species codes and recorded donor rules. The tables identify 8,646
  unmapped rows, 19 ambiguous rows and 207 unused slots. A disposable
  catalog change tested FIA-only, PLANTS-only and conflicting matches
  and rebuilt all 24 initializers in both build systems. The 24 default
  decks matched corrected SP17 (`3ecc8af7`) and SP20 (`54bbc03d`), including
  databases and restarts. The SP20 startup report, SP15 binding and API
  checks, module inventory and NATCRS catalog parser check passed.
  The OP probe confirmed [bug 95](FOUND_BUGS.md#95-op-species-translation-can-index-jspin-at-zero).

- [x] **SP22 — Component pilot.**
  Choose a narrow, self-contained component such as bark ratio or crown width.
  Its coefficient tables become owned by the component rather than COMMON,
  callers pass mapped species, and the component is exposed as an override.
  Acceptance: default runs are unchanged, and override values equal the donor
  variant's equation for the mapped species (direct check).

  Qualify bark ratio with the Blue Mountains (`BM`) and Kootenai (`KT`)
  donors. BM's diameter-dependent equations already own their tables.
  The KT component owns its species coefficients and supplies the values
  that `BLKDAT_KT` copies into the legacy default and restart array. The
  donor call reads the component table directly. The base variant stays
  selected for the run, and the bark-ratio dispatcher passes the mapped
  donor species index with the caller's diameter and height. The legacy
  index-zero sentinel continues through the base routine.

  Put `bark-ratio=BM` or `bark-ratio=KT` in the `--component-config` file
  for a fresh run. FVS validates a donor index for every populated base
  species before opening run files. Use `bark-ratio-surrogate=14:17` to
  resolve base index 14 to donor index 17, or put a donor FVS code on the
  right of the colon. The startup report lists the donor indices and the
  resolution method. A subsequent successful library setup with no
  bark-ratio donor selects the default again. FVS installs the proposed
  override only after successful run setup.

  The pilot accepts fresh runs with no `--stoppoint` or `--restart`
  argument because the existing checkpoint format has no donor identity
  or species map. Treat the result as a research comparison. Bark ratio
  supplies inside-bark diameters used by growth, volume and other model
  calculations.

  Result, 4 December 2026. On macOS arm64, Make and CMake each matched
  corrected SP17 (`3ecc8af7`) and SP21 (`8ed9dade`) for all 24 defaults,
  including databases and restarts. The direct check compared 305 dispatcher
  values with the native BM and KT equations from an `8ed9dade` library.
  The values covered IE with each donor and BC with BM, including a named
  and a numeric surrogate, at five diameter and height pairs. It also covered
  library setup, reset to the default and retention after failed setup.
  Rejected stop-point, restart and surrogate requests created no run files.
  An opt-in IE multistand projection reported the crosswalk and changed
  volumes. The SP20 and SP21 checks, SP15 bindings and first-call images,
  API boundary and memory-table clients, and module inventory passed.
  Repeated Make and CMake builds did no work.

- [x] **SP23 — Extend component by component,** in order of interface
  narrowness: height–diameter, crown, mortality method, establishment model,
  fire and snag tables. Volume is already selectable through keywords and
  NVEL. Where a component needs donor-variant location, habitat or site codes,
  it must map them. Substituting diameter or height growth comes last, is
  marked as research use, and relies on FVS's existing self-calibration.
  Acceptance per component: as SP22, plus documented provenance.

  Four more components accept donors: `height-diameter`, `crown-width`,
  `fire` and `snags`. A donor qualifies when its equation or table row
  depends only on the mapped species, the caller's arguments and a stated
  location. Each component uses the SP21 crosswalk and takes its own
  `COMPONENT-surrogate=BASE_INDEX:DONOR_CODE` lines, as `bark-ratio` does.
  FVS checks every populated base species before it opens run files. A
  successful setup installs all overrides together and a setup without
  donors restores every default. Donor runs reject `--stoppoint` and
  `--restart`, as in SP22.

  | Component | Replaced routine | Qualified donors | Donor inputs | Provenance |
  |---|---|---|---|---|
  | `height-diameter` | `HTDBH` | BM, CA, NC, PN, SO, WC, WS | Mapped species, D or H, mode; BM, PN, SO and WC also need `height-diameter-location=FOREST_CODE` | Each donor's inventory Curtis–Arney equations in `xx/htdbh_xx_mod.f90`, with that donor's coefficients by forest. Forest codes reach the forest index that the donor's `FORKOD` assigns, including its remapped codes. |
  | `crown-width` | `CWCALC` | AK, BC, BM, CI, CR, EC, EM, IE, KT, OP, PN, TT, UT, WC; CS, LS, NE, ON, SN | Mapped species and the stand's latitude, longitude, elevation, basal area and national forest code | Western library `vie/cwcalc_vie_mod.f90` (`CWCALC_VIE_EQUATION`), indexed by the donor's species-to-equation map. Eastern library `vbase/cwcalc_ls_mod.f90` (`CWCALC_LS_CODE`), indexed by the donor's species code or ON's US code table. |
  | `fire` | Species rows of `FMVINIT`: `V2T`, `LEAFLF`, `TFALL`, `DKRCLS`, `LSW` | AK, BC, BM, CI, CR, EC, EM, IE, KT, NC, TT, UT, WS | Mapped species | `FMVINIT_XX_SPECIES` in each donor's `fmvinit_xx_mod.f90`, the donor's own FFE species loop moved unchanged into a row procedure. |
  | `snags` | Species rows of `FMVINIT`: `ALLDWN`, `DECAYX`, `FALLX`, `HTX`, `PSOFT` | As for `fire` | Mapped species | As for `fire`. |

  Height-diameter replaces the inventory equation only where the base calls
  `HTDBH`. That call dubs missing heights when the base does not calibrate
  its Wykoff equation, and it also estimates regeneration diameters. BC, CI,
  CR, EM, IE, KT, TT and UT have no such equation and reject a donor. CA,
  NC and WS reject a location because their equations ignore the forest.
  The CS, LS and NE equations read the base's calibrated Wykoff
  coefficients, and EC reads the base's forest and geographic-location
  globals. SN chooses its Fort Bragg coefficients by forest index, and its
  location codes are ranger-district codes that SP23 does not map. None of
  these five is qualified.

  The crown-width libraries take the variant code and species code as
  arguments. The default binding passes its own codes unchanged. A western
  donor's species map selects the equation, and the stand's national forest
  code applies the Region 6 forest factors where they exist. CA, OC, NC, SO
  and WS choose the Region 5 equations by their own forest index and are
  not qualified. Crown width feeds canopy cover and crown profiles, and in
  CS, LS, NE, ON and SN it also feeds open-grown crown competition factor
  and therefore growth.

  The fire and snag rows are replaced after the base's `FMVINIT`, before
  stand keywords such as `SNAGFALL`, `SNAGDCAY` and `FUELDCAY` apply.
  `FMVINIT_XX` keeps its non-species settings. The base's fire and snag
  equations then use the donor rows, so the substitution changes table
  values, not equation forms. Run setup computes each donor row twice from
  different starting values and rejects a row the donor leaves unset. Base
  CS, LS, NE, ON and SN use the eastern fire model and reject these donors.
  The `FMVINIT` routines for OP, PN and WC read the variant code, those for
  CA and OC read `VARACD`, and SO's assigns species rows outside its loops.
  These five are not qualified donors.

  `crown`, `mortality`, `establishment`, `diameter-growth` and
  `height-growth` still accept only the base. Each replaced routine
  processes the whole tree list, not one tree. It reads the base's species
  groups, per-species stand arrays (`SDIDEF`, `MORTMULT` multipliers,
  calibration factors) and habitat and forest codes. The merged `MORTS`
  and `DGF` code also branches on `CFG_VARIANTCD`. Swapping the dispatcher
  would run donor code on base-indexed state, so no such donor is qualified.
  Qualifying one requires that component's donor equations to take donor
  species, location or habitat codes and coefficients as explicit inputs, as
  `CWCALC_VIE_EQUATION` now does. Each component also needs a direct check
  against the native donor. Growth substitution would also depend on
  self-calibration (SP23's research-use condition).

  Result, 4 December 2026. On macOS arm64, Make and CMake each matched
  corrected SP17 (`3ecc8af7`) and SP22 (`e18e87c0`) for all 24 defaults,
  including databases and restarts. The direct check ran 789 base and donor
  configurations, every qualified donor with every eligible base. It
  compared 279,256 mapped values or table rows with natively selected donors
  in an `e18e87c0` library. The forest tables matched each donor's
  `FORKOD`. Unselected components kept the base values. The default
  crown-width and fire-table values of all 24 variants, and the
  height-diameter values of the seven donors, matched `e18e87c0`. Library setup installed, retained after failed setup
  and reset the overrides. Fourteen rejected setups created no run files.
  The SO height-diameter projection and the IE fire-test crown profile,
  fuels and snag tables each changed under the corresponding override.
  The SP20–SP22 checks, SP15 bindings and first-call images, API boundary
  and memory-table clients, and module inventory passed.

- [x] **SP24 — User documentation.**
  SP15 already generates, from the configuration table, the
  implementation each default binds for every dispatched family. Extend
  that report into per-variant user tables showing which equations each
  variant uses and, with overrides, which variant they come from. Add guidance on when an override is scientifically
  defensible. Acceptance: the tables match the code. Changing any default is a
  separate, documented model change.

  [COMPONENTS.md](COMPONENTS.md) is the user page. Its tables show, for each
  of the 24 defaults, the routine behind every named component. Mortality
  shows the `MORTS` kernel and diameter growth the `DGF` equation family,
  read from the variant guards in the shared code. Further tables list the
  qualified donors and location inputs for each component, the donors each
  base accepts, and the source file of every implementation. An appendix
  lists every dispatched routine. The page explains how to select donors,
  when a donor is a defensible research choice, and why changing a default
  is a separate model change.

  `tests/parity/component_tables.py` generates the tables between markers
  from the SP15 variant table, the `DGF` and `MORTS` guards and the donor
  lists in `base/component_config_mod.f90`. Each implementation must have
  exactly one defining source file. Without `--write`, the script fails if
  any committed table differs from the code. Contributing.md asks for a
  regeneration after binding, guard or donor-list changes. The SP23 direct
  check now also covers bark ratio, so it runs every base and donor pair
  in the base table.

  Result, 4 December 2026. The tables cover 24 defaults, 10 components and
  228 dispatched routines. The check passed, and it failed as intended
  after a planted edit to a table and, separately, to a donor list. The
  extended direct check passed 835 configurations with 288,811 mapped values
  or rows. Model sources are unchanged from `09b3ad91`, so the build and the
  regression suite were not rerun.

## Conditional follow-on C: merge near-identical variant implementations

*Added 1 December 2026.* Rename-and-dispatch kept every per-variant
implementation as it was (rule 5). A measurement on 1 December 2026 found
how much of that code is the same logic with different coefficients. Of
the 1,180 Fortran files used by fewer than all 24 variants (NVEL
excluded; about 144,000 statements), 497 have no sibling. The other 683
form 81 families with several implementations. With comments, whitespace
and variant tags ignored and numeric literals masked, on average 81% of a
file's logic statements also appear in its closest sibling. Only 4% of
statements are DATA or coefficient lists, but 47% contain a numeric
literal: most coefficients are written inline.

| Logic absent from closest sibling | Families | Files | Statements now → distinct logic plus data |
|---|---|---|---|
| ≤5% | 11 | 136 | 10,400 → ~1,500 |
| 5–15% | 18 | 117 | 16,500 → ~4,200 |
| 15–30% | 27 | 253 | 34,400 → ~6,800 |
| >30% | 24 | 153 | 20,700 → ~5,600 |

The right-hand figures count distinct statements, so they are a lower
bound that ignores order, added branches and the tables themselves. The
first two rows (cubrds, fmcblk, fmbiogrp, grinit, fmcrow, fmcroww,
ecocls, esfixh, esgent; blkdat, bfvol, cftopk, misint, varmrt, esuckr,
initre, maical, nbolt, pvref1, fmin, fmsout and the establishment
helpers esin, esinit, esmsgs, esnutr, esout) are essentially one routine
per family with per-variant data; many are the former BLOCK DATA
initializers. In the last two rows the variants differ in equation form
and branching. For example, IE's HTGF has species groups with a
nine-coefficient equation that KT's lacks. Merging those families
moves the variant split from files into branches and is not clearly an
improvement.

These tasks start only after SP18, so that each merge is verified for
all 24 defaults in one build, and only if MRG01 decides to proceed. A
family whose tables are COMMON storage is merged in, or after, the MOD21
batch that gives that storage an owner, so that each block is still
migrated once. Merged coefficient tables are indexed by each variant's
native species numbers; no species crosswalk is involved (that is
SP21). The table form chosen here should be the one SP22 uses for
component-owned coefficients.

- [x] **MRG01 — Similarity inventory, method and decision.**
  Depends on SP18. Add the measurement as a test tool
  (`tests/parity/variant_similarity.py`), with exact literal masking and
  comment handling, and report per family its implementations, the logic
  each lacks relative to its closest sibling, and its tier. Decide whether
  mFVS still imports upstream USFS changes to variant files; if it does,
  record how a merged family receives them before merging any. Define the
  merge method: one implementation per family (`NAME_family`) with a
  per-variant coefficient table (module `parameter` arrays or SP07-style
  initializers), bound for every variant that used a merged
  implementation. Define the bit-identity checks for literal extraction.
  A literal that becomes a table element is loaded at run time, so
  compile-time constant folding (`2.0*3.0*x` becoming `6.0*x`), literal
  kinds and expression order must be preserved explicitly. Every merged
  routine also gets a direct check against the original implementations
  over each variant's species and input range, as `check_stkval.py` does.
  Acceptance: the tool's report, a proceed/defer decision and the agreed
  method.

  *Tool.* `tests/parity/variant_similarity.py` reads the source tree and
  needs no build; `test_variant_similarity.py` checks its rules. A live
  source is a candidate if its file name carries a variant or
  shared-directory tag (`htgf_ie_mod.f90`, `fmin_metric_mod.f90`) or if
  fewer than 24 defaults reach it (`fire/sn/fmcblk_mod.f90`). Its family is
  the stem without the tag. Files that bind the same dispatched name are
  joined (`formcl+formcl_fvs`, `fvsvol+varvol`). Dispatchers, stubs and
  `_CHECKED` wrappers are excluded. A default's variants come from
  reachability. Reachability starts at the program, API and `bind(C)`
  roots and that default's SP15 bindings, then follows resolved calls and
  USE statements. Variant-guarded calls in shared code are followed for
  every default, so a variant set can be too large but never too small.
  Literals are masked by type and kind (`#I`, `#R`, `#D`, plus any kind
  suffix). A sign belongs to the literal only in value context, and
  `2.EQ.X` keeps its operator. Character literals and FORMAT statements
  stay as written. DATA statements, initialized declarations and SP07
  whole-table assignments count as data. `--family NAME` lists each
  implementation's statements that its closest sibling lacks.

  Result, 4 December 2026, at `537faaf7`. There are 887 candidate files
  with 128,996 statements. 252 have no sibling, and 93 families hold the
  other 635. On average 85% of an implementation's logic statements also
  occur in its closest sibling.

  | Tier | Families | Files | Statements | Distinct logic | Data |
  |---|---|---|---|---|---|
  | ≤5% | 14 | 133 | 21,149 | 1,511 | 987 |
  | 5–15% | 31 | 183 | 36,736 | 7,331 | 970 |
  | 15–30% | 31 | 258 | 31,227 | 7,251 | 1,144 |
  | >30% | 17 | 61 | 14,328 | 4,806 | 519 |

  ≤5%: cubrds, fmbiogrp, fmcblk, grinit, fmcroww, esgent, esout, ecocls,
  fmvinit, esblkd, mistoe, esinit, esuckr, blkdat. 5–15%: esfixh, fmcrow,
  misint, initre, esin, bfvol, fmin, sumout, varmrt, esmsgs, cftopk,
  esnutr, dbsfmpf, fmsout, nbolt, fmpofl, dbsstandin, fvsstd, misprt,
  fmfout, fmcba, pvref1, fmsfall, maical, crown, cutstk, fmcons, disply,
  essubh, espadv, misdam. The tiers agree with the 1 December measurement.
  Counting the SP07 table assignments as data moved CUBRDS, FMCBLK and
  BLKDAT to 0.0%, 0.4% and 4.5%. A tier is a statement-weighted family
  figure, so a family can contain an outlier. In 19 of the 45 families
  at or below 15%, at least one implementation lacks more than 15% of
  its own logic from its closest sibling, for example FMVINIT (1 of 20),
  CROWN (6 of 21) and ESSUBH (8 of 20).

  *Upstream changes: decided 4 December 2026, port by hand.* mFVS still
  takes USFS changes to variant files. No upstream patch has applied
  mechanically since the free-form and module conversion, and none has
  been ported yet. Upstream `main` has two staging merges after
  `c2105365`: `5315d09e` (21 November) and `5d725206` (4 December). They
  change 33 non-test sources. Twelve of them are in five families of the
  5–15% tier. One change to report and keyword-date handling edited every
  copy of INITRE (BC, metric, vbase), FMIN, FMFOUT and FMPOFL (base and
  metric). Upstream edited each copy separately, and the edits differ
  where the copies already differed. The MISINT edits (CA, OC, WS) are the
  bug 4 fix. A merged family receives upstream changes as follows:
  - Its module header lists, per variant, the upstream source paths it
    replaces and the upstream commit last reconciled (`c2105365` when
    merged).
  - A port diffs those paths from that commit onwards. A coefficient change
    edits the variant's table. A logic change to all copies edits the
    shared body once. A change to some variants only becomes a named
    branch, which counts against the family under MRG04's rule.
  - A port is a model change. It follows rules 1 and 4, goes in its own
    commit with its own reference, and updates the recorded commit.

  *Decision: decided 4 December 2026, proceed to the pilot.* MRG02 pilots
  ECOCLS (logic, 2.3%, 7 files for 9 variants) and CUBRDS (initializer,
  0.0%, 20 files for 23 variants). MRG03 starts only after a recorded
  decision based on MRG02's diff size, review effort and check cost.

  *Method.*
  - One implementation per family, `NAME_FAMILY`, in
    `vbase/name_family_mod.f90`. The SP15 table binds it for every variant
    that used a merged implementation. An implementation whose own logic
    is more than 15% absent from its closest sibling stays separate unless
    MRG04 merges it.
  - Coefficients become per-variant named constants in that module:
    `real, parameter :: NAME_FIELD_XX(...)`, the SP22 form
    (`KT_BARK_RATIO(MAXSP_KT)`). Each is sized by the variant's native
    extent and indexed by native species number. Variants that shared an
    implementation share its table. There is no combined padded matrix and
    no species crosswalk. The original commentary (sources, plant
    associations, units) moves with the values.
  - The routine selects the variant's tables once per call, with
    `select case (CFG_VARIANTCD)`, and passes them as `intent(in)`
    arguments to one contained worker that holds the logic.
  - An initializer family copies the variant's named constants into the
    same state arrays, in the same order, as the originals did (SP07
    form).
  - Some literals stay in the code, or become named constants that the
    compiler evaluates: exponents (`X**2` expands at compile time, and a
    run-time exponent calls a library power), intrinsic calls with only
    literal arguments (`EXP(-0.5)` is folded by MPFR at compile time but
    computed by libm at run time), and other literal-only subexpressions.
    Integer literals that give dimensions, kinds, lengths, labels, CASE
    values or DO bounds and steps also stay.
  - Each literal keeps its kind: integers stay integer, and default-real
    and double values go in separate tables. A difference in expression
    shape between variants is a branch, not a table. With
    `-ffp-contract=off` and no fast-math options, the remaining
    tabulations change the operands loaded, not the operations performed.

  *Bit-identity checks for each merged family.*
  1. Transcription (static). For each variant, putting that variant's
     table elements in place of the worker's table references reproduces
     the original's statements, in order, with the same literal text and
     kind. The check uses this tool's normalization. It compares text
     because the same text and kind give the same compile-time conversion.
  2. Conversion probe. A generated Fortran program prints the bit pattern
     of every table element and of each original literal converted to the
     kind it was assigned to. This catches cases such as a double literal
     in the DATA list of a real array.
  3. Folding audit. The static check fails if a literal from a kept
     category above has become a table reference.
  4. Direct check. This uses the `check_stkval.py` pattern, retired in
     `cbbd63f6`. Build libraries at the pre-merge commit and at the merge.
     For every variant that used each original, call the original and the
     merged routine over all native species and an input grid covering
     every branch, with gcov on the merged routine as evidence. Compare
     return values, changed arguments and the module state touched, bit
     for bit. Run at the default `-O2 -ffp-contract=off` and at
     `FVS_FOPT=-O0`. The FPE traps also expose any run-time underflow
     that compile-time folding used to hide.
  5. Program. All 24 defaults are bit-identical against the re-pinned
     reference. `check_state_images.py`, the SP15 binding checks, module
     inventory and `component_tables.py` pass; binding changes regenerate
     COMPONENTS.md.

- [x] **MRG02 — Pilot.**
  Depends on MRG01. Merge one logic family from the ≤5% tier (`ECOCLS` or
  `FMCROW`) and one initializer family (`CUBRDS` or `FMCBLK`). MRG01 chose
  ECOCLS and CUBRDS, using its method, bit-identity checks and upstream
  provenance headers. Acceptance:
  all 24 defaults bit-identical against the re-pinned reference, the
  direct checks pass, the merged implementations' former files are
  deleted, and the binding table names one implementation per family.

  *ECOCLS.* `vbase/ecocls_family_mod.f90` replaces the seven ECOCLS_XX
  files. Each plant-association table is a `type(ECOCLS_ROW), parameter`
  array whose elements are the original DATA rows, in order, with their
  comments and reference keys. ECOCLS_FAMILY selects the table for
  `CFG_VARIANTCD` and runs the lookup once, with `TABLE(K)%PA` in place of
  `PA(K)`. The method in MRG01 names one array per column; a row type was
  used instead because all seven tables share one column layout, and it
  keeps each upstream DATA row on one line. The SP15 table binds
  ECOCLS_FAMILY for BM, CA, EC, NC, OC, OP, PN, SO and WC.

  *CUBRDS.* `vbase/cubrds_family_mod.f90` replaces the twenty CUBRDS_XX
  initializers. Each variant's eight volume tables are named constants,
  `real, parameter :: CUBRDS_CFVEQS_IE(7,MAXSP_IE)` and so on, sized by the
  native species count. Eight variants assigned whole tables from one value
  (`= 0.0001`); those constants are initialized the same way. SO, UT and WS
  assigned arrays in column sections; their sections are joined in column
  order. CUBRDS_FAMILY copies the selected variant's tables into
  VOLSTD_MOD in the original order. All 23 BLKINITs that called a
  CUBRDS_XX call CUBRDS_FAMILY at the same point. CUBRDS has no
  dispatcher, so the binding criterion here is that one routine is called.

  Both modules carry the upstream provenance header that MRG01 requires.
  `check_merged_families.py` reads that header, so it also checks the
  header. Both modules have a `case default` that calls DISPATCH_UNBOUND
  for a variant without a table.

  *Checks.* `tests/parity/check_merged_families.py` implements MRG01's
  checks 1–4. It reads the originals from git at `6f96cfb4`.
  1. Transcription: every table matches the original values' text and
     type, in order. The variants of each table match both the pre-merge
     callers (SP15 rows, BLKINIT calls) and the current ones.
  2. Conversion: the probe reads every original DATA row through the
     original declarations, including ECOCLS's SCIEN column, which the
     lookup never returns.
  3. Folding: the lookup's statements equal each original's after the
     table mapping. COPY_TABLES contains no literal except each section's
     lower bound of 1.
  4. Direct: originals and family run in one probe at `-O2
     -ffp-contract=off` with the FPE traps, at `-O0` with bounds checking,
     and under gcov. The plan asked for two libraries; with the originals
     and the family compiled together under the same flags, the probe needs
     no library build and gives gcov the merged routine.

  Four planted faults were each caught. A table value written as `899.0`
  for `899.`, with the same bits, was caught by transcription only. A
  changed site index failed 7 lookups. A dropped OP case failed 244. A
  last-digit change in a WS coefficient failed one state comparison.

  Result, 4 December 2026, on macOS arm64. The direct check passed at
  every setting. ECOCLS matched 924 rows and 3,041 lookups, covering every
  ecoclass, every row index, unknown, blank and other variants' codes, and
  starting indices of 0 and -1. CUBRDS matched 79,488 state elements for
  23 variants, including the untouched columns beyond each native count.
  Both families' unbound cases were reached. gcov showed every executable
  line run, except the END MODULE line, where gfortran places the
  derived-type copy helper. Make and CMake each matched corrected SP17
  (`3ecc8af7`) and the immediate `6f96cfb4` for all 24 defaults. The SP15
  library probe matched 24/24 first-call images against a `6f96cfb4`
  library. The API boundary, memory-table client, SP23 donors (835
  configurations), component configuration and crosswalk checks and the
  module inventory passed. State images matched SP17 at all 14,585
  checkpoints of the 24 defaults, including the one after variant
  selection, where the VOLSTD tables are set; only CASEID is masked.
  `check_variant_defaults.py` now maps a merged table's SP14 binding to
  its family. `component_tables.py` regenerated COMPONENTS.md. The owners
  report lists a contained helper under its host (VOLSTD_MOD:
  CUBRDS_FAMILY). `variant_similarity.py` lists merged families instead
  of measuring them. A repeated build does nothing, and touching a family
  module recompiles only that module. The build has one unused-label
  warning in ECOCLS_LOOKUP, which each of the seven originals also had.

  *For the MRG03 decision.* ECOCLS went from 7 files, 4,896 lines and
  414 statements to 1 file, 4,189 lines and 86 statements. CUBRDS went
  from 20 files, 2,807 lines and 432 statements to 1 file, 2,454 lines and
  232 statements. The lines are mostly tables that moved; the logic now
  exists once. The diff is large but mechanical: conversion scripts
  generated both modules, and the transcription check, not a reader,
  verifies the tables. Review effort is the family routine, the select
  case, the header and the callers, about 250 lines for the pair. The
  family checker runs in about ten seconds. The program-level checks are
  the usual suite runs. Each family needed a few family-specific rules in
  the checker (150 to 200 lines each): the DATA row layout for ECOCLS and
  the section assignments for CUBRDS. MRG03's families will need similar
  extractors.

- [x] **MRG03 — Merge the remaining ≤15% families.**
  Depends on MRG02 and a recorded decision to continue after the pilot.
  One family per batch, from the ≤15% tiers of `variant_similarity.py`
  run at the start of the batch; `PRGPRM`
  (handled by SP15) and the `BINDIMPL_XX` binders (deleted by SP15) are
  excluded. MISINT is subject to bug 4: keep the mislabelled CA/OC/WS
  values exactly as they behave now. Upstream fixed bug 4 in `5d725206`;
  porting that fix is a separate model change. Acceptance per batch: as MRG02.
  Record each family's statement and file counts before and after.

  *Decision, 5 December 2026: proceed in individually verified batches.*
  The pilot removed duplicated logic while retaining the native tables
  and their comments. Static transcription handles the bulk of the diff,
  leaving about 250 lines of logic and wiring to review across both pilot
  families. The direct checks ran in about ten seconds. Each new family
  needs its own transcription and direct coverage before the program
  checks. The inventory at `69c50936` lists 43 remaining families in the
  two tiers. Start with FMBIOGRP (0.0%, three files for BC, IE and KT).

  *FMBIOGRP, 5 December 2026.* Three files and 39 statements became
  one file and 32 statements. The shared worker copies each original
  native table into the same prefix of `FMPROP_MOD%BIOGRP`. The BC, IE
  and KT BLKINITs call it at the original position after their fire
  carbon tables are set. Direct probes at `-O2`, `-O0` and under gcov
  matched all 324 integer slots, including the inactive species, and
  reached the unbound case. GNU Make and CMake each matched SP17
  (`3ecc8af7`) and `69c50936` for all 24 defaults. State images matched
  SP17 at all 14,585 checkpoints with only CASEID masked and the existing
  bug 92 reference guard. The SP15 first-call images, API boundary,
  memory tables, component configuration, crosswalks, all 835 donor
  configurations, module inventory and generated component tables passed
  on macOS arm64.

  *FMCBLK, 5 December 2026.* The next inventory ranked FMCBLK at 0.4%,
  with every implementation individually eligible. Twenty-one files
  and 559 statements became one file and 113 statements. Each region's
  carbon data retains the original year, fate, product and wood ordering
  and its source commentary. All 24 BLKINITs call the shared initializer
  at the original point. BC, IE and KT still call FMBIOGRP immediately
  afterward. Direct probes at `-O2`, `-O0` and under gcov matched 60,768
  state elements, including the inactive regions and species. GNU Make
  and CMake matched SP17 and `69c50936` for all 24 defaults. GNU Make
  also matched the preceding FMBIOGRP batch. State images matched at
  all 14,585 checkpoints with the same guard and mask. SP15 first-call
  images, API and memory-table clients, component checks, the module
  inventory and component tables passed on macOS arm64.

  *ESBLKD, 5 December 2026.* The next inventory ranked ESBLKD at 3.2%.
  Two files and 51 statements became one file and 50 statements.
  Both models still initialize the report unit and the two seed values
  in their original kinds. Only the five full establishment variants
  copy the habitat and site-preparation tables. The contiguous habitat
  sections were joined in column order. Direct probes at `-O2`, `-O0`
  and under gcov matched 15,456 state words, including the untouched
  tables in STRP variants. Make and CMake each matched SP17 and
  `69c50936` for all 24 defaults. Make also matched the preceding FMCBLK
  batch. The 14,585 state images matched the two verified SP17 traces
  with the same guard and mask. The SP15 first-call images, module
  inventory, API and memory-table clients, component checks and
  generated component tables passed on macOS arm64.

  *ESMSGS, 5 December 2026.* The next inventory ranked ESMSGS at 7.7%.
  Two files and 26 statements became one file and 29 statements. One
  write uses the selected format. The formats share the heading and
  keep each original's slash descriptors and habitat-group text. Direct
  probes at `-O2`, `-O0` and under gcov matched 48 reports byte for byte
  on the fixed report unit and a `NEWUNIT` connection. Make and CMake
  each matched SP17 and `69c50936` for all 24 defaults. Make also matched
  the preceding ESBLKD batch. All 14,585 state checkpoints matched with
  the same guard and mask. The SP15 bindings and first-call images,
  API and memory-table clients, module inventory, component checks and
  regenerated component tables passed on macOS arm64.

  *ESFIXH, 5 December 2026.* The next inventory ranked ESFIXH at 5.3%.
  Two files and 38 statements became one file and 36 statements. CI
  and IE retain their native CASE lists and the shared write preserves
  `HHT` for unmatched species. Direct probes at `-O2`, `-O0` and with
  gcov matched all 48 calls over both native species ranges and their
  boundaries. Make and CMake each matched SP17 and `69c50936` for all
  24 defaults. Make also matched the preceding ESMSGS batch. State
  images matched at all 14,585 checkpoints with the same guard and
  mask. The SP15 binding and first-call images, API and memory-table
  clients, module inventory and regenerated component tables passed on
  macOS arm64.

  *ESGENT, 5 December 2026.* The next inventory ranked ESGENT at 2.0%.
  Three files and 151 statements became one file and 73 statements.
  STRP still scales diameter when computing DG, and only full ESTB
  resets diameter when height is capped. The static check restores each
  original body from the corresponding branches and compares the
  statements in order. Direct probes matched 48 calls and 7,832 tree
  records at `-O2`, `-O0` and under gcov. The probes exercise each
  native species with debug output on and off, and check the order and
  arguments of the three collaborator calls with fixtures. Program
  parity uses the live collaborators. Make and CMake each matched SP17
  and `69c50936` for all 24 defaults. Make also matched the preceding
  ESFIXH batch. State images matched all 14,585 checkpoints with the
  same guard and mask. SP15 bindings, first-call images, API and
  memory-table clients, component checks, the module inventory and
  regenerated component tables passed on macOS arm64.

  *ESOUT, 5 December 2026.* The next inventory ranked ESOUT at 2.2%.
  Two files and 92 statements became one file and 66 statements. The
  shared worker retains the two blank-record formats and retry delays.
  The 192 direct comparisons matched report bytes, file state and
  retry arguments at `-O2`, `-O0` and under gcov. The retry probes
  inject close failures and record the delay instead of sleeping.
  Make and CMake each matched SP17 and `69c50936` for all 24 defaults.
  Make also matched the preceding ESGENT batch. All 14,585 state
  checkpoints matched with the same guard and mask. SP15 bindings and
  first-call images, API and memory-table clients, component checks,
  the module inventory and generated tables passed on macOS arm64.

  *ESINIT, 5 December 2026.* The next inventory ranked ESINIT at 3.8%.
  Three files and 208 statements became one file and 101 statements.
  The worker retains each model's stocking word, initial settings,
  report-name length, open policy and retry delay. The former ESEZCR
  entry point becomes a routine in the same module and keeps its own
  SP15 binding. Direct probes at `-O2`, `-O0` and under gcov matched 96
  initializations and 48 ESEZCR calls. The probes use the real seed
  reset and a file-open fixture to compare filenames and retry arguments.
  Make and CMake each matched SP17 and `69c50936` for all 24 defaults.
  State images matched at all 14,585 checkpoints with the same guard and
  mask. SP15 bindings and first-call images, API and memory-table
  clients, component checks, the module inventory and regenerated
  component tables passed on macOS arm64.

  *CFTOPK, 5 December 2026.* The next inventory ranked CFTOPK at 7.9%.
  Two files and 152 statements became one file and 104 statements. The
  KT reduction-factor branch and the other variants' volume clamps
  retain their original equations, order and kinds. Direct probes at
  `-O2`, `-O0` and under gcov matched 352,440 calls spanning every
  default's native species, cones and taper forms, truncation heights
  and volume cases. Make and CMake each matched SP17 and `69c50936`
  for all 24 defaults. Make also matched the preceding ESINIT batch.
  All 14,585 state checkpoints matched with the same guard and mask.
  SP15 bindings and first-call images, API and memory-table clients,
  component checks and generated tables passed on macOS arm64.

  *PVREF1, 5 December 2026.* The next inventory ranked the whole
  family at 12.0%. The EM and KT implementations had 0.0% absent logic.
  Their two files and 163 statements became one file and 57 statements.
  Direct probes matched all 1,683 rows and 20,212 calls at `-O2`,
  `-O0` and under gcov, including duplicate keys, unmatched codes and
  references, and the original returned flags. The IE implementation
  has 30.6% absent logic and retains its six-argument binding for MRG04
  review. Make and CMake each matched SP17 and `69c50936` for all 24
  defaults. Make also matched the preceding CFTOPK batch. All 14,585
  state checkpoints matched with the same guard and mask. SP15 bindings
  and first-call images, API and memory-table clients, component checks,
  the module inventory and generated component tables passed on macOS arm64.

  *Families with one eligible implementation, 5 December 2026.* The
  refreshed inventory gives each family below only one implementation
  at or below the individual 15% limit. Their other implementations
  are candidates for MRG04 under the rule in MRG01. These four batches
  retain their existing source files and statement counts.

  | Family | Files | Statements | Implementations above 15% absent logic |
  |---|---:|---:|---|
  | DISPLY | 2 | 586 | metric 15.756% |
  | FMCONS | 3 | 694 | BC 17.110%, SO 20.961% |
  | FMSOUT | 2 | 274 | metric 15.172% |
  | MISDAM | 2 | 69 | BC 15.152% |

  *MISINT, 5 December 2026.* The next inventory ranked MISINT at 5.8%.
  Sixteen implementations were within the limit. CR's has 33.3% absent
  logic and keeps its own binding for MRG04. Sixteen files and 696
  statements became one file and 178 statements. Each native table
  keeps its species order, kinds and comments. BC still leaves `HGPDMR`
  unset, and OC and OP keep their species-code changes to the shared
  CA and PN tables. Bug 4 is retained: CA, OC and WS keep the first
  `ADGP` initialization and the zero height-growth defaults that the
  original build produced. The ignored DATA statements remain as
  comments for the upstream port. Direct probes at `-O2`, `-O0` and
  under gcov matched 36 initializations for all 18 variants, with debug
  output on and off: 69,984 state words and the debug report. They also
  reached the unbound case. A planted coefficient change failed both
  the transcription check and the probe. Make and CMake each matched
  SP17 and `69c50936` for all 24 defaults. Make also matched the
  preceding PVREF1 batch. All 14,585 state checkpoints matched with the
  same guard and mask. SP15 bindings and first-call images, API and
  memory-table clients, component checks, the module inventory and
  regenerated component tables passed on macOS arm64. The family
  checker now also requires that the bindings of variants outside a
  family do not change.

  *FMCROWW, 5 December 2026.* The next inventory ranked FMCROWW at
  1.5%. Two files and 1,632 statements became one file and 843
  statements. The two implementations differed only in the aspen stem
  volume: BC calls CFVOL, and the other 18 variants call NATCRS with
  zeroed dummy outputs. The shared worker keeps both calls in their
  original order and arguments behind a flag that only BC sets. Direct
  probes at `-O2`, `-O0` and under gcov matched 14,592,000 calls: all 25
  crown species, diameters at and around every breakpoint, heights from
  zero to 160 feet, crown ratios, height percentiles and both specific
  gravities. Fixtures for CFVOL and NATCRS recorded every argument, and
  the records matched. Eight lines are unreachable in both originals:
  diameter is capped at 40 inches before the tests that would reach
  them, and the pinyon and juniper branch biomass is positive above the
  small-tree limit. The checker now accepts a declared list of such
  lines only if gcov reports exactly that list. A planted change to one
  NATCRS dummy failed both checks. Make and CMake each matched SP17 and
  `69c50936` for all 24 defaults. Make also matched the preceding MISINT
  batch. All 14,585 state checkpoints matched with the same guard and
  mask. SP15 bindings and first-call images, API and memory-table
  clients, component checks, the module inventory and generated
  component tables passed on macOS arm64.

  *MISTOE, 5 December 2026.* The next inventory ranked MISTOE at 3.8%.
  Two files and 437 statements became one file and 239 statements. BC
  differed in one respect: when the NISI model is in effect and MISTOFF
  is not, it skips the MISTMULT multipliers and runs DMTREG and DMMDMR
  instead of the interim spread and intensification model. The shared
  worker keeps that branch behind a flag that only BC sets, so the
  other 18 variants never take it. Direct probes at `-O2`, `-O0` and
  under gcov matched 1,216 runs and 368,928 tree records: every
  combination of NISI, MISTOFF, mortality and debug flags, both cycle
  lengths, MISTMULT for one species and for all, ratings 0 to 6, stands
  with and without mistletoe, and an empty tree list. Fixtures replaced
  the options, the random numbers, DMTREG, MISINF and MISMRT, and
  recorded each call. DMMDMR ran as is. A planted change to the NISI
  test failed both checks. Make and CMake each matched SP17 and
  `69c50936` for all 24 defaults. Make also matched the preceding
  FMCROWW batch. All 14,585 state checkpoints matched with the same
  guard and mask. SP15 bindings and first-call images, API and
  memory-table clients, component checks, the module inventory and
  generated component tables passed on macOS arm64.

  *SUMOUT, 5 December 2026.* The next inventory ranked SUMOUT at 7.1%.
  Two files and 154 statements became one file and 110 statements. BC
  and ON keep their metric headings and the unit conversions of their
  database rows. The other variants keep the imperial heading and row.
  The shared worker selects each of the two regions with one flag, and
  the metric default heading moved from label 14 to label 24. The
  static check maps the label back when it compares the statements.
  Direct probes at `-O2`, `-O0` and under gcov matched 9,216 runs: every
  heading of either table, printed and disk output on and off, the
  database call on and off, and the disk copy connected, opened from
  the keyword file name, or written to an unconnected unit. The probes
  compared the message, printed and disk files byte for byte and the
  arguments of every record and database call. A planted change to the
  ON heading failed both checks. Make and CMake each matched SP17 and
  `69c50936` for all 24 defaults. Make also matched the preceding
  MISTOE batch. All 14,585 state checkpoints matched with the same
  guard and mask. SP15 bindings and first-call images, API and
  memory-table clients, component checks, the module inventory and
  generated component tables passed on macOS arm64.

  *MAICAL, 5 December 2026.* The next inventory ranked MAICAL at 12.6%.
  Five implementations were within the limit: EM, IE, SO and UT, and
  KT's empty routine, which 15 variants used. AK, BM (with TT) and CR
  keep their own bindings for MRG04. Five files and 136 statements
  became one file and 63 statements. The four ADJMAI forms share one
  worker. Each passes its table of proxy FIA codes, kept as written,
  including leading zeros. IE also reports the site species and index
  on entry, and SO converts DF and hemlock site indices before the
  lookup; flags select both. The 15 former KT variants still do
  nothing. Direct probes at `-O2`, `-O0` and under gcov matched 7,012
  calls: every native species and site species 0, four site indices
  including zero and indices that reach the 128 cap, and debug output
  on and off. IE's entry report reads `SITEAR(ISISP)` before a zero
  site species is replaced, which is out of bounds in the original as
  well, so species 0 runs with debug off only. A fixture for ADJMAI
  recorded every argument. A planted change to one IE proxy code
  failed both checks. Make and CMake each matched SP17 and `69c50936`
  for all 24 defaults. Make also matched the preceding SUMOUT batch.
  All 14,585 state checkpoints matched with the same guard and mask.
  SP15 bindings and first-call images, API and memory-table clients,
  component checks, the module inventory and generated component
  tables passed on macOS arm64.

  *ESPADV, 5 December 2026.* The next inventory ranked ESPADV at 14.5%.
  EM, IE and KT were within the limit. AK and CI keep their own
  bindings for MRG04. Three files and 214 statements became one file
  and 109 statements. IE and KT differed only in which species they
  clear: KT has eleven, IE twenty-three. EM replaces the grand fir,
  western hemlock and redcedar equations of species 4 to 6 with its
  limber pine, subalpine larch and juniper proxies, and clears 19
  species. One flag selects EM's three equations and two flags select
  the cleared ranges. Direct probes at `-O2`, `-O0` and under gcov
  matched 4,608 calls: every site preparation, eight forest types that
  reach each forest adjustment, habitat and physiographic classes, and
  overstory above and below the threshold. A planted change to one EM
  coefficient failed both checks. A change below single precision
  failed only the transcription check, as in MRG02. Make and CMake
  each matched SP17 and `69c50936` for all 24 defaults. Make also
  matched the preceding MAICAL batch. All 14,585 state checkpoints
  matched with the same guard and mask. SP15 bindings and first-call
  images, API and memory-table clients, component checks, the module
  inventory and generated component tables passed on macOS arm64.

  *NBOLT, 5 December 2026.* The next inventory ranked NBOLT at 10.0%.
  CS, LS, NE and ON were within the limit. SN keeps its own binding
  for MRG04. Four files and 252 statements became one file and 114
  statements. The four shared the bolt equations and differed in their
  six coefficient tables, which keep their DATA statements, repeat
  counts included. NE replaces its red spruce coefficients with black
  spruce ones on poor sites by assigning into its saved table, so the
  change outlasts the call (bug 96). The tables are therefore saved
  module variables, and NE's override runs behind a flag only NE sets.
  Direct probes at `-O2`, `-O0` and under gcov matched 49,536 calls:
  every native species, diameters around both merchantability limits,
  site indices on both sides of 35 in both orders, both top diameters,
  and debug output on and off. Three lines repeat a test that already
  left the routine and are declared unreachable. A planted change to
  NE's override failed both checks. Make and CMake each matched SP17
  and `69c50936` for all 24 defaults. Make also matched the preceding
  ESPADV batch. All 14,585 state checkpoints matched with the same
  guard and mask. SP15 bindings and first-call images, API and
  memory-table clients, component checks, the module inventory and
  generated component tables passed on macOS arm64.

  *FMSFALL, 5 December 2026.* The next inventory ranked FMSFALL at
  12.5%. BASE (ten variants), EM, LS (with ON), NE and PN (six
  variants) were within the limit. SO and VUT (CR, TT, UT) keep their
  own bindings for MRG04. Five files and 323 statements became one file
  and 204 statements. All five share the post-fire rates RSOFT and
  RSMAL. They differ in the fall rate itself: the linear base equation
  with its CS, SN and CI rules, EM's 12-inch break, LS's newer
  equation, NE's interpolated rates and the R6 routines with debug
  output. These are five named forms, `FALL_BASE` to `FALL_R6`, each
  keeping its original statements in a SELECT CASE; only the R6 form
  checks for debugging. The checker resolves that SELECT CASE as it
  does the flags. Direct probes at `-O2`, `-O0` and under gcov matched
  322,560 calls: every rule's species, diameters at each break,
  remaining densities around the 5% limit, post-fire years inside and
  after the period with each PBSOFT and PBSMAL case, fall-rate
  multipliers above and below 1, and debug output on and off. Fixtures
  replaced FMR6SDCY and FMR6FALL and recorded their arguments. A
  planted change to LS's equation failed both checks. Make and CMake
  each matched SP17 and `69c50936` for all 24 defaults. Make also
  matched the preceding NBOLT batch. All 14,585 state checkpoints
  matched with the same guard and mask. SP15 bindings and first-call
  images, API and memory-table clients, component checks, the module
  inventory and generated component tables passed on macOS arm64.

  *BFVOL, 5 December 2026.* The refreshed inventory ranked BFVOL at
  6.8%. Six eligible files and 741 statements became one file and 187
  statements for 13 defaults. EM's 128-statement implementation remains
  separately bound under rule 4 because METHB 2 and 7 read unset top-wood
  volume (bug 97). LS and VBASE stay separate for MRG04. IE, BM, NC
  and SO keep their original Behre top-wood coefficients. UT and WC
  use the equations alone, and WC keeps zero volume at zero. NC's
  ten-argument LOGS remains distinct. The static check allows BM's
  one omission of an assignment to an unread local. Probes matched
  1,841,616 calls at `-O2`, `-O0` and under gcov and ran all 106
  executable lines. Make and CMake matched SP17 and `69c50936` for
  all 24 defaults after restoring the original EM binding. Make also
  matched the preceding FMFOUT batch. All 14,585 state checkpoints,
  SP15 checks, API clients, component checks, inventory and generated
  tables passed.

  *FMCROW, 5 December 2026.* The next inventory ranked FMCROW at 5.3%.
  Sixteen implementations, serving 18 variants, were within the limit.
  BASE (KT, NC) and VBASE (CS, LS, NE, ON) keep their own bindings for
  MRG04. Sixteen files and 922 statements became one file and 167
  statements. Each variant keeps its species map, as written in its
  DATA statement, and a list of the species that use the eastern crown
  equations. The list replaces the variant's CASE labels, ranges
  expanded, and the checker compares it with the expanded labels. SN
  uses the eastern equations for every species, so it skips the height
  percentiles. Flags keep three single-variant statements: CR's map of
  species 13 to Black Hills ponderosa pine in forests 203 and 207,
  which assigns into its saved map (bug 98), PN's exclusion of WC's
  western juniper, and SO's debug total. Some originals read the
  species again where the others use `SPIW`, which holds the same
  value; the static check maps these. Direct probes at `-O2`, `-O0` and
  under gcov matched 360 stand runs: every native species, crowns that
  can and cannot grow, empty stands, forests 203 and 207 between other
  forests, and debug output on and off. Fixtures replaced the sort,
  percentiles and both crown routines and recorded their arguments. A
  planted change to BM's eastern species failed both checks. Make and
  CMake each matched SP17 and `69c50936` for all 24 defaults. Make also
  matched the preceding BFVOL batch. All 14,585 state checkpoints
  matched with the same guard and mask. SP15 bindings and first-call
  images, API and memory-table clients, component checks, the module
  inventory and generated component tables passed on macOS arm64.

  *CUTSTK, 5 December 2026.* The refreshed inventory ranked the six-file,
  496-statement family at 13.5%. CS, LS and ON are individually eligible.
  The bound parent falls through the AUTSTK entry and writes its absent
  result (bug 99). The original parent failed for all three variants at
  both optimization levels in the same single-tree probe that returned
  finite stocking from AUTSTK. Rule 4 defers moving these entry groups
  until the parent contract is resolved. All six files and their
  statements are retained.

  *DBSFMPF, 5 December 2026.* The refreshed inventory ranked DBSFMPF at
  8.6%. Two files and 306 statements became one file and 178 statements.
  The shared writer keeps the original table names, SQL text and
  bindings, including ON's eastern schema. Direct probes at `-O2`,
  `-O0` and under gcov matched 1,728 calls for the table-exists, create,
  prepare, step and finalize paths. The fixture compares SQL bytes,
  numeric bind payloads and call order with the real fuel-binding
  helper. All 24 defaults matched SP17 and `69c50936` with Make and
  CMake. All 14,585 state checkpoints matched with the same guard and
  mask. GNU Make also matched the preceding FMCROW batch. SP15
  bindings and first-call library images, both API clients, all
  component checks, the module inventory and generated tables passed.
  FMCROW also passed the inventory test after its contained helper was
  given a distinct name from FMCROWW's.

  *VARMRT, 5 December 2026.* The refreshed inventory ranked VARMRT at
  7.5%. The six eligible files and 600 statements became one file and
  115 statements for nine defaults. ON's 138-statement four-argument
  implementation stays separate (16.3%). The shared worker keeps all
  eight native tolerance banks and the four original equation forms,
  including CR's crown-ratio cap and WS's species-21 equation. The
  allocation loop already in MORTALLOC is identical to the four
  inlined copies, including labels, arithmetic and debug formats.
  Direct probes at `-O2`, `-O0` and under gcov matched 216 calls and
  covered all 51 executable lines. Make and CMake matched SP17 and
  `69c50936` for all 24 defaults. Make also matched the DBSFMPF batch.
  All 14,585 state checkpoints, SP15 checks, API and memory-table
  clients, component checks, inventory and generated tables passed.

  *ESUCKR, 5 December 2026.* All three copies are individually eligible.
  Their report tails still have the undefined zero-total or invalid
  total-row arguments recorded in bug 29. The STRP zero-total guard
  does not cover its post-loop species index. Rule 4 defers the merge
  until the report tails have defined behavior under bounds and
  floating-point checks. The three files and 747 statements are retained.

  *FMFOUT, 5 December 2026.* The two files and 450 statements became
  one file and 326 statements for all defaults (11.3% similarity
  tier measurement). The common reporting loops keep the historical
  year gates, unit conversions, volume fields, report formats and SQL
  arguments. Direct probes compared 960 calls at both optimization
  levels and under gcov. The seven unrun lines are the retained first-row
  aggregate branch, which requires a positive aggregate before any
  contributing species row has printed. Make and CMake matched SP17
  and `69c50936` for all 24 defaults. Make also matched VARMRT.
  All 14,585 state checkpoints, SP15 checks, API and memory-table
  clients, component checks, inventory and generated tables passed.

  *ESNUTR, 5 December 2026.* The two eligible files and 454 statements
  are retained. The original automatic tally sequence can reach the
  debug write without assigning the activity date in either copy
  (bug 100). Rule 4 defers the merge until the diagnostic is defined.

  *FVSSTD, 5 December 2026.* The two eligible files and 481 statements
  are retained. The metric cycle-zero dead-tree writer reads an
  unset TEM(6) and can report either input or calculated diameter
  growth for the same record (bug 101). Rule 4 defers the merge.

  *FMPOFL, 5 December 2026.* The two files and 831 statements are
  retained. CS and SN skip crown-fire modeling but the original report
  still reads and passes unset CFTYPE strings (bug 102). Rule 4 defers
  the parent and its two bound helpers.

  *ESSUBH, 5 December 2026.* The 12 eligible files and 714 statements
  became one 219-statement file serving 13 defaults. Eight files and
  455 statements remain in the individually more divergent forms.
  The two calling signatures keep the original small-tree growth
  interfaces, Carmean reference ages, and habitat and fixed-height
  equations. The direct probes at `-O2`, `-O0` and under gcov matched
  3,210 calls, covering all 115 executable lines. Make and CMake
  matched SP17 and `69c50936` for all 24 defaults. Make also matched
  the preceding BFVOL batch. All 14,585 state checkpoints, SP15
  checks, API and memory-table clients, component checks, inventory
  and generated tables passed.

  *GRINIT, 5 December 2026.* The 21 files and 6,329 statements became
  one file and 806 statements serving all defaults. The shared initializer
  retains the native writes, omitted writes, domains of the coefficient
  tables, and sequencing of linkage and database calls. ON's minimum
  diameter lookup is kept as a named native zero table. Two direct
  seeds per default matched 10,167,072 bytes at each optimization level
  and under gcov, covering all 483 executable lines. Make and CMake
  matched SP17 and `69c50936` for all 24 defaults. Make also matched
  ESSUBH. All 14,585 state checkpoints, SP15 checks, API and memory-table
  clients, component checks, inventory and generated tables passed.

  *BLKDAT, 5 December 2026.* The 23 eligible files and 1,737 statements
  became an 801-statement initializer module and a 285-statement file
  of checked BLKINIT wrappers. CR's 82-statement outlier keeps its
  native routine and wrapper. Each wrapper retains its original call
  sequence. The shared initializer copies each native table and active
  slice in order, including the original whole-storage assignments.
  Two direct seeds for each merged default matched 2,037,064 bytes at
  both optimization levels and under gcov, covering all 181 executable
  lines. Make and CMake matched SP17 and `69c50936` for all 24 defaults.
  Make also matched GRINIT. All 14,585 state checkpoints, SP15 checks,
  API and memory-table clients, component checks, inventory and generated
  tables passed.

  *FMIN, 5 December 2026.* The two eligible files and 1,748 statements
  are retained. A blank DEFULMOD model number leaves the index of the
  fuel tables unset in both implementations (bug 103). Rule 4 defers
  the parent and its bound helpers.

  *CROWN TT, 5 December 2026.* The TT CROWN and CRCONS entries stay
  together in their native module under rule 4. The default dead-tree
  calculation reads PCCF before assigning its point index (bug 104).

  *MISPRT, 5 December 2026.* The two files and 878 statements became
  one 567-statement file for 19 defaults. The shared report keeps the
  native diameter-class and layout tables, metric conversion, BC
  spatial summaries and SQL call sequence. Direct probes matched 114
  two-call sequences at both optimization levels and under gcov,
  covering all 418 executable lines. Make and CMake matched SP17
  and `69c50936` for all 24 defaults. Make also matched BLKDAT.
  All 14,585 state checkpoints, SP15 checks, API and memory-table
  clients, component checks, inventory and generated tables passed.

  *DBSSTANDIN, 5 December 2026.* The two eligible readers and 1,632
  statements are retained. Both pass fixed-length ecoregion fields
  to a SQLite adapter that can read beyond the Fortran field when a
  result fills it (bug 105). Rule 4 defers moving those fields into
  a shared reader.

  *ESIN, 5 December 2026.* The two files and 1,074 statements became
  one 657-statement file serving all defaults. The full and stripped
  readers share the keyword sequence, with their original plot storage,
  metric conversions and report formats. ESNOAU and ESKEY are checked
  module procedures. The direct probes matched 11,904 cases at both
  optimization levels and under gcov, covering all 436 executable
  lines. Make and CMake matched SP17 and `69c50936` for all 24 defaults.
  Make also matched MISPRT. All 14,585 state checkpoints, SP15 checks,
  API and memory-table clients, component checks, inventory and
  generated tables passed.

  *FMVINIT, 5 December 2026.* The 19 eligible files and 8,058 statements
  became one 264-statement file serving 23 defaults. SO keeps its
  181-statement outlier (56.4%). The stand settings and native species
  rows preserve the decay adjustments, the crown-fall constraints and
  the density conversion. The 13 SP23 donors use the same native row
  data as their original defaults. At both optimization levels and
  under gcov, 46 initializations and 295 donor rows matched 104,164
  state words and covered all 128 executable lines. Make and CMake
  matched SP17 and `69c50936` for all 24 defaults. Make also matched
  ESIN. All 14,585 state checkpoints, SP15 checks, API and memory-table
  clients, all 835 donor configurations, inventory and generated
  tables passed.

  *INITRE, 6 December 2026.* The three files and 9,829 statements
  became one 5,016-statement reader serving all 24 defaults. It shares
  the keyword sequence while retaining BC, ON and U.S. conventions.
  Static projection matched the ordered statements and report formats
  of all three originals. The live-library probe matched 120 cases
  at `-O2`, at `-O0` with bounds checks and under gcov. That probe
  exercised 572 of 3,593 executable lines. Make and CMake matched SP17
  and `69c50936` for all 24 defaults. Make also matched FMVINIT. All
  14,585 state checkpoints, SP15 checks, API and memory-table clients,
  component checks, inventory and generated tables passed. MRG03a–c
  below completed the direct coverage.

  *Last batches, 6 December 2026.* When these subtasks were added, 29 of
  the 43 original families had completed merges and 11 had recorded
  family-wide dispositions. MRG03a–n finished the other three: INITRE's
  direct coverage (a–c), CROWN (d–g) and FMCBA (h–n). MRG03o closed the task.
  Re-run the similarity inventory at the start of each migration batch
  and verify each subset against the preceding batch before moving on. Keep the MRG01 literal, direct
  parity and program checks and record the statement and file counts
  for each migration. Use rule 4 for a reproduced legacy defect.

  - [x] **MRG03a — INITRE input and control-flow coverage.** Extend
    `tests/parity/check_initre_family.py` for keyword packet boundaries,
    additional files, supplemental records, `PARMS`, event blocks,
    recoverable keyword errors and the start, process and stop
    transitions. Compare return codes, diagnostic bytes and the state
    left by each path using the original reader on the same library.

    *Done 6 December 2026.* The `input` packet has 2,616 cases over the
    24 defaults. It gives 41 keywords valid, misplaced and truncated
    `PARMS`, ends the file inside 28 keywords that read further records,
    and covers event blocks, additional files, `CLOSE` to another unit,
    successive stands, `STOP` and end of file. One deck fills the
    activity storage before each scheduled keyword.

  - [x] **MRG03b — INITRE inventory and management coverage.** Exercise
    the stand and tree input, plot design, site and species data,
    thinning and harvest handlers. Include BC and ON metric inputs
    and the corresponding U.S. cases. Check stand state, scheduled
    activity payloads and reports after each targeted packet.

    *Done 6 December 2026.* The `management` packet has 1,440 cases.
    Species fields take all species, one species, a group and an unknown
    code. Tree decks cover screening, site trees, plot-count conflicts,
    nonstocked plots and full tree storage. BC and ON read the same
    numbers as metric input.

  - [x] **MRG03c — INITRE extension and report coverage.** Exercise the
    fire, establishment, other extension, database, volume and report
    handlers, including disabled keyword paths and the U.S.-only FIAVBC
    handler. Reconcile gcov with MRG03a–b against the original paths.
    Record which paths are unreachable and the evidence for each.

    *Done 6 December 2026.* The `extensions` packet has 1,684 cases. All
    5,740 cases in the three packets matched at `-O2`, at `-O0` with
    bounds checks and under gcov. The comparison covers the exit status,
    return codes, output files and 2,542 library storage symbols after
    each reader call. Every reachable line ran in the shared reader and
    in the three originals:

    | Reader | Lines run | Unreachable |
    |---|---:|---:|
    | Shared | 3,132 | 261 |
    | U.S. | 2,371 | 7 |
    | BC | 2,324 | 177 |
    | ON | 2,324 | 244 |

    Of the 261 unreachable lines in the shared reader, 241 are branches
    for a variant that does not use that schema, such as AK and SN under
    the metric readers. The other 20 are:
    - options 118 and 120 (14 lines), because FNDKEY stops at the first
      blank table entry, 114;
    - the read-error branch (2), because KEYRDR never returns code 1;
    - option 30 (2), because KEYRDR upper-cases the name and the table
      has `xSALVAGE`;
    - the second record count in PROCESS (1), because a PROCESS record
      always follows its NOECHO;
    - a BC VOLUME branch that repeats the preceding test (1).

    In the BC and ON originals, the two statements for a stand without a
    site species are also unreachable. BC's GRINIT and ON's SITSET set
    species 3.

    Line coverage does not show the clock-based seed of `RANNSEED 0`,
    which no deck uses because it changes between runs. Planted errors
    in a return code, an activity payload, a metric conversion, species
    group values, a limit test and the `CLOSE` unit were each caught.
    Removing a deck failed the coverage check.

    The decks found three inherited defects, which the shared reader
    keeps (bugs 106–108). MRG03a–c changed no model source, so the
    program suites were not repeated. The checks ran on macOS arm64.

  CROWN has 14 eligible implementations for 17 defaults after the
  TT deferral. Keep AK, BC, CI, CR, IE and WS for MRG04. For each
  CROWN batch, keep CROWN and CRCONS together and verify saved
  CRNMULT activity state across calls, initial and subsequent crowns,
  supplied ratios, and dead-tree and top-kill cases. A scratch
  prototype compiled, but its direct fixture timed out in the
  original NC case. Re-establish a passing native baseline for each
  subset before changing its binding.

  *CROWN, 6 December 2026.* MRG03d–g replaced 14 files (6,510 lines,
  3,529 statements) with `vbase/crown_family_mod.f90` (2,456 lines, 1,180
  statements). One routine holds the setup, the CRNMULT keyword, the
  dead-tree pass and the debug report, and calls one live-tree routine for
  each equation form. The coefficient DATA keep their native text.

  - The static check projects the module for each of the 17 defaults and
    inlines its helpers. Statements, FORMAT text and the statement each
    GO TO reaches all match the original.
  - The direct check makes 360 paired calls for each default and carries the
    CRNMULT settings from call to call. Crown ratios, OLDPCT, CRCON, the
    arguments passed to each collaborator and the debug report matched at
    `-O2`, at `-O0` with bounds checks and under gcov, which ran all 666
    executable lines. The collaborators are fixtures. Program parity uses
    the live ones.
  - The prototype's NC timeout came from its fixture. Its SDICLS set the
    caller's DO index to zero.
  - The 14 private copies of the CRNMULT settings became one, because a
    process can select only one variant. The arrays have new names because
    AK's CRCOEF_MOD owns the old ones and the state-image check rejects
    duplicates.
  - Ten planted faults were caught: a coefficient, a bank, a habitat
    index, a diameter limit, the ORGANON guard, a branch target, a debug
    blank, the CRNMULT reset, the order of two clamps and a respelled
    literal. The last two cannot change a result, and only the static
    check sees them.
  - Two inherited defects in the debug report are kept (bugs 109 and 110).
    Neither affects a run without DEBUG. The direct check leaves out the
    two cases.

  After each batch, Make and CMake matched SP17 and `d856d0c5` for all 24
  defaults, Make matched the preceding batch, and all 14,585 state
  checkpoints matched with the same guard and mask. SP15 bindings and
  first-call images, API and memory-table clients, all 835 donor
  configurations, the module inventory and generated tables also passed.
  After MRG03g the checks of all merged families passed, and touching the
  module recompiled only that module. All checks ran on macOS arm64.

  - [x] **MRG03d — CROWN basal-area equations.** Merge CS, LS, NE and
    ON. Check the native logistic coefficient rows, empty stands and
    inventory and growth calls.

    *Done 6 December 2026.* Four files and 709 statements became 260
    statements. CS keeps its positive rate coefficients and the sign change
    in its exponent. The probe covers every native species, empty and
    dead-only stands, and inventory and growth calls.

  - [x] **MRG03e — CROWN stand-density equations.** Merge BM, EC, SO,
    UT and SN. Keep random draws, small-tree fallback behavior and
    SN's species-specific equation selection. Compare the debug
    formats and the arguments passed to the crown routines.

    *Done 6 December 2026.* Five files and 1,266 statements joined the
    module, which grew from 260 to 618 statements. SN keeps its five mean
    crown ratio equations and has no small-tree fallback. UT keeps its
    woodland crown lengths.

  - [x] **MRG03f — CROWN plot-density equations.** Merge CA/OC, NC and
    OP/PN/WC. Exercise each variant's species map, multi-point input,
    plot density and QMD calculations and the ORGANON path where
    supported. Use the original NC baseline to qualify the fixture.

    *Done 6 December 2026.* Three files and 932 statements joined the
    module, which grew from 618 to 872 statements. PN's combined
    coefficient bank is now separate PN and WC banks. The probe uses five
    points, some without live trees or a maximum SDI, and turns ORGANON on
    and off in OC and OP. The original NC routine passed.

  - [x] **MRG03g — CROWN habitat equations.** Merge EM and KT. Preserve
    the CRCONS habitat-to-coefficient initialization and exercise
    its native habitat and species indices, including successive
    stands with different habitat codes.

    *Done 6 December 2026.* Two files and 622 statements joined the
    module, which grew from 872 to 1,180 statements. One logistic equation
    serves KT's species and EM's subalpine larch. The probe loads CRCONS for
    all 30 habitat types in turn, 12 times, with a new stand each time. EM's
    branch from the small-tree code for CR species was unreachable and is
    not carried over.

  FMCBA has 16 eligible implementations for 20 defaults. Keep CA/OC,
  SN and SO for MRG04. For each FMCBA batch, test the opening and
  subsequent fire years, initial and established fuels, and the
  fuel-loading and photo activities. Compare the affected state and
  scheduled operations. Check every entry point moved with its body.

  *FMCBA, 6 December 2026.* MRG03h–j replaced eight files (4,151 lines,
  1,703 statements) with `vbase/fmcba_family_mod.f90` (2,078 lines, 591
  statements), which serves nine defaults. One form loads fuels by forest
  type and the other by cover species. They share the tree pass, the
  bare-stand warning, the fuel keywords and the division into decay
  classes. The tables keep their native text, comments and storage kinds.

  - NE keeps its own implementation under rule 4. With a forest type fixed
    by MODTYPE, a stand with too little stocking can read past NE's fuel
    table (bug 111). That leaves 15 implementations eligible, for 19
    defaults.
  - The static check projects the module for each default and inlines its
    helpers. The statements and DATA match the originals after these
    changes: the unread largest diameter and the repeated interpolation
    limits are gone, LS's size-class branches are one row offset, locals
    that held one expression are replaced by it, and percent cover has one
    spelling.
  - The direct check makes 5,000 paired calls for each default with the live
    FMSNFT, FMLSFT and ALGSLP. They cover every forest type with every size
    class, every vegetation code, opening and later years, calls from
    SVSTART, bare stands, the fuel keywords and fixed decay rates. Fuels,
    cover, decay rates, the calls made and the reports matched at `-O2`, at
    `-O0` with bounds checks and under gcov, which ran all 256 executable
    lines.
  - The standard decks have no fuel keywords. Another 137 scratch decks add
    FUELINIT, FUELSOFT, FUELFOTO, FUELDCAY, SVS and bare stands. Their
    reports, SVS files and databases matched the program from before MRG03h.
  - Twelve planted faults were caught, including a respelled literal and a
    changed storage kind that only the static check can see.

  After each batch, Make and CMake matched SP17 and `a595dfe5` for all 24
  defaults, Make matched the preceding batch, and all 14,585 state
  checkpoints matched with the same guard and mask. SP15 bindings and
  first-call images, API and memory-table clients, all 835 donor
  configurations, the module inventory and generated tables also passed.
  After MRG03j the checks of all merged families passed. All checks ran on
  macOS arm64.

  *FMCBA, second half, 6 December 2026.* MRG03k–n replaced seven more files
  (4,190 lines, 1,567 statements). The module now serves 19 defaults. Over
  MRG03h–n, 15 files (8,341 lines, 3,270 statements) became 3,981 lines and
  1,018 statements. AK, BC, EM, IE, KT, OP, PN and WC use the cover-species
  form. NC and WS use a new form that weights the fuels of two species. CA/OC,
  SN and SO are left for MRG04, and NE for bug 111.

  - Every table index that the code does not check was traced to the routine
    that sets it. None can go out of range.
  - The static check allows these further changes: the statements that only
    choose a table run after the debug line, the interpolation limits are
    assigned instead of set by DATA, and the WS site index choice is an IF.
    The highest basal area, which the sorted variants never read, is ignored.
  - The direct check makes 5,000 paired calls for each of the 19 defaults. The
    new cases cover every plant association, the forest codes on each side of
    NC's region limits, stands whose largest species has under 0.001 square
    feet of basal area, every habitat code for EM and the inland dry classes,
    and the Dunning decay rates. The habitat hooks are compared for every
    index. All 420 executable lines ran except one that cannot be reached: the
    default cover warning for OP, PN and WC, where every plant association
    has a cover species.
  - Another 200 scratch decks matched the program from before MRG03k. They
    add the fuel keywords, SVS, bare stands, fires and fuel-model debug output.
    PN and OP have no fire model in their standard decks.
  - Sixteen planted faults were caught. Two of them, a respelled literal and a
    changed storage kind, are visible only to the static check.

  After each batch, Make and CMake matched SP17 and `9ea8d698` for all 24
  defaults. The other checks listed above for MRG03h–j were repeated and passed.
  All checks ran on macOS arm64.

  - [x] **MRG03h — FMCBA eastern fuel classes.** Merge CS, LS/ON and
    NE. Check the native cover-type and diameter-class lookups, bare
    stands and the SNGCOE binding.

    *Done 6 December 2026, without NE (bug 111).* Two files and 449
    statements became 303 statements. CS keeps its own basal-area equation
    and still leaves FMTBA unset. SNGCOE does nothing in these variants.

  - [x] **MRG03i — FMCBA interior fuels for CR, TT and UT.** Start the
    shared interior worker with TT and UT, whose statement forms
    are closest, and migrate CR against the same direct checks.
    Compare the native fuel loadings and the decay adjustments.

    *Done 6 December 2026.* Three files and 582 statements joined the
    module, which grew from 303 to 429 statements. CR keeps its separate
    Region 2 and Region 3 cover maps. None of the three adjusts decay rates.

  - [x] **MRG03j — FMCBA interior fuels for BM, CI and EC.** Extend
    the worker where the equations agree. Verify each habitat,
    moisture and dry-site table with its original storage kind.

    *Done 6 December 2026.* Three files and 672 statements joined the
    module, which grew from 429 to 591 statements. BM and EC share one decay
    adjustment by habitat temperature and moisture. CI keeps its own. CI's
    and EC's FMCFMD now import CIPVG, CIS9B and ECMOIST from the module, and
    the direct check compares them for every index.

  - [x] **MRG03k — FMCBA Pacific Northwest fuels.** Merge OP/PN and WC.
    Verify PNFGS and PNWET with the original habitat-indexed tables
    as well as the main fuel initializer and SNGCOE.

    *Done 6 December 2026.* Two files and 465 statements joined the module,
    which grew from 591 to 710 statements. PN and WC keep their own decay
    multipliers. OP still replaces PN's paper birch row with tanoak. PNFGS and
    PNWET are bound to the module for OP, PN and WC only.

  - [x] **MRG03l — FMCBA NC and WS fuels.** Extract their shared fuel
    initialization while retaining the native stand cover and decay
    paths. Test the vegetation code limits and their fallback rows.

    *Done 6 December 2026.* Two files and 506 statements joined the module,
    which grew from 710 to 863 statements. NC keeps its Region 5 and Region 6
    cover maps. WS keeps its site index rule for bristlecone pine and curlleaf
    mountain-mahogany. Both still save the change in percent cover for FMSHRUB.

  - [x] **MRG03m — FMCBA inland habitat fuels.** Merge BASE (BC, IE,
    KT) and EM. Keep the original bank offsets and habitat categories.
    Verify the checked NIFMHAB caller in IE's fuel-model selection.

    *Done 6 December 2026.* Two files and 394 statements joined the module,
    which grew from 863 to 961 statements. These variants still look up a bare
    stand's habitat in every year and do not set OLDCOVTYP. IE's and EM's
    FMCFMD now import NIFMHAB and EMMD from the module.

  - [x] **MRG03n — FMCBA Alaska fuels.** Bring AK into the shared
    worker where the operation sequence agrees. Verify AK's native
    fuel rows, location and cover selection, and opening-year behavior.
    The inventory now puts AK at 16.2%, because its closest match, LS, is
    in the merged module. It was below 15% at the start of MRG03h.

    *Done 6 December 2026.* One file and 202 statements joined the module,
    which grew from 961 to 1,018 statements. AK shares the live fuels and the
    sorted cover type. It keeps its own dead-fuel table by forest type.

  - [x] **MRG03o — Reconcile and close MRG03.** Check every source
    in the 43-family inventory against its migration or recorded
    disposition. Re-run the direct and structural checks, GNU Make
    and CMake suites for all 24 defaults, and the SP17 state-image
    comparison. Check SP15 bindings, the API and memory-table clients,
    component donors and generated tables before marking MRG03 done.

    *Done 6 December 2026.* The inventory at `69c50936` lists 289 files in
    the 43 families. Every file is either merged or still in the tree with
    a recorded reason:

    | Outcome | Files | Statements |
    |---|---:|---:|
    | Merged, in 32 families | 224 | 43,760 |
    | Kept, above the 15% limit (MRG04) | 42 | 5,927 |
    | Kept, within the limit but deferred by a bug | 19 | 6,720 |
    | Kept, the only eligible file in its family (MRG04) | 4 | 632 |

    The 224 merged files (91,100 lines) became 32 family modules and
    `base/variant_initializers.f90`, with 14,307 statements in 45,171 lines.
    Most of the remaining lines are native tables and their comments. The
    11 families still at or below 15% are the 11 with family-wide
    dispositions.

    These merges can resume once a separate model change settles the bug:

    | Bug | Kept implementations |
    |---|---|
    | 29 | ESUCKR (3 files) |
    | 97 | EM BFVOL |
    | 99 | CUTSTK for CS, LS and ON |
    | 100 | ESNUTR (2 files) |
    | 101 | FVSSTD (2 files) |
    | 102 | FMPOFL (2 files) |
    | 103 | FMIN (2 files) |
    | 104 | TT CROWN |
    | 105 | DBSSTANDIN (2 files) |
    | 111 | NE FMCBA |

    The closing checks ran on `7626982a` from empty caches, with the SP17
    state traces generated again. Make and CMake each matched SP17 and
    `69c50936`, the commit before MRG03, for all 24 defaults. All 14,585
    state checkpoints matched with the bug 92 guard and only CASEID masked.
    The static and direct checks of all 34 merged families passed, including
    the full INITRE decks. SP15 bindings and first-call images, API and
    memory-table clients, species crosswalks, all 835 donor configurations,
    the module inventory and generated tables also passed. All checks ran on
    macOS arm64.

- [ ] **MRG04 — Assess the 15–30% and >30% families individually.**
  Depends on MRG03. For each family, merge only if the merged routine is
  shorter than its implementations together and no harder to follow, with
  its variant differences expressed as named equation forms or
  species-group tables rather than identity tests. Leave the rest as
  separate implementations and record why. Acceptance: a decision per
  family; merged families meet MRG02's acceptance.

## Conditional follow-on D: dormant, stale and commented-out code

*Added 4 December 2026.* This assessment measures the committed tree at `2c85aaf6`, with the NVEL submodule at `2503c0de`. It is a measurement and a set of decisions, not a cleanup. Nothing is removed until one of the tasks below decides it. If this follow-on proceeds, it overrides the exclusion of dormant research code in "Work outside this plan" for the items listed here, and for nothing else.

**Method.** The source index from `module_inventory.py --json` gives every subroutine, function and ENTRY point, with its file and calls. The assessment covers the 2,634 callable units in that index, of which 2,040 belong to mFVS and 594 to the NVEL and ORGANON libraries. Comments and string literals were removed, and every name that appears in executable code was recorded. Use, interface and declaration lines are not counted as calls. Roots are the main program, the MOD09 API units, every name that appears in the product C and C++ sources, and every `bind(C)` routine. A procedure is dormant if no path from a root reaches it. Because a name used anywhere counts as a use, the dormant set is a lower bound. Each product candidate was then checked by searching the whole tree.

**Findings.**

1. *Dormant procedures in mFVS code.* Fifteen procedures, 2,209 lines, under 1% of the 394,000 lines of mFVS callable code. Twelve are named nowhere else in code: RGNTSW (658 lines, `canada/on`), SEAMRT (219, `ak`), R8_BEQN_BC (215, `volume/voleqdef_bc_mod.f90`), FIAVOLEQDEF_BC (126, same file), RDDBUG (155, `rd`), RDSPL1 (117, `rd`), FMHIDE (87, `fire/base`), CLCWD (66, `clim/bc`), SVNTR (25, `base`), NATCRZ (13, `canada/bc`), RGNTHW (11, `canada/on`) and DBSACTV (6, `dbsqlite`). Three are named only by dormant code: CLHAB (267, called only by CLCWD), and R5_PNWEQN_BC (87) and R6_PNWEQN_BC (157), both called only by FIAVOLEQDEF_BC. Several are public module procedures, so a public name is not evidence of an external caller. RGNTSW, RGNTHW and NATCRZ are Canadian code. The original ON build stops at keyword input (bug 5), so the ON result cannot be confirmed by decks, and their status needs measurement rather than this analysis alone.

2. *Library code not reached from the FVS program.* NVEL has 119 procedures (10,521 lines) and ORGANON 13 (1,215 lines) that the FVS program does not reach. These are library entry points. Removing them is a library-interface decision, not a cleanup.

3. *ENTRY points.* The index holds 364 ENTRY names. Sixteen appear nowhere in code outside their own host: ECACTV, CVACTV, GRSTOP, BMPPIN, RQSSTG, SEILTHG, OPDEL2, OPDEL3, SVRSED, DBSWW, DBSWW2, CWD2, EVGET4, BGCGO, BGCGRO and BGCFVS. Every host is reached, so only the entry names are in question. The module inventory's count of 45 names with no internal caller used a stricter call-resolution rule and is a different measure.

4. *Commented-out code.* The Fortran sources hold about 105,000 comment lines, excluding tests and changeNotes. A classifier that matches Fortran statement forms (CALL, IF, WRITE, assignments, declarations, END IF and END DO) found 2,505 candidate lines in 312 files. In a random sample of 40 read by hand, about three in four were commented-out statements. The rest were documentation such as `Interval = 1 yrs`. At that rate about 1,900 lines are real. Of the candidates, 1,089 lie in the NVEL submodule, which belongs to another repository, and 1,416 in mFVS code. The largest mFVS concentrations are `canada/on/rgntsw_mod.f90` (69 candidates), `fire/ws/cwhr_mod.f90` (66), the `fmcblk` files in `fire/base`, `fire/sn` and `fire/so` (48 each), and `vbase/initre_vbase_mod.f90` (47). The classifier misses commented code with no recognisable statement form, so the count is approximate.

5. *Stale files.* `organon/orgfert.f` (90 lines) is outside the build selection and is mentioned only in changeNotes. `bin/fvsbuild.c` is also outside the selection, but the bin makefile and CMake files use it, so it is not stale. The NVEL submodule holds 22 files outside its build selection, about 8,400 lines: seven copies in `files_not_in_vollib/` (4,504 lines), a dated test copy `volumelibrary_20210727test.f90` (1,101), `r8dib.f90` (601), the `volMT` C++ tree (about 2,000) and small duplicate or empty files in `vollib/` and the root. The `changeNotes/` directory holds 531 files and 37,138 lines of dated change history. None of it is compiled. Historical-document cleanup is excluded by "Work outside this plan".

6. *Unused module variables.* Of the 1,200 module-level names in the index, two are never used: LUOUT and VEDBG in DEBUG_MOD. Common-block members were not assessed.

7. *Not assessed.* Unreachable branches inside live routines need coverage data from the 24 defaults and the decks. The coverage runs done during the modernization were not kept. Dead code inside NVEL and ORGANON beyond their public surface was also not assessed.

Tasks:

- [x] **DOR01 — Make the assessment repeatable.** Turn the method above into `tests/parity/dormant_code.py`, built on the source index. It should strip comments and strings, use the stated roots, and report per family: unreached procedures, procedures referenced only by dormant code, ENTRY names with no outside reference, commented-code candidates, orphan files and unused module names. Acceptance: the tool reproduces the counts in findings 1–6 within the stated approximations, and it states the over-approximation rule in its report.

  Result, 6 December 2026. Run `python3 -B tests/parity/dormant_code.py`
  for the family report, with `--json` for all source locations. The
  replay on `2c85aaf6` / `2503c0de` recovered all fifteen named mFVS
  procedures and their 2,209 lines, including the three referenced only
  by dormant code. With a separate record for each definition, it also
  found the standalone `FVSVOL` compatibility wrapper and the `GETEQN`
  dispatcher (17 procedures, 2,233 lines). The module body of `FVSVOL`
  is reached via its ENTRY group. `GETEQN` has no executable reference.
  The replay found 124 unreached NVEL procedures (11,026 lines) with C/C++
  roots drawn from the selected product files, and 13 in ORGANON (1,215
  lines).

  The replay also recovered the same 16 ENTRY names out of 364, the two
  unused DEBUG_MOD names out of 1,203 module state names, and the same
  orphan inventory (one ORGANON source and 22 NVEL files, 8,227 lines in
  NVEL). The comment heuristic yielded 2,590 candidates in 289 files
  out of 104,968 comment lines. The changeNotes tally reproduced 531
  files and 37,138 lines. The `7159b2f4` checkout yielded 18 unreached
  mFVS procedures, 122 in NVEL and 13 in ORGANON, with the same 16 ENTRY
  candidates.

- [x] **DOR02 — Decide the volume/voleqdef_bc group.** FIAVOLEQDEF_BC, R5_PNWEQN_BC, R6_PNWEQN_BC and R8_BEQN_BC (585 lines). Check each public name against external consumers, including the volume library and the Canadian volume tables. Acceptance: each routine is kept with a named consumer, or removed in its own batch with bit-identical results for all 24 defaults.

  Result, 6 December 2026 (macOS arm64, GNU Fortran 15.2.0). Removed all four
  routines in separate batches after checking the Canadian table loaders,
  the pinned and upstream NVEL sources, and the documented client interfaces.
  [FVS API](https://github.com/USDAForestService/ForestVegetationSimulator/wiki/FVS-API) ·
  [rFVS reference](https://github.com/USDAForestService/ForestVegetationSimulator-Interface/wiki/rFVS)

  | Removed routine | Consumer check |
  |---|---|
  | `FIAVOLEQDEF_BC` (126 lines) | NVEL's `GETFIAVOLEQ` calls the unsuffixed `FIAVOLEQDEF` in its own source. |
  | `R5_PNWEQN_BC` (87 lines) | Its sole caller was `FIAVOLEQDEF_BC`. NVEL calls its own `R5_PNWEQN`. |
  | `R6_PNWEQN_BC` (157 lines) | Its sole caller was `FIAVOLEQDEF_BC`. NVEL calls its own `R6_PNWEQN`. |
  | `R8_BEQN_BC` (215 lines) | The older product-`01` branch was commented out. The active Region 8 branch calls `R8_CEQN_BC`. |

  BC and ON populate their volume-equation tables through `VOLEQDEF_MOD`.
  BC selects `VOLEQDEF_BC`, and ON selects the NVEL adapter. The Canadian
  upstream `SITSET` sources at `5d725206` and `c85cbf43` also use the
  default volume-equation lookup.

  Each batch passed **24/24** against corrected SP17 `3ecc8af7` and **24/24**
  against immediate `dc1fdf35` with the current decks and the standard
  exact comparisons, including restart files. The Canadian deck checks,
  BC API check, and 560 direct BC and NVEL table lookups passed. The
  library export comparison found the four retired GNU Fortran module
  procedure symbols and matched the other 5,424 exported names and kinds.

- [x] **DOR03 — Decide the other dormant procedures.** RGNTSW, RGNTHW and NATCRZ (682 lines) after ON and BC coverage is measured; CLCWD with CLHAB (333); SEAMRT (219); RDDBUG and RDSPL1 (272); FMHIDE (87); SVNTR (25); DBSACTV (6). Acceptance: a decision per routine, with removals in batches that are bit-identical for all 24 defaults.

  Result, 6 December 2026 (macOS arm64, GNU Fortran 15.2.0). Removed the
  eleven routines below, totaling 1,617 procedure lines at `1082f5ad`.
  Searches of the selected mFVS code, upstream Canadian sources, NVEL,
  and the documented client interfaces found no supported consumer of
  the retired symbols. [FVS API](https://github.com/USDAForestService/ForestVegetationSimulator/wiki/FVS-API)

  Before removal, a targeted coverage build ran the existing BC and ON
  decks, 13 invocations each. `RGNTSW`, `RGNTHW` and `NATCRZ` each recorded
  zero function executions and zero executed blocks in both runs. The
  site-setup controls ran 29 times for BC and 12 times for ON. Both
  instrumented runs matched the uninstrumented outputs.

  | Removed routine | Evidence for removal |
  |---|---|
  | `RGNTSW` | ON regeneration goes through `REGENT_MOD` to `REGON`. |
  | `RGNTHW` | Its legacy external compatibility wrapper was retired in `cbbd63f6`. |
  | `NATCRZ` | The cruise-file integration was retired in 2021. The call in the alternate upstream Ontario `cuts.f` is outside the selected ON build. [2021 change note](https://github.com/brianturnquist/mFVS/blob/8b7a9fa0/changeNotes/2021.07.28_ldavid.txt) |
  | `CLCWD` | The climate-dependent decay prototype's fire-side call in `FMCRBOUT` was already disabled. |
  | `CLHAB` | Its sole caller was `CLCWD`. The two are removed together. |
  | `SEAMRT` | The active Alaska mortality binding is `MORTS_AK`. |
  | `RDDBUG` | The debug call in `RDEND` was already commented out. |
  | `RDSPL1` | The active stump-infection call in `RDSPOR` goes to `RDSPL2`. |
  | `FMHIDE` | The snag and debris debug routine was mentioned in `FMSVOL` comments. |
  | `SVNTR` | The active stand-visualization sampling routines call `SVRANN` directly. |
  | `DBSACTV` | The stub always returned `.true.` through its argument. `DBSINIT` initializes the SQLite output flags. |

  Seven removal batches and the final clean Make build each matched
  **24/24** against corrected SP17 `3ecc8af7` and immediate `1082f5ad`,
  including restart comparisons. Each batch also matched its predecessor.
  Canadian deck and shared-library checks and the SQLite memory-table
  check passed. The clean library's export difference consisted of the
  eleven retired module symbols, with 5,413 other exports matching.

- [x] **DOR04 — Decide the 16 unreferenced ENTRY names.** Each name is either an external entry that stays with its MOD09 consumer, or it is removed with its host's entry table. Acceptance: a recorded decision for each name, using the boundary list in MOD09.

  Result, 6 December 2026 (macOS arm64, GNU Fortran 15.2.0). Removed all 16
  names, with the local variables and imports that only they used. None is
  in [MOD09's boundary list](MODULE_INVENTORY.md#mod09-api-and-library-boundaries)
  or the [retained wrappers](MODULE_INVENTORY.md#sp18a-retained-external-wrappers),
  and NVEL names none of them. Their host routines and other ENTRY points
  stay. "Original" below is the F77 tree at `c2105365`.

  | Batch | Removed name | Host | Evidence for removal |
  |---|---|---|---|
  | a | `BMPPIN` | EXBM | Original callers are in the parallel processor (`metric/ppbase/ppin.f`), which mFVS does not build. BMIN keeps the FORMAT the two shared. |
  | a | `DBSWW`, `DBSWW2` | DBSIN, DBSCASE | Called only by the pine beetle model (`wwpb/bmsdit.f`), which mFVS does not build. |
  | a | `BGCGO`, `BGCGRO`, `BGCFVS` | EXBGC | The calls in GRINCR and GRADD were retired in 2021. [2021 change note](https://github.com/brianturnquist/mFVS/blob/8b7a9fa0/changeNotes/2021.07.28_ldavid.txt) |
  | a | `CVACTV` | EXCOV | No caller in the original. The cover model itself has no such entry. |
  | b | `GRSTOP` | ERRGRO | Its one original call is in `metric/ppbase/ppin.f`. |
  | b | `OPDEL2` | OPFIND | Called only by the tussock moth model (`dftm/dftmgo.f`), which mFVS does not build. |
  | b | `OPDEL3`, `ECACTV`, `RQSSTG`, `EVGET4` | OPFIND, ECVOLS, ISSTAG, EVTSTV | No caller in the original. |
  | b | `SVRSED` | SVRANN | No caller in the original. `check_rng_callbacks.py` was its only user and now sets the seed directly. |
  | c | `SEILTHG` | BECSET | No caller in the original. BECSET still lists the breakpoints it read ([bug 113](FOUND_BUGS.md#113-bc-lists-a-height-growth-adjustment-that-it-does-not-apply)). |
  | d | `CWD2` | FMCWD | FMSNAG, its only caller, uses `CWD2V`. |

  Each batch matched **24/24** against corrected SP17 `3ecc8af7` and **24/24**
  against immediate `a54ba177`, including restart comparisons. The library
  lost exactly the 16 module symbols, and its other 5,341 exports match.
  The IE, BC and ON API checks, the memory-table client, the Canadian deck
  checks, the random-number driver and the inventory tests passed. With
  `BMIN` added to the IE, BC and ON stub decks, the old and new programs
  wrote the same record line and FVS11 error and returned exit status 30.

  `dormant_code.py` now reports one unreferenced ENTRY name, `ONHTDBH` in
  `canada/on/htont_mod.f90`. Its last caller was RGNTSW, removed in DOR03.
  It is not one of the 16, so it stays until a task decides it.

- [x] **DOR05 — Remove commented-out code from mFVS files.** Use DOR01's classifier, review each candidate by hand, and remove one file family per batch. Removing comments cannot change compiled code, but each batch must still give bit-identical results for all 24 defaults. Do not open a file while a MOD21–MOD27 batch is in progress on it. Acceptance: candidates reviewed, and removals recorded per batch.

  Result, 7 December 2026 (macOS arm64, GNU Fortran 15.2.0). Reviewed all
  1,466 candidates outside NVEL and removed 452 of them, in 97 files. A
  disabled statement went with its continuation lines, FORMAT, related
  disabled statements and any note that only described it. ORGANON is
  included because finding 4 counted it with the mFVS code.

  | Batch | Files | Candidates reviewed | Candidates removed | Lines deleted |
  |---|---:|---:|---:|---:|
  | MOD11 database | 3 | 8 | 6 | 10 |
  | MOD11 input, report and expression | 7 | 81 | 46 | 205 |
  | MOD12 equations | 25 | 296 | 104 | 260 |
  | MOD13 core | 12 | 722 | 56 | 103 |
  | MOD13 restart | 2 | 4 | 4 | 14 |
  | MOD14 climate | 1 | 2 | 2 | 5 |
  | MOD14 fire | 23 | 202 | 104 | 204 |
  | MOD14 mistletoe | 2 | 6 | 6 | 8 |
  | MOD14 newmist | 5 | 22 | 16 | 28 |
  | MOD14 root disease | 9 | 18 | 16 | 51 |
  | ORGANON | 8 | 101 | 92 | 149 |
  | MOD09 API and MOD14 cover | 0 | 4 | 0 | 0 |
  | Total | 97 | 1,466 | 452 | 1,037 |

  Eight comment lines were added. They keep the reason for a removed block
  (EVMON, CUTS, FMCROWW, ON SPCTRN) or correct a heading (UT LOGS).

  The other 1,014 candidates stay:

  | Kept | Candidates | Reason |
  |---|---:|---|
  | `vbase/fmcblk_family_mod.f90` | 576 | Headings that identify each data table. |
  | `fire/ws/cwhr_mod.f90` | 78 | The Visual Basic source of the CWHR algorithm, beside its Fortran translation. It was never FVS code. |
  | `canada/bc/crown_bc_mod.f90` | 10 | Crown-change limits disabled under a 2021 note that says a bug there is still to be solved. |
  | `base/mcnvrt_mod.f90` | 9 | Placeholders that name the extension for each keyword slot. |
  | `fire/so/fmcfmd_so_mod.f90` | 6 | Fuel-model rules, with the reason they never apply. |
  | Other files | 335 | Variable definitions, equations, revision notes and prose. |

  Every batch matched **24/24** against corrected SP17 `3ecc8af7` and
  **24/24** against immediate `2fbc5185`, including restart comparisons. In
  each changed file, the lines other than blank and comment lines are
  byte-identical to `2fbc5185`. The static checks of the merged families, the
  inventory tests and the component tables passed.

  Some commented-out code remains, because the classifier does not match
  one-line IF statements or text indented fewer than six columns. Examples
  are the budworm calls in `pg/putstd_mod.f90` and the year tests in
  `fire/vbase/fmburn_mod.f90`.

- [x] **DOR06 — Remove `organon/orgfert.f` and settle the NVEL orphans.** Remove `orgfert.f` after confirming that no build list or document depends on it. The NVEL orphans belong to the VolumeLibrary repository; record their decision there, and change the pinned NVEL commit only in its own task. Acceptance: `orgfert.f` removed, and the NVEL decision recorded.

  Result, 7 December 2026 (macOS arm64, GNU Fortran 15.2.0). Removed
  `organon/orgfert.f`. No build list, source file, test or document outside
  this plan and `changeNotes/` names it. It was a design note with a code
  fragment, not a compilable routine. It explained why OC and OP apply the
  `FERTILIZ` keyword through FVS's own FFERT and not through ORGANON. That is
  still the case: GRINIT sets ORGANON's fertilizer flag `INDS(8)` to 0, and
  nothing sets it to 1. The note's ideas for an ORGANON fertilizer response
  remain in git at `11e7ac50`.

  All 22 NVEL files stay. They come from the official library, and keeping
  them makes later official changes easier to port. Finding 5 called them
  stale, but the Visual Studio project compiles `r8dib.f90`, and `volMT` is a
  separate program with its own solution. The decision and the use of each
  file are recorded in the "Files that mFVS does not compile" section of
  `volume/NVEL/README.md`. The pinned NVEL commit is still `2503c0de`. Moving
  it to include that README section is a separate task.

  Clean Make builds of `11e7ac50` with and without the file gave the same
  `FVS` and `FVS.so`, apart from debug symbols, the code signature and the
  linker's build ID. The suite reported **24/24** against corrected SP17
  `3ecc8af7` and **24/24** against immediate `11e7ac50`. Because the build
  inputs are unchanged, it used the immediate version's fresh results for
  the working tree. `dormant_code.py` now reports no orphan files outside
  NVEL, and the inventory tests passed.

- [x] **DOR07 — Remove the unused module variables.** LUOUT and VEDBG in DEBUG_MOD, and check common-block members with the same method. Acceptance: bit-identical results for all 24 defaults.

  Result, 7 December 2026 (macOS arm64, GNU Fortran 15.2.0). Removed the two
  DEBUG_MOD variables, two former COMMON members and one COMMON block. No
  executable statement used any of them.

  | Removed | Location | Evidence for removal |
  |---|---|---|
  | `LUOUT`, `VEDBG` | `volume/NVEL/debug_mod.f90` | Unit numbers for debug files. VEDBG appears only in commented-out code in `getvoleq.f90`. LUOUT is also named in `files_not_in_vollib/volfor.fvvv`, which no build compiles. |
  | `RTREEDATA` | `dbsqlite/db_state_mod.f90` (former DBSCOM) | A tree-input buffer that nothing reads or writes. |
  | `HMERC` | `canada/bc/min_mod.f90` (former VOLMET) | Its own comment said "not used". |
  | `/INFO/`, nine members | `organon/start2.f90`, F_H40 | F_H40 declared the block but used none of it, and no other routine declares it. |

  Most former COMMON members are now module variables, and DOR01's tool
  missed unused ones because it counted a module's own PUBLIC list as a use.
  `dormant_code.py` no longer does that, does not count a DATA value as a
  use, and also checks the members of the remaining COMMON blocks. Run on
  `9946a9e7`, it found the names above and one more out of 2,131 module
  variables and 17 COMMON members. All eight members of ORGANON's SITEFPRM,
  now the only named COMMON block, are used.

  The one more is `ATMP1` in NVEL's `r8vlist.f90`, which stays. It is a copy
  of the table in `r8vlist.inc`, which R8VOL1 includes instead, and it is the
  only content of its module. The Visual Studio project compiles that file,
  so DOR06's reason for keeping official NVEL files applies.

  The suite, built from an empty cache, matched **24/24** against corrected
  SP17 `3ecc8af7` and **24/24** against immediate `9946a9e7`, including
  restart comparisons. The library lost four exported symbols (`luout`,
  `vedbg`, `rtreedata` and `info_`), and its other 5,503 exports match.
  HMERC was private. The state-image check matched the other 1,815 former
  COMMON members at all 14,585 checkpoints, with the bug 92 guard and only
  CASEID masked. The IE, BC and OC API checks, the memory-table client and
  the inventory tests passed.

  The DEBUG_MOD edit is in the NVEL repository and needs its own commit
  there before mFVS moves its pin from `764c8a3`.

- [x] **DOR08 — Measure unreachable branches in live code.** Build the 24 defaults with coverage and run the existing decks, adding none. Report branches and routines never executed, per family. Report only: removal waits for DOR02–DOR07. Acceptance: the report, and a recorded decision on whether a removal task follows.

  Result, 7 December 2026 (`4db0992c`, NVEL `8b25fef`, macOS arm64, GNU
  Fortran 15.2.0). **Decision: no general removal task follows.** The decks leave
  much code unrun, but that alone does not show it to be unreachable. DOR10
  covers the few items that are.

  The new `tests/parity/branch_coverage.py` builds the program at `-O0` with
  gcov and runs every deck of the 24 defaults. No deck was added. The outputs
  match the ordinary build's, including restart files, except for two ON
  tables affected by [bug 114](FOUND_BUGS.md#114-on-writes-no-fvs_invreference-rows-when-it-uses-nvel-volume-equations),
  which this comparison found. The bug has since been repaired, and all outputs
  now match. Code counts as run if any variant ran it.

  | Family | Routines | Not run | ENTRYs not called | Statements | Not run, in unrun routines | Not run, in run routines | Branch outcomes | Not taken |
  |---|---:|---:|---:|---:|---:|---:|---:|---:|
  | MOD09:API | 77 | 68 | 0 | 1,385 | 1,105 | 76 | 158 | 62 |
  | MOD10:helpers | 23 | 2 | 0 | 495 | 75 | 22 | 174 | 15 |
  | MOD11:database | 76 | 2 | 0 | 5,935 | 6 | 1,108 | 2,290 | 694 |
  | MOD11:input-report-expression | 62 | 10 | 1 | 7,096 | 185 | 3,708 | 2,837 | 1,121 |
  | MOD12:equations | 832 | 82 | 15 | 23,042 | 2,200 | 7,583 | 9,391 | 3,362 |
  | MOD13:core | 441 | 69 | 39 | 30,372 | 1,863 | 7,510 | 13,402 | 3,886 |
  | MOD13:restart | 32 | 2 | 0 | 2,578 | 213 | 61 | 130 | 35 |
  | MOD14:clim | 10 | 1 | 0 | 857 | 10 | 92 | 517 | 150 |
  | MOD14:covr | 15 | 9 | 1 | 1,227 | 781 | 391 | 22 | 11 |
  | MOD14:econ | 33 | 7 | 0 | 1,214 | 74 | 582 | 246 | 81 |
  | MOD14:estb | 23 | 0 | 1 | 2,159 | 0 | 416 | 885 | 195 |
  | MOD14:fire | 155 | 29 | 19 | 12,565 | 1,405 | 3,727 | 3,714 | 1,149 |
  | MOD14:mistoe | 20 | 1 | 0 | 544 | 19 | 225 | 156 | 62 |
  | MOD14:newmist | 36 | 0 | 0 | 1,630 | 0 | 453 | 395 | 122 |
  | MOD14:organon | 5 | 3 | 0 | 387 | 328 | 13 | 22 | 11 |
  | MOD14:rd | 86 | 9 | 0 | 5,049 | 943 | 1,522 | 1,329 | 472 |
  | MOD14:strp | 6 | 0 | 0 | 1,481 | 0 | 571 | 400 | 110 |
  | NVEL | 416 | 294 | 3 | 19,742 | 11,671 | 3,170 | 3,347 | 942 |
  | ORGANON | 175 | 101 | 0 | 4,491 | 1,806 | 804 | 908 | 323 |
  | Total | 2,523 | 689 | 79 | 122,249 | 22,684 | 32,034 | 40,323 | 12,803 |

  Branch outcomes are counted only for decisions that ran. Without the API,
  NVEL and ORGANON, the decks ran 1,629 of 1,855 routines and 63% of the
  statements. `--family` lists each routine and line.

  Most of the model routines that never ran are there for input the decks do
  not contain. Apart from the BC routines below, they were grouped by name and
  caller, not traced one by one:

  | Group | Examples |
  |---|---|
  | Keyword and option handlers | SETCUBICDFLTS, INVBFDEFECT, FMPHOTOVAL, FMPHOTOCODE, the FMK fire keywords, ORIN and ORG_INTREE |
  | Optional output and extensions | SVCWD and SVGRND (fire in the visualization files), most of the cover model, root disease spore infection |
  | Component configuration files | READ_COMPONENT_CONFIG and the PREPARE routines, covered by `check_component_donors.py` |
  | Volume methods the decks do not select | CFVOL for IE, KT and LS, BFVOL, and several LOGS routines |
  | Event monitor functions | The FMEV entries |
  | Extension stub entries | ENTRY points such as BMKEY, DFBKEY and MPKEY |

  The API routines serve library clients, which the decks do not use.

  GNU Fortran emitted no code for 239 statements in routines that ran. The
  measurement itself shows these to be dead:

  | Statements | Location | Decision |
  |---:|---|---|
  | 200 | Extension stubs in `base/ex*.f90` | Keep. They follow `if (.true.) return` to suppress unused-argument warnings. |
  | 36 | NVEL: 35 in R6DIBS, and an empty IF in SCRIB | Keep, as in DOR06. |
  | 1 | `vbase/regent_mod.f90`, REGEC | Keep. `if (DK .lt. DK)` is a probable typing error, now [bug 115](FOUND_BUGS.md#115-ecs-small-tree-diameter-check-compares-dk-with-itself). |
  | 2 | An error call in READ_STAND_KEYWORDS and a debug WRITE in HTGF_UT, each after a GO TO | Remove in DOR10. |

  Tracing the largest unrun group showed ten more dead routines, in
  `volume/voleqdef_bc_mod.f90`: GETVARIANT_BC and the region 2 to 10 routines
  R2_EQN_BC through R10_EQN_BC (1,984 lines, 849 statements). FORKOD_BC resets
  BC's forest code to 0 after every keyword or database value, so SITSET asks
  for region 0 and VOLEQNUM for region 1. Every call passes the variant code,
  so GETVARIANT_BC is not needed.

  Of the 689 routines that never ran, 138 also have no path from a root in
  `dormant_code.py`. NVEL has 122 and ORGANON 13. The other three are the
  `FVSVOL` wrapper and `GETEQN`, known since DOR01, and
  LOAD_FIRE_SPECIES_ROW (`fire/base/fmspecies_mod.f90`), which lost its last
  caller in an MRG03 merge.

- [x] **DOR09 — Decide on `changeNotes/`.** It is 531 files and 37,138 lines outside the build. Whether to move or archive it is a documentation decision, and it stays excluded unless decided here. Acceptance: a recorded decision.

  Result, 7 December 2026. **Decision: remove the folder.** All 531 files are
  gone from the tree and remain in Git at
  [`8b7a9fa0:changeNotes/`](https://github.com/brianturnquist/mFVS/tree/8b7a9fa0/changeNotes).
  No build list, source file or test reads them. The README and the two links in
  this plan now point to that commit, and `dormant_code.py` no longer counts
  them. The suite matched **24/24** against corrected SP17 with the bug 114
  repair. Against immediate `8b7a9fa0` it matched 23/24. ON differs only in the
  two tables that the bug 114 repair fills.

- [x] **DOR10 — Remove the code that DOR08 showed to be dead.** GETVARIANT_BC and R2_EQN_BC through R10_EQN_BC with their branches in VOLEQDEF_BC; the unreachable error call in READ_STAND_KEYWORDS and debug WRITE in HTGF_UT; and LOAD_FIRE_SPECIES_ROW. Decide GETEQN, the external FVSVOL wrapper, and the ENTRY name ONHTDBH left by DOR04. Confirm first that no external consumer needs the BC routines. Acceptance: a decision per item, and bit-identical results for all 24 defaults.

  Result, 7 December 2026 (macOS arm64, GNU Fortran 15.2.0). Removed every item
  except the FVSVOL wrapper.

  | Item | Decision | Evidence |
  |---|---|---|
  | `GETVARIANT_BC`, `R2_EQN_BC` through `R10_EQN_BC` | Removed, with their branches in VOLEQDEF_BC. R1_EQN_BC is now private. | mFVS created these names in SP12, and NVEL and the documented API do not use them. |
  | `GETEQN` | Removed: the dispatcher, ENTRY points GETEQN_ON and GETEQN_VVOLUME, and their variant-table entries | Its only original caller was NATCRZ, removed in DOR03. |
  | `ONHTDBH` | Removed from HTONT | Its callers were RGNTSW, removed in DOR03, and `canada/on/esuckr.f`, which the original ON build did not include. |
  | `LOAD_FIRE_SPECIES_ROW` | Removed | No caller since MRG03. |
  | Error call in READ_STAND_KEYWORDS, debug WRITE in HTGF_UT | Removed | Each followed a GO TO and had no label. |
  | External `FVSVOL` wrapper | Kept | Part of the `fvs*` symbol family in the [retained wrappers](MODULE_INVENTORY.md#sp18a-retained-external-wrappers). |

  The suite, built from an empty cache, matched **24/24** against corrected SP17
  with the bug 114 repair and **24/24** against immediate `a447f658`, including
  restart comparisons. The old and new programs also gave the same listings in
  16 BC runs that combined VOLEQNUM with no forest code or one from region 1, 3,
  6, 8, 9 or 10. In both, only region 1's equations were accepted.

  The library lost the 18 expected module symbols, and its other 5,485 exports
  match. The API, memory-table, Canadian deck, merged-family static, inventory
  and component-table checks passed, as did the full INITRE comparison. The
  INITRE static check now expects the removed error call to be absent.
  `dormant_code.py` reports no unreferenced ENTRY name. Outside NVEL and
  ORGANON, FVSVOL is the only procedure it cannot reach.

This follow-on starts after MOD27, so removals do not collide with batches still moving the same lines. Each removal batch is verified by the 24-default corrected-reference suite and recorded as a dated outcome line under the task that made it.

## Work outside this plan

- Changes to scientific equations, coefficients, units, defaults, precision,
  species lists or mappings, RNG algorithms or numerical tolerances.
- Completing bug fixes inside a restructuring patch.
- Merging implementations beyond what a rename-and-dispatch batch needs,
  except as the conditional follow-on C.
- Threading model routines, adding cross-stand caches or promising speedups.
- Replacing the build system, introducing a new language/API platform or
  redesigning reports, database schemas or restart formats.
- Reducing MAXTRE, changing tree compression/tripling, or dynamic tree storage
  beyond separating storage size from active extent.
- Bulk variable renaming, unrelated formatting, historical-document cleanup or
  removal of dormant research code.

## Appendix: single-program audit, 17 November 2026

This read-only static audit of `d31a9ff0` made no builds, simulation runs or
timings. Its counts come from regex parsing of the 24 source lists; they are
approximate and are refreshed by SP01/SP02 before any edit.

### What already favors one program

Shared state layouts are already unified. There are 88 COMMON blocks in
include files, each declared in exactly one file. Only three includes still
differ by variant: `PRGPRM` (24 versions), `FMBIOGRP` (BC, IE and KT) and
`DGCONS_ENTRY` (EM). The 11 COMMON blocks written directly in source files
each appear in only one set of files. Conflicting COMMON layouts would
normally be the hardest part of combining programs, and the consolidation has
largely done that work. A dispatch pattern already exists (see "Current
starting points"). Variants are also already compositions of borrowed
equations: hundreds of source comments say so, for example "USES IE LM
(ORIGINALLY FROM TT VARIANT)" and "SURROGATE EQUATIONS FROM THE CR VARIANT".
Treating variants as configurations matches how they were built.

### Size

| | Files | Compiled Fortran lines |
|---|---|---|
| One variant | 675–826 list entries | 183k (BC) – 246k (SO) |
| All 24 builds today (sum) | — | about 5.51 million |
| Union of all 24 lists | 1,355 compiled Fortran (+96 includes, 90 C/C++/headers) | 451,846 |

A single program compiles about 1.9 times the largest variant and about 8% of
what an all-variant build compiles today.

### Compile-time variant identity and sizes

| Item | Extent |
|---|---|
| `PRGPRM` values | `MAXSP` 11 (KT) – 108 (NE); `MAXTRE` 3000, BC 4000, ON 6000; `MAXPLT` 500, BC/ON/TT 200; `MAXCYC` 40 everywhere; `LMETRICVAR` true only for BC/ON |
| `VARIANTCD` (constant) | 932 lines in 60 files; about 11 inside `parameter` constant expressions |
| `VARACD` (runtime, set in GRINIT) | 589 lines in 123 files; coexists with `VARIANTCD` |
| `LMETRICVAR` | 402 lines in 86 files; 5 in `parameter` expressions |
| `MAXSP` as loop bound or extent | 972 `do …=1,MAXSP` loops in 310 files, about 1,900 other references |
| `MAXTRE` | 97 loops and about 410 other references in 176 files. Dead/cut tree records occupy `IREC2..MAXTRE`, and API limits use it, so it governs behavior as well as storage |
| `DATA` statements using `MAXSP` | 309, some with literal repeat counts tied to it (e.g. `ws/blkdat.f90` `688*0.0` = 16×43) |
| BLOCK DATA units | 87, about 75 of them per variant (`blkdat` ×24, `cubrds` ×20, `fmcblk` ×20, `rdblk1` ×15). A named COMMON may be initialized by only one BLOCK DATA in a program |
| Restart files | `pg/putstd.f90`/`getstd.f90` write explicit `MAXSP`/`MAXPLT`/`MAXTRE` extents and use EQUIVALENCE packing, so the file format depends on these sizes |
| API | `fvsDimSizes` returns `MAXTRE`/`MAXSP`; `fvsSpeciesAttrC` has a C-bound `dimension(MAXSP)` array; there is no variant-selection call |
| Entry names | Tests and clients run `bin/FVSxx` and load `FVSxx.so` (e.g. `tests/FVSie/makefile`) |

Sizing everything to the maximum is therefore not enough. Storage dimensions
and active extents must become separate quantities.

### Routine-name collisions in the union

211 external routine names have more than one definition across the 24 lists;
each is a link conflict in one program.

| Kind | Names | Extra definitions | Files | Lines |
|---|---|---|---|---|
| Variant equation families (BLKDAT, SITSET, FORKOD, CROWN/CRCONS, GRINIT, HTGF/HTCONS, CUBRDS, FINDAG, BRATIO, CCFCAL, HABTYP, DUBSCR …) | 72 | 419 | 387 | 113k |
| Fire per-variant (FMCBLK, FMVINIT, FMCBA/SNGCOE, FMCROW, FMCFMD, FMSFALL …) | 13 | 118 | 106 | 46k |
| Extension stub vs real (`ex*.f90` vs mistoe, clim, covr, rd, organon, econ …) | 81 | 113 | 109 | 28k |
| Establishment alternates (estb vs strp; AK/CI/EM/IE/KT copies) | 22 | 57 | 72 | 16k |
| Metric twins (BC/ON) | 21 | 26 | 31 | 33k |
| Root disease `RDBLK1`; `VOLS` | 2 | 17 | 19 | 3k |

The parser also reports six names defined twice inside one variant: CFTOPK
(BC, ON), BALMOD (CS, LS, NE) and R9CLARK (ON). These are probably internal or
ENTRY scopes the parser missed; SP02 confirms them.

Extensions are chosen at link time. CS, LS, NE, SN and ON link the climate,
cover, mistletoe and root-disease stubs. ORGANON is linked only in OC/OP. Root
disease is real in 15 western variants and BC. Full establishment (`estb/`) is
used by AK, CI, EM, IE and KT, and partial (`strp/`) by the rest. BC and ON use
no NVEL (3 volume files against 152) and have their own metric, fire and
mistletoe code.

### Costs and risks

The runtime-extent work is broad, about 3,000 sites, and a loop left on the
storage dimension can read inactive storage; SP03's poisoned-storage mode is
the safeguard. Dispatch and loop bounds become runtime values, so SP13 times
the result. Undefined reads become visible after layout changes (bugs 53 and
63). BLOCK DATA values live for the whole process, and some are changed during
a run without being reset per stand, so their replacements must keep that
lifetime. BC/ON carry most of the remaining divergence and have the weakest
references, which is why SP19 adds focused decks before Phase 5. Stage B is
science rather than refactoring, for the reasons given
under "Objectives".

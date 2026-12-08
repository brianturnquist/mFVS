# mFVS completion plan: bug fixes, final merges and file names

Created 7 December 2026 at `48de2325`. It replaces `MODERNIZATION_PLAN.md`,
which stays readable with `git show 48de2325:MODERNIZATION_PLAN.md`.

**All tasks were complete on 8 December 2026.**

The work runs in three phases:

1. **FIX**: fix every open bug in [FOUND_BUGS.md](FOUND_BUGS.md).
2. **MRG**: finish the ten merges that bugs held up, then MRG04 in subtasks.
3. **NAM**: remove `_mod` and `_family` from file names, keeping Git history,
   then delete empty folders.

Renaming comes last so that files about to be merged away are not renamed
first. Until then, new merged modules keep the `name_family_mod.f90` form,
because the test tools recognize it.

## Decisions

D2 and D3 were accepted on 7 December 2026. Each task uses the other
recommendations below unless you change them here before the task starts.

| ID | Question | Recommendation |
|---|---|---|
| D1 | Port all of upstream `5315d09e` and `5d725206`, or only the parts that fix recorded bugs? | Port all of it, bug fixes first (FIX02). The rest adds symbolic operators in expressions, API volume settings and table-column functions. |
| D2 | Several fixes change U.S. results, so mFVS will no longer match USFS FVS in those cases. Accept this? | **Accepted.** Give the before and after results in each commit. [FVS_BUG_REPORT.md](FVS_BUG_REPORT.md) reports the defects to USFS. |
| D3 | Bugs 60, 72, 91, 93 and possibly 70 and 94 change the restart file. How are old `.stop` files handled? | **Accepted.** Make one layout change with a version number. Refuse older files with a clear message. |
| D4 | Bugs 21 and 23: which metric units? | Report SDI per hectare before and after thinning. Leave CCF and relative density unconverted. Convert the newer variables like their older counterparts. Store in `BoardM` the merchantable volume that the report prints. |
| D5 | Bug 3: does the external ADDTREES model apply to AK? | Choose species by FIA code in every variant. Report zero for species the variant lacks. |
| D6 | Bug 16 (WC, PN): which value do the diameter-growth bounds apply to? | The final, scaled increment. |
| D7 | Bug 64 (NE THINAUTO): what is intended? | Treat RSD as a fraction, divide group 4 by its own density and distribute miscellaneous trees once. |
| D8 | Bug 82: which species gives an aspen's stem volume? | The tree's own species, not crown group 2. |
| D9 | Bug 95 (OP): what do `PB` and `WA` map to? | `WA` to red alder (`RA`), `PB` to other (`OT`). FIX04 sends the three madrone rules that name `WA` to madrone (`MA`) instead. |
| D10 | Bug 102 (CS, SN): what do potential-fire reports show without a crown-fire calculation? | A blank fire type, and 0 for POTTYP. |
| D11 | Bug 113 (BC): drop the unused height-growth table from the listing, or apply it? | Drop it. Growth does not change. |
| D12 | Bug 115 (EC): use SO's form of the check? | Yes, after measuring the effect on EC growth. |
| D13 | Keep `check_merged_families.py` after the last merge? | Retire it in MRG04r. It compares merged routines with frozen originals, so every later fix needs an exception. Keep the INITRE decks. |
| D14 | What replaces `_family` where other implementations remain? | `_shared`, for the reason given in phase 3. |

## Rules

1. **One bug per commit.** Show what changed and confirm that nothing else did.
   Never combine a fix with a merge or a rename.
2. **Merges and renames change no results.** All 24 defaults must match the
   preceding commit exactly.
3. **Reproduce before fixing.** Add a small deck or direct check that fails
   before the fix and passes after it. Many entries were confirmed only by
   reading the source.
4. **Update the bug entry** in FOUND_BUGS.md with the repair and its date. Give
   new defects the next number (119 onwards) and add them to a FIX task. If the
   defect is also in official FVS, update FVS_BUG_REPORT.md too.
5. **The build may use nothing the original F77 build did not.** Python is for
   test tools only. Keep test output and build copies out of the repository.
6. **NVEL fixes** go in the `volume/NVEL` repository first. Then update the
   submodule commit here.
7. **Record results briefly.** Add a short dated line under each finished task.

### Checking a change

```sh
python3 -B tests/parity/check_suite.py --reference corrected --with-new-decks \
  --immediate PREVIOUS_COMMIT --cache-dir /private/tmp/mfvs-suite
```

- **During a fix:** use `--variants` to limit the run to affected defaults.
  Explain every difference from the previous commit.
- **At the end of each FIX task:** run all 24 defaults. Then set
  `CORRECTED_REFERENCE` (and its NVEL commit) in
  `tests/parity/prepare_builds.py` to the task's last commit. The next task
  then starts from a clean comparison.
- **For each merge and for NAM06:** also run with `--build-system cmake`.

## Phase 1: bug fixes

### Where each bug is

FOUND_BUGS.md has 177 entries. The tasks below cover 131. The other 46 were
repaired earlier or, for 119, never affected mFVS, so they have no task:

> 1, 5, 9, 10, 11, 12, 13, 20, 22, 30, 31, 38, 40, 42, 44, 46, 47, 49, 50, 51,
> 54, 55, 57, 59, 61, 62, 65, 67, 68, 69, 71, 73, 74, 75, 77, 78, 79, 80, 81,
> 83, 84, 86, 89, 92, 114, 119

Some entries in the tasks are partly repaired, and only the remaining part is
listed: 2, 6, 19, 28, 37, 60, 64, 66 and 82.

### Tasks

- [x] **FIX01: prepare.**
  - Replace the links to `MODERNIZATION_PLAN.md` in README, Contributing,
    COMPONENTS, MODULE_INVENTORY, `bin/CMakeLists.txt`,
    `tests/parity/check_merged_families.py` and the headers of
    `vbase/cubrds_family_mod.f90` and `vbase/ecocls_family_mod.f90`.
  - Run the original-F77 comparison and the full merged-family check once
    more. These are the last runs before results start to change.
  - `check_state_images.py` can only compare with SP17's COMMON storage. Let it
    read module storage from both commits, so it still works after a fix.
  - Add three defects found while writing this plan and the USFS report:
    - 116: POTFIRE prints nothing in BC and ON when the inventory year is
      above zero (`metric/fire/vbase/fmpofl_metric_mod.f90:315`). Found by
      reading the source. Same cause as bugs 24 and 25.
    - 117: IE's MAICAL debug line reads `SITEAR(0)` when no site species is
      set. Noted during MRG03.
    - 118: AK applies only the last FIXMORT scheduled in a cycle. Reproduced
      with official FVS, where the suggested fix also worked.
  - Correct three entries. 88 affects all 22 U.S. variants, not three. 97 can
    only be reached through the API, because BFVOLUME now replaces methods 2
    and 7 with 6. 109 also affects TT.
  - Close bug 7. The table is right and the old comment is gone.

  *Done 7 December 2026.* Original F77 matches 22 of 24 defaults, as expected
  (BC and ON stop at bug 5). All 34 merged families and the 5,740 INITRE cases
  pass. FMVINIT's probe first needed a helper that DOR10 had removed. All 24
  defaults match SP17 and `e4a941a8`, and all 14,585 SP17 state checkpoints
  match. `check_state_images.py --reference COMMIT` now compares module storage.
  Bug 109 also affects WS. Runs confirmed 116 in ON and 118 in mFVS.
  `CORRECTED_REFERENCE` stays at SP17 because no results changed.

- [x] **FIX02: port the upstream fixes.** Fetch upstream first, and check
  whether anything newer fixes another open bug.
  - [x] 4 (CA, OC, WS): restore the mistletoe height-growth defaults. Infected
    trees of the affected species currently stop growing in height.
  - [x] 24, 25, 116 (BC, ON): remove the report-year tests that suppress the
    all-fuels, burn-conditions and potential-fire reports. Upstream removed
    them for every variant.
  - [x] 107 (AK): upstream ignores the date on VOLUME with a warning, which
    removes the failing statement. This changes dated VOLUME and BFVOLUME
    keywords in every variant.
  - [x] The rest of both upstream merges (D1).
  - [x] Update the upstream commit recorded in each affected merged module.

  *Done 7 December 2026.* Nothing upstream is newer than `5d725206`, which keeps
  the same NVEL commit. Official IE, AK, CA, WS and SN were built at `5d725206`.
  mFVS matches their summaries, listings and tables on the standard and new
  decks, except that official FVS now prints a soil heating report for every
  simulated fire. That part was not ported (bug 119).

  Against `46b99b4d`, no existing U.S. deck changes its summary or listing. IE
  gains fire table rows that only the DATABASE keywords request, and BC and ON
  gain the missing fire reports. Restart files differ only in 22 unused integers,
  now zero, and older files can still be read. Infected hosts in CA, OC and WS
  grow in height again. Bug 4 gives the figures.

  Found on the way: 120 (ON) and 121 (`/=`).

- [x] **FIX03: fix the bugs that blocked merges.** Each one unlocks the merge
  in brackets.
  - [x] 29: report a zero mean when there are no sprouts, and pass valid
    elements for the total row. [MRG03p]
  - [x] 97 (EM): set `VT = 0.0` before board-foot methods 2 and 7. [MRG03q]
  - [x] 99 (CS, LS, ON): remove the zero-argument CUTSTK binding. No model
    code calls it. [MRG03r]
  - [x] 100: print the scheduled tally date. [MRG03s]
  - [x] 101 (BC, ON): initialize the FVSSTAND options as the U.S. writer does.
    [MRG03t]
  - [x] 102 (CS, SN): define the crown-fire type (D10). [MRG03u]
  - [x] 26 (BC, ON): test each row's own moisture override. Bug 116 hides this
    one until FIX02. [MRG03u]
  - [x] 103: reject DEFULMOD without a model number. [MRG03v]
  - [x] 104 (TT): load the point index before reading its crown competition.
    [MRG03w]
  - [x] 105: stop the SQLite text adapter reading past a full field. [MRG03x]
  - [x] 111 (NE): use the nonstocked fuel row for size class 5. [MRG03y]

  *Done 7 December 2026.* All 24 defaults match `83655aa5` on every existing
  deck. Six new decks (`IEFix03`, `BCFix03`, `ONFix03`, `CSFireType`,
  `TTDeadCrown` and `NEFixedType`) cover the fixes, and `check_bug_repairs.py`
  covers 97 and 105. Results change only in these cases:
  - A sprout report without sprouts no longer stops the run (29).
  - NE stands with too little stocking and a fixed forest type start with
    nonstocked fuels: 33.4 tons/acre becomes 6.8 for a bare maple-beech-birch
    stand. Aspen-birch no longer stops the run (111).
  - Dead TT trees without a crown ratio use their own point. One changes from
    66 to 82 percent in the test stand (104).
  - BC and ON store the requested potential-fire moistures (26).
  - DEFULMOD without a model number is rejected (103).

  99 removed the zero-argument CUTSTK from all six implementations. THINAUTO
  results are unchanged. 102 never reached the database, because the CS and SN
  table has no fire-type column. Found on the way: 122. `CORRECTED_REFERENCE` has
  been FIX03's commit, `68feb52b`, since FIX04 began.

- [x] **FIX04: fix crashes and invalid memory access.**
  - [x] 6 (NVEL): guard R9DIB's power as R9HT's is guarded.
  - [x] 8: define `IPYR` and `IKEEP` on ESADDT's short-option and error paths.
  - [x] 14: return fuel model 8 consistently from the failsafe.
  - [x] 52 (NVEL): define the outputs for species codes below 10.
  - [x] 53 (NVEL): set `NONSAW` to 0.
  - [x] 76: stop reading after an invalid COMPUTE name.
  - [x] 88 (U.S. variants): allow FERTILIZ on a stand without trees.
  - [x] 95 (OP): map `PB` and `WA`, and guard the zero index (D9).
  - [x] 106: use the group's positive index, and add the missing comma to the
    BC/ON format.
  - [x] 108: reject a species group inside another group.
  - [x] 110 (ON): correct the crown debug format.
  - [x] 112 (OP, OC): apply the lower limit before taking the logarithm.
  - [x] 121: recognize `/=` in expressions.
  - [x] 122: stop the SQLite column-name adapter at the end of its field.
  - [x] 123: reject a negative species number that names no group.
  - [x] 124: cancel an ADDTREES request whose command or file name is too long.

  *Done 7 December 2026.* All 24 defaults match `68feb52b` on every existing
  deck, except that IEDiag no longer leaves `fort.15` and `fort.16` (76). Four
  new decks (`IEFix04`, `ONFix04`, `OPFix04` and `SNFix04`) all crash the old
  program. `check_bug_repairs.py` covers 8, 14 and 122, and
  `check_nvel_repairs.py` covers 6, 52 and 53. Results change only in these cases:
  - Trees 5 to 17 feet tall no longer stop the run for sweetgum and elms in SN,
    or for shagbark hickory in CS, LS and NE. Bug 6 was thought to need direct
    NVEL calls, but ordinary tree records reach it.
  - FERTILIZ on an empty stand (88), OP plantings without ORGANON growth (112),
    and point groups and crown debug output in BC and ON (106, 110) no longer
    stop the run.
  - OP grows white alder as red alder, and genus-level madrone codes as madrone.
    Both were "other" (95).
  - Nested species groups and undefined group numbers are rejected (108, 123).
  - `/=` works in IF expressions (121).

  The comparison tool now ignores the run time in FVSSTAND headers, which
  FIX03's decks were the first to write. `CORRECTED_REFERENCE` has been
  FIX04's commit, `234b8a16`, since FIX05 began.

- [x] **FIX05: fix growth, mortality and fuel calculations.** These change
  results. Report the effect on a representative stand for each one.
  - [x] 3: choose ADDTREES species by code (D5).
  - [x] 15 (CI, UT, EM, IE): apply the growth limit to the triple itself.
  - [x] 16 (WC, PN): bound the final increment (D6).
  - [x] 33 (OP, PN, WC): store attenuation by species.
  - [x] 34 (ON): use each tree's own bark ratio.
  - [x] 35 (WS): store the diameter growth after its upper bound is applied.
  - [x] 41 (CS, SN): weight redcedar height by density, with CS's zero guard.
  - [x] 43 (ON): count planted white pine in pine crown cover.
  - [x] 64 (NE): correct THINAUTO stocking (D7).
  - [x] 82: use the tree's own species for aspen stem volume (D8).
  - [x] 90 (OC, OP): give each hemlock height curve its own coefficients.
  - [x] 96 (NE): apply the poor-site spruce coefficients to one call only.
  - [x] 98 (CR): set the species 13 crown map from the forest on every call.
  - [x] 115 (EC): correct the small-tree diameter check (D12).
  - [x] 118 (AK): apply every FIXMORT scheduled in a cycle.

  *Done 7 December 2026.* On the existing decks, results change only in ON (34)
  and WS (35). The other 22 defaults match `234b8a16`, except that OP, PN and WC
  restart files hold the corrected calibration counts (33). `wst01.sum.save` was
  updated. Thirteen new decks (`AKFix05` to `WCFix05`) and
  `check_bug_repairs.py` (3, 82, 90 and 96) cover the fixes. Effects on the test
  stands:

  | Bug | Variants | Before | After |
  |---|---|---|---|
  | 3 | AK, CI, EM, IE, KT | Douglas-fir seedlings exported as 0 | Exported by FIA code |
  | 15 | CI, EM, IE, UT | 30-year cubic volume, cottonwood | 0 to 0.2 percent lower |
  | 16 | PN, WC | Listed growth of a 3-inch tree: 5.36 inches | 2.68 inches; same projection |
  | 33 | OP, PN, WC | 30-year cubic volume, red alder: WC 1,572, PN 2,080 | 1,657 and 2,057 |
  | 34 | ON | Hardwood test in 2024: 716 trees/ha, 253 m3/ha | 719 and 252 |
  | 35 | WS | `wst01` in 2090: 15,927 cubic feet/acre | 15,842 |
  | 41 | CS, SN | 30-foot redcedar: fuel model 6, 4.6-foot flames | Model 4; 12.2 feet (CS), 10.5 (SN) |
  | 43 | ON | Planted white pine fire: fuel model 8 | Model 9, as for natural white pine |
  | 64 | NE | THINAUTO never thins | Cuts 849 trees/acre to 495 |
  | 98 | CR | Stand after a Black Hills stand: 3.6 tons/acre of foliage | 2.9, as when run first |
  | 115 | EC | 1-foot hemlocks that reach 9.7 feet: 1.8 inches | 2.8 inches |
  | 118 | AK | Two FIXMORTs of 0.9: 321 trees/acre left | 114 |

  82, 90 and 96 changed no projection. No species uses the crown equation of 82,
  and no NE keyword selects the volume method of 96. Fixing 90 removed the last
  named COMMON block outside NVEL. 115 matters only when NOHTDREG calibrates the
  height-diameter curve. After 43, ON's understory counts still left out planted
  species (143, FIX09). `CORRECTED_REFERENCE` has been FIX05's
  commit, `746b25b0`, since FIX06 began.

- [x] **FIX06: fix BC and ON units, classes and reports.**
  - [x] 2: apply the decay-code correction to metric tree input.
  - [x] 21: correct the units of event-monitor variables (D4).
  - [x] 23: convert the sampling error in units, not the percentage (D4).
  - [x] 27 (BC): use 5 cm mistletoe diameter classes that increase with size.
  - [x] 32: echo positive basal-area factors with the right conversion.
  - [x] 48 (ON): correct the MCDEFECT species-group label.
  - [x] 113 (BC): remove the unused height-growth table (D11).
  - [x] 120 (ON): select fuel models for potential fires.
  - [x] 125: restore merchantable cubic volume.
  - [x] 126: restore the full names of the tree, cut and treatment list tables.

  *Done 7 December 2026.* All 22 U.S. defaults match `746b25b0` exactly.
  In BC and ON, only the reports below differ, and restart files hold the restored
  volumes and decay codes. Two new decks (`BCFix06` and `ONFix06`) and
  `check_bug_repairs.py` (2) cover the fixes. Trees grow and die as before. These
  outputs change:

  | Bug | Variants | Before | After |
  |---|---|---|---|
  | 21 | BC, ON | ON test: SDI 485 before thinning, 196 after, in a year without thinning | 485 and 485 |
  | 23 | BC, ON | Sampling error of 691 trees/ha: 67.7 percent, 76.6 trees | 27.4 percent, 189.4 trees |
  | 27 | BC | 5 cm trees counted in the 15-20 cm class | Counted in the 5-10 cm class |
  | 32 | BC, ON | Basal-area factor 4.5 printed as 48.4 | 4.5 |
  | 48 | ON | MCDEFECT group labeled pulpwood | Gross total volume |
  | 113 | BC | Height-growth breakpoints listed but not used | Not listed |
  | 120 | ON | Potential flame length of 0 in years without a fire | 0.6 to 1.1 m |
  | 125 | BC, ON | Merchantable volume of 0 | Hardwood test in 2004: 178 m3/ha |
  | 126 | BC, ON | `FVS_CutList_East_` | `FVS_CutList_East_Metric` |

  Bugs 125 and 126 were found during this task. 125 is also in official FVS. mFVS
  introduced 126. With 125 fixed, `StandStructure.sum` matches its saved file again,
  and MINHARV can be met by merchantable volume, so thinnings that use it can now
  happen. Keyword files that test BC or ON event-monitor variables may need new
  thresholds (21). ON's last mean annual increment still used total volume
  (144, FIX09). `CORRECTED_REFERENCE` has been FIX06's commit, `8f25241b`, since
  FIX07 began.

- [x] **FIX07: fix restarts.** Diagnose all of these before changing the
  layout, so that it changes only once (D3). A resumed run must match the
  uninterrupted run.
  - [x] 70 (ON): find the cause. BC's part is bug 93.
  - [x] 60: save the previous diseased area. Also explain why IE's
    `DBReportTest` differs in six tables after a restart.
  - [x] 72: save the logs of live trees, or nothing if ECVOLS always
    recalculates them.
  - [x] 91 (AK): save the active crown-ratio multipliers.
  - [x] 93 (BC): save the NISI mistletoe state. Audit all of `DMCOM_MOD`.
  - [x] 94: restore the snag fall rates when SVS runs without the fire model.
  - [x] 87: reopen the FVSSTAND file and append to it.
  - [x] 131: save the other state that restarts lost.
  - [x] 132: save the dead trees at stop point 7.
  - [x] 133: do not recalculate changed values when a cycle resumes.
  - [x] 134: rewind the sample-tree file for each stand.
  - [x] 135: keep the reports and summaries of every stand.
  - [x] 136: take root-disease merchantable volume from `MCFV`.

  *Done 7 December 2026.* Resumed runs now match full runs at all seven stop points
  for the 110 decks that can be tested. With the old program, 52 of 108 differed at
  stop point 2. Two outputs are excluded because one stand changes the next in the full
  run: `OPFix04` (128) and BC's mistletoe tree list in `YSM-SkyRanch` (129). The new
  `check_restarts.py` makes this comparison, and `AKFix07` and `IEFix07` are new decks.

  Runs without a restart match `8f25241b`, except for root-disease merchantable volume
  (136). Examples of resumed runs:

  | Bug | Variants | Full run | Resumed before | Resumed now |
  |---|---|---|---|---|
  | 70 | ON | Hardwood test in 2024: 719 trees/ha | 706 | 719 |
  | 72 | U.S. | IE harvest, one log class: 3,351 board feet | 3,562 | 3,351 |
  | 93 | BC | `BCRestart`: 126 infected trees/ha | 272 | 126 |
  | 131 | All | NE stand with sprouts in 2010: 646 trees/acre | 375 | 646 |
  | 131 | All | SN shrub fuel: 1.4 tons/acre | 0.03 | 1.4 |
  | 135 | All | Fire reports of later stands | Missing | Printed |

  Stop files now start with a format number (2) and the variant. Older files, and files
  from another variant, are refused with a message. Change the number whenever the
  stored fields change. Stop files are about 30 percent larger (IE test) and much larger
  with BC's `NEWSPRED`. A new run now deletes an old `.sum` file, and a resumed run adds
  to it. The sample-tree table is still turned off by a stop, as before.

  127 to 130 are new and open. They are not restart defects: one stand or tree affects
  the next. Repairing all but 129 changes results, so they are in FIX08a.
  `CORRECTED_REFERENCE` has been FIX07's commit, `73279917`, since FIX08 began.

- [x] **FIX08: fix diagnostics and database handling.** Model results must not
  change.
  - [x] Debug output that prints unset or wrong values: 18, 19, 36, 37, 39,
    45, 56, 109 and 117. These can share one commit.
  - [x] 17 (BC): initialize `LTEM`, or remove the unused marker.
  - [x] 28 (BC): add the missing name for activity 2010. The rest is repaired.
  - [x] 58: check whether the compiler crash remains. If so, declare or import
    BRATIO explicitly in `vbase/morts_vbase_mod.f90`.
  - [x] 66: bind stand IDs in SQL, and stop the remaining writers from
    committing a caller's transaction.
  - [x] 137: release every prepared statement.

  *Done 7 December 2026.* Model results do not change. On the existing decks, 23 defaults
  match `73279917` exactly. BC differs only as listed below, and its restart files in
  one database switch. Two new decks (`IEFix08` and `BCFix08`) and `check_bug_repairs.py`
  (66 and 137) cover the database fixes. Debug listings from 15 U.S. variants differ only in
  the corrected fields.

  | Bug | Variants | Before | After |
  |---|---|---|---|
  | 28 | BC | Biocontrol activity listed as `*UNKNOWN` | `DMBCA` |
  | 66 | BC | `FVS_DM_Stnd_Sum_Metric`: one row per stand | One row per year (375, not 15, in `YSM-SkyRanch`) |
  | 66 | All | Stand `O'Brien` stored as `O Brien`, or all its rows lost | Stored as `O'Brien` |

  Stand IDs are escaped rather than bound: the result is the same, and no parameter is
  renumbered. Apostrophes in run titles are still replaced by blanks. 58 needed no
  change, because the compiler crash is gone. 137 was found during this task.
  `CORRECTED_REFERENCE` has been FIX08's commit, `0061f999`, since FIX08a began.

- [x] **FIX08a: stop one stand or tree from changing the next.** These change
  results.
  - [x] 127: start new trees without an old crown or merchantable height.
  - [x] 128 (OP, OC): reset ORGANON's growth, mortality and crown arrays, and use FVS
    growth when ORGANON rejects a stand.
  - [x] 129 (BC): reset the mistletoe values listed for the inventory year.
  - [x] 130: reset CRNMULT settings when a stand starts.
  - [x] 138: reset the other values that a stand left to the next.

  *Done 7 December 2026.* Each deck now gives the same results alone as after any other
  deck of its variant: 780 pairs match. With the old program, 90 of 773 differed. The
  new `check_stand_order.py` makes this comparison. Resumed runs match full runs for all
  114 decks that can be tested, without the two exceptions of FIX07.

  On the existing decks, 19 defaults match `0061f999` exactly. Restart files differ in
  IE, OC and ON. BC changes only listed values for the inventory year, and OP changes the
  planted stand. Two new decks (`IEFix08a` and `OPFix08a`) and `check_bug_repairs.py`
  (127) cover the fixes.

  | Bug | Variants | Before | After |
  |---|---|---|---|
  | 127 | All | New trees keep the crown and age flag of an earlier tree | Cleared; no deck changes |
  | 128 | OP | Planted stand in 2005: 16 trees/acre alone, 33 after another stand | 283 |
  | 128 | OP | The same stand, ten cycles: crash | 6,812 cubic feet/acre in 2040 |
  | 129 | BC | Inventory-year crown break points from the stand before | 0 |
  | 130 | All | IE stand after one with CRNMULT, 2060: 9,903 cubic feet/acre | 9,888, as alone |
  | 138 | All | Climate data with fewer attributes than the stand before: crash | Runs |

  128 needed more than the planned reset. ORGANON rejects every even-aged stand up to 6
  years old, and FVS used the empty result. With the reset alone, OP runs that had
  survived on the previous stand's values would have crashed. TREEDATA still reads the last unit
  used when it names none, as intended. 139 was found during this task.
  `CORRECTED_REFERENCE` has been FIX08a's commit, `b39590a2`, since FIX08b began.

- [x] **FIX08b: keep mistletoe infections when records move.** This changes results.
  - [x] 139 (BC): copy infections to tripled, compressed and moved records.
  - [x] 140: copy biomass and carbon to the tripled record.
  - [x] 141 (OC, OP): keep every tree's sawlog volume and carbon with FIAVBC.
  - [x] 142 (western variants): clear the sawlog volume of the stand before.

  *Done 7 December 2026.* All 24 defaults match `b39590a2` on every existing deck, with
  Make and CMake. Two new decks (`BCFix08b` and `OPFix08b`) cover 139, 141 and 142.
  Resumed runs match full runs for all 115 decks that can be tested, and all 778
  stand-order pairs match.

  | Bug | Variants | Before | After |
  |---|---|---|---|
  | 139 | BC | `BCFix08b` in 2033: 47 infected trees/ha | 116 |
  | 139 | BC | The same stand after compression, 2048: 0 | 407 |
  | 141 | OP | Sawlog volume and carbon with FIAVBC: 0 | 597 cubic feet and 4.0 tons/acre, as in PN and WC |
  | 142 | PN | Sawlog volume of a stand after a FIAVBC stand: 18,578 cubic feet/acre | 0, as alone |

  140 changes no result. 140 to 142 were found during this task and are also in
  official FVS. The restart format does not change.

- [x] **FIX09: close the phase.**
  - [x] 143 (ON): count planted conifers in the understory.
  - [x] 144 (ON): use merchantable volume for the last mean annual increment.
  - Confirm that every entry in FOUND_BUGS.md is repaired or has a recorded
    reason to stay open. Two should stay open: 63 (a compiler limit on test
    coverage) and 85 (a Windows runtime defect with a workaround).
  - Update README and Contributing. They say results match official FVS and
    that bugs are not being fixed yet.
  - Run all 24 defaults with Make and CMake, the API and memory-table clients,
    and the donor checks. Set the reference commit for phase 2.

  *Done 7 December 2026.* Every entry is closed except 63 and 85. The suite, the API and
  memory-table clients (Python and R), the donor checks, the merged-family check and the
  focused repair checks pass. `check_canadian_repairs.py` needed the new paths of two merged
  files and the activity name from FIX08. `check_variant_defaults.py` still fails, as it
  did before FIX02, because it compares bindings with SP14.

  143 and 144 were decided after the other checks, which were then repeated for ON. On the
  existing decks, only ON's last mean annual increment changes (2.1 to 1.9 m3/ha/year in
  `ONExtStubs`). In the new `ONFix09`, planted white pine under red pine gives fuel model 146
  instead of 9, and planted spruce under aspen 164 instead of 8, as natural trees do.
  `check_stand_order.py` now leaves out decks whose input the makefile builds, and its 750
  pairs match. **After the commit, set `CORRECTED_REFERENCE` to it.** That is the reference
  for phase 2.

- [x] **FIX10: defects found during the merges.**
  - [x] 145 (U.S.): list three volumes for a dense live-tree record in FVSSTAND.
  - [x] 146 (BC, ON): choose the FVSSTAND format by trees per hectare.
  - [x] 147 (BC, ON): use 40.47 trees per acre for the torching top height.
  - [x] 148 (BC, ON): echo USECFIM's drought code as a real number.
  - [x] 149 (BC, ON): run USECFIM without fuel, wind or trees.
  - [x] 150 (CS, LS, NE, ON): do not calibrate height growth with another tree's growth.
  - [x] 151 (BC, ON): make USECFIM independent of the clock and of earlier stands.
  - [x] 152: allow a fire without intensity or wind.

  *Done 7 December 2026.* No existing deck changes: all 24 defaults match `91fd1aff` with Make
  and CMake, and all state checkpoints and merged families pass. New decks `BCFix10`, `IEFix10`
  and `LSFix10` cover 146, 148 to 150 and 152. In `LSFix10`, the small-tree height factor is
  1.92 instead of 0.31. BC and IE stopped before. 151 and 152 were found while fixing 149.
  **After the commit, set `CORRECTED_REFERENCE` to it,** because two of the new decks crash
  older builds.

- [x] **FIX11: defects found in MRG03v.**
  - [x] 153 (BC, ON): apply FMORTMLT's multiplier and diameter limits.
  - [x] 154: do not stop on SNAGINIT with a species group.
  - [x] 155: do not stop when SNAGBRK's second period is not longer than the first.
  - [x] 156: apply SNAGFALL, SNAGBRK, SNAGDCAY, FUELPOOL and SNAGPSFT to a species group.
  - [x] 157: apply FMORTMLT to a species group.
  - [x] 158 (U.S.): use 1.0 for a blank FMORTMLT multiplier.

  *Done 8 December 2026.* No existing deck changes: all 24 defaults match `530ee108` with Make and
  CMake, and all 16,117 state checkpoints and 912 generated fire keyword cases match. 156 to 158 were
  found while fixing 153 and 154. New decks `IEFix11` and `BCFix11` cover all six. In `IEFix11`, a species
  group and its three species give the same results. In `BCFix11`, FMORTMLT's fields and PARMS do.
  Committed as `14be73c2`, now `CORRECTED_REFERENCE`.

- [x] **FIX12: defect found in MRG04a.**
  - [x] 159 (AK, BM, CA, CI, LS): use FIA equations with FIAVBC, even if VOLEQNUM came first.

  *Done 8 December 2026.* No existing deck changes: all 24 defaults match `179b8b04` with Make and CMake, apart
  from the output of the new decks `AKFix12`, `BMFix12`, `CAFix12`, `CIFix12` and `LSFix12`. In these, volumes,
  biomass and carbon no longer depend on the keyword order. With VOLEQNUM first, CA's merchantable volume at
  inventory is 1,279 cubic feet per acre instead of 997. Committed as `98060fe4`, now
  `CORRECTED_REFERENCE`.

- [x] **FIX13: defects found in MRG04b.**
  - [x] 160 (BC, ON): label the merchantable volume removed with its own species.
  - [x] 161 (ON): print the net volume removed, and its species.

  *Done 8 December 2026.* With Make and CMake, the 22 U.S. defaults match `2ce239d8`. In BC and ON, only the
  merchantable and net volume rows after a thinning change, in 12 listings. In `BCLimit`, 28 percent of the
  merchantable volume removed is now `PL3`, not `AT1`. In `Hardwood`, the net volume removed is 37 instead of 84
  m3/ha, as in the summary. The existing decks cover both bugs. The direct DISPLY check passes. Committed as
  `df5f76d6`, now `CORRECTED_REFERENCE`.

- [x] **FIX14: defects found in MRG04c–e.**
  - [x] 162 (BC): reset the mistletoe DBH threshold for every stand.
  - [x] 163 (OC, OP): pass ECON the tree number with ORGANON volumes.
  - [x] 164 (CI): send Duck Valley to Boise and Fort Hall to Sawtooth.
  - [x] 165 (NC): do not repeat the warning about the vegetation reference code.
  - [x] 166 (CA, NC, OC, SO, TT, UT, WS): reject negative habitat numbers.
  - [x] 167 (OP): keep ORGANON's board-foot volume from underflowing.
  - [x] 168 (OC, OP): use the common western FIAVBC rules. Apply cubic-foot defect to merchantable
    cubic volume and keep board-foot defect out of sawlog cubic volume.

  *Done 8 December 2026.* All seven checks in `tests/parity/check_fix14.py` fail before the repairs
  and pass in both builds. All 24 defaults were compared with `b9147a24` using Make and CMake.
  The 23 other variants match exactly. In BC, the threshold resets from 0 to 2.5 cm in the listings,
  mistletoe report values change, and two restart files record the new threshold. In `BCLimit`,
  the reported aspen mean DMR in 2028 goes from 0.0 to 0.1. The MISIN reader and the VOLS, FORKOD
  and HABTYP direct checks pass. The last repair commit, `12424a35`, is now `CORRECTED_REFERENCE`.

- [x] **FIX15: habitat input outside integer range.**
  - [x] 169: validate numeric habitats in STDINFO and SETSITE before converting to an integer.

  *Done 8 December 2026.* In UT, oversized inputs in both keywords now get FVS14 and the run
  continues. Habitat names and valid sequence numbers still resolve. All 24 defaults match
  `95da0a92` with Make and CMake. The focused check and the INITRE management reader comparison
  pass. The repair commit, `1bfb8919`, is now `CORRECTED_REFERENCE`.

- [x] **FIX16: negative habitat list positions in CR.**
  - [x] 170 (CR): reject negative sequence numbers in the Region 2 habitat list.

  *Done 8 December 2026.* With forest 201 and habitat -40, STDINFO now warns and reports
  UNKNOWN (code 0). SETSITE also warns and leaves the stand habitat in place. The focused
  check passes with Make and CMake, and all 24 defaults match `312f4f41` in both builds.
  The repair commit, `5ee92bca`, is now `CORRECTED_REFERENCE`.

- [x] **FIX17: SN site-setup volume debug status.**
  - [x] 171 (SN): omit the NVEL status from the method-10 trace. Keep the status on the NVEL lookup trace.

  *Done 8 December 2026.* The focused check fails at `e4b9a203` and passes with Make and CMake.
  The FIAVBC debug deck loses 90 status fields. Its other output and both control runs match.
  All 24 defaults match `e4b9a203` and the previous corrected reference in both builds.
  The repair commit, `d2c02a7f`, is now `CORRECTED_REFERENCE`.

- [x] **FIX18: establishment tally array bounds.**
  - [x] 172 (U.S.; NE reproduced): pass only valid arguments
    to the all-species DBSTALLY call. Check the NE regeneration deck with bounds
    checking and compare the U.S. and metric regeneration reports.

  *Done 8 December 2026.* The full models (AK, CI, EM, IE, KT) made the same call and are repaired too. With
  ESTAB bounds-checked, `NERegen` stops before the repair and completes after it, with the same listing as a
  normal build. The tally rows from `tests/parity/check_fix18.py` are the same before and after in all 24
  variants, and all 24 defaults match `345510a3` with Make and CMake. Writing the check turned up 176 (FIX21).
  Committed as `e87fd2fe`, now `CORRECTED_REFERENCE`.

- [x] **FIX19: AK forest-code warning.**
  - [x] 173 (AK): reset FORKOD's two flags on each call. Check a stand with an invalid
    code alone and after a stand with a valid one.

  *Done 8 December 2026.* `tests/parity/check_fix19.py` fails at `3ac2abdb` and passes after the repair with Make
  and CMake. A stand with an invalid code now gets FVS03 whichever stand comes before it. So does a stand
  that calls FORKOD with no code, as in most other variants. All 24 defaults match `3ac2abdb` in both builds.
  Committed as `cb987d62`, now `CORRECTED_REFERENCE`.

- [x] **FIX20: restarts in BC.**
  - [x] 174 (BC): find what `BCFix06` and `BCLimit` lose in a restart. Let
    `check_restarts.py` test decks whose makefile builds their input.
  - [x] 175 (BC, ON): keep the earlier lines of `CFIMdebug.txt`.

  *Done 8 December 2026.* `BCFix06` lost `JBECY`, the row of BC's mortality adjustment. `BCLimit` kept an earlier
  stand's mistletoe ratings for dead trees, which can happen in any variant with the mistletoe model. Restart
  files now hold both, so `STOP_FORMAT` is 3 and older files are refused. `CFIMdebug.txt` keeps its lines after
  a restart, and a new run still replaces it. `check_restarts.py` builds the missing input. Of 137 decks, 135
  match at all seven stop points, and two have no summary to compare. Against `cb987d62`, all 24 defaults
  differ only in their `.stop` files, with Make and CMake.
  Committed as `c0580ef5`, now `CORRECTED_REFERENCE`.

- [x] **FIX21: planted tree heights in SO.**
  - [x] 176 (SO): set `MODE0` and `H` before ESSUBH calls SMHTGF. Check planted white pine,
    western juniper and redcedar.

  *Done 8 December 2026.* `tests/parity/check_fix21.py` fails at `345510a3` and passes after the repair. White
  pine and redcedar no longer stop the run. The heights of the three species match their equations, and no
  longer depend on the number of cycles or on debugging. The other 31 species keep their tally heights. All
  24 defaults match `e87fd2fe` with Make and CMake. Reading SMHTGF turned up 177 (FIX22).
  Committed as `3ac2abdb`, now `CORRECTED_REFERENCE`.

- [x] **FIX22: white oak growth in SO.**
  - [x] 177 (SO): use the tree's own percentile in SMHTGF. Check that a small white oak's growth
    no longer depends on tree record 27.

  *Done 8 December 2026.* Species 27 is Oregon white oak. Its equation is CA's for black oak. REGENT now passes each
  tree's own percentile to SMHTGF, for growth and calibration. `tests/parity/check_fix22.py` fails at `c0580ef5`
  and passes after the repair with Make and CMake. The other 23 defaults match `c0580ef5` in both builds. In SO,
  `sot01` changes in two stands, where white oak height growth differs first. The largest change in total
  volume is 5 percent, in 2140. `sot01.sum.save` was updated.
  Committed as `a9c028e6`, now `CORRECTED_REFERENCE`.

## Phase 2: finish the merges

**Method.** Write one routine per family, with each variant's coefficients in
named tables. Keep literals, kinds and expression order as they are. Express
differences as named equation forms or species tables, not scattered variant
tests. The full method and its bit-identity checks are under MRG01 in the old
plan.

**History.** To start a new merged module, rename its closest implementation
in a commit of its own, then edit it. Git can then follow the file back.

**Acceptance.** Direct checks pass against the pre-merge routines. All 24
defaults match with Make and CMake. State images, bindings, inventory and
component tables pass. The old files are deleted.

### Merges held up by bugs

Each needs its FIX03 bug fixed first. These ten replace 19 files.

- [x] **MRG03p: ESUCKR.** Three files into one, for all 24 defaults (29).
- [x] **MRG03q: EM BFVOL.** Move it into the merged BFVOL (97).
- [x] **MRG03r: CUTSTK for CS, LS and ON** (99).

  *MRG03p–r done 7 December 2026.* Seven files are gone. All 24 defaults match
  `476be7a3`, now `CORRECTED_REFERENCE`, with Make and CMake. All 16,008 state
  checkpoints, all 36 merged families, and the API, memory-table and donor checks
  pass. Only NE has a THINAUTO deck, so temporary CS, LS and ON decks were compared too.
  - ESUCKR now resets the same values of a new sprout in every variant. BC and ON
    used to skip 13 that they never output, such as biomass and cull.
  - ESUCKR keeps one debug difference: AK, CI, EM, IE and KT print the number of cut
    records in two columns, so 100 or more shows as `**`.
  - EM's BFVOL now calls FORMCL, which returns the form class it read directly before.
  - For MRG04p: CLSSTK is the same in all the CUTSTK files. Only AUTSTK differs.

- [x] **MRG03s: ESNUTR.** Two files into one, all defaults (100).
- [x] **MRG03t: FVSSTD.** Two files into one, all defaults (101).
- [x] **MRG03u: FMPOFL.** Two files into one, all defaults (102, 26, 116).

  *MRG03s–u done 7 December 2026.* Seven files became three, and 1,550 fewer lines. All 24
  defaults match `d5e0671e` with Make and CMake. All 16,008 state checkpoints, all merged
  families, and the API, memory-table and donor checks pass. Temporary decks with FVSSTAND, POTFIRE
  and debug output also match for all 24, as does ON's USECFIM report.
  - FVSSTD needed bug 145 fixed first. It now includes FVSSTDREC, which only it called.
  - In BC and ON, the message "FVSSTAND FILE DID NOT OPEN" loses its leading blank.
  - FMPOFL keeps separate metric headers, because their columns differ.

- [x] **MRG03v: FMIN.** Two files into one, all defaults (103). It is the
  largest keyword reader left, so write its decks first, as for INITRE.
- [x] **MRG03w: TT CROWN.** Move it into the merged CROWN (104).
- [x] **MRG03x: DBSSTANDIN.** Two files into one, all defaults (105).
- [x] **MRG03y: NE FMCBA.** Move it into the merged FMCBA (111).

  *MRG03v–y done 8 December 2026.* Six files are gone, replaced by two. All 24 defaults match
  `7c60599e`, now `CORRECTED_REFERENCE`, with Make and CMake. All 16,117 state checkpoints, all
  merged families, and the API, memory-table and donor checks pass.
  - `check_reader_families.py` gives generated fire keywords and SQLite stand tables (2,400
    cases) to the old and new FMIN and DBSSTANDIN in a live library. Output and storage match.
  - The new `base/units_mod.f90` chooses U.S. or metric values and text. MRG04b can use it.
  - DBSSTANDIN reads its 21 fuel columns from a table. The metric fuel names and whole-year
    measurement periods are kept.
  - FMORTMLT stopped BC and ON when echoed. The merged format has the missing comma. The rest of
    bug 153 is kept for FIX11.

### MRG04: the remaining families

This covers 61 families, plus six single files left out of earlier merges.
Merge a group only if the result is shorter than its files together and no
harder to follow. Part of a family can be merged. Otherwise leave it alone and
record why in one line. Leaving a family separate is an acceptable result,
most likely where over 30% of the logic differs.

Counts are from `variant_similarity.py` at `48de2325`. They still include the
CUTSTK, BFVOL, CROWN and FMCBA files that MRG03 will merge, and leave out the
six single files.

- [x] **MRG04a: screen every family.** Change no code. Rerun the inventory and
  record "merge", "merge part" or "leave" for each family below. Subtasks with
  nothing to merge close here.

| Subtask | Families | Files | Statements |
|---|---|---:|---:|
| MRG04b: metric and U.S. reports | DISPLY, FMSOUT, DBSSUMRY | 6 | 1,474 |
| MRG04c: mistletoe | MISDAM, MISIN0, MISIN, MISPUTZ; CR MISINT | 8 | 1,277 |
| MRG04d: volume | VOLS, CFVOL, BFVOL, LOGS, FORMCL, FVSVOL/VARVOL, VOLEQDEF; SN NBOLT | 31 | 3,389 |
| MRG04e: location and habitat codes | HABTYP, FORKOD, SICHG, DUNN, PVREF4, SPCTRN; IE PVREF1 | 59 | 5,725 |
| MRG04f: site setup | SITSET | 24 | 5,316 |
| MRG04g: height, age and yield curves | FINDAG, FNDAG, HTCALC, MAICAL | 36 | 2,344 |
| MRG04h: tree dimensions | BRATIO, HTDBH, CCFCAL, CWCALC, R6CRWD | 52 | 5,620 |
| MRG04i: small-tree and diameter-growth helpers | SMHTGF, SMDGF, DGBND, RCON, BALMOD, BADIST | 23 | 1,053 |
| MRG04j: height growth | HTGF | 21 | 4,770 |
| MRG04k: crowns | CROWN, DUBSCR | 24 | 2,909 |
| MRG04l: establishment helpers | ESADVH, ESXCSH, ESDLAY, ESPREP, ESPSUB, ESPXCS, ESTPP, ESTIME, ESNSPE, ESTOCK, ESPADV, ESSUBH, ESSPRT | 42 | 3,351 |
| MRG04m: establishment driver | ESTAB | 4 | 4,270 |
| MRG04n: fire effects and fuels | FMCONS, FMSFALL, FMCBA, FMCROW, FMSVOL; SO FMVINIT | 13 | 2,343 |
| MRG04o: fuel-model selection | FMCFMD | 14 | 3,739 |
| MRG04p: mortality and stocking | MORTS, CUTSTK; ON VARMRT | 8 | 3,202 |
| MRG04q: species defaults | CR BLKDAT | 1 | 82 |

  *MRG04a done 8 December 2026 at `14be73c2`.* The inventory lists 61 families with 359 files. 28 families
  and one of the six single files have something to merge: 116 files become 27 new modules or join an existing
  one, which removes 89 files and about 5,000 executable statements. That is an estimate from aligning the
  files statement by statement, before tables and variant selection are added. MRG04i, k and q close here.

  A group is merged if it saves about 20 statements or more and its differences can be named: a table, a
  species list, an equation form or a whole block. The differences in each chosen group were sampled in the
  source, not read in full, so a subtask can still leave a group out.

| Subtask | Merge | Leave, and why |
|---|---|---|
| b | FMSOUT and DISPLY, with `units_mod.f90` | DBSSUMRY: the metric tables have other names and columns |
| c | MISIN and MISIN0: BC has the U.S. code plus its own keywords and biocontrol data | MISDAM saves 11 statements. MISPUTZ differs. CR MISINT has tables by model type |
| d | CFVOL: IE, KT. VOLS: IE, ORGANON. LOGS: AK, KT, UT, WS and shared. FORMCL: all but base, as a table by forest. SN NBOLT joins the merged NBOLT | BFVOL, FVSVOL/VARVOL, VOLEQDEF, BC and ON VOLS, BC and LS CFVOL, EM and NC LOGS: different methods |
| e | FORKOD: all but AK, BC, KT and SN, as tables of forest codes and default locations. HABTYP: BM, EC, LS, PN, WC; CA, NC, SO; UT, WS. SICHG: BM, EC, PN, SO, WC, WS | Other HABTYP, CA and NC SICHG, SPCTRN: different lookups. DUNN and PVREF4 are too small. IE PVREF1 returns other values |
| f | First move the volume-equation block, nearly the same in 19 U.S. files, into one routine. Then SITSET: CA, OC; PN, WC; TT, UT | Site index and maximum SDI rules differ in the rest |
| g | FINDAG: TT, UT. HTCALC: PN, WC | Other FINDAG, other HTCALC, FNDAG, MAICAL: different curves and age limits |
| h | HTDBH: CS, LS, NE (same code); BM, CA, EC, NC, PN, SO, WC, WS, as coefficient tables by forest. BRATIO: CA, PN, WC; CR, TT, UT. CCFCAL: TT, UT. R6CRWD: add BC | SN HTDBH, other BRATIO and CCFCAL: different equations. CWCALC is two separate equation libraries |
| i | None | SMHTGF, SMDGF, DGBND, RCON, BALMOD, BADIST: different equations, or under 20 statements saved. CI and TT SMHTGF share only one equation |
| j | HTGF: CA, OC; OP, WC. They differ by the ORGANON block and 5-year growth | The other 17 mix several growth models by species |
| k | None | CROWN: at least 16 differences per pair. DUBSCR: about one equation each, so branches would outweigh the saving |
| l | ESADVH: IE, KT. ESDLAY: EM and shared. ESPSUB and ESPXCS: EM and shared, with separate equations for species 4 to 6. ESXCSH: CI, EM, IE, KT | All AK files, ESSUBH and the rest: different models or under 20 statements saved. ESSPRT is two lists of species rules with little in common |
| m | ESTAB: LS and STRP | AK differs from the full model in 204 places |
| n | FMCONS: IE, BC. BC only adds USECFIM | SO FMCONS, FMSFALL, FMCBA, FMCROW, FMSVOL: different methods. SO FMVINIT is not in table form |
| o | FMCFMD: CA, NC, WS, with species groups as tables | The rest use different fuel-model rules |
| p | CUTSTK: IE and CR join the merged CUTSTK | NE CUTSTK, MORTS, ON VARMRT: different methods |
| q | None | CR BLKDAT shares little with the merged loader |

  For MRG04f: FIX12 aligned volume method 10 in the U.S. SITSET routines. AK uses white spruce for
  Lutz spruce, and SO uses curlleaf mountain-mahogany for birchleaf mountain-mahogany. Keep both
  substitutions. Preserve the trailing NUL cleanup where it applies to a preloaded equation name.

- [x] MRG04b

  *Done 8 December 2026.* FMSOUT and DISPLY have one file each instead of two, and 786 fewer lines in all. All 24
  defaults match `98060fe4` with Make and CMake, and so do all 16,430 state checkpoints. Direct checks match in 3,000
  FMSOUT and 9,600 DISPLY calls. DISPLY no longer saves the stand density index with the sample trees, because
  nothing read it. Bugs 160 and 161 were kept for FIX13.

- [x] MRG04c

  *Done 8 December 2026.* MISIN and MISIN0 have one file each instead of two. BC's extra keywords follow the shared ones.
  516 generated keyword files give the same output and storage with the old and new readers.

- [x] MRG04d

  *Done 8 December 2026.* CFVOL, VOLS, LOGS and FORMCL: 17 files became four. SN's coefficients joined NBOLT. Direct checks
  match in 303,226 calls. Bugs 163, 167 and 168 were kept.

- [x] MRG04e

  *Done 8 December 2026.* FORKOD, HABTYP and SICHG: 34 files became three. FORKOD is now a list of forests for each variant
  and a list of the codes mapped to them. CA, NC, SO and WS share one list of Region 5 habitat types. Direct checks match
  in 424,000 calls. Bugs 164 to 166 were kept.
  - Ten FORKOD messages now have the wording and spacing of the others, such as `MAPPED TO` for `MAPPEDTO`.
  - HABTYP's debug lines are the same in every variant. BM and EC no longer print them from an unset flag.

  *MRG04c–e together:* 56 files became nine, with about 8,100 fewer lines. All 24
  defaults match `df5f76d6` with Make and CMake, and so do all 16,430 state checkpoints. All merged
  families, and the API, memory-table and donor checks pass.

- [x] MRG04f

  *Done 8 December 2026.* CA/OC, PN/WC and TT/UT share three site-setup routines. Eighteen variants
  share the volume-equation loader. Alaska and Southern Oregon keep their method-10 species substitutions.
  SN keeps its product codes and debug trace (171). The eastern method-5/8 and Canadian volume setups
  stay separate. Direct checks match in 212 calls, including preloaded equation names and forest remaps.

- [x] MRG04g

  *Done 8 December 2026.* TT and UT share FINDAG. OP, PN and WC share HTCALC, with the native curve
  choices and Pacific silver fir arithmetic. Direct checks match in 11,844 calls, including debug output.

- [x] MRG04h

  *Done 8 December 2026.* The Pacific and Rocky Mountain BRATIO groups share their equations. HTDBH
  shares the eastern equations for CS, LS, NE and ON, and the western Curtis-Arney calculation for
  BM, CA, EC, NC, PN, SO, WC and WS. Western donors still use their own entry points to choose coefficients.
  TT and UT share CCFCAL. BC joins R6CRWD. The two CWCALC equation libraries stay separate.
  Direct checks match in 124,814 calls, and all 835 component donor configurations pass.

  *MRG04f–h together:* 30 Fortran sources became eight new files and an added BC table in R6CRWD.
  All 24 defaults match `bc32f8d9` and the corrected reference with Make and CMake. State images match
  at 16,430 checkpoints. Bindings, source inventory, generated component tables and API checks pass.

- [x] MRG04i (nothing to merge)
- [x] MRG04j

  *Done 8 December 2026.* CA and OC share the California HTGF equations. OP, PN and WC share
  the Pacific equations. Both groups share HTCONS. OC and OP retain their five-year models
  and ORGANON path. The native shade coefficients and debug reports match. Direct checks
  match in 20,892 calls, and all five variants match with HTGF debugging on.

- [x] MRG04k (nothing to merge)
- [x] MRG04l

  *Done 8 December 2026.* IE and KT share ESADVH. CI, EM, IE and KT share ESDLAY, ESPSUB,
  ESPXCS and ESXCSH, with their native species maps, fixed heights and budworm classes.
  EM keeps its slot 4–6 rules and IE keeps its additional advance-height species.
  Direct checks match in 121,664 calls.

- [x] MRG04m

  *Done 8 December 2026.* LS and STRP share the partial ESTAB driver for 19 variants. CS, LS
  and NE keep their height routine and random-draw limits. BC and ON keep their metric
  reports. All 19 focused regeneration decks match, including their debug listings and
  SQLite output. The pre-existing tally array bounds defect is recorded as bug 172 (FIX18).

  *MRG04j, l and m together:* 18 Fortran sources became seven, with 2,833 fewer lines.
  All 24 defaults match `caead85a` and the corrected reference with Make and CMake.
  State images match at 16,430 checkpoints. Bindings, source inventory, component
  tables, 835 donor configurations, and API and memory-table checks pass. The
  similarity report uses default bindings for dispatched routines, so optional
  donors and shared helpers no longer inflate their variant lists.

- [x] MRG04n

  *Done 8 December 2026.* The IE and Canadian FMCONS routines share the fuel and smoke
  calculations. BC and ON retain USECFIM and its moisture, consumption and reporting
  calculations. Direct checks match in 17,280 cases, and the two Canadian USECFIM
  debug decks match. SO FMCONS and the other fire families keep the methods listed above.

- [x] MRG04o

  *Done 8 December 2026.* CA, NC, OC and WS share FMCFMD's CWHR lookup and dynamic
  blending. CA and NC used identical Region 5 and Region 6 entries. NC keeps its
  own row numbers, and WS keeps its own canopy breakpoints, forest rows and models
  25 and 26. Direct checks match in 38,160 cases. The four fire debug decks match.

- [x] MRG04p

  *Done 8 December 2026.* IE and CR join CUTSTK. Twenty-three variants share
  CLSSTK and keep their native AUTSTK equations. NE retains its stocking method,
  and MORTS and ON VARMRT keep their separate equations. Direct checks match in
  1,562,463 calls, including the Colorado model and user SDI cases. CR and IE
  THINAUTO debug decks match.

  *MRG04n–p together:* Eight Fortran sources became three, with 1,383 fewer lines.
  All 24 defaults match `4de7aeb7` and the corrected reference with Make and CMake.
  State images match at 16,430 checkpoints. The source inventory, bindings,
  component tables, 835 donor configurations, and API and memory-table checks pass.

- [x] MRG04q (nothing to merge)
- [x] **MRG04r: close the phase.** Check that every family has a merge or a
  recorded reason. Run every check from empty caches, then retire
  `check_merged_families.py` (D13).

  *Done 8 December 2026.* Of the 359 files in MRG04a's 61 families, 114 were merged, in 28 families, and
  245 remain. SN NBOLT was merged too, and the other five single files remain. The table above gives the
  reasons, except for these:
  - FORKOD: BC's is empty. KT and SN codes include the district. AK skips the lookup for mapped codes
    and has its own messages and default locations.
  - FORMCL: the base file only returns the form class set for the species.

  From empty caches, all 24 defaults match `bc32f8d9` (before MRG04f) and the corrected reference with Make
  and CMake, and the state images match. All 24 also match with poisoned storage. That tool needed the path
  of the merged INITRE. The last full merged-family run passed for its 52 families. It never covered the
  16 modules from MRG04f–p. Their direct checks were temporary, and the modules have not changed since.

  The INITRE and other keyword reader checks stay, with the helpers they need in
  `tests/parity/merged_sources.py`. The other checks pass, except that three BC decks differ after a
  restart. Two of them already did before phase 2 (174), and the third loses debug lines (175). Reading
  FORKOD also turned up 173. FIX18 to FIX20 are open.

## Phase 3: file names

### Naming rule

**A file is named after its module, without `_MOD`.** `HTGF_IE_MOD` is in
`ie/htgf_ie.f90`, and `INTREE_MOD` is in `base/intree.f90`.

| File | Now | After |
|---|---|---|
| Ordinary module | `base/intree_mod.f90` | `base/intree.f90` |
| Variant implementation | `ie/htgf_ie_mod.f90` | `ie/htgf_ie.f90` |
| Dispatcher | `dispatch/crown_mod.f90` | `dispatch/crown.f90` |
| Merged, the only implementation | `vbase/sumout_family_mod.f90` | `vbase/sumout.f90` |
| Merged, with others remaining | `vbase/crown_family_mod.f90` | `vbase/crown_shared.f90` |
| External wrapper | `base/fvs.f90` | `base/fvs_ext.f90` |

- **Module names keep `_MOD`.** Fortran does not allow a module and a procedure
  inside it to share a name, and 1,007 of the 1,148 modules contain a procedure
  with their own base name.
- **`_family` disappears where one routine serves every variant**, because its
  dispatcher is no longer needed. That covers 16 of today's 34 merged modules,
  and six more after MRG03p–y.
- **The other 18 need a distinguishing word.** The dispatcher already has the
  plain name, and the build puts all objects in one folder, so two files cannot
  both be `crown.f90`.
- **One exception:** `dispatch/voleqdef_mod.f90` becomes
  `dispatch/voleqdef_dispatch.f90`, because NVEL has a `voleqdef.f90`.
- **NVEL's five `_mod.f90` files stay.** Four names come from upstream NVEL,
  and the makefile uses the suffix to find NVEL's modules.

### Keeping Git history

Git does not store renames. It recognizes them by comparing file contents, so:

- Rename files without changing a byte. Edit contents in other commits.
- Ten new names are already used by external wrappers. Move those wrappers in
  an earlier commit. If both moves share a commit, Git sees an edited file
  instead of a rename.
- Do not squash these commits together.

*Trial, 7 December 2026, in a disposable clone.* Git recorded all 10 wrapper
moves and all 1,147 renames as exact (R100). `git log --follow` and `git blame`
crossed the rename in the files sampled, and the renamed tree built with Make.

`git log --follow` already stops at the module conversions of November and
December 2026, which added new files beside the old ones. Renaming cannot
repair that. For older history, ask for the old path, for example
`git log -- ie/htgf.f90`. For shared routines such as `base/intree.f90`, the
new name is the old path, so one command shows both periods.

### Tasks

- [x] **NAM01: remove dispatchers that have one implementation.** Today these
  are CFTOPK, DBSFMPF, ESGENT, ESIN, ESINIT, ESMSGS, ESOUT, FMFOUT, GRINIT,
  INITRE and SUMOUT. MRG03p–y and MRG04 will add more. Give the merged routine
  the dispatcher's module and procedure names, so callers do not change. Remove
  its bindings from the variant table. A check of USE statements found no
  circular dependency for these 11; repeat it for the rest.

  *Done 8 December 2026.* Removed 19 dispatchers with 27 routines: the 11 above and DBSSTANDIN, DISPLY,
  ESNUTR, ESUCKR, FMIN, FMPOFL, FMSOUT and FVSSTD. The merged files keep their `_family_mod.f90` names until
  NAM04. FMIN had one circular dependency, so FMKEYDMP moved to `fire/base/fminkeys_mod.f90`, whose handlers
  also call it. ECOCLS, ESFIXH, FMCROWW, NBOLT and R6CRWD also have one implementation, but it serves only
  some variants. Their dispatchers stay, and stop the run if another variant calls them.

  All 24 defaults match `a9c028e6` with Make and CMake, and so do the state images at 16,430 checkpoints.
  The INITRE, fire, stand database and mistletoe reader checks, 835 donor configurations, and the binding, API
  and bug repair checks pass. An existing Make build updates in one run.
- [x] **NAM02: remove `_FAMILY` from the code.** Rename the remaining
  procedures and modules. BLKDAT, CUBRDS, ESBLKD, FMBIOGRP and FMCBLK have no
  dispatcher and take their plain names. The others become `_SHARED`. Update
  the test tools that recognize `_family`.

  *Done 8 December 2026.* Five modules took their plain names and 44 became `_SHARED`, including
  `HTDBH_EAST_SHARED_MOD` and `HTDBH_WEST_SHARED_MOD`. The test tools now find merged modules by module name
  and header, so the new file names in NAM04 will not affect that. A trial of the NAM04 names found no two
  Fortran files with the same name. All 24 defaults match `c83a1caf` with Make and CMake, and so do the state
  images at 16,430 checkpoints. The reader, donor, binding, API and bug repair checks pass.
- [x] **NAM03: move the ten external wrappers to `_ext.f90`.** They are
  `apisubs`, `cmdline`, `errgro` and `fvs` in `base/`, and `fvsbrucedemars`,
  `fvshannbare`, `fvsoldfst`, `fvsoldgro`, `fvsoldsec` and `fvssierralog` in
  `volume/`. Update only `bin/FVS_common_sources.txt`. **Commit.**

  *Done 8 December 2026.* Git lists all ten as exact renames. All 24 defaults match `6df5f6e1` with Make and
  CMake, the library exports the same symbols, and the API check passes. Until NAM05, one inventory test
  fails because it names `base/cmdline.f90`.
- [x] **NAM04: rename every `_mod.f90` file outside NVEL.** Use one script that
  first checks that all names are unique, ignoring case and including NVEL.
  Update only `bin/FVS_common_sources.txt`. Build, confirm that
  `git diff --cached -M100% --summary` lists only exact renames, then
  **commit**. Test tools that name files will fail until NAM05.

  *Done 8 December 2026.* Git lists all 1,034 as exact renames. Each file takes its module's name, with
  `voleqdef_dispatch.f90` the only exception. All 24 defaults match `6c8dfea9` with Make and CMake. An
  existing Make build updates in one run, and the library exports the same symbols. The API check from
  `6c8dfea9` passes. The current one fails until NAM05, as do many of the inventory tests and the variant
  similarity report test, because they name old files.
- [x] **NAM05: update references to the old names.** First change the ten
  wrappers' old paths to `_ext.f90`. After NAM04 those paths exist again as the
  module files, so a stale reference would look right. They are in the matching
  `_mod.f90` headers, MODULE_INVENTORY, `test_module_inventory.py` and the
  `API` set in `module_inventory.py`. About 590 lines in 470
  Fortran files mention a `_mod.f90` path, mostly in comments. The test tools,
  Contributing, COMPONENTS and MODULE_INVENTORY do too. Rename
  `check_initre_family.py` to `check_initre.py`. Tools that read older commits
  must still find the old names there. Leave historical paths in FOUND_BUGS.md,
  with a note on how to translate them. Replace Contributing's advice to use
  `_mod.f90` with the naming rule.

  *Done 8 December 2026.* Only comments changed in the Fortran files. Paths of files that no longer exist
  keep their old names, because they describe merged originals that the reader checks read from older
  commits. MODULE_INVENTORY also keeps them in the MOD15 call tables and the first pilot's design. The note
  on old names is in FOUND_BUGS.md, before bug 1.

  All 24 defaults match `93324025` with Make, and all 39 tool tests pass. The inventory, ENTRY and similarity
  reports match those from `6df5f6e1` (before NAM03) except for the names. The reader, donor, binding, API,
  bug repair and database checks pass. State images for IE and ON match `a9c028e6` and `93324025`, and IE,
  BC and ON match with poisoned storage.
- [x] **NAM06: verify and close.** Run all 24 defaults with clean Make and
  CMake builds, an incremental build, the API clients and the inventory tests.
  Confirm that no `_mod.f90` or `_family` file name remains outside NVEL, and
  that `git log --follow` crosses the rename for every renamed file.

  *Done 8 December 2026.* From an empty cache, all 24 defaults match `6df5f6e1` (before NAM03) and the
  corrected reference with Make and CMake. No `_mod.f90` or `_family` file name remains outside NVEL.
  `git log --follow` crosses the rename for all 1,034 files and the ten wrappers. All 39 tool tests pass,
  and so do the API check and the Python and R memory-table clients. The rFVS client prints the same as at
  `6df5f6e1` except for the random case IDs.

  Existing Make and CMake builds from `6df5f6e1` update in one run, and the library exports the same symbols.
  With Make, that first run prints "Circular ... dependency dropped" messages, because the old dependency
  files describe the former wrappers. The next run compiles 59 files again and gives the same program, and
  later runs compile nothing. README now says that the merges and renaming are done.
- [x] **NAM07: delete empty folders.** Do this last, because the merges may
  empty more. On 7 December 2026 there were 34, mostly the variants' old
  `common/` folders and some under `fire/`. Git does not track empty folders,
  so this cleans the local checkout and needs no commit. List them, check the
  list, then delete them and confirm that Make and CMake still build:

  ```sh
  find . \( -name .git -o -path ./bin \) -prune -o -type d -empty -print
  find . -depth -type d -empty -not -path '*/.git/*' -not -path './bin/*' -delete
  ```

  *Done 8 December 2026.* Deleted 40 empty folders, and then `oc/` and `metric/fire/`, which held nothing
  else. Make and CMake build, and the API check and all 39 tool tests pass.

# Found Bugs

**As of 8 December 2026, every entry is closed except two.**
63 is a compiler limit on one test method, and 85 is a defect in the Windows runtime, with a workaround. 119
is in official FVS only.

The notes below, and the older text of each entry, describe the code when they were written.

For repaired entries, the reproduction and suggested-fix text records the
pre-repair behavior; the dated status and repair paragraph give the current
outcome. The focused 17 November pass covers sections 9, 20, 30, 31, 38,
54, 55 and 57, plus the directly exposed section-68 prerequisite.

That pass used pre-fix main `3f456123` and NVEL `2503c0de`. All 24 variants
built; all 22 U.S. suites matched that immediate baseline exactly. BC's
expression-only control accounts for the simulation changes; the remaining
Canadian differences are summary indexing/schema corrections. StandStructure
now completes without its expression-related STOP 20. The focused checks and
IE file/memory-table API comparison pass. The original-F77 suite remains
22/24, with only the intentional BC/ON differences and the documented R04
reference accommodation; no comparison masks or tolerances were relaxed.

The first five confirmed model defects below were found during the 2026-11 consolidation of duplicated routines. Every one is already present in the pre-modernization source (commit `c2105365`), so none was introduced by the conversion to free-form Fortran or by the consolidation. M02a–M07a resolve the interfaces in section 1 and the missing arguments in section 2, and remove DBSIN's part of section 5; M12a subsequently repairs BC INITRE/MISIN's buffers in section 5, and M17a repairs ON INITRE's buffers. The remaining defects are deliberately retained. These interface repairs define behavior where the original calls were undefined and cannot establish simulation parity on those paths. Sections 6–8 separately record a reproduced R9 Clark power trap, a historical documentation discrepancy, and ESADDT data-flow concerns requiring follow-up. Section 9 records a reproduced SQLite resource defect with scientific-output impact still unmeasured. Section 10 records a restart-file difference that modernization itself introduced, now corrected. Sections 11 and 12 record two original defects that read undefined values and so make restart files vary between runs. Sections 13 and 14 record an invalid stub diagnostic and a fuel-model fallback defect found during the safe reapplication; neither was fixed. Sections 15–18 record DGDRIV tripling/bounds defects and undefined local reads found during L05; all were preserved. Section 19 records conditional undefined local reads in KT CRATET; these were also retained. Sections 20 and 21 record two defects in the former metric copy of EVLDX found during the M01 audit; the M01a merge carried both into `base/evldx.f90` unfixed. Sections 22–24 were found during the M02–M07 audits: section 22 is an output difference in BC and ON that the free-form conversion introduced, six of whose FORMATs are now corrected by M05a/M07a; sections 23 and 24 are original defects retained in the shared STATS and FMDOUT.

Unless a later status or location is given, file and line references are to the tree at commit `b5657da3` plus the then-uncommitted `VARIANTCD` change. Bugs 1 and 2 have the same root cause: FVS calls external procedures with no explicit interface, so gfortran cannot check argument lists across files. Moving these routines into modules would let the compiler catch this class of bug.

Sections 25–29 were found during the bounded M08–M14 audits on 15 November
2026 at `ed5e92fb`. All are present in the pinned original F77 reference and
remain unfixed. Temporary block checks reproduce the report/classification,
diagnostic and zero-division cases described below; they do not establish
Canadian integrated simulation coverage.

Sections 30–32 were found during the bounded M15–M21 audits on 15 November
2026 at `6dcf25a6`. All three are present in the pinned original F77
reference and were retained during consolidation. Sections 30 and 31 were
subsequently repaired in the focused correctness pass below. Direct
original/current SUMOUT, SQLite and sampling-field checks reproduce them without relying on Canadian keyword
input or claiming integrated simulation parity.

### Old file names

On 8 December 2026, commit `93324025` renamed every `_mod.f90` file outside NVEL. Entries keep the old names:

- `ie/htgf_ie_mod.f90` is now `ie/htgf_ie.f90`. The one exception is `dispatch/voleqdef_mod.f90`, now
  `dispatch/voleqdef_dispatch.f90`.
- `vbase/crown_family_mod.f90` is now `vbase/crown_shared.f90` if the routine has other implementations.
  Otherwise the name is plain, as in `vbase/sumout.f90`.
- A plain name such as `base/fvs.f90` in an older entry can mean a file that has since been replaced. Ten of
  these were external wrappers, which commit `6c8dfea9` moved to `_ext.f90`.

This lists every rename:

```sh
git show -M100% --name-status --format= 93324025
```

---

## 1. `FMSVL2` is called with the wrong number of arguments in BC and ON

**Variants:** BC, ON
**Status:** interface mismatch resolved 15 November 2026 under M07a. BC's
`FMSVL2` now accepts ten arguments; every variant uses the ten-argument call
in `fire/base/fmdout.f90`. BC still ignores crown ratio and the live/dead
flag. Direct BC eight/ten-argument tests match original F77 and the immediate
baseline for all species, height/merchantability cases and debug settings.
ON's original call was undefined, so the repair cannot claim parity with it.
The description below records the pre-repair mismatch.

The snag-volume entry point `FMSVL2` has two incompatible definitions. The shared one in `fire/base/fmsvol.f90:82` takes ten arguments `(JSP,XD,XH,XHT,VOL2HT,CRWNRTO,LIVEDEAD,LMERCHIN,DEBUG,IOUT)`. The BC one in `canada/fire/bc/fmsvol.f90:68` takes eight `(JSP,XD,XH,XHT,VOL2HT,LMERCHIN,DEBUG,IOUT)`, without crown ratio or the live/dead flag. Each variant compiles callers written for the other version.

In **ON**, the shared ten-argument entry is linked, but `metric/fire/base/fmdout.f90:228` calls it with eight arguments. The callee therefore receives `LMERCH` as the crown ratio, `DEBUG` as the live/dead character, and `JOSTND` (a non-zero unit number) as the merchantable-volume switch. Its `DEBUG` and `IOUT` arguments were never passed.

In **BC**, the eight-argument entry is linked, but 26 call sites in shared code use the ten-argument form:

- `base/svcwd.f90` (259, 261)
- `fire/base/fmcrbout.f90` (128)
- `fire/base/fmcwd.f90` (190, 242, 284)
- `fire/base/fmevmon.f90` (294, 309, 580, 590, 666, 737)
- `fire/base/fmsalv.f90` (204, 215)
- `fire/base/fmscut.f90` (104, 136, 164)
- `fire/base/fmsvout.f90` (102, 110, 115, 120, 201, 209, 214, 219)
- `fire/vbase/fmcrowe.f90` (274)

Here the callee reads the crown ratio as the merchantable-volume switch, the `'L'`/`'D'` character as `DEBUG`, and the caller's merchantable flag as the output unit.

The behavior is undefined in both cases. The most likely visible effect is that snag and down-wood volumes switch between merchantable and total volume according to an unrelated value. Because the BC and ON test decks never get past keyword input (see bug 5), no test has exercised these paths.

A third copy of the eight-argument call, formerly in `canada/fire/on/fmcrowe.f90:277`, was not compiled by any variant and was retired under D08 on 13 November 2026. Its original source is available with `git show 9bc35a16:canada/fire/on/fmcrowe.f90`. M07a resolves the live mismatched calls described above.

**Repair completed under M07a:**
1. Give the BC `FMSVL2` the ten-argument interface; it can accept `CRWNRTO` and `LIVEDEAD` and ignore them.
2. Change the metric `fmdout` call to the ten-argument form, passing `ICR(I)` and `'L'` as `fire/base/fmdout.f90:244` does.
3. Merge the `fmdout` twin after the interface fix. The unused ON `fmcrowe` retirement is already complete under D08.

The twin was kept until the BC interface was repaired, then removed under M07a.

---

## 2. Metric `INTREE` calls `DBSTREESIN` with 30 of its 33 arguments

**Variants:** BC, ON
**Status:** missing arguments resolved 15 November 2026 under M02a. All
variants now use `base/intree.f90` and its 33-argument call. Real SQLite
input in both BC and ON verifies cull, decay/stem fields and metric units.
FIX06 added the decay-code correction (below). The description records the old
interface defect.

`dbsqlite/dbstreesin.f90:5` gained three trailing arguments for cull, decay code and woodland stems: `RCULL`, `IDECAY`, `IWDLDSTMS`. `base/intree.f90:135` passes them as `CULL(I)`, `DECAYCD(I)`, `WDLDSTEM(I)`, but the metric copy at `metric/base/intree.f90:136` still passes only the original 30.

`DBSTREESIN` sets all three to zero unconditionally (lines 78–80) and reads them from the `Cull`, `DecayCd` and `WdldStem` columns when present (lines 217–225). In BC and ON those writes go through addresses that were never passed. A scratch build confirmed the effect. With bug 5 fixed, ON crashed with a segmentation fault while reading tree records from the database. When the three arguments were also passed, the ON test ran to completion.

The metric copy also lacked the decay-code correction that the imperial reader applies after the call; M02a preserves that metric behavior. `metric/dbsqlite/dbstreesin.f90`, an older 30-argument version, was not compiled by any variant and was retired under D07 on 13 November 2026. Its original source is available with `git show 9bc35a16:metric/dbsqlite/dbstreesin.f90`. M02a changes the caller's interface; the shared callee is unchanged.

P03 source tracing on 13 November 2026 confirmed 33 versus 30 arguments in both the original `c2105365` source and mFVS before M02a. Earlier documentation counted 31 versus 28, omitting `ABIRTH` and `LBIRTH` from both totals.

**Repaired 7 December 2026 (FIX06).** BC and ON now correct decay codes as the
other variants do: 0 for a live tree, and 3 for a dead tree without a valid code.
Dead trees keep their code, and new trees start at 0. No BC or ON output shows
the code, so `check_bug_repairs.py` reads it from memory.

---

## 3. `ESADDT` bins seedlings by hard-coded species indices that are wrong for several variants

**Variants:** AK, CI, EM, IE, KT (the former ESTB source profile)

When ADDTREES uses an external establishment model, `ESADDT` writes the stand to a `.es1` file for that program. Fields 13–20 hold trees per acre of seedlings (DBH ≤ 1 in.) for eight species. The species are chosen by fixed variant species indices in `estb/esaddt.f90:151–168`. Those indices follow the IE/CI/KT species order, which other variants don't share, and the Douglas-fir index is wrong even in IE order. (Since SP09 + MOD14, ESADDT is ESADDT_MOD's, in `estb/esaddt_mod.f90`, moved unchanged; `estb/esaddt.f90` keeps only its external wrapper.)

| `.es1` field | Intended species | Index used | IE, CI, KT | EM | AK |
|---|---|---|---|---|---|
| 13 | ABGR (grand fir) | 4 | GF | LM | TA |
| 14 | ABLA (subalpine fir) | 9 | AF | AF | LP |
| 15 | LAOC (western larch) | 2 | WL | WL | AF |
| 16 | PICO (lodgepole pine) | 7 | LP | LP | BE |
| 17 | PIMO (western white pine) | 1 | WP | WB | SF |
| 18 | PIEN (Engelmann spruce) | 8 | ES | ES | SS |
| 19 | PIPO (ponderosa pine) | 10 | PP | PP | RC |
| 20 | PSME (Douglas-fir) | 5 | **WH** | **LL** | WS |

Douglas-fir is index 3 in IE, CI, KT and EM. In all of them, the PSME field therefore reports another species (western hemlock or subalpine larch) and Douglas-fir seedlings are not reported at all. In EM, the ABGR and PIMO fields also report the wrong species, and in AK every field does. Only runs that use the external-model form of ADDTREES are affected, through the trees the external model returns.

C10 centralizes all 24 variants in `estb/esaddt.f90`. Compile-time `IDF` preserves index 5 for the five variants above and index 3 for former STRP consumers; every other hard-coded bin is unchanged. Actual original/current/candidate `.es1` exports match for all variants. This relocation does not extend the confirmed scope above to every new consumer of the shared filename, or establish that the former STRP indices are scientifically correct. No species-bin correction was applied.

**Repaired 7 December 2026 (FIX05).** Every variant counts seedlings by FIA
code, and a species it lacks is reported as zero (D5). AK now exports subalpine
fir and lodgepole pine only. `check_bug_repairs.py` covers AK, EM, IE and PN.

---

## 4. Mistletoe height-growth defaults for species 11 and up are written into the wrong array

**Variants:** CA, OC, WS

In `mistoe/misintca.f90` (CA and OC) and `mistoe/misintws.f90` (WS), the default mistletoe height-growth proportions are given by five DATA blocks. Only the first block, rows 1–10, names `AHGP`. The other four (`misintca.f90:176, 188, 200, 212` and `misintws.f90:230, 242, 254, 266`) are labelled `ADGP`, the diameter-growth array, which already has its own DATA blocks for those rows.

Initializing an element twice is not standard Fortran, but gfortran accepts it without a warning, even with `-Wall`, and keeps the *first* value; this was checked with a small test program. So `ADGP` keeps its intended values, and `AHGP` rows 11 to `MAXSP` are never initialized and stay at 0.0 instead of the intended 1.0 (no effect).

`MISHGF` (`mistoe/mishgf.f90:147`) returns `HGPDMR(species, DMR+1)`, forces 1.0 only for uninfected trees, and the height-growth routines multiply by it:
- `ca/htgf.f90:219`
- `oc/htgf.f90:240`
- `ws/htgf.f90:429` and `ws/htgf.f90:745`

As a result, **every infected tree (DMR ≥ 1) of a host species with index 11 or above gets zero height growth**, unless a MistHMod keyword supplies values. The affected hosts are:
- **CA and OC:** KP, LP, LM, JP, SP, WP, PP
- **WS:** WP, PM, SF, KP, FP, CP, LM, MP, GP, WE, GB, BD, MH

**Suggested fix:** rename the four mislabelled blocks in each file to `AHGP`. This changes CA, OC and WS results whenever infected trees of those species are present.

**Status:** repaired 7 December 2026 (FIX02) in `vbase/misint_family_mod.f90`, as in USFS `5d725206`. The `CAMistletoe`, `OCMistletoe` and `WSMistletoe` decks infect one such species at DMR 3. CA and WS now match official FVS at `5d725206` exactly; OC was not built there.

| Deck | Host | Mean host height, before | After | Stand total cubic volume, before | After |
|---|---|---:|---:|---:|---:|
| CA, 2030 | PP | 48.2 ft | 94.7 ft | 9,154 | 9,464 |
| OC, 2010 | PP | 37.6 ft | 58.5 ft | 3,962 | 3,989 |
| WS, 2030 | WP | 17.3 ft | 44.6 ft | 9,300 | 9,615 |

---

## 5. Canadian keyword readers pass seven-field buffers to the twelve-field KEYRDR

**Variants:** BC, ON
**Status:** BC's INITRE/MISIN buffers repaired 15 November 2026 as the
isolated prerequisite for M12a. M17a repairs ON's INITRE on the same date
by widening only its three ARRAY/LNOTBK/KARD declarations from 7 to 12.
M17b/M17d subsequently share only DESIGN through INITDESIGN; keyword
field references and other handlers are unchanged.

`KEYRDR` (`base/keyrdr.f90`) declares `ARRAY(12)`, `KARD(12)` and `LNOTBK(12)` (lines 35, 39, 44) and fills all twelve. The original BC/ON readers declare seven-element arrays, so an ordinary keyword record overwrites the five elements past the end. In `INITRE` this evidently overwrites the neighboring `KEYWRD` variable:
- every keyword reads back as eight NUL bytes;
- each record produces `FVS01 ERROR: INVALID KEYWORD WAS SPECIFIED`;
- the run ends with `STOP 20`.

**Original F77 BC and ON cannot process keyword files at `c2105365`.**
Both variants now read keywords and produce additional model output, so
their pristine-F77 suite comparisons intentionally differ. Upstream commit `08e833b2` (28 August 2025) widened
KEYRDR from 7 to 12 fields without changing the metric and BC copies.

Compiled readers at the audit and their current status:

| File | Status after M17a | Variants |
|---|---|---|
| `canada/bc/initre.f90` | All three buffers widened | BC |
| `metric/vbase/initre.f90` | All three buffers widened | ON |
| `metric/newmist/misin.f90` | All three buffers widened | BC |

The same defect was in pre-modernization `canada/bc/keyopn.f`, `metric/base/ksstag.f` and `metric/clim/clin.f`. The consolidation replaced those with the shared 12-element versions, so it no longer exists there. M05a also retires `metric/dbsqlite/dbsin.f90`; BC/ON now use the shared DBSIN with `KARD(12)`. Direct DBSIN tests exercise the real twelve-field KEYRDR.

Eleven uncompiled files had the same defect (in `archive/bgc/`, `metric/dfb/`, `metric/estb/`, `metric/ppbase/`, `metric/rd/` and `metric/wwpb/`). They were removed with the other unbuilt directories on 14 November 2026.

A pre-M05a scratch build with the then-four compiled files widened to 12 read the BC and ON keyword files correctly.

M12a's full-MISIN fixtures exercise 20 real twelve-field KEYRDR cases with
caller-buffer canaries and bounds checking. Outputs, threshold bits, NEWMOD
reset/enable and all 30 MISKEY slots match original F77 and the immediate
baseline after widening only their corresponding buffers. These controls
avoid the original undefined writes; they do not establish equivalence with
the overrunning calls.

**Buffer repair complete:** M17a supplies ON's separate interface repair.
A shared field-count constant remains a possible follow-up. MISTPRT and
DESIGN are shared; complete INITRE/MISIN merges still require their bounded
audits. DBSIN and the missing DBSTREESIN arguments are already handled under
M05a and M02a.

---

## What the regression tests show for BC and ON

The original BC/ON decks stop at keyword input. After M17a, the whole
original-reference suite reports 22/24 variants matching: both Canadian
variants now run farther and differ from that undefined original behavior.
The 22 U.S. variants match original F77 model outputs.

For M17a/M17b/M17d and M18a–M21a, all eleven BC generated files match the
immediate baseline at `62db12b5`; all five ON generated files match that
baseline with only its three INITRE buffer declarations widened. BC
StandStructure still fails later, while YSM-SkyRanch and ON Hardwood produce
summaries. Guarded twelve-field KEYRDR/DESIGN cases also match native F77
and the immediate baseline exactly. These are controlled comparisons, not
pristine-original Canadian simulation parity or fixes to the remaining
model defects.

R02 subsequently repairs the BC snag-call interface (section 42), allowing
StandStructure's projections to finish with its expression warnings and
`STOP 20`, and repairs ON's snag-volume trap (section 46). Those changes are
separate correctness repairs; the pristine-original comparison remains 22/24.
The 17 November focused pass then repairs sections 20, 30 and 31:
StandStructure completes without the expression-related STOP 20, and the
Canadian summary cycles and ON ordinary database rows are corrected.

An earlier, pre-M05a scratch build with bugs 5 and 2 fixed showed two further,
unexplained problems:

- **ON:** the `Hardwood` test runs to completion. Its starting stand values match `tests/FVSon/Hardwood.sum.save`, as do the post-treatment stand values in later rows. But from the second row on, the `.sum` file's year and growth columns hold wrong values, which points to a further summary-output problem.
- **BC:** both tests still end with exit status 127. `StandStructure` writes no output, and `YSM-SkyRanch` output stops right after the mistletoe keywords (`NEWSPRED`).

Those earlier discrepancies have not been fully traced. The current BC
comparison above supersedes that older input-stage observation. The ON
summary-stride and fresh-schema defects are recorded in sections 30–31
and were repaired later.

---

## 6. R9 Clark inverse-height power underflow

**Status:** R9HT repaired on 16 November 2026 in a separate correctness step
before O04. O02 reproduced the inherited SN stop; the follow-up identified
underflow in the inverse-height power. The historical fixed threshold was
not reinstated. R9DIB repaired on 7 December 2026 (FIX04).
**Demonstrated scope:** SN using the bundled native inventory record below.
**Potential wider scope:** variants selecting NVEL `r9clark.f90` (all current
variants except BC), when the relevant R9 equation path is used.

D11 found that the formerly selected `volume/r9clark_fvsMod.f90` guards the power term in `r9dib` and `r9ht`: when `(1.0-17.3/totht) < 0.005748` and `p > 14`, it sets `Y=0` instead of evaluating `(1.0-17.3/totht)**p`. Before this repair, selected NVEL evaluated that power directly at these two sites. Related guards exist elsewhere in NVEL; this is not evidence that the whole library lacks underflow handling. The pinned original NVEL `38548071` also evaluates these two powers directly.

The local workaround entered build selection in `a19c41b4` (4 March 2024); ON selected it in `d495d604` (26 June 2024). The lists returned to canonical NVEL in `08e833b2` (28 August 2025), before the pinned original F77 reference. The available history establishes that selection change, but does not explain whether these two guards were deliberately dropped, made unnecessary, or overlooked.

O02's larger inventory sweep reached a trap on `Stand_CN=3009010602`
(`Stand_ID=08030101310002`, inventory year 2014, 40 input tree records) in
`tests/FVSie/FVS_Data.db`, whose native variant is SN. A separate single-stand
deck reproduces it: read this Stand_CN from both FVS_StandInit and FVS_TreeInit,
request ten cycles and `FMIN/POTFIRE/FUELOUT/SNAGSUM/END`, then PROCESS/STOP.
The database records were not changed. With O01's Mac toolchain and default
trap flags, both pre-repair main `b344e862` / NVEL `a73e697e` and original main
`c2105365` / NVEL `38548071` terminate with `SIGILL` (process return code -4).
Symbolized backtraces locate `Y=(1.0-17.3/totHt)**p` in R9HT at current
`volume/NVEL/r9clark.f90:1285` and original `r9clark.f:1286`, through
R9CLARK, VOLINIT/VOLINITNVB, NATCRS and VOLS. All four partial output files
from the larger SN sweep match between original and current code after the
existing comparator's run-header and CaseID masks.

The follow-up captured `totHt=17.3999996`, `p=17.8098202`, and the original
single-precision base `0.00574713945`. A probe with underflow halting disabled
confirmed the IEEE underflow flag: the power is about `1.248068e-40`, below
`TINY(real)=1.17549435e-38`. Its subtraction does not change the bits of
`X=0.00484667020` in this case. The R8 outside-bark coefficients select this
exponent; the table and input records were left unchanged.

The repair checks the logarithm of the original real-valued base in double
precision, before evaluating the power. Positive powers below normal real
range use zero for the vanishing term; every normal-range result keeps the
original single-precision expression. This avoids both the demonstrated
trap and the old threshold's suppression of some representable values.
No floating-point trap flags were changed. The historical workaround remains
available with `git show 9bc35a16:volume/r9clark_fvsMod.f90`.

`tests/parity/check_nvel_repairs.py --component r9ht` checks 378 exact result
comparisons across three taper segments and both sides of the normal-range
boundary, including 117 cases where original F77 raises underflow. Only the
fixture's original oracle permits underflow; repaired calls halt on it.
The formerly failing stand and all nine populated SN inventory stands now
finish with exit code zero. All 24 standard-suite variants match the immediate
pre-repair baseline; the 22 U.S. variants still match pristine original F77,
with the existing BC/ON comparison limits retained. No masks were changed.

O10's direct VOLINITNVB cases (16 November 2026) also reached R9DIB's
unguarded power: a 9-inch, 12-foot SN tree with equation `811CLKE611` stops
with the same underflow trap in both the pre-change and current NVEL. Those
cases now use plausible diameter/height pairs.

**R9DIB, 7 December 2026 (FIX04).** Ordinary input reaches this stop. In a
sweep of all eastern species with trees 6, 13 and 30 inches thick, stands 5,
12 and 17 feet tall stopped for SN sweetgum (611) and elms (970, 971, 972 and
975), and for shagbark hickory (407) in CS, LS and NE. R9DIB now uses R9HT's
test for both powers that can underflow, and all 1,780 cases complete.
`check_nvel_repairs.py --component r9dib` compares 720 results with the original
F77, bit for bit. The original underflows in 100 of them. `SNFix04` covers the
stop.

---

## 7. Historical NC crown-mapping comment disagrees with its table

**Status:** closed 7 December 2026 without a code change. The table is right, and the old comment is gone. Recorded during C04 on 14 November 2026 as stale documentation, not a demonstrated numerical defect.
**Variant:** NC, species 12 (coast redwood).

The old `fire/nc/fmcrow.f90` comment says coast redwood maps to equation 3, but the twelfth `ISPMAP` value is 19. Original F77 `c2105365:fire/nc/fmcrow.f` has the same comment and value (lines 71–74). `fire/base/fmcroww.f90` identifies equation 3 as Douglas-fir and equation 19 as giant sequoia/coast redwood, which supports treating the old comment as stale rather than changing the table.

C04 preserves mapping **19**, along with every other KT/NC table entry, in shared `fire/base/fmcrow.f90`. Its comment makes the historical discrepancy explicit. Direct original/current/candidate tests exercise every species with the actual crown equations. No numerical correction is proposed or applied. Revisit the equation assignment only if a separate scientific review supplies evidence that the table itself is wrong.

---

## 8. Deferred ESADDT investigation: locals on short-option/error paths

**Status:** repaired 7 December 2026 (FIX04). `IPYR` now always uses the first
parameter, or 0 without one, and `IKEEP` starts at 0 for each request. A
non-numeric first line in the `.es2` file is treated as a failed request instead
of stopping the run. An ordinary deck reaches the `IKEEP` defect: if the external
program writes no `.es2` file, ESADDT creates an empty one and then kept or
deleted it by chance. It is now deleted. No keyword schedules fewer than two
parameters. `check_bug_repairs.py` covers both cases. Found by source review
during C10 on 14 November 2026.
**Potential scope:** every ESADDT consumer; all current variants select the shared implementation after C10.

`estb/esaddt.f90` assigns `IPYR` only when `IABS(NP) >= 2`, but otherwise defaults `IMETH` to 1 and can reach the export that writes `IPYR`. Determine whether OPGET can return fewer than two parameters for a valid ADDTREES request before treating this as a demonstrated input-path bug.

`IKEEP` is assigned by the `.es2` READ, but a blank external command, an open/write failure, or end-of-file can branch to label 101 and then reach `IF (IKEEP .NE. 1)` at label 202 without that READ succeeding. The subsequent CLOSE can also target a unit that was not successfully opened. No initialization or error-path guard was added during consolidation.

Both patterns are already present in original F77 `c2105365:estb/esaddt.f` (IPYR assignment/use around lines 58–59/129; IKEEP READ/cleanup around 184/190–194) and its STRP twin. C10's tests cover configured two-parameter exports, successful local regeneration responses, no pending requests and the unsupported-method branch. They do not establish safe error recovery. The executable body was preserved after resolving the species-index parameter.

Later work should trace OPGET's parameter-count contract and the unit/IKEEP lifecycle, reproduce a reachable case, and measure the effect before selecting defaults or cleanup changes. Keep any correction separate from original-F77 parity work. Bug 3's species-bin defects were repaired in FIX05.

---

## 9. FIA cut-list and after-treatment writers orphan prepared statements

**Status:** reproduced on 14 November 2026 in original F77 `c2105365`, immediate baseline `fb27261e`, and the C13–C18 candidate. Repaired 17 November 2026 in the focused correctness pass. This is a resource-lifecycle defect; no scientific-output change or full-engine memory-growth measurement is claimed.
**Scope:** all 24 variants select these SQLite writers; both FIA reports must be active for the consecutive-writer reproduction.

**Repair:** each writer finalizes its INSERT before COMMIT and return, so
the next writer cannot orphan it. A direct three-pair empty-report case now
closes cleanly; the same case fails with `SQLITE_BUSY` before the repair.
The description below records the former leak. Transaction failure handling
in section 66 remains separate.

`vbase/cuts.f90` calls `DBS_FIAVBC_CUTLST` followed by `DBS_FIAVBC_ATRTLS`. Both writers prepare an INSERT statement, reset it after each row, and return after COMMIT without finalizing it. `fsql3_prepare_` in `dbsqlite/fvsqlite3.c` overwrites the single `stmtset[dbnum]` pointer. Preparing the after-treatment INSERT therefore loses the pointer to the cut-list statement. `DBSCLOSE` finalizes only the currently tracked statement; that cannot release the orphan. The close wrapper also clears its database slot even if `sqlite3_close` fails.

The controlled IE fixture calls the actual writers in this order with real repository SQLite and an already established CaseID. It supplies case-number/error-reporting context only. SQLite reports **two** outstanding statements after the pair, **one** after normal `fsql3_finalize`, and `SQLITE_BUSY` (5) from direct close attempts at both points. All three source states produce these same observations. The test finalizes the orphan through separate harness teardown so it can release its test database; no model source is repaired. Single-writer retention alone is not the demonstrated defect, because the existing close routine can finalize the last tracked statement.

To reproduce, call both writers on one open output database with both reports enabled and an established CaseID. Count statements with `sqlite3_next_stmt`, finalize the tracked statement through `fsql3_finalize`, count again, and try closing the connection. The original writer sequence and C wrapper already contain the leak; the binding helper preserves it. Later work should measure repeated-report resource growth and review statement ownership across prepare/finalize/close before choosing a fix. Do not combine that correction with F77-preserving cleanup.

---

## 10. Corrected: restart files differed from original F77 after `b5657da3`

**Status:** found and corrected 14 November 2026. Introduced by the consolidation, not inherited. No listing, summary, tree list or database output was affected.
**Variants:** the 17 US variants that use the partial establishment model (all except AK, CI, EM, IE and KT), and by the same change BC and ON.

Original F77 has two versions of `ESFLTR`. `estb/esfltr.f` (AK, CI, EM, IE, KT) tallies `TPAAINV`, the inventory trees per acre on each plot. `strp/esfltr.f` (every other variant) is otherwise the same routine but never touches `TPAAINV`. Commit `b5657da3` removed the `strp` copy and pointed all variants at the `estb` one, so the other 19 variants began computing `TPAAINV`.

`TPAAINV` is read in only one place, `ak/estab.f90`, so no result changed. But `pg/putstd.f90` saves it in restart files, where it showed up as eleven reals per stand (one per inventory plot of the test stands) that are all zero in original F77.

**Fix:** `estb/esfltr.f90` now tallies `TPAAINV` only for AK, CI, EM, IE and KT, through a compile-time test on `VARIANTCD`. Restart files of all variants match original F77 again, apart from the two original defects below. The test exists only to keep that match; whether every variant should tally `TPAAINV` is a separate, model-changing question.

---

## 11. TT takes its geographic location code from a table that is never filled

**Status:** found 14 November 2026 while tracing restart files. Present in original F77 (`c2105365:tt/forkod.f`, lines 35 and 88). Repaired 16 November 2026 as part of prerequisite R01 in `OPTIMIZATION_TASKS.md`.
**Variant:** TT.

`tt/forkod.f90` declared `KFOR(4)` but gave it no values, then executed `IGL = KFOR(IFOR)` whenever a valid forest code was used. Every other variant's `FORKOD` fills `KFOR` with a DATA statement. `IGL` therefore held whatever was in memory: for example 1798184300 in one build of the original code and 1806851564 in another build of the same code.

TT never reads `IGL`, so results were unaffected. Since consolidation, TT compiles shared DGF and REGENT files that read `IGL`, but only in WS's DGF and BC's REGENT branches. The value is saved in restart files (the 25th integer of each stand's record), which is why TT restart files never matched between builds.

**Repair:** `data KFOR/4*1/` keeps the value `GRINIT` assigns (`IGL = 1`), as UT's FORKOD does. In the suite's TT restart file, only the five stands' `IGL` words changed: 20 bytes, from 1861606772 to 1. All other TT outputs match the immediate baseline. Original F77 still stores an undefined value, so `tests/parity/check_suite.py` keeps the TT exception for comparisons with it. The exception now requires the working tree to store 1, which makes the comparison stricter than before.

---

## 12. Decay codes read from tree files are set from the previous record's history code

**Status:** found 14 November 2026 while tracing restart files. Present in original F77 (`c2105365:base/intree.f`). **Repaired by R03 (R03a) on 17 November 2026; see below.**
**Variants:** all, for stands whose tree records come from a tree file rather than a database.

`base/intree.f90` calls `DBSTREESIN` for each tree record and then corrects the decay code (lines 141–146): dead trees (`ITH` above 5) without a valid code get 3, live trees get 0. When trees come from a database, `DBSTREESIN` has just read `ITH`, so this works. When they come from a tree file, the record is not read until line 170, after the correction. The correction therefore uses `ITH` from the *previous* record, and for the first record `ITH` has no value at all.

The effects:
- a tree that follows a dead tree in the file gets decay code 3, and a dead tree gets 0 unless the tree before it is also dead;
- the first tree's code is undefined. With the same IE executable and the same input (`iet01.key` stopped in 2040), six runs gave the first tree, and the eight records later split from it, code 0 four times and code 3 twice.

`ie/vols.f90` resets the code to 0 for live trees at the point where it uses it, and the regression outputs are identical between runs, so the visible effect appears limited to dead trees' codes. That has not been measured. The codes are saved in restart files; `check_suite.py` accepts a 0-versus-3 difference in a single integer there for this reason.

The metric copy `metric/base/intree.f90` has no such correction at all (see bug 2).

**Repair (R03a):** the correction now follows the read from either source, so it uses the record's own history code. A tree-file record starts from decay code 0, since that format has no decay-code field, instead of a code left at the same array position by an earlier record. Metric variants are unchanged.

Temporary builds print every record's history and final decay code. Before the repair, IE `iet01` and KT `ktt01`, each reading its tree file in four stands, gave 8 live tree records code 3 and 8 dead ones code 0, and the first record's code followed integer initialization 0 or 7. After it, dead trees have 3, live trees 0, and both initializations agree. Database input (`ie.key`) is unchanged. In the full suite only the 22 U.S. restart files change: 1,215 single decay codes of live trees go from 3 to 0. Every other output matches the preceding stage.

`check_suite.py` still compares with the unrepaired original, which stores those 3s, so its symmetric 0/3 allowance is now one-sided: the original may store 3 where the working tree stores 0, and nothing else is accepted.

---

## 13. BMIN uses dummy arguments belonging to a different ENTRY

**Status:** confirmed by source inspection on 14 November 2026; present in original F77 `c2105365:base/exbm.f`. The runtime failure was reproduced and repaired during Phase 9 closure.
**Variants:** all 24 select `base/exbm.f90`; the unsupported pine-beetle keyword path calls BMIN when keyword echo is enabled.

`BMIN(LKECHO)` writes using `JOPPRT` and `IRECNT`, which are dummy arguments of `BMPPIN(IREAD,IRECNT,JOPPRT)`, not BMIN. They are undefined when BMIN is called. Its format also expects an A8 field before I6, while the supplied values are `IRECNT,NOBM`. Source inspection of the pinned F77 and current stub confirms both defects; no integrated failure or numerical effect is claimed.

The proposed BMPPIN deletion would turn the two arguments into uninitialized local integers and change this already-invalid diagnostic path. BMPPIN and its declarations were retained during cleanup. A later, separate fix should obtain the correct output unit and record count explicitly and align the format with the argument list, with an unsupported-keyword fixture against a deliberately corrected reference.

**Repair, 4 December 2026.** INITRE passes `JOSTND` and `IRECNT` to BMIN.
BMIN and BMPPIN write the message and record number in the order the
format expects. All callers use `EXBM_MOD`. Inserting `BMIN` before `PROCESS`
in the IE, BC and ON stub decks reproduced a segmentation fault with
keyword echo enabled before the repair. All three now issue FVS11 and
return exit status 30. `NOECHO` suppresses the record line and retains
FVS11 and the same exit status.

---

## 14. Fuel-model failsafe leaves the dominant-model result at -1

**Status:** reproduced at block level on 14 November 2026 in original F77 `c2105365:fire/base/fmdyn.f` and extracted `fire/base/fmmodsel.f90`. Reachability from valid full-model inputs and model-output impact have not been demonstrated. Repaired 7 December 2026 (FIX04): the failsafe also sets `FMD = 8`. `check_bug_repairs.py` covers static and dynamic models.
**Variants:** all 24 select FMDYN; the same tail is used by FMSHRUB for CA, NC, OC and WS.

The failsafe sets `FMOD(1)=8`, its weight to 1 and the warning flag when no dominant model is available, but leaves the return value `FMD=-1`. The later static-model branch then overwrites `FMOD(1)` with that -1. The same statements occur in the original FMDYN and FMSHRUB copies.

A temporary fixture compiled the original F77 tail without changing its statements and compared it with FMMODSEL. Fourteen cases, including ordinary weights, truncation, the 1e-6 threshold and zero weights in both dynamic/static modes, matched exactly. With all weights zero, both return FMD=-1; FMOD(1) is 8 in dynamic mode and -1 in static mode, with one warning request. This isolates the fallback behavior and does not establish a reachable valid-input simulation failure.

A later investigation should reproduce the fallback from a full model run before assigning impact. Any correction should set the dominant result consistently with the intended fallback and be verified separately from F77-preserving consolidation.

---

## 15. DGDRIV tripling limits use the parent record instead of the triple

**Variants:** CI and UT (test and assignment); EM and IE (test)
**Location:** the `ITRIPU`/`ITRIPL` growth-limit blocks in `vbase/dgdriv.f90`

The original `c2105365` copies already have these indices. CI (species 17,
19) and UT (17–19, 22) calculate `GDIF = DG(I)-WKI` and write `DG(I)` after
calculating a triple's growth. EM (11, 13–16, 19) and IE (19, 22) also test
`DG(I)` but write the triple. CR, from which these blocks were copied, tests
and writes the triple itself. Consequently the documented one-third limit
can be bypassed: with `WKI=1`, parent `DG(I)=1` and triple growth 2, the test
is `0 > 0.33` and the triple remains 2 rather than being limited to 1.33.
This is a source-level/synthetic confirmation, not a measured regression-suite
impact. L05 preserved all original indices.

**Repaired 7 December 2026 (FIX05).** All five variants test and limit the
triple itself, as CR did. The new decks `CIFix05`, `EMFix05`, `IEFix05` and
`UTFix05` grow cottonwoods whose measured growth varies widely. Cubic volume
after 30 years falls by 0.1 to 0.2 percent in CI, EM and IE and does not change
in UT. No earlier deck changes.

---

## 16. WC/PN DGDRIV overwrites the bounds on a dubbed diameter increment

**Variants:** WC, PN
**Location:** missing-increment branch after label 215 in `vbase/dgdriv.f90`

The original WC routine, also used by PN, first computes an unscaled increment,
limits it to inside-bark DBH and calls `DGBND`. It then overwrites `DG(I)` with
`SQRT(D*D+EXP((WK2(I)+OLDRN(I)))*SCALE)-D`, without applying either bound again.
The same sequence is present in `c2105365:wc/dgdriv.f`. For example, `D=10`,
`EXP(WK2+OLDRN)=100`, `SCALE=4` gives an initial increment of about 4.14 but
an overwrite of about 12.36, exceeding even `D`. This confirms a possible
bound violation synthetically; its footprint in real stands is unmeasured.
L05 preserved the overwrite.

**Repaired 7 December 2026 (FIX05).** The scaled increment is calculated first
and then bounded (D6), as in the other variants. In the second stand of
`WCFix05`, a 3-inch Douglas-fir with a 20-year measurement period was listed
with 5.36 inches of growth and now has 2.68, its diameter inside bark. The
projections of that stand in WC and PN do not change.

---

## 17. BC DGDRIV can read LTEM before assigning it

**Variant:** BC
**Location:** calibration label 193 in `vbase/dgdriv.f90`

`LTEM(ISPC)` is set only after the empirical-Bayes correction, but the
insufficient-sample path reaches label 193 without that assignment and reads
it to set `CTEM(IREFI)`. This path and the automatic local declaration are
present in `c2105365:canada/bc/dgdriv.f`. `CTEM` is never subsequently read,
so no scientific-output impact has been demonstrated. BC's supplied test
stops at keyword input (bug 5). L05 retains the assignments and read; a
separate cleanup should initialize the flag before all paths to its use,
or establish that the unused marker can be removed.

**Repaired 7 December 2026 (FIX08).** The unused `LTEM` and `CTEM` markers are gone. BC's limit on `COR` is unchanged.

---

## 18. OC/OP DGDRIV prints an unassigned ORGANON status flag

**Variants:** OC, OP
**Location:** ORGANON error diagnostic, FORMAT 125, in `vbase/dgdriv.f90`

When `IERROR=1` and debugging is enabled, the routine prints local logical
`STATUS`, which is neither assigned nor passed to `EXECUTE`. Both original
`c2105365` routines have the same declaration and read. This is a diagnostic
reliability defect; no model-output effect has been established. L05 retains
it. A separate change should identify the intended status value or remove
that diagnostic field, with an ORGANON error-path test.

**Repaired 7 December 2026 (FIX08).** The line no longer prints `STATUS`.

---

## 19. KT CRATET conditionally reads unassigned or stale local values

**Variant:** KT
**Location:** KT height-dubbing branches in `vbase/cratet.f90`
**Status:** confirmed by source tracing in current code and original F77
`c2105365:kt/cratet.f`. **IERRCK was repaired by R03 (R03b) on 17 November
2026, and the XN diagnostic by FIX08.**

`IERRCK` is assigned only the value 1 when `STEP1 <= 0`, but is read in the
small-tree fallback test when the discriminant is positive as well. There
is no initial assignment or reset, so that read can use an undefined value
or a value retained from an earlier record/species. Fortran does not require
short-circuit evaluation of the surrounding `.or.`/`.and.` expressions.
The intended lifetime of this flag needs to be established before changing it.

`XN` is assigned only after the `K1 < 3`/`NOHTDREG` bypass, but the live-tree
dubbing diagnostic prints it on the default-equation path too. With debugging
enabled, a first insufficient-sample/default species can therefore print an
undefined value; later species can print a preceding species' sample count.
This second read affects diagnostics; no model-value impact is claimed for it.

L06 preserves both conditional assignments and reads, along with the original
pre-DBCHK initialization of `RAD` and `SOLN`.

**Repair (R03b):** `STEP1` depends only on the species' regression and SMA,
so IERRCK means "this species' equations have no common solution". Both KT
dubbing sites now set it to 0 before testing the discriminant. All 24 suites
match the preceding stage; ktt01's two regression species both have a
negative discriminant. A modified ktt01 tree file refits LP heights to a
positive discriminant (SOLN 0.33, SMDBH 2.42) and adds a 1.5-inch LP tree
without a height, after DF sets IERRCK. Before the repair that tree took DF's
flag and the linear small-tree height, 15.735 ft; afterwards it gets the
regression height, 19.882 ft. Within each build that deck's results do not
depend on initializing integers to 0 or 1, because DF sets the flag first.
With no common solution, SOLN still keeps the
preceding species' value or its initial 0; that defined carry-over is unchanged.

**Remaining suggested fix:** provide a defined count for the XN diagnostic.

**The XN part was repaired on 7 December 2026 (FIX08).** `XN` is set for every species
before the default-equation test.

---

## 20. BC and ON cannot evaluate an expression that contains a number

**Variants:** BC, ON
**Location:** `MXCNST` in `base/evldx.f90` (before the M01a merge,
`metric/base/evldx.f90:55`)
**Status:** reproduced by a direct call on 14 November 2026; present in
`c2105365:metric/base/evldx.f`. Repaired 17 November 2026 in the focused
correctness pass; M01a had kept the limit for BC and ON.

**Repair:** all variants accept exactly the constant codes 1001 through
`MAXPRM+1000`, using OPCOM's declared PARMS extent rather than the obsolete
metric limit. Direct real-loader checks cover all 7,999 indices and reject
the next instruction. Before repair BC/ON fail at index 6000; IE is a
passing control. Unit conversions and the other section-21 limits are unchanged.

Numbers in `IF` and `COMPUTE` expressions are stored from the top of `PARMS`
downward and loaded with instruction code 1000 plus the index. Upstream
commit `86463e16` (20 April 2025) raised `MAXPRM` from 5999 to 7999 and
changed the test in `base/evldx.f` from `INSTR.LT.7000` to `INSTR.LT.9000`.
The metric copy kept 7000. The first 2,000 constants of a run get codes
7000–8999, which BC and ON reject with return code 2.

A driver linked with the BC objects compiled `YEAR GE 5` to codes
`101 8999 7` and `ALGEVL` returned 2, which `EVMON` reports as `FVS21 ERROR:
AN EXPRESSION WAS INCORRECTLY COMPUTED; ANSWER IS IGNORED`. The same objects
with the imperial routine of that date (`3b15e43a:base/evldx.f90`) returned 0
and true. The BC and ON decks stop earlier, at keyword input (bug 5), so no
test shows this.

**Suggested fix:** remove `MXCNST` and test against 9000 (or `MAXPRM`+1000)
in every variant.

---

## 21. Metric EVLDX applies the wrong factor to several values

**Variants:** BC, ON
**Location:** unit-code tables (`IUTST1`–`IUTST4`) and in-place conversions
in `base/evldx.f90` (before the M01a merge, `metric/base/evldx.f90`)
**Status:** confirmed by source tracing against `base/algkey.f90` and the
routines that set each value; all present in `c2105365`. Repaired by FIX06.

BC and ON convert results by position in fixed tables. Some positions hold
a different kind of value from the one the factor suits:

| Value | Factor applied | Stored value |
|---|---|---|
| `LAT` (137) | ÷ `ACRtoHA` | Latitude, degrees |
| `BHTWTBA` (119) | ÷ `ACRtoHA` | Height, feet |
| `BSCUFT` (120) | ÷ `ACRtoHA` | Cubic feet per acre |
| `AMERBIO` (224) | ÷ `ACRtoHA` | Tons per acre; no other biomass or carbon variable is converted |
| `CROWNIDX` (422) | × `FTtoM` | Wind speed, miles per hour; the fire report uses `MItoKM` |
| `DBHDIST(a,7)` | × `INtoCM` | Total of the attribute (trees or volume per acre), not a diameter |
| `SNAGS(1,…)`, `SNAGS(2,…)` | × `FT3pACRtoM3pHA` | Trees and basal area per acre |
| `ACORNS(1,…)` | × `LBtoKG` ÷ `ACRtoHA` | Number per acre, not pounds |

Paired variables are also treated differently before and after thinning:
`BCCF`, `BSDIMAX`, `BSDI`, `BRDEN` and `BRDEN2` are divided by `ACRtoHA`,
while `ACCF`, `DCCF`, `ASDIMAX`, `ASDI`, `ARDEN` and `ARDEN2` are not.

Variables added after the tables were written are returned in imperial
units: `MAI` (145), `BDBHWTBA` (147), `BSDI2` (150), `BGMD` (159),
`ADBHWTBA` (216), `ASDI2` (218), `AHTWTBA` (219), `ASCUFT` (220), `RSCUFT`
(221), `AGMD` (238), `CRBASEHT` (426) and the stratum heights (440–443).

**Suggested fix:** correct the unit codes in the tables, extend the tables to
the newer variables, give `DBHDIST`, `SNAGS` and `ACORNS` a factor per
attribute, and decide the unit of each density index once for both the
before- and after-thinning forms.

**Repaired 7 December 2026 (FIX06)** as D4 proposes. Every value in the table and
lists above now has the right unit. Stand density index is per hectare before and
after thinning, and CCF and relative density are not converted, also in SPMCDBH.
Three related cases were corrected too:

- `TORCHIDX` is in km/h, like `CROWNIDX`. The value -1, which means that there is
  no index or crown base, is no longer converted.
- ON's board-foot variables (`BBDFT`, `ABDFT`, `RBDFT`, SPMCDBH 4, SUMSTAT 6 and
  10) hold merchantable cubic volume and were returned per acre in cubic feet.
  They now match the summary. BC has no board feet.
- `AMERBIO` is not converted. BC and ON do not calculate biomass or carbon.

In `ONFix06`, before- and after-thinning values agree in cycles without a thinning.
Keyword files that allowed for the old units need new thresholds.

---

## 22. Introduced by the free-form conversion: split FORMAT text prints a stray apostrophe in BC and ON

**Variants:** BC, ON
**Status:** found 15 November 2026 during the M05 and M07 audits and
reproduced with a two-line test program. Not in `c2105365`; introduced when
the files were converted to free form. M05a and M07a remove the first two
files below, restoring six FORMATs to their original F77 text. Direct
DBSIN/FMDOUT comparisons confirm the exercised messages. The other thirteen
FORMATs were left for SP19. The full regression decks cannot reach these
messages because BC/ON stop at keyword input (bug 5).

**Repaired in SP19 on 19 November 2026:** the remaining 14 breaks in 13
FORMATs end their first line with `',&`, as the suggested fix describes. The
ON MORTS FORMAT 351 now lives in `vbase/morts.f90`, and the CLIN message is
`clim/base/clin.f90` FORMAT 9106 (originally `metric/clim/clin.f` 106).
`tests/parity/check_canadian_repairs.py` tokenizes each repaired FORMAT into
text and edit descriptors, merges adjacent text, and requires the sequence
to equal the original F77 FORMAT at `c2105365`; all 13 match, all 13
pre-repair versions differ, and no quote-joined split remains in any
selected source. The U.S. CLIN branch and every other FORMAT are unchanged.

At the audit baseline, nineteen FORMAT statements split a text item
across two lines with no comma between the halves:

```fortran
 1120     FORMAT ('********  ERROR: ',A,' CAN NOT PREFORM'
     &      ' SUBSTITUTIONS IN SQL COMMAND: ',A)
```

gfortran reads that as two text items with a missing comma (a legacy
extension) and prints them one after the other. The conversion wrote the
break as `'&` followed by `&'`. In free form that joins the two quotes into
`''`, which is one apostrophe inside a single text item. The original prints
`CAN NOT PREFORM SUBSTITUTIONS`; the converted file prints
`CAN NOT PREFORM' SUBSTITUTIONS`.

| File | Formats |
|---|---|
| `metric/dbsqlite/dbsin.f90` (retired M05a; corrected) | 1120, 2710, 2810 |
| `metric/fire/base/fmdout.f90` (retired M07a; corrected) | 702, 802, 902 |
| `metric/fire/base/fmin.f90` | 5610 |
| `fire/base/fmsrecord_mod.f90` (moved by M09a; retained) | 201 (formerly metric FMSOUT 200) |
| `metric/fire/vbase/fmfout.f90` | 318 |
| `metric/fire/vbase/fmpofl.f90` | 132 |
| `metric/newmist/misprt.f90` | 905 |
| `canada/bc/becset.f90` | 31, 34, 41 (two breaks), 61, 71 |
| `canada/bc/sitset.f90` | 57 |
| `canada/on/morts.f90` | 351 |
| `clim/base/clin.f90` | 9106, the BC/ON branch only |

The audit searched every Fortran file for a line ending in `'&` followed by
a line starting with `&'` and found these sites and no others. Wherever the
imperial twin has the same message, it has the comma.

**Suggested fix:** end the first line with `',&`. Text items separated by a
comma print exactly as the original did. Retiring a metric copy in favour of
the imperial file (M05a, M07a) removes its sites as well.

---

## 23. Metric STATS converts the percent sampling error and leaves the error in units unconverted

**Variants:** BC, ON
**Location:** `base/stats.f90`, the metric trees, cubic-volume and basal-area
blocks
**Status:** found 15 November 2026 during the M04 audit by reading the
source; present in `c2105365:metric/base/stats.f`. Repaired by FIX06.

The last two columns of the sample-point table are the sampling error in
percent (`SEP`) and in units (`SEU`). The metric copy multiplies or divides
`SEP` by the unit factor (`ACRtoHA`, `FT3pACRtoM3pHA`, `FT2pACRtoM2pHA`) and
writes `SEU` as computed, per acre. A percentage has no unit to convert, so
both columns are wrong, in the printed table and in the `FVS_Stats_Stand`
rows.

Two smaller points in the same routine:

- The species table prints the `BFV` total as net merchantable cubic metres,
  but the value sent to the database column `BoardM` is multiplied by zero.
  For ON, where `BFV` holds merchantable volume, the report and the database
  disagree.
- STATS passes `LABELS(I)` and `IDIST(1,I)` to `DBSSTATS` for
  every species row, with `I` up to the number of species present. The arrays
  have six entries after M04a (the former metric copy had four). `DBSSTATS`
  does not read them for species rows, so nothing visible follows, but a bounds-checked
  build would stop on a stand with more than six species.

**Suggested fix:** apply the factor to `SEU` and not to `SEP`; decide whether
`BoardM` should carry the merchantable volume the report shows; pass a fixed
element for the unused arguments.

**Repaired 7 December 2026 (FIX06)** with the suggested fix, and `BoardM` carries
the merchantable volume (D4). In `ONFix06`, the sampling error of 691 trees per
hectare was printed as 67.7 percent and 76.6 trees. It is 27.4 percent and 189.4
trees, which matches the confidence limits.

---

## 24. BC and ON do not produce the all-fuels report that FUELOUT requests

**Variants:** BC, ON
**Location:** the metric branch in `fire/base/fmdout.f90` with
`fire/base/fmfuelreq_mod.f90`, called by option 15 in both FMIN readers.
**Status:** found 15 November 2026 during the M07 audit by reading the
source; present in `c2105365`. M07a preserves this rule in the
shared routine; direct drivers exercise it, while Canadian integrated
simulation acceptance remains limited by bug 5. M08d/M08e subsequently
extract the DWDCVOUT/FUELOUT requests without changing these contracts.
**Repaired 7 December 2026 (FIX02).** As in USFS `5d725206`, the report-year
variables are gone from every variant. A DATABASE keyword alone now fills its
fire table; the printed report needs its FMIN keyword. `BCFire` and `ONFocused`
print the report. `IEFireTables` covers tables without printed reports and
matches the official tables. One difference from the official code: text for a
report that nobody requested is not written to the scratch file.

The metric branch of FMDOUT decides whether to produce each report from the
begin variable alone: the report is skipped when it is greater than zero.

```fortran
LPRINT = .true.
if (IFLALB .gt.0) LPRINT = .false.
```

The metric FMIN sets the down-wood variables to −1 for `DWDVLOUT` and
`DWDCVOUT`, which this test accepts. For `FUELOUT` it sets `IFLALB = IY(1)`,
the inventory year, as the imperial FMIN does for a begin-and-end-year test.
With any inventory year above zero the test fails in every cycle, so neither
the printed all-fuels report nor the `DBSFUELS` rows are written, although
the keyword echo says `THE ALL FUELS REPORT WILL BE PRINTED`. The report
appears only if `FUELOUT` is read while the inventory year is still zero.

The imperial FMDOUT tests `IYR` against `IFLALB` and `IFLALE`, and its FMIN
sets all three reports' variables to the inventory year and that year plus
999.

**Suggested fix:** use the imperial year-window test in FMDOUT and the
imperial settings in the metric FMIN for all three reports. M07a deliberately
retains the old rule. M08 confirms DWDVLOUT's paired flag contract; it is an
audit, not the model correction. Correct the producer and consumer together
in separate model-fix work. Changing either alone turns the down-wood reports
off or leaves the all-fuels report off.

---

## 25. The metric burn-conditions report rejects the begin year that BURNREPT sets

**Variants:** BC, ON.
**Location:** the metric branch in `fire/vbase/fmburnreport_mod.f90`, called
by `metric/fire/vbase/fmfout.f90`, with option 4 in `metric/fire/base/fmin.f90`.
**Status:** confirmed during M10 by source tracing and block checks in
current code and `c2105365:metric/fire/vbase/fmfout.f` /
`c2105365:metric/fire/base/fmin.f`. M10a preserved it in the helper.
**Repaired 7 December 2026 (FIX02)** with bug 24.

BURNREPT assigns `IFMBRB = IY(1)` and `IFMBRE = IY(1)+999`. The metric
FMFOUT section executes only when `IFMBRB < 0` and `IFIRE >= 0`, ignoring
the end year. An inventory year of zero or a positive calendar year
therefore suppresses both DBSFMBURN and the burn-conditions text, despite
the keyword echo promising the report. The imperial section accepts the
current year within the requested window. This is analogous to bug 24,
but affects a different report and uses a strict negative-flag test.

Thirty-six block cases per copy cover begin flags -1/0/2020, IFIRE -1/0/1,
FMD zero/nonzero and database-only/text output. Each copy matches its F77
section; the metric cases with begin 0 or 2020 produce no report. These
checks supply report inputs directly and do not demonstrate full-engine
reachability beyond the existing keyword-input blocker.

**Suggested fix:** adopt a consistent begin/end-year contract in the input
handler and consumer, with explicit zero-year and out-of-window cases.
Keep that result-changing correction separate from M10a's shared section.

---

## 26. Metric potential-fire database conditions use the moderate flag for both rows

**Variants:** BC, ON.
**Location:** `fire/vbase/fmpotcond_mod.f90`, called by the metric FMPOFL.
**Status:** confirmed during M11 in current code and
`c2105365:metric/fire/vbase/fmpofl.f`. Repaired 7 December 2026 (FIX03): each
row tests its own flag. With a severe-only POTFMOIS (`BCFix03`), the severe row
of FVS_PotFire_Cond_Metric gave the default 4, 4, 5 and 10 percent for the first
four fuel classes. It now gives the requested 3, 4, 5 and 6, as the printed
report does. `ONFix03` covers a moderate-only override.

The preceding FMOIS loop leaves IDPL equal to 2. Before M11a, the subsequent
IDPM=1,2 database loop tested `PRESVL(IDPL,1)` but copied moisture from
`PRESVL(IDPM,2:8)`. The shared helper retains this by setting IPRES to the
incoming IDPL in the metric branch. Both rows are controlled by the moderate
override flag. A severe-only override is ignored; a moderate-only override
also makes the severe row use its inactive PRESVL values. The fire
calculation and text condition rows test their respective scenario flags,
so the database can disagree with both. The imperial database loop correctly
tests IDPM.

Block drivers with the exact original/current loops match all eight records
from the four override-flag combinations. They set the documented incoming
IDPL=2 and supply distinguishable FMMOIS defaults and PRESVL rows, isolating
the flag-selection error without running the fire model.

**Suggested fix:** test `PRESVL(IDPM,1)` in this loop and verify both
asymmetric override cases against the text and calculation inputs. Preserve
the old selection during M11a; apply this correction separately.

---

## 27. BC mistletoe diameter classes are non-monotonic

**Variant:** BC; ON selects the mistletoe stub and is unaffected.
**Location:** the metric class-index branch in `mistoe/misclass_mod.f90`,
called by `metric/newmist/misprt.f90` after M13a.
**Status:** reproduced during M13 in current code and
`c2105365:metric/newmist/misprt.f`. Repaired by FIX06.

The routine converts DBH to integer centimetres and computes:

```fortran
IVAL = IFIX(DBH(ITREE)*INtoCM)
IDBH = IVAL / 5 + MOD(IVAL,5)
IDBH = MAX(1,MIN(20,IDBH))
```

The remainder adds zero through four classes instead of locating a tree in
one five-centimetre interval. Diameters 3.25, 4.25 and 5.25 cm go to classes
3, 4 and 1, respectively; 10.25 cm goes to class 2 and 45.25 cm to class 9.
These disagree with the printed five-centimetre headings. Counts, infection,
mortality and DMR/DMI contributions are assigned to the wrong columns in
the size summary and species/size detail, including database size summaries.
The imperial remainder modulo 2 does not generalize to modulo 5.

One hundred non-boundary diameters give identical original/current indices
and reproduce the decreasing classes. The tests isolate classification;
no integrated BC stand-output footprint has been measured. The subsequent
1–20 clamp and summary folding of classes 11–20 do not correct the problem.

**Suggested fix:** define the exact interval endpoints and use monotonic
five-centimetre binning, testing every boundary and both summary/detail
tables. Keep the existing formula during M13a's structural extraction.

**Repaired 7 December 2026 (FIX06).** The classes are 0-5 cm, 5-10 cm and so on,
with the lower limit included. A tolerance of 0.001 cm keeps a tree entered as
5.0 cm in the second class, because the conversion to inches and back loses two
parts in a million. `BCFix06` has trees at every limit from 5 to 50 cm.

---

## 28. BC biocontrol keywords have diagnostic and dispatch defects

**Variant:** BC.
**Location:** DMBCI/DMBCA handlers in `metric/newmist/misin.f90`, with
`canada/newmist/dmcycl.f90` as the application consumer.
**Status:** found during M12. All three defects are present in
`c2105365:metric/newmist/misin.f`; DMCYCL's original consumer also selects
activity 2010. M12a repairs BC's separate field-width defect (bug 5)
and preserves these biocontrol handlers.

**Repaired in SP19 on 19 November 2026:** the DMBCI echo passes `ISPL`, DMBCA
schedules activity 2010, and DMBCA sets `IPRMPT = 0`. The last follows the
reader's own contract: MISIN rejects every record with a nonzero KODE,
PARMS records included, so a DMBCA record never carries PARMS; accepting
them as FMIN does would be a new feature. The new `tests/FVSbc/BCBiocontrol`
deck defines agent 1 for PL and applies it in 2024. Before the repair it
stops with `Fortran runtime error: Expected INTEGER for item 4`; afterwards
the echo reads `Host species: PL (CODE= 7)` and the activity summary shows the
application DONE IN 2024, so DMCYCL found it. That summary labels the
activity `BASE *UNKNOWN`, because the activity-name table has no entry for
code 2010; the label is cosmetic and left unchanged.

- DMBCI's unconditional WRITE supplies keyword, agent index, species text
  and REAL mortality values. FORMAT 2902 also expects an integer species
  code between the text and the mortality values, but ISPL is missing from
  the argument list. Executing the extracted original/current WRITE and
  FORMAT with defined agent data makes GNU Fortran stop with an
  INTEGER/REAL type error. Valid agent definition therefore cannot finish
  that echo, even when keyword-buffer overflow is bypassed.
- DMBCA sets `IKD = 2004` and passes it to OPNEW/OPNEWC. DMCYCL searches
  for activity 2010; 2004 belongs to MISTHMOD, whose MISHGF consumer expects
  a species plus six growth modifiers rather than three application values.
  This producer/consumer mismatch is source-confirmed; a full run's wrong
  growth or application effect has not been measured.
- DMBCA tests local IPRMPT, which is declared but never assigned anywhere in
  this MISIN. The PARMS branch therefore depends on an undefined value;
  moreover the reader's earlier nonzero-KODE handling rejects negative
  return codes before this handler. Source tracing confirms the missing
  assignment/dispatch, not a measured distribution of runtime outcomes.

**Suggested fix:** isolate the biocontrol repairs from consolidation: add
the missing diagnostic argument, align the application activity with 2010,
and define PARMS/error dispatch before using IPRMPT. Verify with defined
twelve-field input, real scheduling consumers and each supported agent.

**Activity name added 7 December 2026 (FIX08).** The activity summary of `BCBiocontrol`
now prints `MIST     DMBCA`.

---

## 29. ESUCKR divides by zero when a sprout report has no generated sprouts

**Variants:** BC/ON (`metric/strp/esuckr.f90`) and AK/CI/EM/IE/KT
(`estb/esuckr.f90`). The 17 variants selecting `strp/esuckr.f90` have a
zero-total guard. Since SP09 + MOD14 the three copies are ESUCKR_METRIC,
ESUCKR_ESTB and ESUCKR_STRP in `metric/strp/esuckr_metric_mod.f90`,
`estb/esuckr_estb_mod.f90` and `strp/esuckr_strp_mod.f90`, moved unchanged.
**Status:** found during M14; reproduced in the report-tail statements of
all three original/current copies. Repaired 7 December 2026 (FIX03): the total
mean is zero when there are no sprouts, and the total row passes element 1.
`IEFix03` and `ONFix03` thin sprouting species with a SPROUT multiplier of zero.
Both runs stopped in ESUCKR before the repair and now complete, with a total row
of 0 trees and a mean height of 0.

ESUCKR can enter with removed stump records, then generate no sprouts
because removal density is too small or a multiplier/equation suppresses
them. TPATOT remains zero. With printing enabled, the metric and ESTB
tails unconditionally execute `WTAVEHT = WTAVEHT/TPATOT` after initializing
WTAVEHT to zero. This gives an invalid 0/0 result for the total DBSSPRT row,
or a floating-point trap. STRP instead sets the total mean to zero when
TPATOT is zero. Temporary original/current tail drivers with defined zero
totals trap in metric/ESTB and return zero in STRP.

The imperial ESTB/STRP tails also pass `TPASUM(I)` and `HTAVE(I)` after the
species loop, when I is NSPSPE+1. Those actual array elements are out of
bounds. DBSSPRT ignores these two values for the total row (TOT=2), so no
result impact is claimed; bounds checking can still reject the call. Metric
passes element 1 instead. This additional tail issue is source-confirmed.

**Suggested fix:** apply a defined zero-total mean and pass valid elements
for unused total-row arguments, with a no-sprouts report/database case.
Keep the repair separate from M14a's height/DBH extraction.

---

## 30. Metric DISPLY passes a 20-row stride for the 22-row summary array

**Variants:** BC, ON.
**Location:** `metric/vbase/disply.f90` calls SUMOUT with I20=20;
`metric/vbase/sumout.f90` and its shared text writer
`vbase/sumoutrec_mod.f90` declare `IOSUM(I20,LENG)`, while selected
`common/OUTCOM.f90` declares `IOSUM(22,MAXCY1)`.
**Status:** confirmed during M18 by source tracing and direct
original/current routine calls. Present in `c2105365` (including its
`common/OUTCOM.F77`). Repaired 17 November 2026 in the focused correctness
pass. The historical direct-call reproduction follows.

**Repair:** DISPLY passes `size(IOSUM,1)`, keeping the existing 20-field metric
report selection. Native YSM-SkyRanch and Hardwood runs now retain the correct
year/age sequence across their cycles, including final rows. The focused
checks exercise these native decks separately from pristine-original parity.

DISPLY stores cycles in columns of a 22-row array. SUMOUT instead advances
20 elements between columns. The first cycle is read correctly, but every
later cycle starts two elements earlier per preceding column. In cycle 2,
the printed/database year and age come from the preceding column's rows
21 and 22; its tree count comes from the actual second column's year.
The per-cycle SUMTAB arrays still use their proper cycle index, mixing
these shifted values with the correctly indexed basal-area/QMD data.

Direct calls to the unmodified original F77 and current metric SUMOUT,
using a defined two-column input `IOSUM(i,j)=100*j+i` and the caller's
I20=20, both pass year/age 101/102 for the first DBSSUMRY call and 121/122
for the second, where the actual second column contains 201/202. The
database call is captured to isolate the stride issue from bug 31. This
demonstrates argument indexing, not successful Canadian simulation input.

**Suggested fix:** pass the true leading dimension, 22, from metric DISPLY,
while retaining the metric record's existing 20-field selection and units.
Test two or more cycles, final-cycle rows and text/database agreement in a
separate result-changing repair; do not combine it with M18a's writer
extraction.

---

## 31. Ontario's ordinary Summary table cannot accept its own INSERT

**Variants:** ON, when ISUMARY=1 creates a fresh summary table.
**Location:** the first routine in `metric/vdbsqlite/dbssumry.f90`.
**Status:** confirmed during M21 with actual original/current DBSSUMRY
routines linked to SQLite. Present in `c2105365`. Repaired 17 November 2026;
DBSSUMRY2's
separate ISUMARY=2 record is outside this audit.

**Repair:** the ordinary writer uses its existing CREATE schema's
TCuM/MCuM/CCuM and RTCuM/RMCuM/RCCuM columns for ON's GTV/GMV/NMV values.
A read-only schema probe also accepts existing MCuM/SCuM/NCuM and
RMCuM/RSCuM/RNCuM tables, retaining their column meanings and previous rows.
Direct SQLite checks use distinct values in all six fields, two successive
cycles, fresh tables and a pre-existing legacy row. BC is a passing control;
no table is renamed or migrated.

ON selects `FVS_Summary_East_Metric`. Its CREATE and INSERT disagree:

| Volume group | CREATE columns | INSERT columns |
|---|---|---|
| Standing | TCuM, MCuM, CCuM | MCuM, SCuM, NCuM |
| Removed | RTCuM, RMCuM, RCCuM | RMCuM, RSCuM, RNCuM |

On a fresh database, preparation fails with `table
FVS_Summary_East_Metric has no column named SCuM`. DBSSUMRY sets ISUMARY=0
and returns without a row, disabling later summary writes too. Temporary
drivers using defined, already converted arguments reproduce the same
schema, diagnostic and empty table in original F77 and current code. The
corresponding BC ordinary Summary record and imperial IE/CS records each
write their row. A pre-existing table with INSERT-compatible columns can
avoid this particular failure; the defect is in the routine's fresh schema.

**Suggested fix:** choose and document the ON column names/volume meanings,
align CREATE with INSERT and handle existing database schemas explicitly.
Verify all six volume fields and output-switch behavior. Keep this schema
change separate from M21a's common binding-prefix extraction.

---

## 32. Metric stand input echoes positive basal-area factors with a density factor

**Variants:** BC, ON, for positive BASAL_AREA_FACTOR input with keyword echo.
**Location:** sampling-field conversion and echo in
`vdbsqlite/dbsstanddesign_mod.f90`, called by metric DBSSTANDIN after M20a.
**Status:** confirmed during M20 using the original/current blocks with
real SQLite input, including NULL controls. Present in `c2105365`. Repaired by FIX06;
this is an echo defect, not a demonstrated change in stored sampling state.

The reader correctly converts nonnegative BASAL_AREA_FACTOR from m2/ha to
ft2/acre with M2pHAtoFT2pACR. Negative values represent inverse plot area
and correctly use division by HAtoACR instead. After assignment to BAF,
the echo unconditionally prints `BAF/ACRtoHA`, which reverses only the
negative-value density conversion.

An input of 4.5 stores BAF about 19.602348, then prints 48.4 instead of
4.5. The original and current blocks produce exactly the same state bits
and echo. Negative, zero and SQL NULL cases were checked separately;
the presence flags prevent NULL input from replacing the existing state.
The metric INITRE DESIGN handler already chooses the echo conversion by
BAF sign, using FT2pACRtoM2pHA for the nonnegative case.

**Suggested fix:** use the same sign-dependent BAF echo conversion as
DESIGN, with positive/negative/zero/NULL and echo-off tests. Keep the
diagnostic change separate from M20a's sampling-field extraction.

**Repaired 7 December 2026 (FIX06)** with the suggested fix. `BCFix06` and
`ONFix06` print 4.5 instead of 48.4. Negative factors print as before.

---

## 33. Coastal DGCONS initializes attenuation by equation instead of species

**Variants:** OP, PN and WC.
**Location:** `ATTEN(KSP) = OBSERV(JSPC,IB)` in `vbase/dgf.f90:873`
(DGFPAC; KSP is the equation index JSPC for OP/PN/WC). Originally
`op/dgf.f90:523`, `pn/dgf.f90:516` and `wc/dgf.f90:498`.
**Status:** reproduced during the complete L04 audit on 15 November 2026
with actual original F77 and current DGCONS routines. Present in `c2105365`;
repaired by FIX05. No integrated growth-impact measurement is claimed.

DGCONS loops over native species ISPC but stores ATTEN at the mapped growth
equation index JSPC. OP/PN have 39 native species and a 20-row equation bank
with row 17 unused; WC has 39 species and a 19-row bank. DGDRIV subsequently
reads `ATTEN(ISPC)` for the species' calibration prior, rather than looking
it up through MAPSPC. Thus multiple species overwrite the same equation
slot, some populated slots contain another species' observation count,
and many native slots retain their incoming value.

Direct bounds-checked calls initialize all ATTEN values to -999, provide
defined site/forest/aspect/correction state, then call each native DGCONS.
Original and current results agree exactly:

| Variant | Native ATTEN slots still -999 | Count |
|---|---|---:|
| OP, PN | 17,21–39 | 20 each |
| WC | 20–39 | 20 |

The sentinel demonstrates missing writes; it is not a claim that a normal
model run starts with -999. Existing initialization or earlier state can
mask the omission. DGDSQ is also equation-indexed in these routines, but
DGF reads it by equation index, so that assignment is a different contract.

**Repaired 7 December 2026 (FIX05)** with the suggested fix. ATTEN weights the
variance of the growth error, so only species with enough growth measurements to
calibrate are affected. For six red alders (`WCFix05`, `PNFix05`), cubic volume
after 30 years rises from 1,572 to 1,657 in WC and falls from 2,080 to 2,057 in
PN. No earlier deck changes.

**Suggested fix:** assign `ATTEN(ISPC)=OBSERV(JSPC)`, leaving native
observation types and the equation-indexed DGDSQ behavior intact. Verify
all 39 native slots and calibration results in a separate model-changing
repair; do not include this correction in DGF consolidation.

---

## 34. Ontario DGF reuses the last predicted tree's bark ratio

**Variant:** ON.
**Location:** bark calculation at `vbase/dgf.f90:9595` (DGFON; was
`canada/on/dgf.f90:360`), followed by the separate final loop's use at
line 9797.
**Status:** reproduced during L04 with actual original/current DGF and
Ontario BRATIO. Present in `c2105365`; repaired by FIX05. The direct
routine comparison does not establish Canadian integrated simulation parity.

The first tree loop calculates each tree's grown diameter, calls BRATIO
and stores its bark-adjusted diameter increment in TEMD. After that loop,
the final loop calculates `DDS=DIAGR*(2.0*DIAM(I)*BARK+DIAGR)` using the
single scalar BARK left by the last successfully predicted tree. It neither
retains each tree's ratio nor recalculates it. A later species can therefore
change an earlier tree's stored growth even when that earlier tree's own
predictors and diameter increment are unchanged.

A defined two-tree direct case uses native species 1 (jack pine) and 4
(red pine), each D=10 inches and H=60 feet, with fixed stand BA/QMD/site/
competition and neutral correction factors. The disabled hybrid branch
remains disabled. Original F77 and current DGF give identical results:

| First tree's context | WK2 for species 1 |
|---|---:|
| Predicted alone | 2.5945756 |
| Followed by species 4 | 2.5589375 |

Actual BRATIO returns 0.9609000 for species 1 and 0.9260800 for species 4.
The changed final-loop multiplier accounts for the earlier tree's different
result. This controlled state demonstrates the data-flow defect, not its
frequency or total effect in field inventories.

**Repaired 7 December 2026 (FIX05)** with the suggested fix. Every ON deck that
grows trees changes slightly. In the Hardwood test, 2024 has 719 trees per
hectare instead of 716, and 252 cubic metres instead of 253.

**Suggested fix:** retain each tree's bark ratio from the original grown-
diameter call and use that ratio in the final conversion. Recomputing it
at the original diameter is a different change because some Ontario bark
equations depend on diameter. Test mixed species, diameter-dependent bark,
corrections, skipped trees and the inactive hybrid contract separately from
structural DGF sharing.

---

## 35. Western Sierra DGF's upper growth bound does not reach WK2

**Variant:** WS, species 1–3,5–8,11,13,18,22,24,28–33,40,42,43,
when the calculated DDS exceeds DDSMAX and ICR is positive.
**Location:** `vbase/dgf.f90:7290–7313` (DGFWS; was `ws/dgf.f90:732–755`).
**Status:** reproduced during L04 with actual original/current DGF and
native WS bark. Present in `c2105365`; repaired by FIX05. No field-case
prevalence or integrated projection effect was measured.

DGF applies its lower clamp, stores DDS in WK2 at line 7290, then calculates
the species/crown/DBH upper bound and reduces local DDS. WK2 is not written
again. Debug mode can report that the bound is being invoked while callers
still receive the value from before that bound.

A direct bounds-checked species-1 case uses D=10, ICR=50, defined stand/
point state and COR(1)=1 to reach the upper-bound path. Density outputs are
controlled, and the actual DGF/BRATIO routines are unchanged. Original and
current both store WK2=5.2058067, above the calculated bound
`-3.91+1.42*ALOG(50*10)=4.9147434`. This is a controlled routine case, not
a claim that its correction factor represents a particular production run.

**Repaired 7 December 2026 (FIX05)** with the suggested fix. In `wst01`, the
bound also lowers the growth predicted for the measurement period, so sugar
pine's scale factor rises from 0.24 to 0.27. The unthinned stand gains 0.5
percent in cubic volume by 2000 and loses 0.5 percent by 2090 (15,927 to
15,842).

**Suggested fix:** store the final bounded value after the upper-limit
logic, while preserving the existing skipped-diameter behavior. Verify
every listed species, the ICR<=0 bypass, both sides of each bound and the
interaction with the lower clamp in a separate result-changing repair.
Moving that store during consolidation would silently fix the model bug.

## 36. DGF diagnostics print crown ratio, BAL and AK's PFCOMP2 that some branches never set

**Variants:** IE (juniper 15,16), SO (juniper 11, red alder 22), TT
(juniper 4,11,12), OP/PN/WC red alder (CR, BAL and PCCF(IPCCF) in the
8000F line), and AK (PFCOMP2 in the PF MODIFIER line for species outside
the permafrost group 4–7,13,16–23); debug output only.
**Location:** the end-of-tree debug writes at `vbase/dgf.f90:1678` (TT),
`vbase/dgf.f90:2715` (IE), `vbase/dgf.f90:768` (coastal 8000F) and
`vbase/dgf.f90:5895` (SO), and the PF MODIFIER write at
`vbase/dgf.f90:7868` (AK).
**Status:** found by the L04 old/new routine comparisons on 15 November
2026 (AK during L04o). Present in `c2105365`; repaired 7 December 2026 (FIX08).

These branches compute DDS without assigning the CR/BAL locals that the
shared diagnostic prints. AK assigns PFCOMP2 only for permafrost species
but prints it for every species. If such a tree is the first one DGF
processes in a call, the values are whatever the stack holds; later trees
print the previous tree's values. All model state and WK2 are unaffected, and every
compared common block matched bit for bit. Only the DEBUG text differs
between builds whose stack layout differs (for example `CR=-0.0000`,
`CR=*******` or `CR=    NaN` where the original printed `CR= 0.0000`;
AK prints `PFCOMP2 NaN` where the original printed `0.00000000`).

**Suggested fix:** assign CR, BAL and PFCOMP2 (or print only defined
values) in these branches, in a separate diagnostic-only change. Until then,
comparisons of DGF debug output must expect these fields to vary.

**Repair:** IE, SO and the coastal variants calculate CR and BAL for every tree. TT
prints zero when an equation does not use them, as UT does, and AK prints a zero
PFCOMP2 outside the permafrost species.


## 37. MORTS reads unset FIXMORT flags and diagnostic work values

**Variants:** AK for the control-flow defect; the shared MORTS consumers
for the pre-loop FIXMORT diagnostic; OP/PN/WC for the Pacific diagnostics.
**Location:** `ak/morts.f90`, the FIXMORT block and following reallocation;
`vbase/morts.f90`, FIXMRT and MORPAC.
**Status:** reproduced during L01–L03 on 15 November 2026. The same reads
are present in pinned original F77 (`c2105365`). **AK's control-flow defect
was repaired by R03 (R03c) on 17 November 2026, and the diagnostic reads by FIX08.**

AK assigns KBIG and KPOINT only inside the scheduled FIXMORT activity loop,
then tests them outside that loop. With no scheduled activity they, and the
other activity locals used by the selected branch, can be unset. A scratch
extraction with identical executable statements entered the reallocation
branch on later cycles of the ordinary AK deck, printed garbage flag values,
and sorted IWORK1/WORK3 where the immediate baseline did not. Summaries and
database rows matched in these cases; wider model impact was not measured.
AK therefore retains its original selected `ak/morts.f90`; its extraction
is deferred until this separate model defect has an authorized resolution.

FIXMORT also prints ITODO before starting the loop that defines it. In
OP/PN/WC, the `IN MORTS EQ I,XCHECK,...` diagnostic prints XCHECK even when
the establishment branch that assigns it was skipped. The final per-tree
diagnostic prints RELDBH1(I) for records whose calculation was skipped
because of zero probability, or OP's already-computed ORGANON mortality.
Those entries can be unset or stale. Raw old/shared debug comparisons
reproduced differences in precisely these fields while model files matched.

For focused comparison only, temporary copies initialize ITODO, and Pacific
XCHECK/RELDBH1, to the same sentinel on both sides. This establishes a
separate diagnostic comparison contract; repository code and the whole-suite
comparator are unchanged. It does not legitimize masking AK's control-flow
differences or changing any defined diagnostic value.

The unset values reach more than the reallocation. With KBIG=KPOINT=0, AK
falls into its "normal FIXMORT" branch, using IP and the species and DBH
range that a MORTMULT processed in the same call left in ISPCC and PRM.

**Repair (R03c):** AK now skips all post-loop FIXMORT processing when no
FIXMORT is scheduled; every scheduled activity assigns the flags, species
and option it uses. All 24 suites match the preceding stage. GNU Fortran does
not initialize MORTS's locals (bug 63), so focused AK decks preset KBIG,
KPOINT and IP to 0 or 1 at entry in temporary builds. With a species-specific
MORTMULT and no FIXMORT, 1 produced phantom FIXMORT mortality before the
repair: first-period mortality rose from 12 to 59 cu ft/acre/year. After the
repair both presets give the zero-preset result. Scheduled size, point and
plain FIXMORT decks are unchanged.

**Remaining suggested fix:** print the activity count or a defined counter
before FIXMORT, and restrict Pacific diagnostics to values assigned on the
executed path. These reads affect debug output only.

**The diagnostics were repaired on 7 December 2026 (FIX08).** FIXMORT prints `NTODO` in
every variant, including AK's last line, which printed ITODO without a FIXMORT. Pacific
`XCHECK` and `RELDBH1` start at zero. The final Pacific line also printed the last
species for every tree, and now prints the tree's own.


## 38. EM REGENT calls a different DUBSCR argument contract

**Variant:** EM.
**Location:** REGEM in `vbase/regent.f90` (formerly `em/regent.f90`), the
small-tree transition call; `em/dubscr.f90`.
**Status:** source-confirmed during L03. Both contracts are present in
pinned original F77. Repaired 17 November 2026 in the focused correctness
pass; prevalence and total projection impact remain unmeasured.

**Repair:** REGEM uses the same six-argument call as EM CROWN, with CR in
argument four and `PCT(I)` in the unused TPCT slot. BA, AVH and RMAI remain
the callee's PLOT values. An explicit local interface checks the contract.
A native-stand API case stops before growth and supplies a defined missing-
crown transition. Before repair BA is overwritten; afterwards BA remains
85.1312714 and the tree receives a 54 percent crown ratio. The ordinary EM
suite does not change; this case supplies the missing branch coverage.

REGENT calls `DUBSCR(ISPC,DNEW,HK,BA,CR,TPCCF,AVH,RMAI)`, the eight-argument
contract used by IE/CI. EM's selected routine instead declares
`DUBSCR(ISPC,D,H,CR,TPCT,TPCCF)`. Thus the callee's crown-ratio output aliases
the caller's stand BA, while the intended crown-ratio argument occupies the
unused TPCT slot; the final two actual arguments are extra. DUBSCR writes its
CR argument, so this call can overwrite stand basal area. Consolidation keeps
the call unchanged and leaves this one legacy interface implicit instead of
inventing a corrected contract.

**Suggested fix:** separately determine the intended EM transition equation
and argument mapping, then add a matching explicit interface and targeted
before/after model tests. Merely making the signatures compile together
would not establish the intended scientific behavior.

## 39. REGENT calibration prints unset tree and table indices

**Variants:** OP, PN, WC and UT.
**Location:** REGPAC in `vbase/regent.f90`, the calibration section's
`1ST-K` and `2ND-K` diagnostics (formerly `op/regent.f90` and
`wc/regent.f90`), and REGUT's `SI,RELSI,X,ISPC,J` diagnostic (formerly
`ut/regent.f90`).
**Status:** reproduced in immediate-baseline/shared real-engine comparisons
with REGENT debugging enabled. Present in pinned original F77. Repaired 7 December 2026 (FIX08).

The initial LSTART calibration path selects the tree with I but prints K
after its two SMHGDG calls. K is assigned in the separate growth path,
which has not yet executed on the first call. The index printed in these
two diagnostics consequently varies with stack layout. The paired probes
matched model outputs and common-block state while printing different K
values. Temporary comparison copies initialize only this diagnostic index
on both sides; repository routines and the suite comparator are unchanged.

UT's initial calibration diagnostic similarly prints J without assigning it
on that path. The paired runs printed 1 and 0 with otherwise matching state
and output. J is defined by species-table searches on the growth path; the
calibration diagnostic cannot rely on those earlier calls. Temporary copies
initialize this diagnostic local consistently too.

**Suggested fix:** print the calibration loop's I, or explicitly assign the
intended index on this path, in a separate diagnostic change. Preserve the
existing SMHGDG calls, arithmetic, random draws and period conversion.

**Repair:** the coastal lines print I (labels `1ST-I` and `2ND-I`). UT's line no longer
prints J.


## 40. CS/SN fuel-model selection reads unassigned moisture weights

**Variants:** CS, SN

**Location:** `fire/vbase/fmcfmd_cs.f90:119-136`, shared by CS/SN under
F13. Former locations: `fire/cs/fmcfmd.f90:119-136` and
`fire/sn/fmcfmd.f90:119-136` at `6943c310`.

**Status:** reproduced during a fresh source audit on 15 November 2026 at
`1cf093f3`. Present in original F77 `c2105365`. **Repaired by R03 (R03d) on
17 November 2026; see below.**

For hardwood and mixed forest types (`IFFEFT=1:3`) with `SMALL<=6`, the dry
branch assigns only `MOISWT(9)` and the wet branch assigns only `MOISWT(8)`.
Both elements are then read to fill `EQWT(8:9)`. The local `MOISWT` array has
no initialization, so the other weight is undefined or left over from an
earlier call. `EQWT`'s initialization does not initialize `MOISWT`.

**Confirmation:** temporary drivers called the actual CS/SN FMCFMD routines
and their actual forest-type classifiers in both original F77 and current
code. Only DBCHK and the downstream FMDYN were stubbed; the latter captured
its incoming weights. With `IFORTP=504`, `SMALL=2`, and gfortran
`-O0 -finit-real=snan -fcheck=all`, moisture 0.10 produced a non-finite
weight 8, and moisture 0.30 produced a non-finite weight 9, in all four
original/current variant runs. NaN initialization exposes the undefined
read; ordinary builds can instead supply arbitrary or stale values. This
checks the weights passed to FMDYN, not whole-model fire-output impact.

**Repair (R03d):** both weights are zeroed before the dry, wet or
interpolated case is selected, as in the pine branch, so the unselected model
has weight 0. All 24 suites match the preceding stage; their decks reach this
branch only at the interpolated moistures 0.17 and 0.20. CS and SN decks with
POTFMOIS 3+ moistures of 10% and 30% stop with a floating-point trap at
`fmcfmd_cs.f90:135` in the ordinary pre-repair build. After the repair they
complete with weights (w8, w9) of (0, 1) dry and (1, 0) wet, the interpolated
weights are unchanged, and plain and signaling-NaN builds match.

## 41. CS/SN redcedar fuel selection divides unweighted heights by tree density

**Variants:** CS, SN

**Location:** `fire/vbase/fmcfmd_cs.f90:154-184`, shared by CS/SN under
F13. Former locations: `fire/cs/fmcfmd.f90:154-175` and
`fire/sn/fmcfmd.f90:154-175` at `6943c310`.

**Status:** reproduced during the fresh audit on 15 November 2026 at
`1cf093f3`. Present in original F77 `c2105365`; repaired by FIX05.

The eastern-redcedar branch adds each record's height to `RCHT`, adds its
trees per acre (`FMPROB`) to `RCTPA`, and divides the first sum by the
second. The numerator omits the density weight. Consequently, the height
used at the 4.5/7.5-foot fuel thresholds depends on density and on how an
otherwise identical stand is divided into tree records.

**Confirmation:** the actual original/current CS/SN routines and forest-type
classifiers were exercised with `IFORTP=181`, species 2, and 10-foot trees;
a capturing FMDYN stub reported the input weights. One record representing
1 tree/acre selected weight 4=1 and weight 6=0; at 10 trees/acre it selected
4=0 and 6=1. More directly, one record representing 2 trees/acre gave
weights `(0.16667,0.83333)`, while two identical records representing
1 tree/acre each gave `(1,0)`. All four original/current variant runs
agreed. These are direct fuel-candidate checks, not an integrated measure
of fire-output impact.

**Repaired 7 December 2026 (FIX05).** Heights are weighted by trees per acre,
and SN has CS's guard. In `CSFix05` and `SNFix05`, 30-foot redcedars now get
fuel model 4 instead of 6. The severe potential flame length rises from 4.6 feet
to 12.2 in CS and 10.5 in SN.

**Suggested fix:** confirm the intended average-height definition, then
accumulate `HT(I)*FMPROB(I)` before dividing by total density. Review the
zero-density case at the same time: CS guards the division, whereas SN
divides unconditionally. Keep this model change separate from merging the
two routine definitions.

## 42. BC snag volume calls the ten-argument CFTOPK with nine arguments

**Variants:** BC

**Location:** `canada/fire/bc/fmsvol.f90:124-126`, calling
`ie/cftopk.f90:5` selected by `bin/FVSbc_sourceList.txt`.

**Status:** confirmed by source inspection and compiler diagnostics during
the fresh audit on 15 November 2026 at `1cf093f3`. Present in original F77
`c2105365:canada/fire/bc/fmsvol.f:118`. Repaired by R02 on 16 November 2026.

BC calls `CFTOPK(ISPC,D,H,VN,VM,VMAX,LCONE,BARK,IHT)`, but the selected
routine expects `(ISPC,D,H,TCF,MCF,SCF,VMAX,LCONE,BARK,ITHT)`. The missing
sawtimber-cubic argument shifts every subsequent actual argument: VMAX is
used as SCF, a logical is passed as VMAX, a real as LCONE, an integer as
BARK, and ITHT has no actual argument. The call is therefore undefined.
It is reached when `CTKFLG` and `LTKIL` are true; BC CFVOL does not change
CTKFLG after FMSVOL initializes it from LTKIL.

**Confirmation:** temporary compilations put the actual caller and callee
in one translation unit with their selected BC includes. For both pinned
original F77 and current sources, gfortran diagnosed the LOGICAL-to-REAL,
REAL-to-LOGICAL and INTEGER-to-REAL argument mismatches. No repository
source or compiler flags were changed.

**Repair:** FMSVOL now passes a separate `SCF=0.0` and the complete ten-argument
list, checked by an explicit interface. BC CFVOL/MIN returns total and
merchantable cubic volume, without a separate sawtimber-cubic product. The
existing total/merchantable correction, Kozak calculation and truncation
sequence are retained; no new sawtimber standard or equation is introduced.

Before repair, StandStructure traps with arguments shifted into VMAX, LCONE,
BARK and ITHT. After repair its projections finish with the existing expression
warnings (`STOP 20`); YSM-SkyRanch remains identical to its immediate baseline.
The other 23 standard-suite variants match exactly. Additional BC snag/down-wood
decks finish, and direct entry/height/merchantability cases pass with bounds
checking and signaling-NaN initialization. The pristine-original suite still
reports only the BC/ON differences. The independent live-tree VOLS call sites
remain under section 54.

## 43. ON planted white pine is omitted from pine crown cover in fuel selection

**Variants:** ON

**Location:** `fire/vbase/fmcfmd_ls.f90:345-379`. Former location:
`canada/fire/on/fmcfmd.f90:345-379` at `6943c310`.

**Status:** reproduced during F12 consolidation on 15 November 2026.
Present in original F77 `c2105365`; repaired by FIX05.

The red/white-pine cover group includes planted white pine (species 70)
in its basal area, but its `PINECRA` calculation counts only species 3–5.
Consequently, planted white pine contributes no pine crown cover. In a
mixed stand, the `PINECOV/PERCOV < 0.5` test can select candidate fuel model
8 where the equivalent native white-pine record (species 5) selects
candidate model 9.
ON's species table identifies 70 as planted white pine and 5 as white pine.

**Confirmation:** temporary drivers compared actual original F77,
baseline `6943c310` and shared FMCFMD. Only DBCHK and the downstream FMDYN
were stubbed; FMDYN captured its incoming candidate weights. Two 12-inch
records represented 100 white-pine trees/acre and 25 red-maple trees/acre,
both with 20-foot crown widths. With stand cover 59.4045%, average height
40 feet, wind 6, habitat type 1, no dead surface fuel and no activity fuel,
species 5 produced `(EQWT(8),EQWT(9))=(0,1)` while species 70 produced
`(1,0)`. All three implementations agreed. This confirms a difference in
fuel-candidate weights; integrated fire-output impact was not measured.

**Repaired 7 December 2026 (FIX05).** Planted white pine counts as pine crown
cover. In `ONFix05`, its fire uses fuel model 9 instead of 8, as natural white
pine does, and the flame length rises from 0.4 to 0.6 metres. The understory
counts of white pine and conifers still leave out the planted species (69 to
72). Bug 143 covers them.

**Suggested fix:** review the plantation-species treatment in the crown
cover and understory tests, then include the appropriate native aliases
consistently. Validate resulting fuel selection as a separate model change.

## 44. ON CRNMULT processing uses an unset species index

**Variants:** ON

**Location:** `canada/on/crown.f90:98-130`.

**Status:** reproduced during F15–F20 verification on 16 November 2026.
Present in original F77 `c2105365` (`canada/on/crown.f:116-146`);
deliberately unfixed. **Repaired in SP19 on 19 November 2026; see below.**

**Repair:** `ISPCC = INT(PRM(1))` after OPDONE, as in the U.S. routines. The
new `tests/FVSon/ONCrnmult` deck applies CRNMULT 0.5 to MH in 2004 and 0.8 to
all species in 2014. Compared with the same deck without CRNMULT, the first
cycle changes the crowns of 48 of 50 MH records and no BE or IW record; from
2014 every species changes. Before the repair the same comparison changed no
MH crown at all, the multiplier having gone to whatever index the stack held.

For each scheduled CRNMULT activity, CROWN reads the keyword parameters with
OPGET but never assigns `ISPCC = INT(PRM(1))`, which the other variants'
CROWN routines do immediately after OPDONE. `ISPCC` is an unset local, so
the species/group/all-species branch is chosen from whatever value is on the
stack, and `CRNMLT(ISPCC)`, `DLOW(ISPCC)`, `DHI(ISPCC)` and `ICFLG(ISPCC)` can
be written outside their bounds. The keyword's species field is ignored.

**Confirmation:** ON's Hardwood deck with two CRNMULT keywords and DEBUG
added completed with HEAD `1fefe63c` but stopped with a segmentation fault
at line 126 (`CRNMLT(ISPCC) = PRM(2)`) when routines elsewhere in the
executable changed the stack contents. The regression decks do not use
CRNMULT. Scientific impact of the original run's stray writes was not
measured.

**Suggested fix:** add `ISPCC = INT(PRM(1))` after `call OPDONE(I,IDT)`,
as in the US CROWN routines, and verify CRNMULT runs as a separate model
change.

## 45. PN/WC/OP HTGF diagnostics print an unassigned variable

**Variants:** PN, WC, OP

**Location:** `wc/htgf.f90:31,380-381` (PN and WC) and
`op/htgf.f90:32,406-407`.

**Status:** reproduced during F18 verification on 16 November 2026.
Present in original F77 `c2105365` (`wc/htgf.f:51,410` and
`op/htgf.f:54,435`); repaired 7 December 2026 (FIX08).

The redwood height-growth diagnostic writes `'MAP=',MAPPHD`, but `MAPPHD` is
declared and never assigned. The printed value is stack contents, so it
changes whenever another routine's stack frame changes. Model results are
unaffected; debug output is not reproducible.

**Confirmation:** decks with DEBUG enabled for HTGF matched line for line
between HEAD `1fefe63c` and the F18 working tree except for the `MAP=`
values (2,030, 2,014 and 185 lines in PN, WC and OP).

**Suggested fix:** remove `MAPPHD` from the diagnostic, or print the
intended mapping value.

## 46. ON snag-volume reports stop with a floating-point trap

**Variants:** ON

**Location:** `ie/cftopk.f90:95-107` (BEHRE calls and the top-kill
volume ratio) and `base/behre.f90:26`, reached from
`fire/base/fmsvol.f90:144` by the snag list (FMSOUT, SNAGOUT keyword) and
the down-wood report (FMDOUT).

**Status:** reproduced during F21–F22 verification on 16 November 2026 at
`94c172ea`. Original F77 `c2105365` cannot reach this path, because its ON
decks stop at keyword input (bug 5). Diagnosed and repaired by R02 on
16 November 2026.

ON's Hardwood regression deck with `FMIN`, `SNAGOUT` and `END` added before
`PROCESS` stops with a trapped invalid floating-point operation while
computing snag merchantable volume for top-killed snags. Depending on the
stand, the trap is either in BEHRE's logarithms or in the ratio
`SCF*VOLTK/VOLT` that follows. The regression decks do not request snag
reports for ON. BC's own regression deck stops on the same path, via its
nine-argument call (bug 42).

**Confirmation:** the HEAD build and the F21–F24 working tree stop at the
same statement with identical output up to that point.

**Cause and repair:** ON's older CFVOL/OCFVOL contracts do not return the
separate SCF that the shared FMSVOL now passes to CFTOPK. OCFVOL also returns
positive `0.0001` total/merchantable placeholders below DBHMIN. A reproduced
snag with D=0.100147352 inches and H=4.70686865 feet has TOPD=3.937 inches.
Its positive merchantable placeholder reaches BEHRE with HTMRCH=-0.00758577324
and `AHAT*HTMRCH+BHAT=-0.000192962121`, outside the logarithm's domain.
Separately, undefined positive SCF enters an unsupported sawtimber correction
using uninitialized Canadian sawtimber standards or a zero integral.

FMSVOL now sets the unused Canadian SCF to zero and sets MCF to zero below
the existing DBHMIN threshold before top-kill correction. Total cubic volume,
the FFE tiny-tree cone floor, equations, standards and U.S. paths are unchanged.
No logarithm clamp, epsilon denominator or disabled trap was added.
Hardwood with SNAGOUT/down-wood reporting now finishes. Its ordinary standard
suite remains identical to the BC-repaired baseline for all 24 variants;
the pristine-original result remains 22/24, with only BC/ON differing.

## 47. BC prints undefined volume-equation codes after an invalid VOLEQNUM

**Variants:** BC

**Location:** reached from the VOLEQNUM handler (`vbase/initrevol_mod.f90`;
formerly `canada/bc/initre.f90`) through `volume/voleqdef.f90`; the
printed values appear in the listing's NATIONAL VOLUME ESTIMATOR LIBRARY
EQUATION NUMBERS table. Diagnosed in SP19: `canada/bc/sitset.f90`.

**Status:** reproduced during F21 verification on 16 November 2026 at
`94c172ea`. Original F77 `c2105365` cannot reach this path for BC (bug 5).
**Diagnosed and repaired in SP19 on 19 November 2026; see below.**

**Cause and repair:** an invalid code blanks `VEQNNC`/`VEQNNB`, and BC's
SITSET then fills blank entries by calling VOLEQDEF with region
`KODFOR/100`. BC's forest code is 0, so VOLEQDEF matches no region and
returns SITSET's local `VOLEQ` unassigned; it also never writes the eleventh
character, since its dummy is ten characters long. SITSET now starts `VOLEQ`
from BC's own default, `---` (the value BC's GRINIT gives every species),
before each call, so a reset code returns to that default, as the message
promises, and a valid region still overwrites the first ten characters. The
new `tests/FVSbc/BCVoleqnumInvalid` deck reproduces the original 112
non-printable bytes before the repair; afterwards the table is printable
text with `---` for every species.

On BC's StandStructure deck, adding `VOLEQNUM` with an invalid cubic-foot
equation number for all species prints the expected "INVALID VOLUME
EQUATION NUMBER: THE DEFAULT CUBIC FT EQUATION NUMBERS WILL BE USED"
message, but the equation table then contains 112 non-printable bytes
instead of codes or `---`. An invalid board-foot code for one species
leaves 7 such bytes. The bytes look like memory addresses and differ
between builds: apart from them, the HEAD and F21 builds produced
identical output up to BC's later StandStructure stop. Without VOLEQNUM
the table prints `---`.

**Suggested fix:** trace how the default BC equation numbers are assigned
after VOLEQNUM resets VEQNNC/VEQNNB, find the undefined source, and
initialize it. Treat as a separate model change.

## 48. ON MCDEFECT labels species-group gross volume as pulpwood

**Variant:** ON.

**Location:** `INVMCDEFECT` in `vbase/initrevol_mod.f90`, formerly the
MCDEFECT handler in `metric/vbase/initre.f90`.

**Status:** reproduced during F21b verification on 16 November 2026 against
baseline `c12c9be1`. The same branch and FORMAT are present in original F77
`c2105365:metric/vbase/initre.f`. Repaired by FIX06.

An immediate MCDEFECT request for a species group includes ON in the
`CS/LS/NE/SN` branch and uses FORMAT 4332, which calls the result
"PULPWOOD VOLUME DEFECT". The all-species and single-species ON branches
instead use their own "GROSS TOTAL VOLUME DEFECT" messages. A two-species
group reproduced the discrepancy in both baseline and extracted builds;
the defect arrays and scheduled-operation bytes matched exactly. This is
a diagnostic inconsistency; no changed calculation was demonstrated.

**Suggested fix:** give ON's species-group echo the same gross-total-volume
wording as its other MCDEFECT forms in a separate diagnostic change.

**Repaired 7 December 2026 (FIX06)** with the suggested fix. `ONFix06` covers it.

## 49. R8PREPCOEF skips a fresh coefficient record using undefined previous keys

**Status:** confirmed and repaired on 16 November 2026 during the separate
correctness work preceding O04. Present in NVEL `a73e697e` and pinned original
`38548071`; not introduced by modernization.

**Location:** `volume/NVEL/r8clkdib.f90:R8PREPCOEF`. It is selected by all
23 variants that use NVEL; BC uses its separate volume implementation.
Callers are R8CLKDIB, HT2TOPD, R8VOL2 and R8CLKHT, including calls that switch
between COEFFS and COEFFST or reset the record before coefficient preparation.

The routine compared SPEC/EQN/GEOA with uninitialized local SPECPR/EQNPR/GEOAPR
and filled COEFFS only when a key differed. Those locals have no SAVE or
initialization. Matching bytes left on the stack can therefore skip the
entire fill, even when the caller supplies a different record. Saving just
the keys would retain that destination-identity defect: a matching equation
does not establish that the current caller's record contains its coefficients.

Two consecutive calls for `810CLK0100` with separate zeroed records reproduce
the failure under default GNU Fortran 15.2 settings. The first receives
R=24.20656, A4=-0.41002, P=7.15667 and FIXDI=3.5; the second retains zeros,
with both error flags zero. Pinned original F77 fails the same regression.
A static-local diagnostic build also fails; an optimized component build
behaves differently. This demonstrates compiler-sensitive coefficient loss,
without claiming that every integrated simulation previously encountered it.

The repair removes the previous-key condition and fills the caller's record
on every valid call. Lookup tables, searches, normalization, error paths,
success error-flag behavior and branch-specific assignments are unchanged.
Geometry and other fields outside those assignments remain caller-owned;
the repair neither clears the whole record nor adds saved/shared state.

`tests/parity/check_nvel_repairs.py --component r8prep` verifies independent
records, total/four-inch equation alternation, species aliases, untouched
geometry and invalid-equation errors under default and static-local builds.
All 24 standard-suite variants match the immediate R9HT-repaired baseline,
and all completed nine-stand SN inventory outputs also match exactly. The
22 U.S. variants still match pristine original F77 on the standard suite;
the documented Canadian comparison limits remain. No masks were changed.

## 50. STKVAL reads coefficient row zero before falling back

**Status:** confirmed and repaired on 16 November 2026 as a separate
correctness step before accepting O04.

**Location:** the four stocking-stage coefficient reads in `vbase/stkval.f90`.
All 24 variants select this routine. In CS/LS/NE/SN/ON, FIA 299 has
`TAB3(299,2)=0`; western variants explicitly replace that row selector with 8.
The same lookup/fallback ordering is present in original F77 `c2105365`.

Each stage read `TAB2(TAB3(IFIA,2),1:2)` before checking for zero coefficients
and falling back to the unknown-species row. A zero row therefore accesses
TAB2 outside its declared `1:36` bounds before that check can protect it.
This is reachable with SN's native `OS` species, mapped to FIA 299 in
`sn/blkdat.f90`, rather than requiring an invalid species code.

A derived first-stand `snt01` deck, limited to one cycle with its tree species
fields changed to native `OS`, reproduces the invalid access when only
STKVAL is compiled with bounds checking. Before repair it stops with
`Index '0' ... of array 'tab2' below lower bound of 1` (exit 2); after repair
it completes (exit 0). Normal builds before/after produce exactly matching
listing, summary, tree-list and database outputs on this Mac. That agreement
does not make the former out-of-bounds read defined or portable.

The repair resolves a zero coefficient selector to the existing FIA-999
fallback before indexing TAB2, at each of the four sites. Nonzero selectors,
the existing zero-coefficient fallback, species/forest-type mappings,
accumulation order and all coefficient values are unchanged. This introduces
no new stocking equation or species mapping.

`tests/parity/check_stkval.py` uses bounds checking and a frozen reference
with only this correctness repair applied. It checks 60 cases per variant
(1,440 total), exact result bits, size/stocking classes and debug output,
including empty input, excluded trees, blank/padded codes and both stocking
branches. Separate eastern cases require FIA 299's stocking totals/classes
to match the established FIA-999 fallback while retaining its own forest-type
mapping. All 24 full-suite variants match the preceding NVEL-repaired
baseline; the pristine-F77 suite remains 22/24 with the known BC/ON limits.

## 51. VOLINITNVB passes NSVB an equation whose eleventh character is undefined

**Status:** confirmed on 16 November 2026 while preparing O06–O08, and
repaired the same day as part of prerequisite R01 (before O10). Present in
NVEL `d0e634fa`/`70fbb02` and pinned original `38548071`
(`CHARACTER*11 VOLEQ,NVBEQN` in `volinit.f`); not introduced by
modernization or by the O06–O08 parsing changes.

**Location:** `volume/NVEL/volinit.f90:VOLINITNVB`, the branch for a VOLEQ
that is not an NSVB equation. All 23 variants that use NVEL select it; BC
uses its separate volume implementation. NVEL's own `vollibcs.f90` entry
points call the same routine.

`NVBEQN` is a `character(len=11)` local. Its only assignment is through
`NVB_DefaultEq`, whose dummy `NVBEQ` is `character(len=10)`, so
`NVBEQN(11:11)` is never defined before NVBC receives it. NVBC and SPEQCOEF
test `LEN_TRIM(VOLEQ)` and that character. A `'P'` sets STDORG=1, so slash
pine (111) and loblolly pine (131) use the planted-stand rows and other
species fall back to Jenkins-group or species-999 coefficients. A digit
triggers NVBC's four-digit-species reset, which with FIASPCD supplied leaves
a blank there. Blanks, NUL and other characters leave results unchanged.

A temporary driver called VOLINITNVB for an SN region 8 tree (10 in. DBH,
60 ft, default `811CLKE` equations) after setting only that byte. With
`' '` or NUL, the aboveground dry biomass `DRYBIO(1)` was 447.5671 (131),
622.7170 (111) and 572.9487 (316). With `'P'` it was 473.3537, 567.0146
and 549.4144; `VOL(1)` was unchanged. A disposable instrumented build saw
many byte values at this site in IE `ie`/`iet01`, PN `pnt01` and SN
`snt01`/`sn`, including 80 (`'P'`) and digits in SN.

No FVS output effect has been demonstrated. In this branch FVS takes its
volumes from VOLINIT, and it uses the NSVB biomass only under FIAVBC
(`BIODRYIN = BIODRY` when `LFIANVB`). FIAVBC gives every non-woodland
species an NSVB equation, which takes the other branch; its woodland
species are Jenkins group 10, for which NVB_DefaultEq returns before NVBC.
Direct NVEL callers receive the affected biomass.

**Repair:** VOLINITNVB now sets `NVBEQN = ' '` immediately before calling
NVB_DefaultEq. NVB_DefaultEq, NVBC, SPEQCOEF and the deliberate `'P'` that
NVBEQDEF writes for FIAVBC planted stands are unchanged. Results equal the
former behavior with a blank, NUL, digit or other non-`P` byte.

`tests/parity/check_nvel_repairs.py --component nvbeqn` fills the stack with
blank, `P`, `0`, `7`, NUL and 255 before each of 120 default-equation calls.
These cover five regions, 30 species, two tree sizes and live/dead trees; all
return ERRFLAG 0. The repaired routine gives identical bits for every fill,
equal to the frozen pre-repair routine with a blank. A `P` fill changes
the pre-repair results in 114 cases, which shows the fill reaches the byte.
The other fills change none.

All 24 standard-suite variants match the immediate baseline (bug 11 already
applied), and the pristine-original suite remains 22/24 with the known
BC/ON limits. FIAVBC versions of IE `iet01` and SN `snt01` (natural and
planted origin) also produce identical outputs before and after the repair.

## 52. NVB_RefSpcData leaves its outputs undefined for species codes below 10

**Status:** repaired 7 December 2026 (FIX04): codes below 10 now return
species 999's values, with the same error flag.
`check_nvel_repairs.py --component inputs` covers it. Confirmed on 16 November
2026 during O10's direct checks. Present in NVEL `9655442` and pinned original `38548071`
(`nsvb.f` NVB_RefSpcData and GetRegnWF).

**Location:** `volume/NVEL/nsvb.f90:NVB_RefSpcData`, used by GetRegnWF in
the same file and by VOLINITNVB in `volinit.f90`. All 23 variants that use
NVEL select them; NVEL's own `vollibcs.f90` entry points call them too.

For a species code below 10, NVB_RefSpcData sets `ERRFLG = 6` and returns
before assigning SPGRPCD, WDSG, SFTHRD, CF, SPGRNWF or SPDRYWF. An unknown
code of 10 or more instead receives species 999's values. GetRegnWF ignores
the error flag and copies its own unassigned SPGRNWF into WtFac and DeadWF.
VOLINITNVB's DBH-only branch uses the unassigned CF, SPGRNWF and SPDRYWF in
the same way. Its default-equation branch tests SPGRPCD after the lookup has
failed.

**Confirmation:** in a pre-change NVEL build, two direct VOLINIT cruise-weight
cases (`CTYPE='C'`) stopped with a floating-point trap at GetRegnWF's
`DeadWF = WtFac*...`. One supplied species 1 (`CONSPEC='1   '`). The other
used R6's default equation `616BEHW000`, whose species field gives 0 when
CONSPEC is not numeric. NVBC rejects codes below 10 before its own
GetRegnWF calls.

**FVS reachability:** not demonstrated. FVS passes VOLINITNVB the variant's
FIA code with cruise type `F` or `I`. Reaching the defect needs a missing or
one-digit FIA code on a DBH-only tree or a failed default-equation lookup.
Direct NVEL callers can reach it with cruise type `C` or such a code. The
O09–O12 direct cases avoid these inputs, because no comparison of them is
meaningful.

**Suggested fix:** return species 999's values for codes below 10, as for
other unknown codes, or define every output before returning. Callers
should also honor `ERRFLG`. This is a separate correctness change.

## 53. R1KEMP's cubic sawlog volume subtracts an unassigned percentage

**Status:** repaired 7 December 2026 (FIX04): `NONSAW = 0`, so sawlog volume
equals gross cubic volume before the minimums.
`check_nvel_repairs.py --component inputs` covers it. Confirmed on 16 November
2026 during O10's direct checks. Present in NVEL `9655442` and pinned original `38548071`
(`r1kemp.f`, the NONSAW lines).

**Location:** `volume/NVEL/r1kemp.f90`, reached through DVEST for region 1
equations `102`–`106...DVE`. These are, for example, IE's defaults for grand
fir and several other species (`102DVEW017`, `102DVEW108`, `102DVEW106`).
All 23 variants that use NVEL select it.

The statements that set NONSAW (`NONSAW = IDEF`) are commented out, but
`CBSAW = CBGRS - NONSAW / 100.0 * CBGRS` still uses it. NONSAW is an unsaved
local, so `VOL(5)`, the cubic sawlog volume, depends on whatever integer the
stack holds.

**Confirmation:** during O10's direct checks the current NVEL build gave
`VOL(5)` = 2.0423009 in one run and 2.0629303 in another for
`102DVEW017` (6-inch tree), consistent with NONSAW of 1 and 0. In 80 runs of
the same executable, 14 differed, only in `VOL(5)` and only for that
equation. The pre-change build's 100 runs happened to agree, because each
build leaves different values on the stack.

**FVS impact:** none demonstrated. FVS uses `VOL(1)`, `VOL(2)`, `VOL(4)`,
`VOL(7)` and `VOL(10)` from NVEL, and VOLINITNVB does not use `VOL(5)`.
Direct NVEL callers receive the undefined value. As a test-only control,
`check_nvel_parsing.py` sets NONSAW to 0 in both of its temporary builds, so
it can compare `VOL(5)` meaningfully. Repository sources are unchanged.

**Suggested fix:** decide NONSAW's intended source. With no defect input,
`NONSAW = 0` (sawlog volume equal to gross cubic volume) appears to be the
intent. This is a separate correctness change.

## 54. Canadian live-tree VOLS still calls CFTOPK with nine arguments

**Variants:** BC and ON

**Location:** `canada/bc/vols.f90:143`, `canada/on/vols.f90:155`, and the
ten-argument interface in `ie/cftopk.f90`.

**Status:** confirmed by source inspection and compiler diagnostics during
R02 on 16 November 2026. The same calls occur in pinned original F77.
Repaired 17 November 2026 in the focused correctness pass; R02 had repaired
the separate snag callers in sections 42/46.

**Repair:** both live-tree callers pass a separate zero SCF and an explicitly
checked ten-argument interface, retaining their native two-product volume
contracts. The cone flag starts false before a provider can override it.
ON also excludes the below-minimum merchantable placeholder from top-kill
integration, as in section 46. A direct native ON provider/Behre oracle
matches both VOLS products; the pre-repair caller traps in CFTOPK. BC's
ordinary CFVOL still returns VMAX=0, so its live correction remains unreachable
through that provider; compilation checks the repaired BC contract.

Both live-tree callers still pass `(ISPC,D,H,VN,VM,VMAX,LCONE,BARK,ITRUNC(I))`,
omitting SCF and shifting the remaining arguments as in section 42. Compiling
ON's selected VOLS and CFTOPK together diagnoses LOGICAL/REAL/INTEGER argument
mismatches. The calls require top kill and positive VMAX; BC's current CFVOL
sets VMAX to zero, so its normal path does not reach this call. Runtime impact
on ON live trees has not been measured. Standard-deck completion does not
verify this separate broken-top path.

**Suggested fix:** separately establish the Canadian live-tree volume
contracts and pass a complete, explicitly checked interface. Do not bundle
that model change with the snag-volume optimization.

## 55. ON's shared snag wrapper passes the newer NATCRS interface to the older entry

**Variant:** ON

**Location:** `fire/base/fmsvol.f90` calls NATCRS for METHC 6/10, but
`canada/on/varvol.f90:NATCRS` implements the older thirteen-argument entry.

**Status:** confirmed by source inspection and a combined-translation-unit
compiler check during O16 on 16 November 2026. The mismatch is inherited from
the pre-modernization sources. Repaired 17 November 2026 in the focused
correctness pass. The standard ON deck uses the native OCFVOL path instead.

**Repair:** an ON-only contained adapter calls the native thirteen-argument
entry through its explicit interface, with IT=0 for a snag. The U.S. call is
unchanged. Direct real-NVEL cases cover methods 6 and 10, intact and truncated
heights, and both total/merchantable FMSVL2 selections. Section 68 records the
additional internal R9CLARK mismatch exposed while verifying this path.

The shared call supplies the newer twenty-one-argument total/merchantable/sawtimber,
biomass and live/dead contract. ON expects total, merchantable and board-foot
volumes followed immediately by species and geometry. SCF and BBFV therefore
shift the old species and diameter arguments, with additional incompatible
positions later. gfortran diagnoses the REAL/INTEGER/LOGICAL mismatches when
the actual caller and callee are compiled together.

**Suggested fix:** reconcile ON's older NATCRS product meanings and argument
contract as a separate model repair. O17 leaves this path unchanged and does
not reuse its output. R02's supported native Canadian paths remain covered.

## 56. FVSVOL debug output prints the undefined retired I1 local

**Variants:** all 22 U.S. variants selecting `vvolume/fvsvol.f90`.

**Location:** NATCRS's cubic and board-foot debug records in
`vvolume/fvsvol.f90:283-284,444-445`.

**Status:** reproduced during O17 on 16 November 2026, including different
debug records from two fresh runs of the identical immediate-baseline binary.
Present in pinned original F77. Repaired 7 December 2026 (FIX08); no model calculation
uses this retired local.

The former I1 arguments were replaced by initialized HTLOG/HTREF in 2022 and
the I1 assignments were commented out. Both FVSVOL debug WRITE statements
still print I1, so their final integer depends on leftover stack contents.
One observed record prints 1 in the baseline and 0 after O17, while an
unchanged-baseline repeat differs later in the same field. Ordinary model
outputs and restart files match.

The extended FVSVOL debug comparison therefore gives I1 a test-only zero in
both temporary builds. This controls an undefined diagnostic input without
changing the comparator, masking a field or shipping a model/diagnostic fix.
Other defined debug output must still match exactly. Uncontrolled native
FVSVOL debug output remains unsuitable for exact whole-file comparison.

**Suggested fix:** remove the retired I1 field from the diagnostic text and
argument list as a separate diagnostic repair.

## 57. The memory-table test compares column names instead of row values

**Scope:** the test helper `tests/APImemTables/memtables_ctypes.py`, not the
model or memory-table API.

**Location:** `_rows`, line 340.

**Status:** reproduced during O18. Repaired 17 November 2026 in the focused
correctness pass.

**Repair:** SELECT uses escaped double-quoted column and table identifiers.
The focused check distinguishes values 10 and 99, accepts embedded quotes,
counts duplicate rows and preserves the helper's NULL/empty-text normalization.

The SELECT list formats column names with Python `repr`, which puts ordinary
names in single quotes. SQLite interprets these as string constants, so each
returned row contains the column names instead of their values. The test
still checks table names, declared types and row counts, but can accept
arbitrary value changes when those agree. Calling the actual helper on two
one-row REAL tables containing 10 and 99 returns the same counter.

O18 separately compares the actual SQLite schemas and typed rows between
baseline and optimized runs, in both file and memory modes, with the suite's
existing exact comparator. Its acceptance does not rely on this helper.

**Suggested fix:** quote SELECT identifiers with escaped double quotes and
add a focused changed-value check. Retain the API test's intentional NULL
normalization and ignored run-identity fields.

## 58. GNU Fortran initialization crashes on a host-associated external function

**Scope:** diagnostic compiler compatibility, not demonstrated model-value
corruption in an ordinary build.

**Location:** `vbase/morts.f90:49`, BRATIO's real type declaration and calls
from contained procedures; 23 variants select this file (all except AK).

**Status:** reproduced during O20 with GNU Fortran 15.2.0 and 16.2.0.
`-O0 -finit-real=snan` produces an internal compiler error in
`fold_convert_loc`. Integer initialization alone compiles.

A small reproducer declares `real :: fn` in an outer subroutine and calls
`fn(1.)` from a contained subroutine. It also crashes with real initialization;
declaring `real, external :: fn` avoids the crash. The same explicit external
attribute lets the actual shared MORTS compile with both diagnostic flags.
It does not initialize or alter the external function's result.

O20 applies that declaration only in both temporary controls, and separately
checks the plain control against unchanged sources. No blanket SAVE or
production diagnostic flags are introduced.

**Suggested fix:** make the external attribute explicit in a separate compiler
compatibility change, or verify a compiler that handles this case correctly.

**Closed 7 December 2026 (FIX08).** The crash is gone. The kernels now import BRATIO from
`BRATIO_MOD`, and GNU Fortran 15.2.0 compiles `vbase/morts_vbase_mod.f90` with
`-O0 -finit-real=snan`. No change was needed.


## 59. BC DMNB reads an undefined zero-count probability for its central ring

**Variant:** BC; the only current manifest selecting
`canada/newmist/dmnb.f90`.

**Location:** DMNB's `j=0` branch at lines 141-144 and reweighting at line 167.

**Status:** reproduced on native `YSM-SkyRanch.key` during O20. The same
assignments and read occur in pinned original F77. **Repaired by R03 (R03e)
on 17 November 2026; see below.**

For `RQ=1`, the inner disk is a point. The routine sets `NB(1,1)=1` and
`EMark(1)=1`, but leaves `NB(0,1)` undefined. Reweighting then evaluates
`1/(1-NB(0,1))` before setting that entry to zero. The undefined value feeds
the central-ring weights used by the dwarf-mistletoe model.

With signaling-NaN initialization, the native deck traps at line 167.
LLDB traces DMNB through DMTREG, MISTOE, GRADD and TREGRO. Temporary value-only
instrumentation confirms `RQ=1`, `i=1`, and `NB(0,1)` bits `7FA00000`
immediately before the read. The ordinary baseline completes; the size of
any ordinary-build numerical error has not been measured.

**Repair (R03e):** the point now sets `NB(0,1)=0` with `NB(1,1)=1`, so the
reweighting factor is exactly 1. All 24 suites match the preceding stage:
the ordinary BC build already read zero there. With signaling-NaN locals,
YSM-SkyRanch traps at line 167 before the repair; afterwards it runs past
DMNB to the separate DMTREG field read (bug 62), and completes once that is
repaired.

## 60. RDPR relies on an unsaved previous-year diseased-area array

**Variants:** BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC and WS
select `rd/rdpr.f90`; the native reproduction is IE `DBReportTest.key`.

**Location:** LYAREA declaration at line 65, cycle-zero initialization at
lines 71-76, tests at lines 158-161, and area change/update at lines 298/316.

**Status:** reproduced during O20. Present in pinned original F77.
**Repaired by R03 (R03f) on 17 November 2026; see below.**

LYAREA is initialized at cycle zero and updated to the current diseased area
before returning. It has no SAVE or other persistent storage, yet later calls
read it as last year's area. These reads control report branches and the
reported change in diseased area. Growth-calculation impact is not established.

The poisoned native build traps at line 158 in RDPR, called by FVS. Temporary
value-only instrumentation shows cycle 0, root-disease type 3, LYAREA zero
and PAREA 10.0267; at cycle 1 PAREA is 10.3467 but LYAREA has signaling-NaN
bits `7FA00000`. The prior call's assignment has not survived the new call's
initialization. Plain builds can instead read leftover storage. No ordinary
numerical error size is claimed from a matching uninitialized baseline.

**Repair (R03f):** LYAREA is now saved, with an initial zero. It holds the
previous call's area within a process and is reset at cycle 0 of each stand,
as with the static local storage of older compilers. It is not added to the
restart file, which would change the 15 variants' restart layout; the first
report after restarting in a new process therefore uses zero.

All 24 suites match the preceding stage; the plain builds' stack happened
to hold the previous area. With signaling-NaN locals, multi-stand,
multi-cycle DBReportTest traps at RDPR before the repair, in continuous and
stop/restart runs. After it, both run past RDPR (to bug 61's trap until that
repair) and match zero-initialized builds. That deck's restarted runs differ
from continuous runs in six tables both before and after this repair, so the
restart effect cannot be isolated with it; that difference was not
investigated.

**Repaired 7 December 2026 (FIX07).** `LYAREA` is now in `RDCOM_MOD` and in the restart file. The six
DBReportTest tables differed for three other reasons: new trees keep the old crown
left in their record (bug 127), tree lists lost the flag that shows an age was
measured (bug 131), and `Live_Merch_CuFt` came from a work array (bug 136). Resumed
DBReportTest runs now match the full run in every table.

## 61. FMFOUT leaves the large-fuel consumption percentage undefined at zero fuel

**Variants:** all 24 select the imperial or metric FMFOUT. Runtime confirmation
is on IE through the shared-library API.

**Location:** `fire/vbase/fmfout.f90:112-158,166-170` and
`metric/fire/vbase/fmfout.f90:111-152,169-173`.

**Status:** reproduced during O20; the same conditional assignment and
unconditional report use occur in both pinned original F77 copies.
**Repaired by R03 (R03g) on 17 November 2026; see below.** The demonstrated
effect is on report/database values.

PDUFF is zeroed before calculating consumption percentages, but PGR3 is
assigned only when `SUMG3+TOTG3>0`. It is then passed to DBSFMFUEL and printed
even when no large fuel exists. A later call can therefore read an undefined
or stale percentage.

The actual IE DBReportTest API runs, in both file and memory-table modes,
differ in exactly one consumption value: stand `s16y2015c0302u01c79p085115`,
year 2021, `Percent_Consumption_ge3` is 0 in the plain build and SQL NULL in
the poisoned build. All other compared tables agree. Temporary value-only
instrumentation confirms `SUMG3=TOTG3=0` and PGR3 still has the signaling-NaN
bits `7FA00000` before the writer; SQLite binds that NaN as NULL. This is
separate from RDPR's earlier trap in the native executable.

**Repair (R03g):** both FMFOUT copies now zero PGR3 with PDUFF, so a fire
without large fuel reports 0% consumed, as for duff. All 24 suites match the
preceding stage. Before the repair, signaling-NaN builds stop in the native
DBSFMFUEL on IE DBReportTest (continuous and stop/restart) and on a BC fire in
the inventory year, where the metric report has no 7.6+ cm fuel. After it, both
complete and match zero-initialized builds; the BC report shows 0%. IE API
file and memory-table runs match their plain counterparts.

## 62. BC DMTREG adds dwarf-mistletoe field values to unassigned work arrays

**Variant:** BC; the only manifest selecting `canada/newmist/dmtreg.f90`.

**Location:** DMTREG's SprFld/IntFld work arrays and its two DMADLV calls;
the additions are at `canada/newmist/dmadlv.f90:290` and `:294`.

**Status:** found during R03 on 17 November 2026, after bug 59's repair let
signaling-NaN builds of native `YSM-SkyRanch.key` run farther. Present in
pinned original F77. **Repaired by R03 (R03h) on 17 November 2026.**

DMADLV adds to both work fields at every call. DMTREG zeroes SprFld only for
each source in its spread loop, and IntFld only before its final
intensification pass. The spread loop therefore adds to IntFld before any
assignment, and the intensification pass adds to SprFld, which is never
assigned when a target has no sampled sources. Those sums are not read: IntFld
is zeroed again before use, and SprFld is not read after intensification. The
model values are unaffected, but a signaling-NaN leftover stops the run. LLDB
places the traps at line 290 (IFld) and then line 294 (SFld).

**Repair (R03h):** DMTREG zeroes both work fields once at entry; the existing
zeroing before use is unchanged. All 24 suites match the preceding stage.
Both BC decks give the same results with zero and signaling-NaN real
initialization; before the repair YSM-SkyRanch traps with signaling NaNs.

## 63. GNU Fortran does not initialize locals of procedures with ENTRY

**Scope:** diagnostic coverage limit, not a model defect.

**Status:** found during R03 on 17 November 2026 with GNU Fortran 15.2.0.

`-finit-integer` and `-finit-real` do not initialize the locals of a
procedure that contains an ENTRY statement. A minimal reproducer initializes
an ordinary subroutine's locals but leaves the same declarations in a
subroutine with an ENTRY untouched. `-ftrivial-auto-var-init` does not
initialize gfortran locals at all. 146 of the 1,541 selected source files
contain ENTRY statements. They include HTGF, CROWN, REGENT, CUTSTK, SDICAL,
RANN, AK MORTS and the host part of shared MORTS. O20's and R03's poisoned
builds therefore cannot detect undefined reads in those procedures.

R03's AK MORTS check presets the affected locals in temporary builds instead.
Other ENTRY procedures are covered only by their ordinary results and by
O21's exact optimized-build comparisons.

## 64. NE AUTSTK accumulates stocking into unassigned locals

**Variant:** NE; the only manifest selecting `ne/cutstk.f90`.

**Location:** ENTRY AUTSTK, SPTPA and SPATOT; called by CUTS for THINAUTO.

**Status:** found on 17 November 2026 from GNU Fortran's `-O2` warning
"'spatot' is used uninitialized" while preparing O21. Present in pinned
original F77. **Repaired by R03 (R03i) on 17 November 2026.** CUTSTK has
ENTRY statements, so the poisoned builds of O20 and R03 could not see this
(bug 63).

AUTSTK adds each tree's density to `SPTPA(group)` and sums SPTPA(1:7) into
SPATOT, but never assigns either before adding. The full stocking it returns,
which THINAUTO compares with current stocking, therefore depends on leftover
stack values.

**Repair (R03i):** AUTSTK zeroes SPTPA and SPATOT before accumulating. All 24
suites match the preceding stage; no suite deck uses THINAUTO. Temporary NE
THINAUTO builds preset both locals to 0 or 1 at entry. Before the repair, the
full stocking returned in 1990 was 76,344 or 75,188 trees/acre; afterwards it
is 76,344 for both.

These values are implausibly large: RSD sums density ratios as a fraction,
but `TPAPRD = (100.0/RSD)*OLDTPA` treats it as a percentage. In that deck
THINAUTO therefore never thinned, even at 10–20% limits. Two further defects
remained. Group 4 was divided by group 3's predicted density,
`SPTPA(4)/TPRED(3)`. Miscellaneous trees were also distributed twice:
proportionally, and then again by one seventh each.

**Repaired 7 December 2026 (FIX05)** as D7 proposes. RSD is a fraction, group 4
uses its own density, and miscellaneous trees are distributed once: in
proportion, or evenly if there are no others. In `NEFix05`, full stocking is 825
trees per acre. THINAUTO with limits of 60 and 80 percent now cuts the stand
from 849 to 495 trees in 1990.

## 65. DBSREFERENCE orphans one prepared statement per species row

**Variants:** all 24; every manifest selects `vdbsqlite/dbsreference.f90`.

**Location:** the species loop in `vdbsqlite/dbsreference.f90`, with
`fsql3_prepare_` in `dbsqlite/fvsqlite3.c`.

**Status:** found on 17 November 2026 while classifying O29's transaction
candidates. Present in pinned original F77, whose `dbsreference.f` prepares
inside `DO I=1,MAXSP` and finalizes once after `ENDDO`. Reproduced with
`tests/parity/check_db_transactions.py`, by both the pre-O32 and the batched
routine. Table contents are not affected. **Repaired by R06 on 17 November
2026:** each row's statement is finalized after its step. The fixture now
reports no outstanding statements and a clean close, while the unrepaired
routine still shows 21/42 and `SQLITE_BUSY`. The repeated SN stand peaks at
11.8, 12.5 and 14.3 MiB for 10, 40 and 160 stands, with identical outputs.

DBSREFERENCE prepares a new INSERT for every non-blank species, which FVS
does for every stand, and finalizes only the last one. `fsql3_prepare_`
overwrites the connection's single `stmtset` pointer, so every other
statement is orphaned, as in bug 9. Each stand leaves one fewer outstanding
statements than it has species: 21 for the fixture's 22 IE species and 42
after a second stand. A direct close then returns `SQLITE_BUSY` (5). SQLite
holds 95,760 more bytes after the fixture's second stand.

Full SN runs show the cost. One inventory stand (90 species rows) was
repeated with one cycle per stand. Peak resident memory was 15.8, 28.7 and
79.6 MiB for 10, 40 and 160 stands: about 0.42 MiB per stand. A temporary
diagnostic build that finalizes each statement after its step used 11.8,
12.4 and 14.1 MiB, with the same row counts. The orphaned statements
therefore account for about 97% of that growth. At this rate a run of 10,000
such stands would hold roughly 4 GiB.

**Suggested fix:** finalize each statement after its step, or prepare once
with the species text bound as parameters and reset it per row. Verify
unchanged tables with the full suite, the fixture's statement counts and
repeated-stand memory. Keep it separate from F77-preserving changes, and
review it with bug 9's statement ownership.

## 66. Batched database writers leave their transaction open after a failure

**Variants:** all 24; the writers are shared.

**Location:** returns taken after a writer's `Begin;` without a `Commit;`:
- after CREATE TABLE fails: DBSCMPU (`dbsqlite/dbscmpu.f90:114`), DBSCUTS
  (`dbscuts.f90:177`), DBSFMCANPR (`dbsfmcanpr.f90:105`), DBSFMDSNAG
  (`dbsfmdsnag.f90:148`), DBSFMDWCOV (`dbsfmdwcov.f90:107`), DBSFMDWVOL
  (`dbsfmdwvol.f90:112`), DBSFMHRPT (`dbsfmhrpt.f90:107`) and DBSFMMORT
  (`dbsfmmort.f90:153`);
- after the INSERT fails to prepare: DBSCALIB (`dbscalib.f90:129`),
  DBSECHARV_open (`dbsecharv.f90:98`; DBSECHARV_close then skips its COMMIT
  because IDBSECON is 0), DBSFMCANPR (`:116`), DBSFMDSNAG (`:175`),
  DBSFMHRPT (`:120`), DBSFMMORT (`:181`), DBSMIS1 (`dbsmis.f90:127`) and
  DBSMIS3 (`dbsmis.f90:575`);
- after a row INSERT fails: DBSCUTS (`dbscuts.f90:319`).

DBSATRTLS, DBSTRLS and the three FIA writers commit before such returns.

**Status:** found on 17 November 2026 while examining transaction ownership
for O29–O32. The same returns are in pinned original F77, for example
`dbsfmcanpr.f:108`, `dbscmpu.f:125` and `dbscuts.f:128,243`. DBSFMCANPR's
prepare failure is reproduced with `tests/parity/check_db_transactions.py`;
the other locations are from inspection. **Repaired on 4 December 2026,
before MOD19 moved the database state:** `DB_TRANSACTION_MOD`
(`dbsqlite/db_transaction_mod.f90`) records whether the writer's BEGIN
succeeded. At each return listed above, the 12 writers now roll back only a
transaction they began. At the end they commit only their own transaction,
and they roll back a refused COMMIT, as DBSREFERENCE does. A caller's
transaction is left for the caller. DBSECHARV keeps that ownership from its
open to its close, which ECCALC calls in the same block. The check now makes
DBSFMCANPR fail at its INSERT, at CREATE TABLE and at a refused COMMIT. It
also fails inside a caller's transaction, and DBSECHARV_open fails at its
prepare. Each failure leaves autocommit on and no outstanding statement.
DBSREFERENCE's 22 later rows are visible to another connection and remain
in the database after exit. The caller's rollback removes its rows, and no
failed batch leaves a table. With only this repair, all 24 defaults matched
SP17 and immediate `e8edf359` on macOS arm64.

The writers that commit before such returns are unchanged. They are
DBSATRTLS, DBSTRLS, the three FIA writers and BC's DBSMISDM. DBSMIS2's metric
COMMIT, which has no matching BEGIN, is also unchanged. These writers still
commit a caller's open transaction. Stand IDs are still copied into SQL
text unescaped.

The output connection then stays inside the failed writer's transaction.
Rows from later single-row writers join it. The next batched writer's BEGIN
fails unnoticed and its COMMIT then commits everything, but rows are lost if
no commit follows before the program ends. The fixture triggers this with a
stand ID containing a quote: these writers copy stand IDs into SQL text
unescaped, so DBSFMCANPR's INSERT cannot be prepared. DBSREFERENCE's 22 rows
written afterwards are invisible to another connection and absent from the
database after exit. This happens with both the original and the batched
DBSREFERENCE, which commits only a transaction it began.

**Suggested fix:** at each such return, end the writer's own transaction,
using BEGIN's result to decide ownership as DBSREFERENCE now does. Escaping
or binding stand IDs is a separate change. Decide both together with bug 9's
statement-ownership review.

**The rest was repaired on 7 December 2026 (FIX08).**

- **Transactions:** DBSATRTLS, DBSTRLS, the three FIA writers and DBSMIS5 end only a
  transaction that they began. After a failure they still keep the rows already written.
- **Missing BC rows:** DBSMIS2's COMMIT without a BEGIN always failed outside a caller's
  transaction, which turned the table off after one row. `YSM-SkyRanch` now has 375 rows
  in `FVS_DM_Stnd_Sum_Metric`, as in its 2022 saved dump, instead of 15.
- **Stand IDs:** `SQL_TEXT` (`dbsqlite/db_text_mod.f90`) doubles the quotes in a stand ID
  wherever it enters SQL text, including `%StandID%` inside single quotes. Binding would
  have renumbered every parameter for the same result. FVS no longer replaces an
  apostrophe in the stand ID with a blank when the database opens.

Before the repair, `IEFix08` lost every output row, because its ID arrives after the
FVS_Cases row. `BCFix08` could not read its stand. `check_bug_repairs.py` covers the
transactions. Run titles, management IDs, stand CNs, keyword file names and groups still
lose their apostrophes when the case row is written.


## 67. One incremental Make build compiles a changed unit without relinking

**Variants:** all; seen in IE, PN, CA and SN with GNU Make 3.81 on macOS.

**Location:** `bin/makefile`, the object-receipt rules introduced by O26's
final bookkeeping refinement (`c3d5201f`): `$(object): %.o: | %.o.stamp` and
the ordinary `%.o.stamp` compile recipes.

**Status:** found on 17 November 2026 while measuring O32. Introduced by
modernization; not present in pinned original F77. **Repaired by R05 on 17
November 2026:** after a successful compile each ordinary recipe rewrites its
receipt with a shell redirection (`&& echo > $@`), adding no program the
original build did not use. One `make` now compiles and relinks; a following
no-op `make` does nothing. The description below records the defect.

After an ordinary Fortran or C source changes, one `make FVSxx.setup`
recompiles its object but links neither the executable nor the shared
library. Both were reproduced, with `-j4` and sequentially. The stamp recipe
does not touch its stamp; receipts are synchronized in the next prepare. The
object's only route to the stamp is order-only, and the object has no
recipe, so Make keeps the modification time it read before compiling. The
link rules therefore see no newer prerequisite. A second `make` relinks
without compiling. Until then, the executable and library still contain the
previous code: in O32's scratch builds, DBSREFERENCE in the binaries still had
the pre-change `fsql3_exec` calls.

`check_suite.py` and fresh builds are unaffected because they link into new
trees. Units compiled through `shared_compile.py` (SQLite, FOFEM and NVEL)
publish receipts immediately and were not tested.

The repair gives up one optimization: the redirection makes Make start each
compile through the shell, about 1% more fresh-build time (R05). Make's own
rules offered no shell-free alternative: an object rule with an empty recipe
is still never remade by an order-only receipt.

## 68. ON NATCRS omits R9CLARK's three log-count outputs

**Variant:** ON, using the NATCRS entry for cruise volume.

**Location:** all five R9CLARK calls in `canada/on/varvol.f90`.

**Status:** found and repaired 17 November 2026 while verifying section 55.
Present in pinned original main `c2105365`; pinned original NVEL `38548071`
already requires the three additional outputs.

The callers supplied 22 arguments, ending at UPSHT1, while R9CLARK expects
25, including integer TLOGS and real NUMLOGP/NUMLOGS. Its writes therefore
use addresses that were never passed. A direct ON NATCRS call with a valid
LS/region-9 default equation for FIA species 68, D=12 inches and H=80 feet
segfaults in the pre-repair routine. Repairing the outer FMSVOL call alone
does not make this internal call valid.

**Repair:** provide three separate local outputs at every call and declare
the actual R9CLARK interface, including its array dimensions. The counters
are not used to alter ON's products, equations or standards. Direct native
NVEL/FMSVL2 cases now return positive volumes and match the separately
called provider and Behre correction for methods 6/10, top-kill on/off and
both product selections. The normal ON regression deck selects OCFVOL and
does not reach this path.

## 69. Exported recursive Make variables leave Windows `-j` builds serial

**Variants:** all; build tooling only. Reproduced with Rtools 4.5's GNU Make
4.4.1 (MSYS) on Windows.

**Location:** `bin/makefile`, the exported source-list variables
(`sourceList`, `includes`, `mods`, `mods_mods`, `source`, `object`) and
`FVSprgs`.

**Status:** found on 19 November 2026 during MOD06. Present in pinned original
F77 (`c2105365:bin/makefile`, lines 115 and 130–135) and in the upstream
makefile since at least 2012; not introduced by modernization. **Repaired in
MOD06 on 19 November 2026:** the variables are simply expanded (`:=`). Their
values are unchanged, because every input is fixed when the makefile is read.
No model output can change.

GNU Make re-expands an exported recursive variable to build the environment of
every recipe it starts. `sourceList` was `$(shell cat $(sourceFileList))`, and
the other variables expand it, so each compile ran several `cat` processes in
Make's main loop before starting. Process creation is cheap on macOS and
Linux, so this went unnoticed there. Under MSYS on Windows it costs about as
much as a small compile: `make FVSie.setup -j12` never had more than one
compiler running (Make's `--debug=jobs` log showed one live child throughout),
and it averaged about 5 seconds per object. A minimal makefile with a single
such export kept 5 of 12 jobs running; with `:=` it ran all 12. After the
repair, 432 remaining IE objects compiled and linked in 118 seconds at `-j12`.

## 70. BC and ON restarted projections diverge from the straight run

**Variants:** BC and ON; reached by `--stoppoint`/`--restart`.

**Status:** found 19 November 2026 by the SP19 restart decks
`tests/FVSbc/BCRestart` and `tests/FVSon/ONRestart`, at `f17ff270` with the
SP19 repairs. Original F77 `c2105365` cannot reach this path for BC or ON
(bug 5). Repaired (below). MOD24 traced BC's divergence to
[bug 93](#93-a-bc-restart-loses-the-nisi-dwarf-mistletoe-model-state): the
restart omits the NISI model state, and without `NEWSPRED` the BC deck's
fresh resume matches the straight run.

Each deck runs one stand straight through, then stops it and restarts it
from the `.stop` file. The restarted projection does not reproduce the
straight run. ON's Hardwood stand, stopped in 2019, differs from the first
restarted cycle: in 2024 it has 706 rather than 716 trees per hectare, with
a different mortality column, and the difference persists. BC's YSM029-271
stand with the spatial mistletoe model, stopped in 2034, matches until 2043
and differs from 2048. Both results are deterministic: a repeated stop and
restart gives the same summary and, after run identifiers are masked, a
byte-identical `.stop` file. The U.S. stop/restart decks (for example IE's
iet02 against iet01) do not show this, which points to Canadian state that
PUTSTD/GETSTD do not save or restore.

The decks' `diff` of the two summaries records the divergence as an ignored
make error in the suite status, so any change to it is detected.

**Suggested fix:** compare the COMMON and extension state that BC and ON use
with what PUTSTD/GETSTD and the extension serializers write, find the value
that is lost, and verify with these decks that the restarted summary equals
the straight run. MOD17 and SP06 also depend on these serializers.

**Repaired 7 December 2026 (FIX07).** In ON, the restart lost `IBASP`, the basal
area class for which MORTS last chose its coefficients. The resumed Hardwood stand
had 706 trees per hectare in 2024 instead of 719. `IBASP` is now saved. BC's part is
bug 93. Both decks' resumed summaries now equal their full runs.

## 71. The build helper gives up when Windows briefly locks a fresh object

**Variants:** all; build tooling only, Windows.

**Location:** `replace_path` in `bin/fvsbuild.c`, used when a compiled or
cached object is published into a build directory.

**Status:** found 19 November 2026 during SP19, when ON's build of the pinned
corrected reference stopped with `fvsbuild: cannot install voleqdef.o` while
BC's build ran alongside it. Introduced by modernization with the helper
(O22–O28); not in pinned original F77. **Repaired on 19 November 2026.**

On Windows, publishing replaces the destination with
`MoveFileEx(..., MOVEFILE_REPLACE_EXISTING)`. That fails with a sharing
violation if any process still has the destination open, and a virus
scanner or indexer commonly opens a file just written by the compiler.
One failed attempt stopped the whole variant build. No output was ever
wrong: the build failed rather than producing a mixed object set.

**Repair:** on Windows, retry the move for up to about five seconds before
giving up. Other platforms keep the single atomic `rename`.
`check_build_support.py` still passes. Commits before the repair keep the
old helper, so a reference build can still fail this way; rerunning it is
the remedy.

## 72. The economics restart moves the wrong part of the per-tree log arrays

**Variants:** every variant that links the economics extension (all but BC
and ON); reached by `--stoppoint`/`--restart` with ECON active.

**Location:** `pg/ecnput.f90` and `pg/ecnget.f90`, the four transfers of
`logBfVol`, `logDibBf`, `logFt3Vol` and `logDibFt3` (`common/ECNCOM.f90`,
dimensioned `(MAXTRE,MAX_LOGS)`, `MAX_LOGS` = 20).

**Status:** found 29 November 2026 during SP06, by inspection. Present in
the pinned original F77 reference. Repaired (below). SP06 had made the
transfer independent of the storage size.

Each array is written and read as one run of `ITRN*MAX_LOGS` words starting
at element `(1,1)`. In storage order that run is the first column (log 1)
of every record, then the start of the second column, and so on, not logs
1–20 of the `ITRN` live trees. A restart therefore restores log 1 of every
tree but loses logs 2–20 of most trees, and carries values of record slots
beyond `ITRN`. Before SP06 the words moved also depended on `MAXTRE` once
`ITRN*MAX_LOGS` exceeded it (`ITRN` above 150 at 3,000 records); SP06's
`BFWRTR`/`BFRDTR` (`pg/putgettr_mod.f90`) move the same words as the native
layout at any storage size.

ECVOL refills each tree's logs from VOLS, and CUTS calls ECVOLS before a
harvest when the extension is active, so the restored values may always be
overwritten before ECHARV reads them. Whether a restarted economic
projection can differ from the straight run has not been measured.

**Suggested fix:** transfer `(1:ITRN, 1:MAX_LOGS)` column by column (or not
at all, if ECVOLS always recomputes them first), then check an ECON
stop/restart deck against its straight run. This changes the restart file
layout, so it needs its own decision.

**Repaired 7 December 2026 (FIX07).** The loss did change reports. ECVOLS belongs to
CHEAPO, so nothing recalculates the logs before a harvest. IE's `EconDB`, stopped at
the start of 2064, put 3,562 board feet in one Douglas-fir diameter class instead of
3,351. Restart files now hold every log of the live trees.

## 73. ON's fire initialization leaves four species' snag classes undefined

**Variants:** ON; LS shares the routine but has only the 68 species it
covers.

**Location:** `fire/ls/fmvinit.f90`, the species loop `do I = 1,CFG_MAXSP`
(originally `MAXSP`). Since SP11 + MOD14 the unchanged routine is FMVINIT_LS
in `fire/ls/fmvinit_ls_mod.f90`, which ON's binder binds to FMVINIT.

**Status:** found 29 November 2026 during SP06, when ON's `ONRestart.stop`
differed in 16 bytes under poisoned storage (all three sizes raised).
Present in the pinned original F77 reference. Fixed on 3 December 2026
before the SP14 common-source checkpoint.

ON has 72 species, and its first 68 follow LS's order, but the routine's
`select case (I)` stops at case 68. For ON's species 69–72 (`JP`, `WP`,
`SP`, `BP`) nothing assigns `V2T`, `LEAFLF` or `DKRCLS` (they keep their
initial or previous COMMON values), or the locals `TFALLCLS` and `SNAGCLS`,
which are then read undefined by the `select case` statements that set
`TFALL`, `DECAYX`, `FALLX`, `ALLDWN` and `HTX`. Which branch those reads
take depends on whatever the stack holds, so it changes with memory layout.
In the native build they matched no case, leaving zeros; with poisoned
storage two of the four species took the first `TFALLCLS` branch, giving
`TFALL` 2, 2, 5, 10, 10 instead of 0 for classes 1–5. That is the whole
difference in `ONRestart.stop` and in SP06's `ONLimitRestart.stop`: with
both locals zeroed in a disposable copy, ON's poisoned run matched both
references in all 27 files. No other output changed: ON's decks use only
BE, MH and IW (Hardwood data) and plant nothing.

SP14 reproduced this with the ordinary `-O2 -ffp-contract=off` build of
the common-source prototype on 2 December 2026. Both restart files
again differed by 16 bytes each after run-identifier normalization. The
changed `TFALL` values were the same as in the poisoned-storage run.
The ON build with only the new establishment-table capacities matched
the pre-SP14a reference.

**Fix:** ON's `SITSET` explicitly pairs each plantation index with its
natural species. Share the fire coefficients for those pairs, including
their softwood classification (`LSW`).

| ON plantation index | Natural counterpart |
|---|---|
| 69 `JP`, jack pine | 1 `PJ` |
| 70 `WP`, eastern white pine | 5 `PW` |
| 71 `SP`, white spruce | 6 `SW` |
| 72 `BP`, black spruce | 9 `SB` |

The native correction matched all nine LS outputs and 39 of 41 ON outputs
against pre-fix `4ce21c56` and `513a51c5`. The two ON restart files kept
their lengths and each changed 126 normalized bytes in the four species'
fire state. The focused `on-fire-classes` case checks the initialized values
after seeding all four slots with different values. It passes with the fix
and fails on the old initializer.

## 74. The ALSOTRY keyword reads an echo flag that EVALSO does not receive

**Variants:** all 24.

**Location:** `base/evtact.f90`, entry `EVALSO`: its `goto 5` joins
`EVTHEN`'s code, which reads `LKECHO` (`if (LKECHO) write(JOSTND,6)` and
later). `LKECHO` is a dummy argument of `EVTHEN` and `EVEND`, not of
`EVALSO (DEBUG,JOSTND,IREAD,IRECNT,KEYWRD,ARRAY,LNOTBK,KARD,IPRMPT)`. The
three INITRE copies (`vbase`, `metric/vbase`, `canada/bc`) call `EVALSO`
with those nine arguments.

**Status:** found 29 November 2026 by MOD08's ENTRY-group review
(`module_inventory.py --entries`). Present in the pinned original F77
(`base/evtact.f`, the same entry, `GOTO 5` and `IF(LKECHO)`). Repaired during Phase 9 closure.

A dummy argument that the called entry does not list has no actual argument;
gfortran passes a null address for it. An IE deck with `IF`, `THEN`,
`THINBBA`, `ALSOTRY`, `THINBBA` and `ENDIF` stops with a segmentation fault
(exit 139) on the macOS arm64 build of `ae45f35a`; the same deck without the
`ALSOTRY` line and its activity completes. No test deck uses `ALSOTRY`, so
the suite never reaches the path.

**Suggested fix:** give `EVALSO` the trailing `LKECHO` argument that
`EVTHEN` and `EVEND` already have, and pass it from the three INITRE
callers. That changes the entry's argument list, so it is a separate
correctness change; MOD08 leaves the EVTACT group blocked until it is made.

**Repair, 4 December 2026.** The three INITRE implementations pass their
keyword echo flag to EVALSO. The group lives in `EVTACT_MOD`, including
EVEND for the implicit close of a preceding IF group in EVIF. IE, BC and
ON cases with an ALSOTRY branch reproduced the pre-repair crash. The
repaired cases complete with the expected echo, including `NOECHO` and a
continued `PARMS` branch multiplier.

## 75. ON's Gevorkiantz volume path passes GVRVOL a flag its entry does not receive

**Variants:** ON.

**Location:** `canada/on/varvol.f90`, entries `OCFVOL` and `OBFVOL`. When
`METHC(ISPC)` (cubic) or `METHB(ISPC)` (board-foot) is 5, each calls
`GVRVOL(...,CTKFLG,BTKFLG,IT)`. `OCFVOL` receives `CTKFLG` but not
`BTKFLG`; `OBFVOL` receives `BTKFLG` but not `CTKFLG`. `ls/gvrvol.f90`
reads both only in its unused-argument suppression (`LDANUW = BTKFLG`,
`LDANUW = CTKFLG`).

**Status:** found 29 November 2026 by MOD08's ENTRY-group review. Present in
the pinned original F77 (`canada/on/varvol.f`, both `CALL GVRVOL`
statements). Repaired 1 December 2026 by SP12a, as a separate change before
SP12c moved the group (see the repair paragraph below).

The missing dummy is passed as a null address, so GVRVOL's two reads are
reads through it. They are dead stores, which `-O2` removes: ON's Hardwood
deck with `VOLUME 0 0 9.0 7.6 30.0 80.0 5.0` completes on the macOS build of
`ae45f35a`, and its volumes change as method 5 should. An unoptimized build,
another compiler, or any GVRVOL change that uses either flag would read or
write through the null address. ON's default methods are 8, and no test deck
selects 5.

**Suggested fix:** pass a local logical in place of the flag the entry does
not receive; GVRVOL ignores both, so results cannot change. Make it with
the batch that renames ON's volume entries (SP10/SP12), as a separate
correctness change.

**Repair (SP12a, 1 December 2026):** VARVOL has a local logical, `LNOFLG`,
set to `.false.` before each GVRVOL call; OCFVOL passes it for BTKFLG and
OBFVOL for CTKFLG. A new ON deck, `ONGevorkiantz`, selects method 5 for
cubic and board-foot volume with a thinning, a cut list and the snag
reports, so both entries reach GVRVOL. Built with `-O0`, the pre-repair ON
program stops on it with a segmentation fault at `gvrvol_mod.f90:48`
(`LDANUW = BTKFLG`, address 0); the repaired one completes, and its summary
tables equal those of the default `-O2` build. At `-O2` ON's 37 suite
outputs, the new deck's included, match corrected `513a51c5` and immediate
`d3de4dd3`, as expected, since GVRVOL ignores both flags. With the repair the
MOD08 review no longer flags the group, and SP12c moved it intact.

## 76. After an invalid COMPUTE name, ALGEXP keeps reading the closed keyword file

**Variants:** all 24.

**Location:** `base/algexp_mod.f90` (moved from `base/algexp.f90` by MOD11a),
label 310: `call ERRGRO (.false.,39)` followed by `goto 1`.

**Status:** found 30 November 2026 while writing MOD11's diagnostic deck
`tests/FVSie/IEDiag.key`. Present in the pinned original F77
(`base/algexp.f`: `310 CONTINUE`, `CALL ERRGRO (.FALSE.,39)`, `GOTO 1`).
Repaired 7 December 2026 (FIX04) with the suggested fix. IEDiag no longer leaves
`fort.15` and `fort.16`.

`ERRGRO(.false.,...)` passes the error code to `fvsSetRtnCode`, which closes
every file once the code is nonzero (`CMDLINE_MOD`). ALGEXP then goes back
to read the next expression record from the keyword unit it no longer has.
gfortran reopens the unit under its default name, creating an empty
`fort.15` in the working directory, reaches its end at once, and ALGEXP's
end-of-file branch calls `ERRGRO(.false.,2)`. That FVS02 message ("NO
"STOP" RECORD IN KEYWORD FILE") goes to the closed output unit, creating
`fort.16`. The projection has already stopped, so no result changes; the
run leaves two stray files and a misleading FVS02 message outside the
output file. A coverage build confirms that ALGEXP's end-of-file branch is
the only `ERRGRO(.false.,2)` reached. IEDiag's second stand reproduces it
(`STOP 30`) in the working tree and in both suite references.

**Suggested fix:** after `ERRGRO(.false.,39)`, call `fvsGetRtnCode` and
return when the code is nonzero, as the end-of-file branch already does.
That removes `fort.15`, `fort.16` and the stray FVS02 line from IEDiag's
outputs, so it is a separate change.

## 77. ESUCKR passes DBSSPRT a two-character species label it reads as three

**Variants:** the 22 U.S. variants (`estb/esuckr.f90` and `strp/esuckr.f90`;
since SP09 + MOD14, ESUCKR_ESTB and ESUCKR_STRP in
`estb/esuckr_estb_mod.f90` and `strp/esuckr_strp_mod.f90`, moved unchanged
with their DBSSPRT calls). BC and ON use `metric/strp/esuckr.f90`, whose
label is already three characters.

**Location:** ESUCKR declares `character(len=2) :: CLABEL` and calls
`DBSSPRT(CLABEL,...)` for each sprouting species. DBSSPRT
(`dbsqlite/dbssprt_mod.f90` since MOD11g) declares `character(len=3) :: CSP`
and tests `CSP .eq. "ALL"`, which reads one byte past the caller's label.

**Status:** found 30 November 2026 when MOD11g gave DBSSPRT a checked
interface: gfortran warns "Character length of actual argument shorter than
of dummy argument 'csp' (2/3)" in the 22 U.S. builds. Present in the pinned
original F77 (`estb/esuckr.f` and `strp/esuckr.f`: `CHARACTER CLABEL*2`;
`dbsqlite/dbssprt.f`: `CHARACTER*3 CSP`). Repaired during Phase 9 closure.

The undefined byte only matters if the first two characters are `AL`; no
variant defines a species code starting with `AL`, so the test is always
false and the sprout rows are unaffected. The call is still invalid
Fortran, so MOD11g leaves the two U.S. ESUCKR copies on DBSSPRT's legacy
external, which does not check it; the BC/ON copy imports DBSSPRT_MOD.

**Suggested fix:** declare `CLABEL` with length 3, as the metric copy does,
and have the two U.S. copies import DBSSPRT_MOD. The written species codes
cannot change, so the suite should still match; make it a separate change.

**Repair, 4 December 2026.** ESUCKR_ESTB and ESUCKR_STRP declare `CLABEL`
with length 3, as the metric copy does, and import DBSSPRT from DBSSPRT_MOD.
The listing's `A2` edit descriptor prints the same two characters. The
legacy external `dbsqlite/dbssprt.f90` was removed. All 24 defaults
matched SP17 and `3ae58670`.

## 78. CUTQFA passes CLSSTK an integer as its real lower height limit

**Variants:** every variant (`base/cutqfa.f90`).

**Location:** CUTQFA's two `CLSSTK` calls pass `...,DCLS(I)+DIACW/2.,0,999.,0)`.
The sixth argument is CLSSTK's lower height limit `HL`, declared REAL in
every CUTSTK implementation (`ie/cutstk_ie_mod.f90` and its five siblings
since MOD12a); CUTQFA passes the INTEGER constant `0`.

**Status:** found 30 November 2026 when MOD12a gave CUTSTK's ENTRY points a
checked interface: gfortran rejects both calls ("Type mismatch in argument
'hl'; passed INTEGER(4) to REAL(4)"). Present in the pinned original F77
(`base/cutqfa.f`: `CALL CLSSTK (CSTOCK,1,ISPCUT,DCLS(I)-DIACW/2.,
DCLS(I)+DIACW/2.,0,999.,0)`). Repaired during Phase 9 closure.

CLSSTK only compares heights with it (`H.lt.HL`). The integer zero and the
real zero have the same 32-bit representation, so CLSSTK reads 0.0 and the
Q-factor targets are unaffected. The call is still invalid Fortran, so
MOD12a leaves CUTQFA on CLSSTK's legacy external, which the dispatcher file
keeps and which does not check it.

**Suggested fix:** pass `0.` and have CUTQFA import CUTSTK_MOD. The value
read cannot change, so the suite should still match; make it a separate
change.

**Repair, 4 December 2026.** CUTQFA passes `0.` and imports CLSSTK from
CUTSTK_MOD. `dispatch/cutstk_ext.f90`, the last legacy CUTSTK-family
external, was removed. All 24 defaults matched SP17 and `3ae58670`.

## 79. IE's BFVOL reads RXDIBS's integer log count as a REAL

**Variants:** IE (`ie/bfvol_ie_mod.f90` since MOD12c, formerly
`ie/bfvol.f90`).

**Location:** BFVOL declares `real :: ...,NUMLOG,...` and calls
`RXDIBS(D,FC,H,TD,SMDIA,GLOGLN,NUMLOG,JOSTND)`; RXDIBS (`base/rxdibs_mod.f90`
since MOD12f) declares and returns `integer :: NUMLOG`, the number of 16-foot
logs. BFVOL then loops `do I = 1,INT(NUMLOG)` and tests `I .lt. INT(NUMLOG)`.
Every other caller (the BM, EM, NC, SO, UT, WC and shared BFVOL copies, and
IE's and KT's CFVOL) declares it INTEGER.

**Status:** found 30 November 2026 when MOD12f gave RXDIBS a checked
interface: gfortran rejects IE's call ("Type mismatch in argument 'numlog';
passed REAL(4) to INTEGER(4)"). Present in the pinned original F77
(`ie/bfvol.f`: `REAL DIB,FC,NUMLOG,...`; `base/rxdibs.f`: `INTEGER
JOSTND,NUMLOG,I`). Reproduced and repaired during Phase 9 closure.

The call is on the Region 6 log-rule path, board-foot methods 3 and 4. IE's
GRINIT sets every species' method to 999, and no IE deck selects 3 or 4.
On that path BFVOL would read the integer count's bits as a REAL, a
subnormal number close to zero, so `INT(NUMLOG)` is 0 and the log loops
would not use the logs RXDIBS found; builds that trap subnormal operands
could stop there instead. MOD12f leaves IE's BFVOL on RXDIBS's legacy
external, which does not check the call.

**Suggested fix:** declare NUMLOG INTEGER in IE's BFVOL, as the other copies
do, and have it import RXDIBS_MOD. Board-foot volumes with methods 3 and 4
would change in IE, so this is a model correction, made separately with a
deck that selects those methods.

**Repair, 4 December 2026.** IE BFVOL imports RXDIBS from RXDIBS_MOD and
uses INTEGER `NUMLOG` in its Region 6 loops. The external wrapper was
removed. A fixed IE stand set to methods 3 and 4 through the species API
changed only board-foot volume in all eleven numeric summary rows. The
1990 value changed from 0 to 5,615 board feet per acre for method 3 and
from 4,287 to 5,110 for method 4. Method 6 matched all eleven rows.

## 80. BC's VOLS calls ECVOL with an older five-argument list

**Variants:** BC (`canada/bc/vols.f90`).

**Location:** VOLS calls `ECVOL(ISPC,IT,LOGDIA,LOGVOL,.true.)` for every
tree with merchantable cubic volume. The economics extension's ECVOL takes
four arguments, `ECVOL(treeId,LOGDIA,LOGVOL,isCubic)`
(`econ/ecvol_econ_mod.f90` since SP08 + MOD14), and the U.S. VOLS routines
call it that way (`ie/vols.f90`: `ECVOL(IT,CFLDIA,CFLVOL,.true.)`). BC links
the economics stub, whose ECVOL entry declared an older five-argument list
`(I1,I2,ARRAY,ARRAY1,LTMP)`, so the call matched the stub but not the
routine the stub stands in for.

**Status:** found 1 December 2026 when SP08 + MOD14 gave ECVOL a checked
interface: gfortran rejects BC's call (more actual than formal arguments, a
REAL passed for the LOGICAL `isCubic`, and too few elements for `LOGVOL`).
Present in the pinned original F77 (`canada/bc/vols.f`: `CALL ECVOL(ISPC,
IT,LOGDIA,LOGVOL,.TRUE.)`; `base/execon.f`: `ENTRY ECVOL (I1,I2,ARRAY,
ARRAY1,LTMP)`). Repaired during Phase 9 closure.

BC never links the real economics extension and the stub ignores its
arguments, so nothing is computed from the call. SP08 + MOD14 gives the
stub the real routine's four arguments (bug 81) and leaves BC's VOLS on
ECVOL's legacy external, listed as deferred, which does not check the call.
SP12 moved BC's VOLS into VOLS_BC_MOD (`canada/bc/vols_bc_mod.f90`) with the
call unchanged and still deferred. With the real extension, the call would pass the species index as the tree
index, IT as the log diameters and LOGDIA as the log volumes.

**Suggested fix:** pass the four arguments ECVOL takes, the tree index and
the cubic log arrays, as the U.S. VOLS routines do, and have BC's VOLS
import EXECON_MOD. The stub ignores the call, so BC's results cannot change;
make it a separate change.

**Repair, 4 December 2026.** BC's VOLS calls `ECVOL(IT,LOGDIA,LOGVOL,.true.)`
and imports ECVOL from EXECON_MOD. `LOGDIA(21,3)` and `LOGVOL(7,20)` already
have the shapes ECVOL declares. BC binds the economics stub, which ignores
the call. `dispatch/execon_ext.f90` was removed. All 24 defaults matched
SP17 and `3ae58670`.

## 81. Extension stubs declared argument lists that their callers do not pass

**Variants:** every variant that linked a stub: the climate stub (AK, CS,
LS, NE, ON, SN), cover (BC, CS, LS, NE, ON, SN), economics and
fertilization (BC, ON), ORGANON (all but OC and OP), root disease (AK, CA,
CS, LS, NE, OC, ON, OP, SN), mistletoe (CS, LS, NE, ON, SN) and the Canadian
crown-fire stub (the 22 U.S. variants).

**Location:** the stub library (`base/ex*.f90`, `fire/base/excfim.f90`,
since SP08 + MOD14 the `*_stub_mod.f90` modules). Several ENTRY points
declared other arguments than the real routines and their callers use:

* argument count: FFIN 7 (INITRE passes 10), ORIN 2 (INITREKEYS passes 3),
  ORGTAB 2 (CRATET passes none), MISINF 1 (the real MISINF and its caller
  MISTOE use none) and ECVOL 5 (the real ECVOL takes 4; bug 80);
* rank: ECHARV's first argument (CUTS passes `BFV(IT)`), ECIN's species
  codes and species groups, MISCPF's `PRFCUT` (CUTS passes `PRFMIS(MAXSP,6)`),
  RDESTB's probability (ESTAB passes `PROB(ITRN)`), RDPPPT's and RDPPGT's
  restart buffer, and MSCHPUT's and MSCHGET's character buffer, which was a
  scalar that gfortran read as a function in `CBUFF(1)` (MOD08);
* shape and intent: the restart buffers of CLPUT, CLGET, CVGET and CVPUT,
  RDCMPR's arrays, and the econ entries, whose real routines declare
  INTENT and explicit shapes;
* type: FMCFIM's flame length, INTEGER in the stub and REAL in BC's FMCFIM
  and its callers.

**Status:** found by SP02's signature comparison (19 November 2026) and
MOD08's EXMIST review; repaired 1 December 2026 by SP08 + MOD14, which binds
each stub to a dispatcher with the real routine's interface. gfortran checks
type, rank, shape and intent when it binds a procedure, so each stub ENTRY
now declares its dummy arguments as the real routine does. Present in the
pinned original F77 (`base/exfert.f`: `ENTRY FFIN (JOSTND,IRECNT,KEYWRD,
ARRAY,LNOTBK,KARD,LKECHO)`; `base/exorganon.f`: `ENTRY ORGTAB(JOSTND,
IMODTY)`; `base/exmist.f`: `CHARACTER*1 CBUFF`; `fire/base/excfim.f`:
`INTEGER ... FLAME`, and the others).

The repair changes declarations only. The stubs read their arguments only in
statements that never run (`if (.true.) return` precedes them), except
FMCANC and FMCFIM, which copy them into scratch variables (FLAME now into the
REAL one), and MISCPF, which zeroes `PRFCUT(1..CFG_MAXSP)`: the first column
of CUTS's `PRFMIS(MAXSP,6)`, now written as `PRFCUT(I,1)`, the same elements.
The suite and the new stub decks in AK, BC, CA, CS and ON confirm that the
stub variants' results are unchanged. Where two econ entries need different
declarations for one dummy name, the later entry's dummy is renamed
(`IY_ECHARV`, `IY_ECCALC`, `ICYC_ECIN`, and the real routines' names in
ECVOL, ECNGET and ECNPUT).

## 82. FMCROWW passes NATCRS a LOGICAL as its one-character live/dead code

**Variants:** AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT,
WC and WS, which link the western crown-weight routine FMCROWW
(`fire/base/fmcroww_base_mod.f90` since SP11 + MOD14).

**Location:** for crown species group 2 (aspen), FMCROWW computes the stem
volume with `call NATCRS(V,VM,SCFDUM,BFDUM,SPI,D,H,.false.,...,LDDUM,
CTKFDUM,BTKDUM,-1)`. `LDDUM` is a LOGICAL set to `.false.`; NATCRS
(`vvolume/fvsvol.f90`, now NATCRS_VVOLUME) declares that argument
`character(len=1) :: LIVEDEAD`. NATCRS passes it on to NVEL's VOLINITNVB as
`LIVE`, which reads it and, when it is not `'D'`, assigns `'L'` to it
(`volume/NVEL/volinit.f90`, line 778). The call also passes `SPI`,
FMCROWW's crown species group (1 to 19), where NATCRS expects the variant's
species index, which it uses to select METHC and VEQNNC.

**Status:** found 1 December 2026 when SP12 gave NATCRS a checked
interface: gfortran rejects the call (a LOGICAL(4) passed to CHARACTER(1)).
Present in the pinned original F77 (`fire/base/fmcroww.f`: `CALL NATCRS (V,
VM,SCFDUM,BFDUM,SPI,D,H,.FALSE., ... LDDUM,CTKFDUM,BTKDUM,-1)` with `LOGICAL
LDDUM`). The call used the legacy external until the Phase 9 interface repair.

NVEL reads the first byte of `LDDUM` (zero), which is neither `'L'` nor
`'D'`, so it treats the tree as live, and its assignment writes `'L'` into
that byte of the LOGICAL. FMCROWW sets `LDDUM` again before each call and
reads it nowhere else, so the write has no further effect. The species
index is a separate question for the model: an aspen tree's volume comes
from the equation of whichever native species has index 2.

**Suggested fix:** declare the live/dead argument `character(len=1)` and pass
`'L'`, which is what NVEL now substitutes, so results cannot change; then
FMCROWW can import NATCRS from NATCRS_MOD. Decide the species index
separately, as a model correction with its own comparison.

**Repair, 4 December 2026.** FMCROWW declares `LDDUM` as `character(len=1)`,
sets it to `'L'` before the call and imports NATCRS from NATCRS_MOD. Both NATCRS
paths pass the code to VOLINITNVB, which replaces any value other than `'D'`
with `'L'` before reading it; NATCRS reads it only together with `TKILL`, which
FMCROWW passes as `.false.`. Only NATCRS's debug output can show the difference.
`dispatch/natcrs_ext.f90` was removed. The species index question was left open.
All 24 defaults matched SP17 and `3ae58670`.

**Species index, 7 December 2026 (FIX05).** FMCROWW receives the tree's species
as well as its crown group and uses it for the stem volume (D8). BC's CFVOL call
had the same defect. Results cannot change: no variant assigns a species to
crown group 2, because aspen uses the eastern equations (group 41).
`check_bug_repairs.py` calls the routine directly.

## 83. OPINCR declares the cycle-year array with one element and passes it as 41

**Variants:** every variant (`base/opadd.f90`, OPADD_MOD's OPADD since
MOD13b).

**Location:** OPADD declares its dummy `integer :: IY(1)`, the pre-Fortran 77
way of writing an array of unknown size. Its entry OPINCR receives the
model's cycle-year array there (every caller passes CONTRL's `IY(MAXCY1)`)
and calls `OPCYCL (NCYC,IY(1))`. OPCYCL (`base/opcycl.f90`) declares
`integer :: IY(MAXCY1)`, 41 elements, and reads up to `IY(NCYC+1)`.

**Status:** found 2 December 2026 when MOD13b gave OPCYCL a checked
interface: gfortran rejects the call ("Actual argument contains too few
elements for dummy argument 'iy' (1/41)"). Present in the pinned original
F77 (`base/opadd.f`: `INTEGER IY(1)` and `CALL OPCYCL (NCYC,IY(1))`).
The call used the legacy external until the Phase 9 interface repair.

The defect is in the declaration only. Every caller passes the whole
41-element array, so OPCYCL reads the real cycle years, and the schedule is
unaffected.

**Suggested fix:** declare the dummy `IY(*)` (or `IY(MAXCY1)` with
PRGPRM), which changes no value read, then let OPADD_MOD import OPCYCL.
The suite should still match; make it a separate change.

**Repair, 4 December 2026.** OPADD declares `IY(MAXCY1)`, OPINCR passes the
whole array, and OPADD_MOD imports OPCYCL from OPCYCL_MOD. Every OPINCR call
compiled against the new interface. `base/opcycl.f90` was removed. All 24
defaults matched SP17 and `3ae58670`.

## 84. Configuring CMake in `bin/` replaces the GNU makefile

**Variants:** all; build tooling only. Reproduced on macOS (APFS, case
insensitive) with CMake 4.4.3.

**Location:** `bin/CMakeLists.txt`, the per-variant project generator that
preceded SP16's single-program targets.

**Status:** found 3 December 2026 during SP16. Present in pinned original
F77 (`c2105365:bin/CMakeLists.txt`); not introduced by modernization.
**Repaired in SP16 on 3 December 2026.** No model output can change.

The recipe wrote each variant's project into `bin/FVSxx_CmakeDir` and
configured it from the top-level file, which therefore had to be configured
with `bin/` as its own build directory. CMake then generated `bin/Makefile`
for that top level. On a case-insensitive file system, the default on macOS
and Windows, that file is the tracked `bin/makefile`: configuring HEAD
`bf7bdaba` with `cmake -G "Unix Makefiles" .` in `bin/` left `git status`
reporting `M bin/makefile`, now 463 lines of generated rules. GNU Make then
builds nothing FVS needs until the file is restored. Configured outside
`bin/`, the top level still wrote `bin/FVSxx_CmakeDir`, but its
`execute_process` call ran in a relative directory that did not exist
there, failed without a message, and left the per-variant project
unconfigured.

**Repair:** `bin/CMakeLists.txt` is now one project, configured outside
`bin/` (`cmake -S bin -B build`). Its build files stay in that directory,
apart from the compilation cache `bin/.shared_build/` that Make also uses.
Configuring it with `bin/` as the build directory stops with an error before
any makefile is generated; `bin/makefile` is unchanged, and the message asks
for the cache files CMake has already written to be removed.

## 85. The MinGW libgfortran can abort an R process after formatted I/O

**Variants:** all; the shared library loaded into R on Windows. Reproduced
with Rtools45 (GCC 14.3.0, `x86_64-w64-mingw32.static.posix`, UCRT) and R
4.6.1.

**Location:** the statically linked GNU Fortran runtime, not FVS source.
The first failing statement is the internal `READ (KARD(I),'(G10.0)')` in
KEYRDR (`base/keyrdr_mod.f90`), on the first simulation call.

**Status:** found 3 December 2026 during SP16. A toolchain defect, present
in every build with this runtime; not introduced by modernization: the
unmodified SP14 `tests/APIviaR/Rapi.R` ended this way on its first `fvsRun`
in one of ten runs against the SP14 `FVSie.dll` (`5d5becbf`). The R test
clients avoid it; FVS is unchanged. No model output can change.

In about one R process in three, the first `fvs` call ended the process with
status `0xC0000409` and no message. In a failing run, a C runtime
invalid-parameter handler showed the call: `setlocale` called from
libgfortran's `finalize_transfer`, under `st_read_done`, under KEYRDR. On a
target without `uselocale`, libgfortran saves the pointer returned by
`setlocale(LC_NUMERIC, NULL)` before formatted I/O, sets `"C"`, and passes the
saved pointer back to `setlocale` afterwards. The UCRT frees that string when
the category is set again, so the restore can read freed memory, and the UCRT
ends the process when the name is invalid. R's default locale (UTF-8
categories with `LC_NUMERIC=C`) exposed it; Python's ctypes clients and
`FVS.exe` did not fail in any run, including Python with R's locale.

**Workaround:** with `Sys.setlocale("LC_ALL", "C")` before loading the
library, R failed in none of 10 runs, and the `Rapi.R` transcript from the SP14
library was otherwise unchanged. `tests/APImemTables/memtables_r.R` and
`tests/APIviaR/Rapi.R` now set it. Other R clients, including rFVS users
on Windows, should do the same until the toolchain's libgfortran is fixed.

## 86. BC's SEILTDG declares padded outputs for native-size DGF buffers

**Variant:** BC, on both `LV2ATV` paths in `vbase/dgf_mod.f90`.

**Status:** found in SP18a, 4 December 2026. The two calls used the external wrapper in `canada/bc/becset.f90`
until Phase 9 closure.

Each call passes seven real arrays and one logical array with `MAXSP_BC`
(15) elements. `BECSET_MOD` declares the corresponding SEILTDG dummies
with the shared capacity `MAXSP` (108). GNU Fortran 15.2 rejects both
calls through the checked interface. The entry writes only `CFG_MAXSP`
elements, which is 15 in BC. The standard and poisoned SP17 suites and
the SP18a suite preserve the observed results on the BC decks.

**Proposed repair:** give the eight BC-only dummy arrays their native
extent and check both call paths with a BC `BECINFO` deck before removing
the wrapper.

**Repair, 4 December 2026.** BECSET_MOD declares SEILTDG's seven real
outputs and `LBEC8` with BC's native extent (`MAXSP_BC`, 15), and DGFBC
imports SEILTDG from BECSET_MOD. The entry writes `CFG_MAXSP` elements, so
nothing written changes. `canada/bc/becset.f90` was removed. All 24
defaults matched SP17 and `3ae58670`.

## 87. A resumed run writes FVSSTAND records to `fort.27`

**Variants:** all 24; the FVSSTAND writers in `vbase/fvsstd_vbase_mod.f90`
and `metric/vbase/fvsstd_metric_mod.f90` share the restart logic.

**Status:** found in MOD19, 4 December 2026, with a two-stand IE deck that
requests `FVSSTAND`, stops in 2010 and resumes in a new process. Present
in immediate `e8edf359` and the MOD19 build, which agree byte for byte.
The same logic is in pinned original F77: `pg/putstd.f:415` saves FSTOPEN
in logical slot 37, `pg/getstd.f:410` restores it, and `vbase/fvsstd.f:117`
opens the file only when FSTOPEN is false. No regression deck requests
FVSSTAND. Repaired (below).

The first process opens `<keyword file>.fst` on unit KOLIST (27) and sets
FSTOPEN. GETSTD restores FSTOPEN as true in the new process, where unit 27
is not connected, so FVSSTD does not reopen the file. GNU Fortran then
writes the remaining records to `fort.27`. In the fixture, `reports.fst`
holds each stand's records through 2010, and `fort.27` holds the 2020 and
2030 records.

**Suggested fix:** reopen the file when FSTOPEN is restored but KOLIST is
not connected, and append to the existing file. Alternatively, leave
FSTOPEN out of the restored state. Either change alters a resumed run's
files, so compare it with a restarted reference run.

**Repaired 7 December 2026 (FIX07).** GETSTD reopens the file and appends to it, also
when another stand created it after this stand stopped. CHEAPO's output file, which
had the same problem, is appended to as well. `IEFix07` covers FVSSTAND.

## 88. FERTILIZ on a stand without trees divides zero by zero

**Variants:** all 22 U.S. variants, which bind FFERT_BASE. BC and ON use a
stub. (Corrected 7 December 2026; this entry first listed AK, BM and CA.)

**Location:** `base/ffert_base_mod.f90:141`, `CDFGF = (RELDSP(3) +
RELDSP(4))/RELDEN`; the same statement is at `base/ffert.f:128` in pinned
original F77.

**Status:** found in MOD20, 4 December 2026, while preparing a fertilizer
restart deck. A deck whose stand read no tree records scheduled FERTILIZ.
In the treatment cycle, RELDEN (stand CCF) and both RELDSP values were zero.
The division raised an invalid operation, which the Make build's trap flags
turn into SIGILL on Apple silicon, so the run ended. The same deck stops
the same way in `e04c9d7b`. With tree records, the decks run. No regression
deck schedules FERTILIZ in these variants. Official FVS also stops in IE with
NOTREES and FERTILIZ in cycle 1. Repaired 7 December 2026 (FIX04): a stand
without trees skips the species-composition check. `IEFix04` covers it.

**Suggested fix:** skip the species-composition check, or treat the share
as zero, when RELDEN is zero. Then compare the warnings and growth with an
empty-stand deck and a stocked one.

## 89. The Make build keeps copies of includes dropped from the selection

**Variants:** all 24; the GNU Make build of the single program. CMake does
not stage includes.

**Location:** `bin/fvsbuild.c`, `prepare`. It copies each selected include
(or, without native sources, every selected file) into `bin/FVS_buildDir`,
where the compile line's `-I.` finds it.

**Status:** found in MOD20, 4 December 2026. MOD20 removed 27 include files.
An incremental build in the repository still compiled after an interface
body kept `include 'ECNCOM.f90'`, because a copy from 10 November remained
in the build directory. A clean build failed as it should. **Repaired on
4 December 2026:** `prepare` records the names it stages in
`.staged-files`. On the next run, it removes each recorded copy that the
selection no longer names. A build directory from before the record has no
other source-named files, so its stale copies are found by suffix.

The check was made in a scratch copy of `093eb494`. STDSTK.f90, which 20
sources include, was removed from both lists and from disk. With the
previous helper, the incremental build succeeded on the stale copy. With
the repaired helper, the next build removed the copy, and `prepare`
stopped at the first source that still includes it. After STDSTK.f90 was
restored, the build succeeded and a second build compiled nothing.
`check_build_support.py` checks the same behavior on a fixture, which the
previous helper fails. With the repaired helper, all 24 defaults matched
SP17 and `093eb494` on macOS arm64.

## 90. ORGANON's western hemlock curves overwrite each other's cached coefficients

**Variants:** OC and OP when using the ORGANON western hemlock height curves.

**Location:** `organon/start2.f90` (`SITECV_F_EDIT`, `SITEF_C_EDIT`) and
`organon/whphg.f90` (`SITECV_F`, `SITEF_C`). Each height routine saves its own
last site index. Both coefficient routines write `/SITEFPRM/`, whose sixth
word, H1, is `INTEGER*4` in the edit routine and `REAL*4` in the growth
routine. The second writer replaces the first routine's coefficients while
its saved site index still says they are current.

**Confirmation:** at breast-height age 40, call `SITECV_F_EDIT` with a site
index of 30 m, call `SITECV_F` with 31.3716 m, then repeat the first call.
The edit result changes from 24.87480 m to 26.73940 m, the value from the
intervening growth call. This reproduced in the `2c85aaf6` and MOD21 GNU
libraries. The effect on a full projection was not measured.

**Status:** found during MOD21. Repaired 7 December 2026 (FIX05): each height
routine saves its own coefficients, with its own H1 type, and the COMMON block
is gone. `check_bug_repairs.py` interleaves the two curves at ten ages. All OC
and OP decks are unchanged, and so are trial stands of western hemlock at two
site indexes.

## 91. An AK restart loses active crown-ratio multipliers

**Variant:** AK.

**Location:** `ak/crown_ak_mod.f90` marks each CRNMULT activity done and
keeps the multiplier, diameter limits and flag in the old CRCOM state
(`CRCOEF_MOD` after MOD21). The restart saves the completed activity and
omits this state. A fresh process therefore uses the load-time defaults
for the remaining cycles instead of the settings already applied.

**Confirmation:** add CRNMULT for WS (0.70 in 2000) and LP (1.30 in 2010,
DBH 3 to 12 inches) before TREEDATA in the first stand of `akt01.key`.
Stop at point 2 in 2020 and resume in a fresh process. With DEBUG enabled
in that stand, CROWN's first resumed cycle logs 1.00 for both species.
The uninterrupted run keeps 0.70 and 1.30. Nine summary rows differ in
the `2c85aaf6` run with CRNMULT. With the two keywords removed, all 56
summary rows match. The MOD21 build reproduces the same lost settings.

**Status:** found during MOD21. Define how to restore this state while
reading existing restart files before changing the AK payload. Compare
continuous and resumed projections across a diameter-limited treatment
and successive stands.

**Repaired 7 December 2026 (FIX07).** The other variants lost these settings too. They
kept them in local variables. BC, CI, CR, IE, TT and WS now share the arrays in
`CROWN_SHARED_MOD`, AK keeps its own, and restart files hold both. `AKFix07` and
`IEFix07` cover it.

## 92. FIAVBC writes before an ecodivision field that contains no digits

**Scope.** Any FIAVBC run that sends a blank or other digit-free ecodivision
to `NVB_REGION_CHECK`. The issue was reproduced in IE.

**Location.** `fiavbc/nvb_region_check_mod.f90` assigns the result of
`SCAN(ECOREG, '0123456789', .true.)` to `I`, then writes `ECOREG(I:I)` before
checking the division. With no digit, `I` is zero. The later `0000` fallback
and diagnostic 43 still run in the unchecked build.

**Confirmation.** On macOS arm64 with GNU Fortran 15.2, a blank division in
`af612a14` changed `DBCN(40:40)` to `0`. The same check with `-fcheck=bounds`
reported substring lower bound zero for `ECOREG`. A valid `M260` left the
adjacent field intact and issued no diagnostic. During MOD23, giving the
plot characters separate storage placed the last byte of `ELEV` at that
address. This changed IE's `IEDiag` calibration input from 33.0 to about
4.8e-10 and changed the growth and output for that deck. Keeping the original
character layout in `PLOT_MOD` restored parity. The effect of the legacy
write on downstream `DBCN` users was not measured.

**Status.** Fixed during Phase 9 closure.

**Repair, 4 December 2026.** NVB_REGION_CHECK normalizes the substring only
when SCAN finds a digit. A digit-free code still falls back to `0000` and
emits diagnostic 43. A bounds-checked probe covered blank, alphabetic,
valid and invalid numeric codes. The adjacent database field and elevation
kept their inputs in every case. All 24 default decks, including `IEDiag`,
matched SP17 and `3ae58670`. The character fields are now ordinary
`PLOT_MOD` variables and the `PLTCHR` symbol has been retired.

## 93. A BC restart loses the NISI dwarf mistletoe model state

**Variant.** BC with the NISI spread and intensification model (`MISTOE`,
`NEWSPRED`).

**Location.** No restart routine saves or restores `DMCOM_MOD` or
`DMRANN_MOD`. The mistletoe pair MSPPPT/MSPPGT transfers only `MISCOM_MOD`
fields, including the older `JRAN`. After a resume in a fresh process,
`NEWMOD` is false, so `canada/newmist/mistoe_bc_mod.f90` no longer calls
DMTREG (`NEWSI = NEWMOD .and. MISFLG`). The remaining cycles use the interim
model. The NISI stream (`DMS0`, `DMSS`) is also zero. A stop and resume in
the same process keeps all of this state.

**Confirmation.** Insert `DMSED` with field 1 set to 7158 after `NEWSPRED`
in `tests/FVSbc/BCBiocontrol.key`, then stop at point 2 in 2024. In the
uninterrupted run, a library probe sees DMTREG draw from the NISI stream in
every cycle. At the stop, `DMS0 = 1652980284` and `DMSS = 7159`. After a
fresh resume both are zero, and no remaining cycle draws. Writing the saved
values back at the stop point changes no output, because DMTREG is never
called. Three of the seven `.sum` rows differ from the uninterrupted run.

This also explains BC's part of
[bug 70](#70-bc-and-on-restarted-projections-diverge-from-the-straight-run).
With `NEWSPRED` removed from `tests/FVSbc/BCRestart.key`, a fresh resume at
2034 reproduces all nine `.sum` rows of the straight run. With `NEWSPRED`,
three rows differ from 2048. On macOS arm64 with GNU Fortran 15.2, the
BCRestart results are the same in corrected `3ecc8af7`, in `9d390e17` and
after MOD24. The library probe used `9d390e17` and the MOD24 build. The
original F77 MSPPPT and MSPPGT also include only MISCOM, but original BC
stops during keyword input (bug 5).

**Status when found.** A repair needs a NISI restart payload: `NEWMOD`, the
`DMS0`/`DMSS` stream and any other `DMCOM_MOD` state that NISI carries
between cycles. That other state has not been audited. Define how existing
restart files without the payload are read. Then check that fresh resumes of
BCBiocontrol with `DMSED` and of BCRestart reproduce their uninterrupted runs.

**Repaired 7 December 2026 (FIX07).** When `NEWSPRED` is on, restart files hold all of
`DMCOM_MOD` except its constant shading tables, and the random-number state. Resumed
runs of BCRestart, and of BCBiocontrol with and without `DMSED`, match their full
runs, including the mistletoe tables.

## 94. A resumed SVS stand without the fire model divides by zero in FMSFALL

**Scope.** Reproduced in IE. It needs SVS output without the fire model and a
resume in a fresh process after SVS snags exist.

**Location.** FMVINIT sets the snag fall-rate multipliers `FALLX` when INITRE
calls FMINIT for each stand. PUTSTD and GETSTD transfer the fire state
through FMPPPUT and FMPPGET only when the fire model is active (`LFM`).
SVSNAGE calls FMSFALL for its snags in either case. After a fresh resume of
a stand without `FMIN`, `FALLX` is zero, and
`fire/base/fmsfall_base_mod.f90:198` evaluates
`(0.05 - 1) / (-BASE*FALLX(KSP))`. Original F77 PUTSTD and GETSTD use the
same `LFM` guard; the original build was not run.

**Confirmation.** Use one stand from `tests/FVSie/iet01.tre` with the
`iet01.key` tree format, `INVYEAR 1990`, `NUMCYCLE 4` and
`SVS 1 0 0 0 0 0 1`. Stop at point 2 in 2010, then resume in a fresh process.
On macOS arm64 with GNU Fortran 15.2, the Make builds stop with SIGILL at
line 198 in corrected `3ecc8af7`, in `9d390e17` and after MOD24. The
uninterrupted run finishes. The CMake build has no floating-point traps; it
finishes the resume and reports `IEEE_DIVIDE_BY_ZERO`. With a second stand
and establishment added, the CMake resume's `.sum` file matched the
uninterrupted run apart from run times. Adding `FMIN` and `END` to each stand removes the trap. The effect
on SVS snag output was not measured.

**Status when found.** Restore or reinitialize the snag fall parameters that
SVS uses when the fire model is inactive, without changing the payload of
fire-active restart files. Then compare SVS snag output from the resumed and
uninterrupted runs.

**Repaired 7 December 2026 (FIX07).** Restart files hold the fire model's state whenever
SVS is on. Resumed runs write the same pictures as the full run, with and without
the fire model. `IEFix07` covers it.

## 95. OP species translation can index JSPIN at zero

**Variant.** OP, when tree input reaches `SPCTRN_VIE` with a code whose
translation names `PB` or `WA`.

**Location.** The OP column of `vie/spctrn_vie_mod.f90` contains five
rules targeting `PB` and four targeting `WA`. OP's first `NSP` column in
`op/blkdat_op.f90` has neither target. The search leaves `ISPC1` at zero
and writes `JSPIN(ISPC1)` before substituting `CFG_MAXSP`.

**Confirmation.** A GNU Fortran bounds-checked probe of `54bbc03d` used
OP's 39 native `NSP` entries. FIA `375` (paper birch) and PLANTS `ALRH2`
each stopped with index zero in `JSPIN`. The unknown-code path returned
the other-tree index 39 and FIA `202` returned the Douglas-fir index 16.

**Status.** Repaired 7 December 2026 (FIX04). The five `PB` rules now give
other (`OT`), the species these trees already received. White alder gives red
alder (`RA`), as in OC. The other three `WA` rules are for madrone, which OP
has, so they give `MA`, as in OC. D9 had proposed `RA` for every `WA` rule. An
index of zero is replaced before it is used. Before the repair, all nine
rules gave `OT`. `OPFix04` covers FIA 352, 360 and 375.

## 96. NE red spruce coefficients persist after one poor-site call

**Variant.** NE, when NBOLT is called for red spruce (species 4) with a
site index below 35.

**Location.** NBOLT_NE replaced the six species-4 height coefficients with
the black spruce values in its DATA-initialized arrays. Those arrays are
saved, so every later call for species 4 used the black spruce
coefficients, whatever its site index. Since MRG03 the arrays are the
module tables `NBOLT_B1_NE` to `NBOLT_B6_NE` in
`vbase/nbolt_family_mod.f90`, with the same behavior.

**Confirmation.** A GNU Fortran probe of NBOLT_NE at `69c50936` called it
for a 14-inch, 60-foot red spruce at site index 65, then 30, then 65
again (basal area 110). The first call gave 5 pulpwood bolts and the
third gave 6. The MRG03 NBOLT probe runs the original and the family in
both site orders, so the persisted tables are compared as well.

**Status.** Repaired 7 December 2026 (FIX05) with local copies of the
coefficients. `check_bug_repairs.py` repeats the probe. NE projections cannot
change: VOLUME replaces the method that counts bolts (1) with method 6.

## 97. EM board-foot volume reads an unset VT for METHB 2 and 7

**Variant.** EM, when a species' board-foot method (`METHB`) is 2 or 7.
Only the API can set these methods (`fvsSpeciesAttr`, `bfmeth`), because the
BFVOLUME keyword replaces them with 6. (Corrected 7 December 2026.)

**Location.** BFVOL_EM skips the `VT = 0.0` that the IE, BM, NC and SO
versions run before the METHB 2 and 7 branch to label 15. It then adds
the unset local `VT` to the equation volume.

**Confirmation.** A GNU Fortran probe of BFVOL_EM at `69c50936` with
METHB 2 for a 12-inch, 70-foot tree returned NaN board feet, both with
`-finit-real=nan` and in a plain `-O0` build, where the value is
whatever the stack holds.

**Status.** Repaired 7 December 2026 (FIX03). BFVOL_EM sets `VT = 0.0` as the
other versions do. `check_bug_repairs.py` compiles it with unset locals made NaN.
The old routine returns NaN for methods 2 and 7, and the new one returns the
equation.

## 98. CR's forest-specific crown map for species 13 persists

**Variant.** CR, in a run whose stands include forest 203 or 207 and a
later stand in another forest.

**Location.** FMCROW_CR set `ISPMAP(13) = 25` (Black Hills ponderosa
pine crown equations) in forests 203 and 207 by assigning into its
DATA-initialized, and therefore saved, species map. Nothing restored
the default 13, so later stands kept equation 25. Since MRG03 the map
is the module table `FMCROW_ISPMAP_CR` in `vbase/fmcrow_family_mod.f90`,
with the same behavior.

**Confirmation.** A GNU Fortran probe of FMCROW_CR at `69c50936`, with
fixtures for the crown equations, ran one species-13 tree in forests
110, 203 and 110. The western crown routine received equation 13, then
25, then 25.

**Status.** Repaired 7 December 2026 (FIX05). The forest is tested for each tree
and the map is no longer changed. `CRFix05` runs the same ponderosa pine stand
in forests 303, 203 and 303. The third stand had 3.6 tons per acre of foliage
and now has 2.9, as the first does.

## 99. The CUTSTK parent writes the absent AUTSTK result

**Variants.** CS, LS and ON confirmed. The zero-argument `CUTSTK`
dispatcher binds these parent routines. Thinning code calls the
`AUTSTK` and `CLSSTK` entries through their own dispatchers.

**Location.** `cs/cutstk_cs_mod.f90`, `ls/cutstk_ls_mod.f90` and
`canada/on/cutstk_on_mod.f90`. A call to the parent falls through the
`AUTSTK` entry and reaches `FSTOCK = STTPA` without receiving `FSTOCK`.

**Confirmation.** A single-tree GNU Fortran probe used species 1, a
12-inch DBH and RMSQD, and 100 trees per acre. The valid `AUTSTK` entry
returned finite stocking for each variant. The parent call terminated
with an invalid memory reference for all three at `-O2` and `-O0`.

**Status.** Repaired 7 December 2026 (FIX03). The zero-argument CUTSTK and its
bindings are gone for all 24 defaults. In all six implementations AUTSTK is now
the subroutine and CLSSTK its ENTRY point, so no parent can fall through. The
statements that thinning runs are unchanged.

## 100. Automatic regeneration tallies print an unset activity date

**Variants.** All 24 defaults. Both ESNUTR_ESTB and ESNUTR_STRP print IDT
at label 220.

**Location.** `estb/esnutr_estb_mod.f90` and `strp/esnutr_strp_mod.f90`.
When a subsequent tally is due because NTALLY is positive and the
disturbance was within 19 years, ESNUTR schedules the tally with a
defined KDT and goes to label 200. With no earlier option to read,
IDT has not been assigned. The full establishment model's AUTAL path
also goes to label 200 without assigning IDT.

**Confirmation.** With a disturbance in 2014, a cycle ending in 2019,
NTALLY set to one and no options returned by OPFIND, the original
bodies scheduled the same tally and called ESTAB with 2019. GNU
Fortran probes at `-O0` and `-O2` printed IDT=11111 or IDT=22222
according to the initialization sentinel. The scheduling arguments
were identical. The demonstrated difference is in debug output.

**Status.** Repaired 7 December 2026 (FIX03). Both automatic tallies set IDT to
the scheduled date. In IE the debug line printed `IDT=*****`, and `IEFix03` now
prints 1999 and 2009. `ONFix03` covers the STRP routine.

## 101. Metric FVSSTAND reads an unset diameter-growth option

**Variants.** BC and ON use `metric/vbase/fvsstd_metric_mod.f90`.

**Location.** In the cycle-zero output loop for dead inventory trees,
FVSSTD_METRIC tests TEM(6) to choose WORK1 or DG. OPGET gets at most
two values for this keyword. The imperial writer initializes all six
positions before calling OPGET. The metric writer omits that loop.

**Confirmation.** A direct BC FVSSTD_METRIC probe used one dead inventory
record at the last active tree slot, cycle zero and an FVSSTAND activity
with one parameter. WORK1 was 1.25 inches and DG was 0.75 inches. The
original routine printed 3.17 cm with GNU Fortran's zero-real sentinel
and 1.90 cm with the infinity sentinel at both `-O0` and `-O2`. The
probe used the original writer with fixtures for scheduling and clock
services. It did not measure occurrences in production stands.

**Status.** Repaired 7 December 2026 (FIX03). The metric writer zeroes TEM as
the U.S. writer does. With the writer's locals filled with infinity, dead trees
with 1.5 cm of measured growth (`ONFix03`) printed 1.50, and with zero they
printed 0.00. Both now print 0.00. DGDRIV fills WORK1 for live trees only, so the
cycle-zero records of dead trees show no growth in any variant.

## 102. CS and SN potential-fire reports pass unset crown-fire types

**Variants.** CS and SN, which intentionally skip the crown-fire
calculation in `fire/vbase/fmpofl_vbase_mod.f90`.

**Location.** FMPOFL_VBASE fills OINIT1 and OACT1 with −1 on that path.
It does not set CFTYPE. The routine still checks CFTYPE to set the
potential-fire event monitor field POTTYP and passes both strings to
DBSFMPF for the severe and moderate scenarios.

**Confirmation.** The original routine received defined inputs for both
scenarios and a database-only report request. A GNU Fortran probe at
`-O0` and `-O2` captured two AAAAAAAA fields with the character
sentinel set to A and two BBBBBBBB fields with it set to B, in both CS
and SN. Both POTTYP elements retained the test's prior values. An IE
control ran the crown-fire fixture, passed SURFACE for both scenarios
and assigned POTTYP to 1. The probe used the original report body and
captured database arguments before SQL.

**Status.** Repaired 7 December 2026 (FIX03). CS and SN set the crown-fire type
to blank and POTTYP to 0 (D10). `CSFireType` reads POTFTYPE, which gave 0 before
and after the repair. The type never reached the database: FVS_PotFire_East, the
table these variants use, has no fire-type column.

## 103. DEFULMOD with a blank model number reads an unset index

**Variants.** Both the imperial and metric fire keyword readers.

**Location.** `fire/base/fmin_base_mod.f90` and
`metric/fire/base/fmin_metric_mod.f90`, now `vbase/fmin_family_mod.f90`. Both set LOK true before checking
field 2. If this field is blank, neither branch sets IFMD or clears LOK.
Omitted fuel parameters then read SURFVL and FMLOAD with the unset IFMD.
PRMS(1) is still the missing-value sentinel of −1.

**Confirmation.** The original IE and BC executables read a DEFULMOD
keyword with a blank model number and a blank supplemental record. Both
reported changes to model −1 and scheduled activity 2539. The omitted
parameters came from the undefined lookup. The probe established the
keyword and scheduling behavior for these inputs.

**Status.** Repaired 7 December 2026 (FIX03). Both readers reject the keyword
with FVS04, as they do an invalid model number (`IEFix03`, `BCFix03`).

## 104. TT dead-tree crown ratios can use the wrong point

**Variant.** TT.

**Location.** `tt/crown_tt_mod.f90`. In the dead-tree branch for species
other than 15 and 18, CROWN reads PCCF(IITRE) before loading IITRE from
ITRE(I). The first applicable tree can use an unset value and a later
tree can use the preceding tree's point.

**Confirmation.** The original CROWN ran with two dead species-1 trees
on points with PCCF values 10 and 80 and no live trees. At `-O0` the
bounds check trapped at the first PCCF read with index zero. At `-O2`,
setting the index sentinel to 1 or 2 changed the first DUBSCR fixture
call to 10 or 80. The second call always passed 10. The probe intercepted
DUBSCR to capture the point argument.

**Status.** Repaired 7 December 2026 (FIX03). ITRE(I) is loaded first. In
`TTDeadCrown`, which has a dead lodgepole pine on a sparse and on a dense point,
the first tree's crown ratio changes from 66 to 82 percent. The second tree does
not change.

## 105. SQLite text that fills the destination can cause an out-of-bounds read

**Variants.** Both DBSSTANDIN readers use the affected SQLite adapter.

**Location.** `dbsqlite/fvsqlite3.c`, fsql3_coltext. For a nonempty
SQLite text result, strncpy copies up to the supplied field length. If
the result fills the field, no null byte is appended. The subsequent
strlen can read past the destination. The imperial stand reader uses a
10-character ECOREGION field and the metric reader uses 30 characters.

**Confirmation.** The stock adapter read ECOREGION text from an
in-memory SQLite database into buffers using those field lengths.
AddressSanitizer reported a read beyond each buffer when the text
exactly filled it, at both `-O0` and `-O2`. With one fewer character,
the adapter returned the correct length. The original IE and ON
executables completed equivalent queries on macOS arm64. The sanitizer
finding is at the C bridge in the isolated fixture.

**Status.** Repaired 7 December 2026 (FIX03). fsql3_coltext counts at most
`mxlen` characters. `check_bug_repairs.py` runs it under AddressSanitizer with
text of every length in 10- and 30-character fields. It fails with the old code.
Bug 122 is the same defect in other adapter routines.

## 106. SETPTHIN with a point group reads the wrong name length and stops BC and ON

**Variants.** All. The run stops only in BC and ON.

**Location.** `vbase/initre_family_mod.f90`, SETPTHIN (option 128). For a
point group, PTGDECD returns a negative group number. The handler reads
the name length from IPTGRP(ITHNPN,52) without changing the sign, so the
first group uses row −1. The BC and ON echo then uses a FORMAT with no
comma between I3 and the text that follows. gfortran compiles it and
rejects it when the record is written. The U.S. FORMAT has the comma.

**Confirmation.** A deck with PTGROUP PTG and SETPTHIN for that group ran
in the current program and in the BC and ON programs built before the
merge. BC and ON stopped with "Missing comma between descriptors". IE
continued and printed `POINT=  -1` without the group name. With bounds
checks, the original and shared readers both stop at the IPTGRP index in
all 24 defaults. With NOECHO, BC and ON complete. The original F77 at
`c2105365` has the same index and FORMAT.

**Status.** Repaired 7 December 2026 (FIX04) with IPTGRP(-ITHNPN,52) and the
comma. `IEFix04` and `ONFix04` print `POINT= PTG -1`.

## 107. AK stops on a dated VOLUME keyword for a species group

**Variant.** AK.

**Location.** `vbase/initre_family_mod.f90`, VOLUME (option 43). For a
species group with a date, the AK branch writes ARRAY(3) to ARRAY(10)
with FORMAT 4544, which has five numeric fields after the species code.
The sixth value starts the FORMAT again and reaches the integer date field.
The AK branch for one species writes ARRAY(3) to ARRAY(7).

**Confirmation.** VOLUME with cycle 1 and a species group stopped the
current AK program and the AK program built before the merge with
"Expected INTEGER or UNSIGNED for item 11 in formatted transfer, got
REAL". The same deck completed in IE and CS, and in AK with NOECHO. The
original F77 at `c2105365` has the same WRITE and FORMAT.

**Status.** Repaired 7 December 2026 (FIX02), by porting USFS `5d725206`, which
removes the statement. In every variant, VOLUME and BFVOLUME now apply from the
start of the run. A date, or a place between THEN and ENDIF, is ignored with
warning FVS55. VOLEQNUM gives the same warning between THEN and ENDIF, while
MCDEFECT and BFDEFECT are scheduled there. Runs that relied on dated VOLUME or
BFVOLUME changes will give different volumes. The `AKVolumeDate` deck stopped
before the repair and now matches official FVS.

## 108. A species group can contain another group's negative number

**Variants.** All.

**Location.** `vbase/initre_family_mod.f90`, SPGROUP (option 125). When a
member of the list is the name of an earlier group, SPDECD returns that
group's negative number. The handler rejects only −999 and zero, so it
stores the negative number as a species. The echo then reads NSP at that
index. Keywords that loop over the group, such as SDIMAX and SITECODE,
would use it as an array index for writing.

**Confirmation.** After group GRP was defined, a group with the members
`GRP 4` was accepted by the current IE program and by the IE and AK
programs built before the merge. IE listed its members as `-1 =  ;   4 =GF`.
With bounds checks, the original and shared readers both stop at NSP(-1,1)
in all 24 defaults. The later writes were found by reading the code and
were not run. The original F77 at `c2105365` has the same echo.

**Status.** Repaired 7 December 2026 (FIX04). A negative member is dropped with
the existing species message, FVS29. A group with the same name as a species
code also hides that code inside its own list, so the member is dropped with
the same message. `IEFix04` covers it.

## 109. UT's crown debug report prints an unset height for dead trees

**Variants.** UT, TT and WS, with DEBUG for CROWN. (TT and WS added
7 December 2026, from the source.)

**Location.** `vbase/crown_family_mod.f90`, dead-tree pass, species 17–19
and 22. TT has the same line in `tt/crown_tt_mod.f90:403` (species 15 and 18)
and WS in `ws/crown_ws_mod.f90:543` (species 21). The line labelled `I,H,BA,CL,ICRI=` writes HF, the height after
growth of a live tree, instead of H. HF is unset if no live woodland tree
was processed in that call.

**Confirmation.** With one live Douglas-fir and two dead trees 55 and 45
feet tall, the UT program built before the single-program change, the
program before MRG02 and the current program all printed a height of 0.0
for both dead trees. The original F77 at `c2105365` has the same WRITE. The
crown ratios use H and are not affected.

**Status.** Repaired 7 December 2026 (FIX08). All three lines print H.

## 110. ON stops when debugging the crown of a top-killed inventory tree

**Variant.** ON, with DEBUG for CROWN.

**Location.** `vbase/crown_family_mod.f90`, format 9030. ON's format has
`2I5,3F10.3` where the other variants have `3I5,2F10.3`, so the integer
NORMHT meets an F field.

**Confirmation.** A two-tree ON stand with one top-killed tree and no
recorded crown ratios stopped with "Expected REAL for item 3 in formatted
transfer, got INTEGER". This happened in the ON program built before the
single-program change, the program before MRG02 and the current program.
The same deck completed without DEBUG. The original F77 at `c2105365` has
the same FORMAT.

**Status.** Repaired 7 December 2026 (FIX04). ON uses the other variants'
format. `ONFix04` covers it.

## 111. NE can read past its initial fuel table

**Variant.** NE, with the fire model and a forest type fixed for all cycles
by MODTYPE.

**Location.** `fire/ne/fmcba_ne_mod.f90`. The dead-fuel row is
`(IFFEFT-1)*3 + ISZCL`, and only forest type 999 has its own nonstocked row.
A stand with too little stocking has size class 5. If its type is fixed,
FORTYP keeps that type instead of 999. Aspen-birch (901–904) then reads row
32 of 31. The other types read a row of the next forest type.

**Confirmation.** A bare NE stand with `MODTYPE` field 3 set to 1901 gave
1.0 tons/acre of dead fuel over 3 inches in the NE program built before the
single-program change, and 1.6 in the program before MRG02. The program at
`a595dfe5` stopped in FMCBA_NE with a floating-point trap. With 1801
(maple-beech-birch) all three loaded the aspen-birch row. The original F77
at `c2105365` has the same index.

**Status.** Repaired 7 December 2026 (FIX03). Size class 5 uses row 31. In
`NEFixedType`, bare stands with types 901 and 801 now start with the fuels of an
ordinary nonstocked stand. The first stopped the program before. The second
started with 33.4 tons/acre of surface fuel and now starts with 6.8.

## 112. OP stops when ORGANON predicts no diameter growth

**Variant.** OP. OC has the same statement.

**Location.** `vbase/dgdriv_mod.f90`, the loop that loads WK2 for valid ORGANON
trees. It takes the logarithm of the growth in squared diameter before it
applies the lower limit of -9.21. With zero growth the logarithm is a division
by zero, which the build flags trap.

**Confirmation.** A bare OP stand with `PLANT` in 1992 of 300 grand fir or
Douglas-fir stops with a floating-point trap, with or without the fire model.
The OP program built before the single-program change stops at the same
statement, where the debugger shows -1/0 inside `logf`. Noble fir, which
ORGANON does not grow, completes. The same three decks complete in OC. The
original F77 at `c2105365` has the same statement in `op/dgdriv.f` and
`oc/dgdriv.f`.

**Status.** Repaired 7 December 2026 (FIX04). DDS is -9.21 when the argument is
not positive. The second stand of `OPFix04` covers it. The stop needs default
site information: with the STDINFO record of `opt01`, the same planting already
completed. Found while testing MRG03k.

## 113. BC lists a height-growth adjustment that it does not apply

**Variant.** BC, for BEC subzones that use the version 2 calibration and have
height-growth breakpoints.

**Location.** `canada/bc/becset_mod.f90`. BECSET prints "THE FOLLOWING
BREAKPOINTS WILL BE USED FOR ADJUSTING HEIGHT GROWTH" and the LTHGMOD values.
Only the SEILTHG entry turned those values into a growth multiplier, and
nothing called it.

**Confirmation.** By source inspection only; no test deck prints the table. The
original F77 at `c2105365` has the same table and no call to SEILTHG.

**Status.** Repaired 7 December 2026 (FIX06) by dropping the table (D11). DOR04 had
removed SEILTHG. Growth does not change. For subzones without breakpoints, the
listing printed the height-growth message twice, the second time for mortality.
It now prints one message that names mortality. `BCFix06` uses MSdk, which has
breakpoints.

## 114. ON writes no FVS_InvReference rows when it uses NVEL volume equations

**Variant.** ON, for species with cubic or board-foot method 5, 6 or 9.

**Location.** `canada/on/sitset_on_mod.f90`. VOLEQ holds 11 characters, but
VOLEQDEF sets only the first 10, so VEQNNC and VEQNNB store whatever the last
byte held. DBSREFERENCE puts both into its INSERT statement. The other variants
that call VOLEQDEF blank VOLEQ first.

**Confirmation.** The ordinary build creates an empty FVS_InvReference table in
the ONGevorkiantz and ONNatcrs decks. An `-O0` build writes 72 rows, with a
stray control character after each equation number. With `VOLEQ = ' '` added
before the species loop, the ordinary build writes 72 clean rows in each deck,
and the `.out` and `.sum` files change only in their run identifiers. The
original F77 at `c2105365` also leaves the byte unset.

**Status.** Repaired 7 December 2026. Found during DOR08. ON now assigns the
whole of VOLEQ before both calls, which blanks the rest of it. Against
`8b7a9fa0`, the only outputs that change are the two FVS_InvReference tables,
which go from 0 to 72 rows. `check_suite.py` makes the same repair in its
disposable copies of SP17, SP14 and SP19. All 24 defaults match the repaired
SP17, and an `-O0` build now matches the ordinary build for all 24.

## 115. EC's small-tree diameter check compares DK with itself

**Variant.** EC, species that use the WC equations (11, 13-15, 17-30 and 32).

**Location.** `vbase/regent_mod.f90`, REGEC. `if (DK .lt. DK) DKK = DK+.01` can
never be true, and GNU Fortran emits no code for it. The line before it,
`if (DKK .lt. 0.0) DK = D`, also differs from SO, which has
`IF(DKK .LT. 0.0) DKK=D` and then `IF(DK .LT. DKK) DK=DKK+.01`.

**Confirmation.** By source inspection and the missing code. The original F77 at
`c2105365` has the same two lines in `ec/regent.f`. The effect on growth was not
measured.

**Status.** Repaired 7 December 2026 (FIX05) with SO's form (D12). Found during
DOR08. It matters only when the height-diameter curve is calibrated (NOHTDREG)
and a seedling under 1.4 to 2.9 feet, depending on species, passes 4.5 feet in
one cycle. In `ECFix05`, 1-foot hemlocks that grow to 9.7 feet now reach 2.8
inches instead of 1.8. The 2-foot hemlock beside them reaches 2.7 both before
and after. Stand basal area in 2020 rises from 167 to 193. No earlier deck
changes.

## 116. BC and ON print no potential-fire report

**Variants.** BC and ON, when the inventory year is above zero.

**Location.** `metric/fire/vbase/fmpofl_metric_mod.f90:315`,
`if (IPFLMB .gt.0) return`. POTFIRE sets IPFLMB to the inventory year, so FMPOFL
returns before it writes the printed report or the database tables. The U.S.
routine tests the year against IPFLMB and IPFLME. Bugs 24 and 25 have the same
cause.

**Confirmation.** The ONFocused deck requests POTFIRE for a 2004 inventory. Its
listing says "THE POTENTIAL FIRE REPORT WILL BE PRINTED", but the report never
appears. BC was checked by reading the source. The original F77 at `c2105365`
has the same test.

**Status.** Found 7 December 2026 while writing the completion plan. Repaired the
same day (FIX02) with bug 24. `ONFocused` and `BCFire` now print the report. The
repair exposes bugs 26 and 120.

## 117. IE's MAICAL debug line reads SITEAR(0)

**Variant.** IE, with DEBUG for MAICAL and no site species set.

**Location.** `vbase/maical_family_mod.f90:121`. The debug WRITE prints
`SITEAR(ISISP)` before the statement that changes a zero ISISP to 3.

**Confirmation.** By source inspection, during MRG03. The original F77 at
`c2105365` has the same order in `ie/maical.f`. Model results are not affected.

**Status.** Repaired 7 December 2026 (FIX08). The default species is set before the WRITE.

## 118. AK applies only the last FIXMORT in a cycle

**Variant.** AK.

**Location.** `ak/morts_ak_mod.f90:443-505`. The loop over the scheduled FIXMORTs
ends before the code that applies them, so only the last one takes effect,
although all of them are marked as done. In the other variants the loop includes
that code.

**Confirmation.** Trees per acre in 2000 for the first stand of `akt01.key`, with
each FIXMORT in 1990 at a rate of 0.9. mFVS at `e4a941a8` and official FVS give
the same values:

| FIXMORT | Now | With the fix, in official FVS |
|---|---:|---:|
| None | 615 | 615 |
| WH | 449 | 449 |
| YC | 515 | 515 |
| WH, then YC | 515 | 349 |
| YC, then WH | 449 | 349 |

**Status.** Repaired 7 December 2026 (FIX05) with the fix below. `AKFix05`
applies 0.9 to WH and then YC: 114 trees per acre remain in 2000, instead of
321. Found 7 December 2026 while preparing
[FVS_BUG_REPORT.md](FVS_BUG_REPORT.md), entry 16, which gives the fix: end the
loop after the code that applies each FIXMORT.

## 119. Official FVS prints a soil heating report for every simulated fire

**Variants.** All, in official FVS from `5315d09e`. mFVS is not affected.

**Location.** `fire/vbase/fmsoilheat.f` in USFS `5d725206`. The removal of the
report-year variables also removed `IF (ISHEATB .EQ. 9999) RETURN`, which skipped
the report unless SOILHEAT was given.

**Confirmation.** Official IE prints the FOFEM soil heating report for the
`IEFireTables` deck, which has SIMFIRE but not SOILHEAT.

**Status.** Not ported. FIX02 replaces the removed test with
`if (IDSHEAT .eq.0) return`, because SOILHEAT sets that report ID.

## 120. ON potential fires use no fuel model in years without a fire

**Variant.** ON. Hidden by bug 116 until FIX02.

**Location.** `metric/fire/vbase/fmpofl_metric_mod.f90:175`. FMPOFL selects fuel
models again for CR, CS, LS, SN, TT and UT, but not for ON. FMCFMD2 leaves the
selection to FMPOFL for those variants and for ON, and FMBURN includes ON.

**Confirmation.** In `ONFocused`, the potential-fire report shows a fuel model
only in 2014, the year of the simulated fire. Flame lengths are zero in the other
years. Adding `'ON'` to the list gives fuel model 186 in all six years, with
severe flame lengths of 0.6 to 0.8 m. Nothing else in the listing or summary
changed. USFS `5d725206` has the same list in `metric/fire/vbase/fmpofl.f:157`.

**Status.** Repaired 7 December 2026 (FIX06) by adding ON to the list. Found during
FIX02. Four existing ON decks and `ONFix06` now show fuel models and flame lengths
in every year.

## 121. The `/=` operator is not recognized in expressions

**Variants.** All, since FIX02 ported the symbolic operators.

**Location.** `base/algkey_mod.f90` lists `/=` as "not equal", but
`base/algcmp_mod.f90` reads the `/` as division before it looks for symbolic
operators.

**Confirmation.** Official AK at `5d725206` rejects `BTPA /= 5` with FVS12 and
accepts `BTPA != 5`. mFVS has the same statements.

**Status.** Repaired 7 December 2026 (FIX04): `/=` is recognized before division.
`IEFix04` covers it. Found during FIX02. In COMPUTE, any comparison written with
`=` still ends the run with FVS39, because ALGEXP takes the last `=` on the line
as the assignment. COMPUTE has no use for a logical result.

## 122. Long database column names are read past the end of their field

**Variants.** All, when an input table or SQLIN query has a column name of 50 or
more characters.

**Location.** `dbsqlite/fvsqlite3.c`, fsql3_colname. strncpy adds no null byte
when the name fills the field. The loop that converts it to upper case then
continues into the memory that follows, and can change it. The returned length
is also too large. fsql3_errmsg and the routine that returns query results as
text read past a full field in the same way, but do not write there.

**Confirmation.** AddressSanitizer reports the overrun in the loop for a
20-character name in a 20-character field, and nothing for 19 characters. The
Fortran callers pass 50. USFS `5d725206` has the same code.

**Status.** Repaired 7 December 2026 (FIX04). All four routines that return text
share one bounded count. `check_bug_repairs.py` covers text, column names and
error messages. Found during FIX03.

## 123. A negative species number that names no group is accepted

**Variants.** All.

**Location.** `base/sgdecd_mod.f90`. Any negative number in a species field is
taken as a species group, and NAMGRP is read at that index without checking
that the group exists. NAMGRP has 30 rows.

**Confirmation.** With one group defined, IE accepted BAIMULT for species -9 and
listed it with a blank name. USFS `5d725206` has the same statements.

**Status.** Repaired 7 December 2026 (FIX04), when it was found. The number is
now rejected like any other invalid species code (FVS04, or FVS29 in SPGROUP).
`IEFix04` covers it.

## 124. ADDTREES can write past its command and file name

**Variants.** All, with a long ADDTREES command or keyword file path.

**Location.** `estb/esaddt_mod.f90`. The command and the `.es1` file name are
built in 250-character variables. The loop that appends the file name can write
character 251, and the file name itself has no check. A command that did not fit
was also run with part of its file name missing.

**Confirmation.** With bounds checks, a 240-character command stops with "upper
bound (251) of 'cmdln' exceeds string length (250)". USFS `5d725206` has the
same statements.

**Status.** Repaired 7 December 2026 (FIX04), when it was found. A request that
does not fit is canceled, like other failed requests.

## 125. BC and ON report no merchantable cubic volume

**Variants.** BC, ON.

**Location.** `canada/bc/vols_bc_mod.f90` and `canada/on/vols_on_mod.f90`. Since
the FIA volume update of August 2025, the shared routines read merchantable volume
from `MCFV`. The BC and ON VOLS routines still stored it in `WK1` only.

**Effect.** Merchantable volume was zero in the summary, removals and stand totals,
and so was mean annual increment, except in ON's last row. By the source, a thinning
with a minimum merchantable harvest (MINHARV) could not meet it. SPMCDBH and the
database tree lists were correct, because they read `WK1`.

**Confirmation.** `YSM-SkyRanch` and `StandStructure` ended with 0 where their
saved summaries have volumes. USFS `5d725206` has the same statements, but its BC
and ON do not run (bug 5).

**Status.** Repaired 7 December 2026 (FIX06), when it was found. VOLS sets `MCFV`,
and new trees and sprouts start at zero. `StandStructure.sum` now matches its saved
file exactly. `YSM-SkyRanch.sum` differs from its saved file in 5 of 375 lines, by
up to 3 trees or 1 m of height, instead of 339. `Hardwood.sum.save` was updated.

ON's mean annual increment uses merchantable volume, as EVTSTV does for every
variant, but DISPLY still used total volume for the last row. Bug 144 covers it.

## 126. BC and ON tree, cut and treatment list tables have cut-off names

**Variants.** BC, ON. Introduced by mFVS when the metric and U.S. writers were
merged in November 2026. Official FVS is not affected.

**Location.** `TBLNAME` in `dbsqlite/dbstrls_mod.f90`, `dbscuts_mod.f90` and
`dbsatrtls_mod.f90`. It had 17 characters, and the metric names need up to 24.

**Confirmation.** The Hardwood test wrote `FVS_TreeList_East` and
`FVS_CutList_East_` instead of `FVS_TreeList_East_Metric` and
`FVS_CutList_East_Metric`, so its database dump found no such tables.

**Status.** Repaired 7 December 2026 (FIX06), when it was found.

## 127. New trees inherit values from the tree that had their record before

**Variants.** All. Also in official FVS.

**Location.** The establishment and sprouting routines do not reset `OLDHT`,
`OLDCRL` and `OLDCRW`, which FMSDIT uses to find how far a crown has lifted. They also
keep `GROW` and `CROWNW` (a crown burned by a fire) and `LBIRTH` (whether an age was
input). Sprouts, and some trees from ESTAB, keep `HT2TD`, the merchantable heights in the
database tree lists.

**Effect.** A new tree can drop crown litter that belongs to an earlier tree. In the
IE decks this changes fuels in about the sixth digit. A new tree without volume can be
listed with the merchantable height of an earlier tree.

**Confirmation.** A restart used to clear these values, so resumed runs differed from
full runs. Writing the old values back removed the difference.

**Status.** Repaired 7 December 2026 (FIX08a). `ESNEWT` (`estb/esnewt_mod.f90`) clears them
whenever a tree record starts. No existing deck changes its results. Filling the unused
records with other values no longer changes any deck, and `check_bug_repairs.py` covers
five variants.

## 128. OP uses the previous stand's ORGANON growth

**Variants.** OP and OC. Also in official FVS, by its source.

**Location.** `DGRO`, `HGRO`, `MORTEXP` and `CR2` in `ORGANON_MOD` are not reset
between stands.

**Confirmation.** The second stand of `OPFix04` plants Douglas-fir, and ORGANON
predicts no growth for it. Run alone, it has 16 trees per acre in 2005. After the first
stand, it has 33. Copying these four arrays into the single run gives 33 too.

**Cause.** ORGANON does not predict zero growth here. It rejects the stand and sets no
results. It does so for every even-aged stand up to 6 years old (`SERROR(6)`), which
DGDRIV's debug output calls "ERROR IGNORED". Alone, the planted stand stops growing,
and a run of ten cycles crashes with the logarithm of zero.

**Status.** Repaired 7 December 2026 (FIX08a). When ORGANON rejects a stand, FVS grows its trees for
that cycle, as it already did for stands without a major ORGANON species. GRINIT also
clears the four arrays. The planted stand now has 283 trees per acre in 2005.
`OPFix08a` runs it for ten cycles.

## 129. BC's mistletoe tree list starts with the previous stand's values

**Variants.** BC with `NEWSPRED`.

**Location.** `canada/newmist/dbsmisdm_mod.f90` writes `BRKPNT`, `NEWSPR` and `NEWINT`
for the inventory year, before the model has set them for the new stand.

**Confirmation.** In `YSM-SkyRanch`, crown break points and new infections in
`FVS_DM_TreeList_Metric` depend on the stand that ran before. No other table changes.

**Status.** Repaired 7 December 2026 (FIX08a). DMINIT clears them for each stand, so they are zero in
the inventory year. MISPUTZ clears a new tree's `NEWSPR` and `NEWINT`.

## 130. CRNMULT settings continue into later stands

**Variants.** All. Also in official FVS.

**Location.** No routine resets the CRNMULT arrays when a stand starts.

**Confirmation.** In IE, a stand without CRNMULT has 6,714 cubic feet per acre in 2060.
After a stand that uses CRNMULT, it has 6,711.

**Status.** Repaired 7 December 2026 (FIX08a). `NEWSTAND` (`vbase/newstand_mod.f90`) restores the
defaults before each new stand. In `IEFix08a`, the second stand has 9,888 cubic feet per
acre in 2060, as when run alone, instead of 9,903.

## 131. Restart files omit other state

**Variants.** All, as listed. Also in official FVS.

**Location.** `PUTSTD`, `GETSTD` and the routines that they call.

**Effect.** A resumed run lost:

- plant community, `PCOM`: in SN, shrub fuel fell from 1.4 to 0.03 tons per acre;
- stumps that had not sprouted, at stop points 3 to 6: an NE stand had 375 trees per
  acre in 2010 instead of 646;
- the later rows of long summary tables, because 20 of 22 columns were counted: in
  BC's `StandStructure`, the year became 0;
- merchantable heights, and the flag for measured ages, in database tree lists;
- biomass and carbon totals, in stands that use FIAVBC;
- the last fertilizer application, and budworm years for the establishment model;
- NE basal area by diameter class, at stop points 5 and 6;
- AK permafrost and point density, BC version 2 mortality constants, species codes set
  by SPCODES, the ecoregion, and the trees cut this cycle that SPMCDBH reads.

Stand labels were padded with null characters, which broke the SQL for `FVS_Cases`. A
run without an input database created an empty `FVS_Data.db` when it resumed.

**Confirmation.** The memory of a stopped run was compared with memory after a
restart, for 108 decks at 7 stop points. Lost values were then put back until the
resumed run matched. A list of variables that no restart routine writes added the
fertilizer, budworm, permafrost, SPCODES and BC version 2 items. Of these, no run
confirmed the BC one.

**Status.** Repaired 7 December 2026 (FIX07), when it was found. `RESTART_STATE_MOD`
holds the added state. `check_restarts.py` compares resumed and full runs.

## 132. Restarting from stop point 7 loses the dead trees

**Variants.** All. Also in official FVS, by its source.

**Location.** Dead inventory trees are kept at the end of the tree arrays until the
first cycle, and PUTSTD stored only the live ones.

**Confirmation.** Resumed runs of most decks changed from the first cycle. OP, PN and WC
decks could stop with an illegal memory access.

**Status.** Repaired 7 December 2026 (FIX07), when it was found.

## 133. Resuming inside a cycle recalculates values that have changed

**Variants.** All. It affects restarts from a file and stops through the API. Also in
official FVS.

**Location.** `base/grincr_mod.f90` and `base/gradd_mod.f90`.

- In the first cycle, `OLDFNT` was copied from `FINT` again, after `FINT` had been set
  to the new cycle length.
- Tripling was decided again after a thinning, so it could be turned on.
- At stop point 6, the cover model's canopy statistics were skipped.

**Confirmation.** A BC stand with 5-year cycles, stopped in its first cycle, ended with
a mean diameter of 10.352 cm instead of 10.349. The other two were found in the source.

**Status.** Repaired 7 December 2026 (FIX07), when it was found. Trees added during a
stop can still turn tripling off.

## 134. A stopped stand can make a later stand fail

**Variants.** All. Also in official FVS, by its source.

**Location.** DISPLY did not rewind the sample-tree scratch file for a new stand.

**Confirmation.** In `emt01`, three stands stop in 2070 and two end earlier. The first
stand that did not stop read the records of a stopped one. The run ended with FVS19,
and the remaining stands were lost.

**Status.** Repaired 7 December 2026 (FIX07), when it was found.

## 135. A restart loses the reports of later stands

**Variants.** All. Also in official FVS, by its source.

**Location.** Fire, climate, mistletoe and structure reports wait in one scratch file
(`_genrpt.txt`), and establishment reports in another (`_RegenRpt.txt`). All stopped
stands shared them, and the first resumed stand deleted them. Some routines wrote to
`fort.93` instead. The resumed run also replaced the `.sum` file, which lost the
summaries of stands that had already finished.

**Status.** Repaired 7 December 2026 (FIX07), when it was found. Each stand's reports
are in the restart file. A new run deletes an old `.sum` file, and a resumed run adds
to it, as for `.out`, `.trl` and `.sng`. Resuming twice from one stop file therefore
repeats the summaries.

## 136. Root-disease reports take merchantable volume from a work array

**Variants.** The 15 with the root disease model. Also in official FVS.

**Location.** `rd/rdpr_rd_mod.f90` read `WK1`, which no longer holds merchantable
volume.

**Confirmation.** `Live_Merch_CuFt` in `FVS_RD_Sum` changed after a restart, and
depended on the stand before.

**Status.** Repaired 7 December 2026 (FIX07), when it was found. RDPR reads `MCFV`.

## 137. Five database writers abandon prepared statements

**Variants.** All for the summary and mistletoe size-class tables, BC for the mistletoe
tree list. Also in official FVS, by its source.

**Location.** DBSSUMRY2 (both versions) and DBSCARBBIOSUMRY released only the last of two
statements in a cycle with a harvest. DBSMIS3 and DBSMIS5 prepared their INSERT again for
every row.

**Confirmation.** With the old program, closing the database after any of these writers
returns `SQLITE_BUSY`. Table contents are not affected, but memory use grows, as in
bug 65.

**Status.** Repaired 7 December 2026 (FIX08), when it was found. `check_bug_repairs.py`
covers it.

## 138. Other values continue into the next stand

**Variants.** All. Also in official FVS, by its source.

**Location and effect.**

- `clim/base/clin_base_mod.f90`: CLIMDATA did not clear the attribute names. If a stand's
  climate data had fewer attributes than the stand before, the run stopped with a read error.
- `OACC` and `OMORT`: in a stand's first cycle, `DBHDIST(1,n)` and `DBHDIST(2,n)` returned
  the accretion and mortality distributions of the stand before.
- `HTG` and `WORK1`: tree lists gave dead inventory trees the growth of the tree that had
  their record in the stand before.
- `LBIRTH`: ORGANON tree input never sets it, so a tree list could show an age that was
  not input.

**Confirmation.** Each deck was run after every other deck of its variant. `Clim` stopped
after `climate`. `BCLimit` listed 23 dead trees with the wrong height growth. The last
item is by source.

**Status.** Repaired 7 December 2026 (FIX08a), when it was found. CLIMDATA clears the
names, and `NEWSTAND` clears the rest. `check_stand_order.py` repeats the comparison.

## 139. BC's spatial mistletoe model loses infections when records move

**Variants.** BC with `NEWSPRED`. Also in official FVS, by its source.

**Location.** `canada/newmist/misputz_bc_mod.f90`. MISPUT copies a tree's infections and
crown break points from `DMKLDG`, but no routine ever fills `DMKLDG`. Triples therefore
start without infections. So do compressed records and records that TREMOV moves.

**Confirmation.** `BCRestart` has 138 infected trees/ha in 2033 with NOTRIPLE. Without
NOTRIPLE it has 47.

**Status.** Repaired 7 December 2026 (FIX08b). `DMMOVE_MOD` copies or exchanges the
infections wherever TRIPLE, COMPRS and TREMOV move a rating, and `DMKLDG` is gone. Filling
`DMKLDG` in MISGET would not have been enough: MISPUTZ runs the same code, so new trees
would have taken the infections of the last tree read. A compressed record has an average
height, so it starts without previous break points, as DMNTRD expects. In `BCFix08b`, 116
trees/ha are infected in 2033 instead of 47, and the infections survive the compression in
2043. The restart file keeps the unused words of `DMKLDG`, so its format does not change.

## 140. Tripling copies biomass and carbon to the wrong record

**Variants.** All. Also in official FVS (`base/triple.f:94-99`).

**Location.** `base/triple_mod.f90`. Foliage biomass, the four carbon values and the carbon
fraction went to record `ITRN`, the last tree before tripling, instead of the new record
`ITFN`.

**Confirmation.** By source. No result changes, because VOLS recalculates these values for
every tree before they are used.

**Status.** Repaired 7 December 2026 (FIX08b), when it was found.

## 141. ORGANON variants lose sawlog volume and carbon with FIAVBC

**Variants.** OC and OP with FIAVBC. Also in official FVS, by its source
(`organon/vols.f:343, 359`).

**Location.** `organon/vols_organon_mod.f90`. VOLS cleared sawlog carbon for all trees
(`CUBSAW_CARB = 0`) each time it calculated one, and never stored the sawlog cubic volume.

**Confirmation.** `OPFix08b` uses the same inventory as PN and WC, which report 597 cubic
feet and 4.0 tons of sawlog carbon per acre in 1990. OP reported 0 for both.

**Status.** Repaired 7 December 2026 (FIX08b), when it was found. OP now reports 597 and 4.0.

## 142. A FIAVBC stand leaves its sawlog volume to the next stand

**Variants.** All western U.S. variants. Also in official FVS, by its source.

**Location.** Without FIAVBC, western VOLS never sets `SCFV`, so each record kept the value of
the tree that had it in the stand before.

**Confirmation.** A PN stand reports no sawlog cubic volume when run alone. After a FIAVBC
stand it reported 18,578 cubic feet per acre.

**Status.** Repaired 7 December 2026 (FIX08b), when it was found. `NEWSTAND` clears `SCFV`
and the biomass and carbon values. `OPFix08b` covers it.

## 143. ON leaves planted conifers out of its understory counts

**Variants.** ON. Also in official FVS (`canada/fire/on/fmcfmd.f:179, 181`).

**Location.** `fire/vbase/fmcfmd_ls_mod.f90`. The counts of understory conifers and of white
pine, which help choose the fuel model, left out planted jack pine, white pine, white spruce
and black spruce (69 to 72).

**Confirmation.** `ONFix09` compares natural and planted understories. Under red pine, natural
white pine gave fuel model 146 and planted white pine 9. Under aspen, natural white spruce
gave 164 and planted white spruce 8.

**Status.** Repaired 7 December 2026 (FIX09), as the user decided. Planted trees now count as
natural ones do, and each pair uses the same fuel models. Noted under bug 43.

## 144. ON's last mean annual increment mixes total and merchantable volume

**Variants.** ON. Also in official FVS (`metric/vbase/disply.f:520`).

**Location.** `metric/vbase/disply_metric_mod.f90`. In the last summary row, DISPLY added total
standing volume to merchantable removals. EVTSTV uses merchantable volume for every other
row, and the U.S. DISPLY for the last row too.

**Confirmation.** The last row of `ONExtStubs` had 2.1 m3/ha/year.

**Status.** Repaired 7 December 2026 (FIX09), as the user decided. It is now 1.9. On the
existing decks, nothing else changes. Noted under bug 125.

## 145. FVSSTAND stops on a dense live-tree record

**Variants.** The 22 U.S. variants. Also in official FVS (`vbase/fvsstd.f:306`).

**Location.** `vbase/fvsstd_vbase_mod.f90`. A live record of 10,000 or more trees per acre
uses a second format. Its WRITE listed four volumes, but the format has three, so the board-foot
volume reached an integer field and the run stopped.

**Confirmation.** An IE stand with one small tree counted 99 times on a 1/130-acre plot stopped with
"Expected INTEGER ... for item 22 in formatted transfer, got REAL". FVS40 only warns about such
records.

**Status.** Repaired 7 December 2026 (FIX10). The WRITE lists the same volumes as the normal
one. `check_bug_repairs.py` covers IE and SN.

## 146. Metric FVSSTAND prints dense records as asterisks

**Variants.** BC and ON. Also in official FVS (`metric/vbase/fvsstd.f`).

**Location.** `vbase/fvsstd_family_mod.f90`, WRITE_RECORD. The writer keeps three decimals below 10,000
trees per acre, but prints trees per hectare. Records of 10,000 to 24,710 trees per hectare
do not fit the field.

**Confirmation.** A BC record of 12,870 trees per hectare printed `********`.

**Status.** Repaired 7 December 2026 (FIX10). The limit applies to trees per hectare. `BCFix10` now
prints 12870.00.

## 147. BC and ON torching uses 40.57 trees per acre for top height

**Variants.** BC and ON. Also in official FVS (`metric/fire/vbase/fmpofl.f:670`).

**Location.** `vbase/fmpofl_family_mod.f90`, FMPOFL_FMPTRH. Top height should use
the first 40.47 trees per acre (100 per hectare). The last record is cut to bring the sum
to 40.57 instead, and the two other uses of the limit have 40.47.

**Confirmation.** Found by reading the source. The probability of torching can change slightly.

**Status.** Repaired 7 December 2026 (FIX10). All three uses have 40.47. No test deck
changes.

## 148. USECFIM stops the run when keywords are echoed

**Variants.** BC and ON. Also in official FVS (`metric/fire/base/fmin.f:2628`).

**Location.** `metric/fire/base/fmin_metric_mod.f90`, FORMAT 5510. The drought code is real, but
its field is `I3`.

**Confirmation.** USECFIM stops BC and ON with "Expected INTEGER ... got REAL". After NOECHO it
does not.

**Status.** Repaired 7 December 2026 (FIX10) with `F5.0`. `BCFix10` covers it.

## 149. USECFIM stops when there is no fuel, wind or trees

**Variants.** BC and ON. Also in official FVS (`fire/cfim/cfim.cpp`).

**Location.** `cfim_driver` in `fire/cfim/cfim.cpp`. Without surface fuel to burn, wind or trees, the
plume starts with no mass and the model divides zero by zero. Very wet duff (about 265% moisture
with the default drought code) also gave negative litter and duff consumption in
`canada/fire/bc/fmcons_bc_mod.f90`.

**Confirmation.** `BCFire` with USECFIM and NOECHO stopped in `derivs` after the 2030 fire burned all
the fuel. Run alone with 80 sets of inputs, the model stopped for zero and negative fuel, zero wind and
zero height.

**Status.** Repaired 7 December 2026 (FIX10). Without fuel there is no fire. Without wind or trees the
surface fire keeps its spread rate, intensity and flame length, and cannot ignite a canopy. Consumption
cannot be negative. `BCFix10` covers no fuel, no wind and no trees. In the 74 sets that worked before,
canopy ignition and the surface fire are unchanged. One set still stops, with a crown base above the tree tops.

## 150. Height calibration uses another tree's growth

**Variants.** CS, LS, NE and ON. Also in official FVS (`ls/htcalc.f:389`, `canada/on/htcalc.f:362`).

**Location.** `ls/htcalc_ls_mod.f90` and `canada/on/htcalc_on_mod.f90`. For a tree within a foot of the
maximum height for its site, HTCALC returns without setting the height growth. When projecting, REGENT
tests for this, but its calibration does not. It then used the growth of the tree before. A
debug line also printed the unset value.

**Confirmation.** `LSFix10` has six red pines at the maximum height, with 1 foot of measured growth each.
They were given 4.1 feet of predicted growth, and the calibration factor was 0.31.

**Status.** Repaired 7 December 2026 (FIX10). HTCALC returns zero, which REGENT raises to 0.1 foot, as
when projecting. The factor is 1.92.

## 151. USECFIM depends on the clock and on earlier stands

**Variants.** BC and ON. Also in official FVS (`fire/cfim/cfim.cpp`).

**Location.** `fire/cfim/cfim.cpp`. The radiation calculation took its random seed from the clock. The
length of the plume calculation, which grows for tall stands, was kept for later stands. Each increase
also leaked memory.

**Confirmation.** Three identical runs gave maximum fuel temperatures of 567.99, 567.91 and 567.87 K. A
canopy ignites at 600 K, so a stand near the limit could change fire type between runs.

**Status.** Repaired 7 December 2026 (FIX10). The seed is fixed, the length starts at its initial value
and the memory is released.

## 152. A fire without intensity or wind stops the run

**Variants.** All 24. Also in official FVS (`fire/vbase/fmpofl.f:162`, `fire/vbase/fmburn.f:472`).

**Location.** `vbase/fmpofl_family_mod.f90` and `fire/vbase/fmburn_mod.f90`. Scorch height divides by the
square root of intensity plus wind cubed, so fuels too wet to burn and no wind give 0/0.

**Confirmation.** `IEFix10` stopped in FMPOFL.

**Status.** Repaired 7 December 2026 (FIX10). Scorch height is zero when there is no intensity.

## 153. FMORTMLT does not work in BC and ON

**Variants.** BC and ON. Also in official FVS (`metric/fire/base/fmin.f:2534-2552`).

**Location.** `vbase/fmin_family_mod.f90`, option 54. The metric reader scheduled a multiplier of 1.0 for
all diameters, whatever the user entered. It converted the diameter limits only when they were blank, and
it rejected the keyword unless both were given. A comma was also missing in the format that echoes the keyword.

**Confirmation.** With both limits, BC stopped with "Missing comma between descriptors". With NOECHO it
scheduled 1.0 instead of 0.5. Without limits it gave FVS04. IE accepts all three.

**Status.** Repaired 8 December 2026. The merged format (MRG03v) has the comma. FIX11 uses the multiplier
and the limits, which are in centimeters, and gives blank limits the U.S. defaults. In `BCFix11`, fields and
PARMS now give the same results.

## 154. SNAGINIT with a species group stops the run

**Variants.** All 24. Also in official FVS (`fire/base/fmin.f`, option 22).

**Location.** `fire/base/fminkeys_mod.f90`, FMKSNAGINIT. A group gives a negative species number, which
FMSNAG uses as an array index.

**Confirmation.** IE and BC decks with SNAGINIT for a group stopped with a segmentation fault. The same
record for species 1 ran.

**Status.** Repaired 8 December 2026 (FIX11). The FFE guide asks for one species, so SNAGINIT rejects a group
with FVS04 and the run continues. `IEFix11` and `BCFix11` cover it.

## 155. SNAGBRK stops when the second period is not longer than the first

**Variants.** All 24. Also in official FVS (`fire/base/fmin.f:540`).

**Location.** `fire/base/fminkeys_mod.f90`, FMKSNAGBRK. If the years to 30 percent height are not more than
the years to 50 percent, they are set 0.001 year later. `(0.3/0.5)**1000` then underflows, and underflow
stops the run.

**Confirmation.** IE and BC stopped with 10 years for both. With 10 and 30 years they ran. They also
stopped when only a short second period was given, because the default first period is longer.

**Status.** Repaired 8 December 2026 (FIX11). The second period lasts at least one year, as the first does, so
10 and 10 give the same result as 10 and 11. When all species are set, one species' adjusted period no
longer carries over to the next. Results that ran before can change only if the first period is blank and the
second is less than a year longer. `IEFix11` and `BCFix11` cover it.

## 156. Five fire keywords write outside their arrays for a species group

**Variants.** All 24. Also in official FVS (`fire/base/fmin.f:471, 532, 637, 970, 1680`).

**Location.** `fire/base/fminkeys_mod.f90`: SNAGFALL, SNAGBRK, SNAGDCAY, FUELPOOL and SNAGPSFT. A group
gives a negative species number, which they use as an array index. The group's species keep their old values,
and other data is overwritten.

**Confirmation.** In IE and BC, SNAGFALL, SNAGBRK, SNAGDCAY and SNAGPSFT for a group changed nothing in the
reports. The same values for each species did.

**Status.** Repaired 8 December 2026 (FIX11). The keyword applies to each species in the group, as the keyword
guide says. In `IEFix11`, a group and its three species give the same results.

## 157. FMORTMLT ignores a species group

**Variants.** All 24. Also in official FVS (`fire/base/fmmain.f:84`).

**Location.** `fire/base/fmmain_mod.f90`. It compares each tree's species with the group's negative number, so
no tree matches. The keyword's echo also cut the group's name to three letters.

**Confirmation.** An IE multiplier of 0.3 for a group of three species changed nothing. For each species, basal
area 20 years after the fire was 151 instead of 120 square feet per acre.

**Status.** Repaired 8 December 2026 (FIX11). `IEFix11` and `BCFix11` cover it.

## 158. FMORTMLT without a multiplier prevents all fire mortality

**Variants.** The 22 U.S. variants. Also in official FVS (`fire/base/fmin.f:2506`).

**Location.** `vbase/fmin_family_mod.f90`, option 54. A blank multiplier is used as 0. The FFE guide gives 1.0 as the
default.

**Confirmation.** In IE, a blank multiplier gave the same results as 0.

**Status.** Repaired 8 December 2026 (FIX11). A blank multiplier is 1.0. An entered 0 still prevents
mortality. `IEFix11` covers it.

## 159. FIAVBC keeps an equation that VOLEQNUM entered first

**Variants.** AK, BM, CA, CI and LS. Also in official FVS (`ak/sitset.f:318`, `bm/sitset.f:281`,
`ca/sitset.f:268`, `ci/sitset.f:201`, `ls/sitset.f:419`).

**Location.** SITSET in each variant. FIAVBC selects volume method 10, which uses FIA equations. These five set the
FIA equation only if the species has none. The keyword guide says VOLEQNUM cannot change cubic-foot equations while
FIAVBC is in effect. FVS ignores VOLEQNUM after FIAVBC, but not before it.

**Confirmation.** With one regional equation for all species, CA's merchantable volume at inventory was 997 instead of
1,279 cubic feet per acre, and aboveground biomass 22.4 instead of 27.3 tons. The other four changed too.

**Status.** Repaired 8 December 2026 (FIX12). FIAVBC always sets the FIA equation, as in the other variants. In the
five `Fix12` decks, both keyword orders give the same volumes, biomass and carbon.

## 160. The metric removal report labels merchantable volume with other species

**Variants.** BC and ON. Also in official FVS (`metric/vbase/disply.f:153, 163`).

**Location.** `vbase/disply_family_mod.f90`. After a thinning, the merchantable row prints its own species shares
(`OSPMR`) with the species codes of the total volume (`IOSPTV`). If the species rank differently by the two volumes,
shares appear beside the wrong species.

**Confirmation.** In `BCLimit`, 28 percent of the merchantable volume removed was listed as `AT1`. It is `PL3`.

**Status.** Repaired 8 December 2026 (FIX13). The row uses its own species codes (`IOSPMR`), as in the U.S. variants.
`BCLimit` covers it.

## 161. ON's net volume removed is the merchantable volume

**Variants.** ON. Also in official FVS (`metric/vbase/disply.f:166`).

**Location.** `vbase/disply_family_mod.f90`. After a thinning, the net volume (NMV) row prints the total of
`OMCREM`, not `OBFREM`. It also lists no species, unlike the same row for the current stand.

**Confirmation.** In all ON test decks that thin, the NMV and GMV totals are equal. In `ONFix06`, every diameter of the
NMV distribution but the last is 0, and the total is still 50 m3/ha.

**Status.** Repaired 8 December 2026 (FIX13). The row prints `OBFREM` and its species. In `Hardwood`, the total is 37
instead of 84 m3/ha. With a board-foot method other than 8, the row now shows board feet per hectare, still labeled
`CU M`, as the current-stand row and the summary already did. VOLS scales them for this on purpose.

## 162. BC keeps the mistletoe DBH threshold from the previous stand

**Variants.** BC. Also in official FVS (`canada/newmist/misin0.f`).

**Location.** `vbase/misin0_family_mod.f90`. The U.S. variants set `DMRMIN`, the smallest tree counted in the mistletoe
reports, to 1 inch for every stand. BC does not set it.

**Confirmation.** MISTPRT without a value used 0 in the first stand. After a stand with `MISTPRT 5`, it used 5 cm.

**Status.** Repaired 8 December 2026 (FIX14). MISIN0 resets the threshold to 1 inch for every stand,
the value the U.S. variants use. With a blank MISTPRT field, the listing shows 2.5 cm both at the start
of a run and after a stand that sets 5 cm.

## 163. ECON gets an unset tree number with ORGANON volumes

**Variants.** OC and OP with ORGVOLS and ECON. Also in official FVS (`organon/vols.f:290`).

**Location.** `vbase/vols_family_mod.f90`. The ORGANON branch passes `IT` to ECVOL, but only the other branches set it.

**Confirmation.** OC ran with ORGVOLS. With ECON as well, it stopped with a segmentation fault.

**Status.** Repaired 8 December 2026 (FIX14). VOLS sets the current tree index before either volume
path, so ECON receives it with both cubic- and board-foot volume. The OC and OP check decks finish.

## 164. CI uses the wrong forest for two reservations

**Variants.** CI. Also in official FVS (`ci/forkod.f:56, 61`).

**Location.** `vbase/forkod_family_mod.f90`. Duck Valley (7721) and Fort Hall (8107) both become Payette (406). The messages
and comments say Boise (402) and Sawtooth (414).

**Confirmation.** Both stands report location 406 right after the message that names the other forest.

**Status.** Repaired 8 December 2026 (FIX14). Duck Valley maps to Boise (402) and Fort Hall maps to
Sawtooth (414), as their messages say.

## 165. NC repeats a warning about the vegetation reference code

**Variants.** NC. Also in official FVS (`nc/habtyp.f:209-225`).

**Location.** `vbase/habtyp_family_mod.f90`. CA and SO test `PCOMX` to keep a second call from repeating the warnings. NC
tests `PCOM`, which never holds that mark.

**Confirmation.** An unknown code and reference give three warnings in NC and two in CA. Results do not change.

**Status.** Repaired 8 December 2026 (FIX14). NC uses the same second-pass mark in PCOMX as CA and SO.
The unknown code and reference give one FVS33 warning and one FVS32 warning.

## 166. A negative habitat number reads outside the code list

**Variants.** CA, NC, OC, SO (Region 5 forests), TT, UT and WS. Also in official FVS (`ut/habtyp.f:215`).

**Location.** `vbase/habtyp_family_mod.f90`. A code that is not found is used as a position in the list if it is not above
the list's length. Negative numbers pass this test.

**Confirmation.** In UT, habitat -40 was accepted, and the listing showed unreadable characters as its code.

**Status.** Repaired 8 December 2026 (FIX14). A sequence number must be positive and within the list.
Habitat -40 follows the unknown-habitat path in all seven affected variants.

## 167. ORGANON board-foot volume can stop the run

**Variants.** OP with ORGVOLS. OC ran with the same trees. Also in official FVS, by its source (`organon/voleqns.f:844`).

**Location.** `organon/voleqns.f90`, SCRIB_VOL. `EXP(A3*(HABH/DOB)**2)` underflows for a thin, tall stem, and
underflow stops the run.

**Confirmation.** The `OPFix08b` trees with `ORGVOLS 1` stop at inventory. No test deck uses ORGVOLS.

**Status.** Repaired 8 December 2026 (FIX14). For a taper exponent of -80 or smaller, SCRIB_VOL uses
the limiting coefficient AA1. The exponential term is too small to change it at single precision.
An OP check with a 10-inch, 100-foot Douglas-fir now finishes with a positive Scribner volume.

## 168. With FIAVBC, ORGANON variants apply defect differently

**Variants.** OC and OP, or the other western variants. Also in official FVS (`organon/vols.f:452, 537`, `ie/vols.f:424`).

**Location.** `vbase/vols_family_mod.f90`. With FIAVBC, OC and OP reduce sawlog cubic volume by the board-foot defect, and
leave out the cubic defect. The other western variants do the opposite. Which is intended is not known.

**Confirmation.** With a 40 percent BFDEFECT, OP's sawlog volume at inventory falls from 597 to 358 cubic feet per acre.
PN's, for the same trees, stays at 597. The cubic part is by source.

**Status.** Repaired 8 December 2026 (FIX14). OC and OP follow the other western variants. With FIAVBC,
cubic-foot defect from the tree record reduces merchantable cubic volume, and board-foot defect
reduces board-foot volume. The FIA sawlog cubic volume is independent of board-foot defect. The OC,
OP and PN checks exercise each defect separately.

## 169. A habitat number outside integer range stops keyword input

**Variants.** UT confirmed. U.S. variants share the reader. The same conversions are in official FVS
(`vbase/initre.f:897, 5711` at `5d725206`).

**Location.** `vbase/initre_family_mod.f90`. STDINFO and SETSITE convert the optional habitat field with
`IFIX(ARRAY(2))` before calling HABTYP. A value outside the integer range traps before habitat validation.

**Confirmation.** In UT, `-1.0E+30` and `1.0E+30` in field 2 of either keyword stopped the GNU Make build.
STDINFO also stopped before FIX14.

**Status.** Repaired 8 December 2026 (FIX15). STDINFO, SETSITE and the habitat decoders share a bounded
conversion. A value outside the integer range follows the usual habitat lookup with its original text.
In UT, both extremes now get FVS14 and STDINFO uses the unknown habitat. SETSITE keeps the stand
habitat when the override does not resolve. UT habitat 41970 still resolves to code 40 by name or
sequence number, and SN still resolves its named ecological units.

## 170. CR accepts negative Region 2 habitat list positions

**Variants.** CR in Region 2 forests. Also in official FVS (`cr/habtyp.f:360` at `5d725206`).

**Location.** `cr/habtyp_cr_mod.f90`. If no habitat name matches, the Region 2 fallback only checks that the
sequence number is at most `NR2`. It then uses a negative number as the subscript of `R2HABT`.

**Confirmation.** In CR, STDINFO with forest 201 and habitat -40 prints a habitat with code -40 and gives
no unknown-habitat warning. UT takes the unknown-habitat path for -40 after FIX14.

**Status.** Repaired 8 December 2026 (FIX16). A Region 2 sequence number must be positive and within
the list. With forest 201 and habitat -40, STDINFO now issues FVS14 and reports UNKNOWN (code 0).
SETSITE warns and keeps the stand habitat when the override is invalid. Named codes and the valid
Region 2 and Region 3 sequence numbers still resolve.

## 171. SN reports an unset or stale NVEL status for NVB equations

**Variants.** SN with SITSET debugging enabled. The same write is in official FVS (`sn/sitset.f:644-647` at `5d725206`).

**Location.** `sn/sitset_sn_mod.f90`, in the cubic-foot method-10 branch. `NVBEQDEF` returns the
equation name and leaves `ERRFLAG` untouched. The debug write prints `ERRFLAG` anyway. If no NVEL
lookup has run, the value is unset. Otherwise it belongs to an earlier lookup.

**Confirmation.** A direct SN check put method 6 before method 10 and gave the NVEL lookup two
different return statuses on separate runs. The method-10 trace repeated the earlier status in each
run while the NVB equation name stayed the same. A method-10 trace before any NVEL lookup printed
different unset values across runs.

**Status.** Repaired 8 December 2026 (FIX17). With SITSET debugging enabled, method 10 reports
the NVB equation name and the NVEL lookup still reports its own status. The focused check runs
SN with both volume options and checks that debug output is absent when debugging is off.

## 172. The establishment total passes species indices past the tally loop

**Variants.** All U.S. variants, reproduced in NE. The same calls are in official FVS at `5d725206`
(`ls/estab.f:789`, `strp/estab.f:786`, `estb/estab.f:1598` and `ak/estab.f:2426`).

**Location.** The final U.S. DBSTALLY call in ESTAB uses `I` after the
`do I = 1,CFG_MAXSP` loop. It passes seven elements at `CFG_MAXSP + 1`.
NE uses all 108 slots, so index 109 is outside the arrays. In the other U.S.
variants, including the full models in AK, CI, EM, IE and KT, that index is
past the initialized species.

**Confirmation.** With just ESTAB compiled with `-fcheck=bounds`, the existing
`NERegen.key` deck stopped at `TOTTPA(109)` in the old LS implementation.
The normal build completes. DBSTALLY uses the supplied totals instead of
the per-species arguments for this call.

**Status.** Repaired 8 December 2026 (FIX18). The three ESTAB routines pass the first species' values,
as the metric call already did. The tally rows do not change in any variant, and NE runs with bounds
checking.

## 173. AK warns about an invalid forest code only until a valid one is read

**Variants.** AK, in runs with more than one stand. Also in official FVS (`ak/forkod.f:71` at `5d725206`).

**Location.** `ak/forkod_ak_mod.f90`. `FORFOUND` and `USEIGL` get their values in the declaration, so they
keep them between calls. Once a valid code sets `FORFOUND`, a later invalid code is taken as found.
`USEIGL` stays false after an invalid code, which has no effect because AK's only `IGL` value is 1.

**Confirmation.** A stand with forest code 999 gets FVS03 and the message that 1005 is used. The same stand
after one with code 1005 gets neither, and still uses 1005.

**Status.** Repaired 8 December 2026 (FIX19). FORKOD sets both flags at the start of each call. A stand with
an invalid code gets FVS03 whichever stand comes before it. So does a stand with no code when DESIGN or a
database calls FORKOD, as in most other variants. The forest used does not change.

## 174. Resumed BC runs of two decks differ from the full run

**Variants.** BC for `JBECY`, and every variant with the mistletoe model for `IMIST`. Also in official FVS, by its
source.

**Location.** Two values were missing from restart files:

- `JBECY` (`canada/bc/becset_mod.f90`), the row of BC's mortality adjustment for the BEC subzone. Without it,
  resumed stands in the MS, ESSF and PP zones lost the reduction in large-tree diameter growth.
- `IMIST`, the mistletoe rating, for dead inventory trees. It is always zero, but after a restart from stop
  point 7 a later stand kept the ratings of an earlier one and printed them in its first tree list.

`check_restarts.py` skipped decks whose makefile builds their input, so it had not tested these two.

**Confirmation.** With the input databases in place, `BCFix06` differs at all seven stop points. Stopped at
point 2 in 2023, its total volume in 2028 is 892 m3/ha instead of 889. The 50 cm trees grow slightly more.
`BCLimit` differs at point 7, in 16 rows of the tree list. Both decks also differ at `73279917` (FIX07) and
`476be7a3`, so the later merges did not cause this.

**Status.** Repaired 8 December 2026 (FIX20). Restart files hold both values. Their format number is now 3, so
older files are refused. `JBECY` is stored, not looked up again, because SETSITE can change the zone
while the stand keeps its row. `check_restarts.py` now builds the missing input.

## 175. A resumed run overwrites CFIMdebug.txt

**Variants.** BC and ON, with USECFIM debug output. Also in official FVS (`fire/cfim/cfim.cpp:212`).

**Location.** `fire/cfim/cfim.cpp` opens the file with `w+` the first time each process writes to it.

**Confirmation.** In `BCFix10`, stopped in 2030 at points 1 to 6 and resumed, the file lacks 14 to 24 of the
full run's lines. All other output matches.

**Status.** Repaired 8 December 2026 (FIX20). CFIM appends to the file. `CFIM_DEBUG_FILE` first deletes the file of
an earlier run, unless the run is a restart.

## 176. SO calculates planted tree heights with unset arguments

**Variants.** SO. Also in official FVS (`so/essubh.f:85` at `5d725206`).

**Location.** `so/essubh_so_mod.f90` calls SMHTGF with `MODE0` and `H`, which it never sets. SMHTGF uses
`MODE0` for white pine (WP) and redcedar (RC), and `H` for western juniper (WJ). EC's ESSUBH sets `MODE0` to 0.

**Confirmation.** On bare ground with 300 WP per acre planted in 1991, the run stops in SMHTGF
(`so/smhtgf_so_mod.f90:77`). RC stops it in some runs, depending on the number of cycles and other input. The SO decks plant
only species 2 and 10. Found while writing the check for 172.

**Status.** Repaired 8 December 2026 (FIX21). ESSUBH sets `MODE0` and `H` to zero before the call. The
heights match the equations, and no longer depend on the number of cycles or on debugging. With the
default site, the 300 WP average 6.0 feet in the first tally. The other 31 species keep their tally heights
when planted the same way.

## 177. SO white oak growth depends on tree record 27

**Variants.** SO, Oregon white oak (species 27, `WO`) up to the small-tree size limit. Its equation is CA's
for black oak. Also in official FVS
(`so/smhtgf.f:234` at `5d725206`).

**Location.** `so/smhtgf_so_mod.f90`, `case(27)`. The basal area in larger trees uses `PCT(I)`. In this
routine `I` is the species, so it reads the percentile of tree record 27. REGENT calls it for
growth and calibration.

**Confirmation.** In a list of 30 trees, an oak of 1 inch and 8 feet is record 30. Record 27 is
a tree of another species. When that tree's diameter goes from 5 to 30 inches, the oak's potential
5-year height growth goes from 0.6 to 10.1 feet. Found while fixing 176.

**Status.** Repaired 8 December 2026 (FIX22). REGENT passes the tree's own percentile to SMHTGF. In a stand of 30
trees, six small oaks had 1.46, 1.49 or 10.83 feet of potential 5-year growth, depending on which tree was
record 27. They now have 1.46 to 1.48 feet in any order. `sot01` changes in two stands. Only white oak
height growth differs at first, and then mortality. In the stand with THINDBH, total volume in 2150 goes from
2,567 to 2,654 cubic feet.

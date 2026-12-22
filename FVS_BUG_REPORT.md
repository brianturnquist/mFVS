# Defects found in the Forest Vegetation Simulator

**For:** USFS FVS staff.
**Source reviewed:** `ForestVegetationSimulator` `main` at `5d725206` (4 December 2026), with NVEL at `38548071`.
**Report date:** 8 December 2026.

These defects were found while converting FVS to free-form Fortran in
[mFVS](https://github.com/brianturnquist/mFVS). Every entry was checked against
the official source above, and many were then reproduced with the official
programs (8 December 2026). File and line numbers refer to it.

## Start here

These affect U.S. variants with ordinary input. "Run" means the unmodified
official program shows the problem.

| # | Variants | Problem | Evidence |
|---|---|---|---|
| [1](#1-alsotry-crashes) | All | ALSOTRY crashes the program | Run |
| [3](#3-dry-or-wet-potential-fire-moistures-crash-cs-and-sn) | CS, SN | Dry or wet potential-fire moistures crash the program | Run |
| [4](#4-op-crashes-when-organon-predicts-no-diameter-growth) | OP, OC | Zero ORGANON diameter growth takes the logarithm of zero | Run (OP) |
| [16](#16-ak-applies-only-the-last-fixmort-in-a-cycle) | AK | Only the last FIXMORT in a cycle takes effect | Run |
| [17](#17-ak-can-apply-mortality-when-no-fixmort-is-scheduled) | AK | Unset variables can apply FIXMORT mortality that nobody requested | mFVS |
| [18](#18-ws-does-not-apply-its-upper-diameter-growth-limit) | WS | The upper limit on diameter growth is never applied | Run |
| [19](#19-op-pn-and-wc-store-calibration-counts-under-the-wrong-index) | OP, PN, WC | Calibration observation counts are stored under the wrong index | Run |
| [20](#20-tripled-records-skip-the-one-third-growth-limit) | CI, EM, IE, UT | Tripled records skip a growth limit | Run |
| [105](#105-every-simulated-fire-prints-a-soil-heating-report) | All | Every simulated fire prints a soil heating report, with or without SOILHEAT | Run |
| [22](#22-em-can-overwrite-stand-basal-area-with-a-crown-ratio) | EM | A crown ratio can overwrite stand basal area | mFVS |
| [38](#38-crnmult-settings-are-lost-after-a-restart) | All | CRNMULT settings are lost after a restart | Run (AK), mFVS |
| [108](#108-restart-files-omit-other-state) | All | Restarts lose stump sprouts, plant community, reports and dead trees, which changes results | mFVS |
| [47](#47-r9ht-and-r9dib-underflow-and-stop-eastern-variants), [155](#155-r9cufts-underflow-guard-leaves-gaps) | CS, LS, NE, SN | An NVEL underflow stops an SN inventory stand, and stands with short sweetgum, elm or shagbark hickory | Run (SN), mFVS |
| [52](#52-bc-and-on-do-not-link), [53](#53-bc-and-on-cannot-read-keyword-files) | BC, ON | Neither variant links. Once linked, neither can read a keyword file | Run |

### Already fixed or reported

- **Fixed in `main`:** the CA, OC and WS mistletoe height-growth tables, and
  the report-year tests that hid BC and ON fire reports.
- **Open issues:** [#63](https://github.com/USDAForestService/ForestVegetationSimulator/issues/63)
  covers BC's missing source files (entry 52 adds ON).
  [#106](https://github.com/USDAForestService/ForestVegetationSimulator/issues/106)
  covers the Windows crash inside R, which mFVS also saw.

## How to read an entry

**Evidence** says how the problem was confirmed:

- **Run:** reproduced with the official program at `5d725206`, built with its
  own makefile and GNU Fortran on an Apple silicon Mac. BC and ON needed the
  source-list additions in entry 52.
- **Routine:** reproduced by running the original routine or its statements in
  a small test program, at the earlier commit `c2105365`.
- **Compiler:** GNU Fortran reports the mismatch when it sees both routines.
- **mFVS:** reproduced in mFVS. The official source has the same statements.
- **Source:** found by reading the code. Not run.

**Fix status** says how far the suggested fix has been tested:

- **Tested here:** compiled into the official source. The failing case then
  ran correctly, and the standard test's summary file did not change for IE,
  AK, CS, SN, OP and NE.
- **Used in mFVS:** in place there and checked against its test suite.
- **Proposed:** not tested.

Some crashes happen because the makefile traps floating-point errors. A build
without those traps continues with an undefined or infinite value.

Keyword examples use 10-column fields. "mFVS" numbers refer to
[FOUND_BUGS.md](https://github.com/brianturnquist/mFVS/blob/5c67c578/FOUND_BUGS.md),
which has more detail.

---

## Part 1. Crashes and keyword errors

### 1. ALSOTRY crashes

**Variants:** all. **Evidence:** Run (IE). **Fix:** Tested here. **mFVS:** 74.

`base/evtact.f:43`. `ENTRY EVALSO` joins code at line 116 that reads `LKECHO`,
but `EVALSO` does not receive that argument. Segmentation fault.

```text
IF
(YEAR GE 2000)
THEN
THINBBA            0        50
ALSOTRY
THINBBA            0        80
ENDIF
```

**Suggested fix:** add `LKECHO` to the end of EVALSO's argument list, and pass
it at `vbase/initre.f:2735`, `metric/vbase/initre.f` and `canada/bc/initre.f`.

### 2. BMIN crashes instead of reporting a missing extension

**Variants:** all. **Evidence:** Run (IE). **Fix:** Tested here. **mFVS:** 13.

`base/exbm.f:127-129`. `BMIN(LKECHO)` writes with `JOPPRT` and `IRECNT`, which
belong to a different entry point. The format also expects the text before the
number. Segmentation fault when keyword echo is on.

```fortran
      ENTRY BMIN(LKECHO,JOPPRT,IRECNT)
        IF(LKECHO)WRITE(JOPPRT,20) NOBM,IRECNT
   20   FORMAT (/1X,A8,'RECORD: ', I6)
```

Call it as `CALL BMIN(LKECHO,JOSTND,IRECNT)` in the three INITRE files. The
program then prints FVS11 as intended. `BMPPIN` has the same format error.

### 3. Dry or wet potential-fire moistures crash CS and SN

**Variants:** CS, SN. **Evidence:** Run. **Fix:** Tested here. **mFVS:** 40.

`fire/cs/fmcfmd.f` and `fire/sn/fmcfmd.f`, lines 136-150. For hardwood and
mixed types, the dry branch sets only `MOISWT(9)` and the wet branch only
`MOISWT(8)`. Both are then used, so one is undefined. Three-inch fuel moistures
of 10% (both variants) and 30% (CS) stop the program. CS completes at 20%.

```text
FMIN
POTFIRE
POTFMOIS           1        10        10        10        10        10       100       100
END
```

```fortran
          MOISWT(8) = 0.0
          MOISWT(9) = 0.0
          IF (MOIS(1,4) .LE. 0.15) THEN
```

### 4. OP crashes when ORGANON predicts no diameter growth

**Variants:** OP. OC has the same statement. **Evidence:** Run (OP).
**Fix:** Tested here (OP). **mFVS:** 112.

`op/dgdriv.f:436`, `oc/dgdriv.f:448`. The code takes `ALOG` of the growth in
squared diameter before applying the lower limit of -9.21. Zero growth gives
`ALOG(0)`. A bare stand with this planting stops:

```text
ESTAB
PLANT           1992        16       300       100
END
```

```fortran
        DDS = DIAGR * (2.0 * DBH(I) * BARK + DIAGR)
        IF(DDS .GT. 0.0) THEN
          DDS = ALOG(DDS)
        ELSE
          DDS = -9.21
        ENDIF
```

### 5. FERTILIZ crashes on a stand without trees

**Variants:** the 22 U.S. variants, which all use this file.
**Evidence:** Run (IE). **Fix:** Tested here. **mFVS:** 88.

`base/ffert.f:128` divides by `RELDEN`, which is zero. Reproduce with `NOTREES`
and `FERTILIZ` in cycle 1.

```fortran
      CDFGF = 0.0
      IF (RELDEN .GT. 0.0) CDFGF = (RELDSP(3) + RELDSP(4))/RELDEN
```

The run then completes and prints the existing species-composition warning.
mFVS skips that warning when there are no trees.

### 6. NE reads past its initial fuel table

**Variants:** NE. **Evidence:** Run. **Fix:** Tested here. **mFVS:** 111.

`fire/ne/fmcba.f:214`. The fuel row is `(IFFEFT-1)*3 + ISZCL`. A stand with too
little stocking has size class 5, but with a forest type fixed by MODTYPE it
keeps that type. Types 901-904 then read row 32 of 31. Other types read the
next type's row without an error. A bare stand with the fire model and field 3
of MODTYPE set to 1901 stops.

```fortran
        IF (IFFEFT .EQ. 11 .OR. ISZCL .EQ. 5) FTDEADFU = 31
```

This also changes the starting fuels of other nonstocked stands with a fixed
type.

### 7. DEFULMOD accepts a missing model number

**Variants:** all. **Evidence:** Run (IE). **Fix:** Tested here (U.S. file).
**mFVS:** 103.

`fire/base/fmin.f:1828-1836`, and the same code in `metric/fire/base/fmin.f`. A
blank field 2 leaves `IFMD` unset, and the keyword is accepted. The output
reports changes to "FUEL MODEL -1", using table values from an undefined index.

**Suggested fix:** add an `ELSE` branch to `IF (LNOTBK(2))` that sets
`LOK = .FALSE.`. The keyword is then rejected with FVS04.

### 8. A species group can contain another group

**Variants:** all. **Evidence:** Run (IE). **Fix:** Tested here (U.S. file).
**mFVS:** 108.

`vbase/initre.f:4628-4652`, and both Canadian copies. If a member of SPGROUP is
the name of an earlier group, its negative number is stored as a species. The
output lists it as `-1 =  `. Keywords that loop over the group would then use
it as an array index.

```text
SPGROUP          GRP
WP DF
SPGROUP         GRP2
GRP GF
```

**Suggested fix:** change the test `IS.EQ.-999` to `IS.LE.0`. This drops the
nested group without a message. mFVS also calls KEYDMP and `ERRGRO(.TRUE.,29)`.

### 9. SETPTHIN reads a point group's name length from the wrong row

**Variants:** all. **Evidence:** Run (IE); the BC and ON stop is mFVS (ON).
**Fix:** Tested here (U.S. file). **mFVS:** 106.

`vbase/initre.f:4739`, `metric/vbase/initre.f:4796`, `canada/bc/initre.f:4706`.
The group number is negative but is used directly: `IPTGRP(ITHNPN,52)`. IE
prints `POINT=  -1` without the group name. BC and ON also stop, because
FORMAT 12812 lacks a comma after `I3`.

**Suggested fix:** use `IPTGRP(-ITHNPN,52)`, and add the comma in the two
Canadian files.

### 10. OP species translation can write to index zero

**Variants:** OP. **Evidence:** mFVS. **Fix:** Used in mFVS. **mFVS:** 95.

`vie/spctrn.f:1346-1354`. Some input codes translate to `PB` or `WA`, which are
not OP species. Examples are FIA 375 (paper birch) and PLANTS `ALRH2`. The
search fails, and `JSPIN(ISPC1)` is written with `ISPC1 = 0`.

**Suggested fix:** map these codes to OP species. mFVS uses `OT` for the birches,
`RA` for white alder and `MA` for the three madrone rules that name `WA`. Set
`ISPC1` to `MAXSP` before the assignment, not after it.

### 11. FIAVBC writes before the ecoregion field

**Variants:** the 22 U.S. variants. **Evidence:** mFVS. **Fix:** Used in mFVS. **mFVS:** 92.

`fiavbc/nvb_region_check.f:19-21`. With no digit in `ECOREG` (for example, when
it is blank), `SCAN` returns 0 and `ECOREG(0:0)` overwrites the preceding byte.

```fortran
      IF (I .GT. 0) THEN
        ECOREG(I:I) = '0'
        ECOREG = ECOREG(:I)
      ENDIF
```

### 12. Stocking calculation reads table row zero

**Variants:** CS, LS, NE, SN and ON, for FIA 299. **Evidence:** mFVS.
**Fix:** Used in mFVS. **mFVS:** 50.

`vbase/stkval.f:391, 423, 478, 546`. `TAB3(IFIA,2)` is 0 for FIA 299, so
`TAB2(0,1)` is read before the fallback is tested. SN's `OS` species reaches it.

**Suggested fix:** use the FIA 999 row when `TAB3(IFIA,2)` is zero, before
reading TAB2.

### 13. Sprout report divides by zero when nothing sprouts

**Variants:** AK, CI, EM, IE, KT, BC, ON. **Evidence:** Run (IE), mFVS (ON).
**Fix:** Used in mFVS. **mFVS:** 29.

`estb/esuckr.f:374`, `metric/strp/esuckr.f:361`. `WTAVEHT/TPATOT` is 0/0.
`strp/esuckr.f:369` already has the guard. The two U.S. files also pass
`TPASUM(I)` and `HTAVE(I)` after the loop, when `I` may be out of bounds.

**Suggested fix:** copy the STRP guard, and pass element 1 for the two unused
values.

### 14. Database text that fills its field is read past the end

**Variants:** all. **Evidence:** mFVS (AddressSanitizer). **Fix:** Used in mFVS.
**mFVS:** 105.

`dbsqlite/fvsqlite3.c:673-702`, `fsql3_coltext`. `strncpy` adds no null byte
when the text fills the field, so the final `strlen(txt)` reads beyond it. A
10-character ECOREGION value triggers it.

**Suggested fix:** return a bounded length:

```c
  int n = 0;
  while (n < *mxlen && txt[n] != '\0') n++;
  return n;
```

### 114. Long database column names are read past the end

**Variants:** all. **Evidence:** mFVS (AddressSanitizer). **Fix:** Used in mFVS.
**mFVS:** 122.

`dbsqlite/fvsqlite3.c`, `fsql3_colname`. This is entry 14's problem with a worse
effect. For a column name of 50 or more characters, the loop that converts it to
upper case continues past the field and can change other memory.

**Suggested fix:** stop the loop, and the returned length, at `*mxlen`.

### 115. A negative species number is accepted without a group

**Variants:** all. **Evidence:** Run (IE). **Fix:** Used in mFVS. **mFVS:** 123.

`base/sgdecd.f:35-36`. Any negative number in a species field is taken as a
species group, and `NAMGRP(-ISPC)` is read without checking that the group
exists. BAIMULT for species -9 is accepted, and -99 reads outside the table.

**Suggested fix:** return `IFLAG = 0` when `ISPC` is less than `-NSPGRP`. SPDECD
then reports an invalid species code.

### 116. The `/=` operator is not recognized

**Variants:** all. **Evidence:** Run (AK). **Fix:** Used in mFVS. **mFVS:** 121.

`base/algkey.f:332` lists `/=` as "not equal", but `base/algcmp.f` reads the `/`
as division first. `BTPA /= 5` gives FVS12. `!=` works.

**Suggested fix:** test for `/=` before the division symbol, or remove it from
the table and from the comment in `algcmp.f`.

### 130. A fire without intensity or wind crashes

**Variants:** all. **Evidence:** Run (IE). **Fix:** Used in mFVS. **mFVS:** 152.

`fire/vbase/fmpofl.f:162`, `fire/vbase/fmburn.f:472`, `metric/fire/vbase/fmpofl.f:199`. With fuels too wet
to burn and no wind, scorch height is 0/0. POTFWIND with zero speeds and POTFMOIS with 200% dead fuel
moistures show it.

**Suggested fix:** set `SCH=0.0` when `BYRAM` is zero.

### 132. SNAGINIT with a species group crashes

**Variants:** all. **Evidence:** Run (IE), mFVS (BC). **Fix:** Used in mFVS. **mFVS:** 154.

`fire/base/fmin.f`, option 22. A group gives a negative species number, which FMSNAG uses as an array index.

**Suggested fix:** reject groups with FVS04. The FFE guide asks for one species.

### 133. SNAGBRK crashes when the second period is not longer than the first

**Variants:** all. **Evidence:** Run (IE), mFVS (BC). **Fix:** Used in mFVS. **mFVS:** 155.

`fire/base/fmin.f:540, 582`, `metric/fire/base/fmin.f:540, 582`. `YRS30` is set 0.001 year after `YRS50`, and
`(0.3/0.5)**1000` underflows. Builds that trap underflow stop. SNAGBRK with 10 years for both shows it.

**Suggested fix:** use a difference of at least one year. In the loop over all species, start each species from
the years entered, not from the value adjusted for the species before.

### 134. Five fire keywords write outside their arrays for a species group

**Variants:** all. **Evidence:** Run (IE, SNAGFALL), mFVS (IE, BC). **Fix:** Used in mFVS. **mFVS:** 156.

`fire/base/fmin.f:471, 532, 637, 970, 1680` and the same statements in `metric/fire/base/fmin.f`. SNAGFALL, SNAGBRK,
SNAGDCAY, FUELPOOL and SNAGPSFT use a group's negative number as an array index. The group's species do not change,
and other data is overwritten.

**Suggested fix:** when `JSP` is negative, loop over `ISPGRP(-JSP,2)` to `ISPGRP(-JSP,ISPGRP(-JSP,1)+1)`.

### 123. FVSSTAND stops on a dense live-tree record

**Variants:** U.S. variants. **Evidence:** Run (IE), mFVS (SN). **Fix:** Used in mFVS.
**mFVS:** 145.

`vbase/fvsstd.f:306`. For a live record of 10,000 or more trees per acre, the WRITE lists
`CFV(I),MCFV(I),SCFV(I),BFV(I)`, but FORMAT 20 has three volume fields. The run stops when
`BFV(I)` reaches an integer field.

**Suggested fix:** list `RTCUFV,RMCUFV,BFV(I)`, as line 383 does.

### 141. ORGVOLS with ECON uses an unset tree number

**Variants:** OC, OP. **Evidence:** mFVS (OC). **Fix:** Used in mFVS. **mFVS:** 163.

`organon/vols.f:290-291`. The ORGANON branch calls ECVOL with tree number `IT`, which only the other branches set.
The effect depends on what is left in memory: mFVS crashed, but the official program completed the same test.

**Suggested fix:** set `IT=I` at the start of the branch.

### 142. ORGVOLS can stop on a thin, tall tree

**Variants:** OP, and by its source OC. **Evidence:** Run (OP). **Fix:** Used in mFVS. **mFVS:** 167.

`organon/voleqns.f:844`. `EXP(A3*(HABH/DOB)**2)` underflows, and the makefile traps underflow.

**Suggested fix:** when the exponent is -80 or smaller, use AA1 for PP1. At single precision the
exponential term is too small to change PP1 at that point.

### 143. A negative habitat number reads outside the code list

**Variants:** CA, NC, OC, SO, TT, UT, WS. **Evidence:** Run (CA), mFVS (UT). **Fix:** Used in mFVS. **mFVS:** 166.

`ut/habtyp.f:215` and the same test in the other variants. A code that is not found is used as a list position if
`IHB.LE.NR4`, so negative numbers are accepted.

**Suggested fix:** also require `IHB.GT.0`. In CA, NC and SO, use this only for the Region 5 list.

### 148. CR accepts negative Region 2 habitat list positions

**Variants:** CR. **Evidence:** Run. **Fix:** Used in mFVS. **mFVS:** 170.

`cr/habtyp.f:360, 375`. The Region 2 fallback accepts negative sequence numbers because it checks only
the upper bound. With forest 201 and habitat -40, it indexes `R2HABT` below the lower bound.

**Suggested fix:** also require `IHB.GT.0`, as with the other sequence-number lookups in entry 143.

### 147. A habitat number outside integer range stops keyword input

**Variants:** U.S. variants share the reader. **Evidence:** Run (UT). **Fix:** Used in mFVS. **mFVS:** 169.

`vbase/initre.f:897, 5711`. STDINFO and SETSITE convert field 2 with IFIX before calling HABTYP.
An out-of-range value such as `1.0E+30` or `-1.0E+30` can stop the run.

**Suggested fix:** check the range before converting in both keyword handlers and in the habitat decoders.
Use a numeric zero with the original habitat text when the value is outside the integer range.

### 153. Planting white pine or redcedar can stop SO

**Variants:** SO. **Evidence:** Run. **Fix:** Used in mFVS. **mFVS:** 176.

`so/essubh.f:85`. ESSUBH calls SMHTGF with `MODE0` and `H`, which it never sets. SMHTGF uses `MODE0` for
species 1 and 18, and `H` for species 11. Planting species 1 on bare ground stops the run in mFVS.

**Suggested fix:** set `MODE0=0` and `H=0.` before the call. `ec/essubh.f:63` already sets `MODE0`.

### 15. Reading continues after an invalid COMPUTE name

**Variants:** all. **Evidence:** Run (IE). **Fix:** Used in mFVS. **mFVS:** 76.

`base/algexp.f:182-184`. FVS39 closes the files, but the code then goes back to
read the next record. The run leaves stray `fort.15` and `fort.16` files.
Reproduce with `A-B = 5` inside COMPUTE.

```fortran
  310 CONTINUE
      CALL ERRGRO (.FALSE.,39)
      CALL fvsGetRtnCode(IRTNCD)
      IF (IRTNCD.NE.0) RETURN
      GOTO 1
```

---

## Part 2. Growth, mortality, fuels and volume

### 16. AK applies only the last FIXMORT in a cycle

**Variants:** AK. **Evidence:** Run. **Fix:** Tested here. **mFVS:** 118 (new).

`ak/morts.f:448-727`. The loop over scheduled FIXMORTs ends at line 499, before
the code that applies them. Only the last one is applied, although the output
marks all of them as done. In other variants, the loop includes that code.

Trees per acre in 2000, from the first stand of `akt01.key`:

| FIXMORT 1990, rate 0.9 | Official | With the fix |
|---|---:|---:|
| None | 615 | 615 |
| WH only | 449 | 449 |
| YC only | 515 | 515 |
| WH, then YC | 515 | 349 |
| YC, then WH | 449 | 349 |

**Suggested fix:** move the `ENDDO` and `ENDIF` at lines 499-500 to just after
label 295, and change `GOTO 300` at line 450 to `GOTO 295`. This also fixes
entry 17.

### 17. AK can apply mortality when no FIXMORT is scheduled

**Variants:** AK. **Evidence:** mFVS. **Fix:** Tested here, as part of entry 16. **mFVS:** 37.

`ak/morts.f:504, 690`. `KBIG`, `KPOINT`, `IP` and `ISPCC` are set only when a
FIXMORT is scheduled, but are tested every cycle. With a species MORTMULT and
no FIXMORT, changing the leftover values from 0 to 1 raised first-period
mortality from 12 to 59 cubic feet per acre per year.

### 18. WS does not apply its upper diameter-growth limit

**Variants:** WS, species 1-3, 5-8, 11, 13, 18, 22, 24, 28-33, 40, 42, 43.
**Evidence:** Run. **Fix:** Used in mFVS. **mFVS:** 35.

`ws/dgf.f:761-779`. `WK2(I)=DDS` is stored before `DDS` is limited to `DDSMAX`,
and is not stored again. In one test, WK2 was 5.206 against a limit of 4.915.
With the fix, the first stand of `wst01.key` loses 0.5 percent of its cubic
volume by 2090.

```fortran
        IF(DDS .GT. DDSMAX) THEN
          DDS = DDSMAX
          WK2(I) = DDS
```

### 19. OP, PN and WC store calibration counts under the wrong index

**Variants:** OP, PN, WC. **Evidence:** Run (PN, WC). **Fix:** Used in mFVS. **mFVS:** 33.

`op/dgf.f:543`, `pn/dgf.f:537`, `wc/dgf.f:522`. DGCONS stores `ATTEN(JSPC)`, by
equation number. DGDRIV reads `ATTEN(ISPC)`, by species (`wc/dgdriv.f:364`).
In each variant, 20 of the 39 species never get a value, and some others get
another species' count. The count weights the variance of the growth error. In a
test with six measured red alders, the fix changed cubic volume after 30 years
by +5 percent in WC and -1 percent in PN.

```fortran
      ATTEN(ISPC)=OBSERV(JSPC)
```

### 20. Tripled records skip the one-third growth limit

**Variants:** CI (species 17, 19), UT (17-19, 22), EM (11, 13-16, 19),
IE (19, 22). **Evidence:** Run. **Fix:** Used in mFVS. **mFVS:** 15.

The limit is tested on the parent record instead of the triple. CI and UT also
write the result to the parent. CR, where the code came from, is correct.

| File | Upper triple | Lower triple |
|---|---|---|
| `ci/dgdriv.f` | 316-318 | 334-336 |
| `ut/dgdriv.f` | 301-303 | 319-321 |
| `em/dgdriv.f` | 292 (test only) | 311 (test only) |
| `ie/dgdriv.f` | 284 (test only) | 301 (test only) |

**Suggested fix:** use `DG(ITRIPU)` and `DG(ITRIPL)`, as in
`cr/dgdriv.f:270-286`. In cottonwood test stands, cubic volume after 30 years
fell by 0.2 percent or less.

### 21. WC and PN overwrite a bounded diameter increment

**Variants:** WC, PN. **Evidence:** mFVS. **Fix:** Used in mFVS. **mFVS:** 16.

`wc/dgdriv.f:728-734`. A missing increment is calculated, limited to the
inside-bark diameter and passed to DGBND. The next statement recalculates it
with `SCALE` and applies no limit. With a 20-year measurement period, a 3-inch
Douglas-fir was listed with 5.36 inches of growth, and has 2.68 with the fix.
The projection did not change.

**Suggested fix:** calculate the scaled value first, then apply both limits.
Please confirm that the limits are meant for the scaled value.

### 22. EM can overwrite stand basal area with a crown ratio

**Variants:** EM. **Evidence:** mFVS. **Fix:** Used in mFVS. **mFVS:** 38.

`em/regent.f:1039` calls `DUBSCR(ISPC,DNEW,HK,BA,CR,TPCCF,AVH,RMAI)`. EM's
routine is `DUBSCR(ISPC,D,H,CR,TPCT,TPCCF)`, so its crown-ratio result is
written into `BA`. This happens when a small tree passes 3 inches without a
crown ratio.

**Suggested fix:** use the same arguments as `em/crown.f:512`, with `CR` in
position four.

### 23. TT uses the wrong point for dead-tree crown ratios

**Variants:** TT. **Evidence:** Run. **Fix:** Used in mFVS. **mFVS:** 104.

`tt/crown.f:405-406`. `PCCF(IITRE)` is read before `IITRE` is set for the tree.
The first tree uses an old or unset index, and later trees can use the previous
tree's point.

**Suggested fix:** swap the two lines.

### 24. KT height dubbing reuses another species' error flag

**Variants:** KT. **Evidence:** mFVS. **Fix:** Used in mFVS. **mFVS:** 19.

`kt/cratet.f:401-410` and `496-505`. `IERRCK` is set to 1 when a species'
equations have no common solution, and is never reset. Later species can then
use the wrong small-tree equation. In one test, a lodgepole pine was given a
height of 15.7 feet instead of 19.9.

**Suggested fix:** set `IERRCK=0` before each `STEP1` test.

### 25. EC's small-tree diameter check compares a variable with itself

**Variants:** EC, species 11, 13-15, 17-30 and 32. **Evidence:** Run.
**Fix:** Used in mFVS. **mFVS:** 115.

`ec/regent.f:416-417`:

```fortran
          IF(DKK .LT. 0.0) DK=D
          IF(DK .LT. DK) DKK=DK+.01
```

`so/regent.f:541, 545` has what looks like the intended code:

```fortran
          IF(DKK .LT. 0.0) DKK=D
          IF(DK .LT. DKK) DK=DKK+.01
```

This matters when NOHTDREG calibrates the height-diameter curve and a seedling
passes 4.5 feet in one cycle. In one test, 1-foot hemlocks that grew to 9.7 feet
reached 1.8 inches, while a 2-foot hemlock reached 2.7. With SO's code, the
1-foot trees reach 2.8.

### 26. Redcedar height in CS and SN fuel selection is not weighted

**Variants:** CS, SN. **Evidence:** Run. **Fix:** Used in mFVS. **mFVS:** 41.

`fire/cs/fmcfmd.f` and `fire/sn/fmcfmd.f`, lines 169-181. The code adds
unweighted heights and divides by trees per acre. Fuel-model choice therefore
depends on density, and on how the stand is divided into records. SN also
divides by zero when there are no redcedar records. In one test, 30-foot
redcedars got fuel model 6 instead of 4.

```fortran
              RCHT = RCHT + X*Y
```

Use CS's guard, `IF (RCTPA .GT. 0)`, in SN too.

### 27. NE THINAUTO calculates implausible full stocking

**Variants:** NE. **Evidence:** Run.
**Fix:** Used in mFVS. **mFVS:** 64.

`ne/cutstk.f:71-115`:

- `SPTPA` and `SPATOT` are added to without being set to zero first.
- Line 111 divides group 4 by group 3's density: `SPTPA(4)/TPRED(3)`.
- Line 114 uses `100.0/RSD`, but `RSD` is a fraction, not a percentage.
- Miscellaneous trees are distributed twice (lines 83 and 92).

After zeroing the totals, one test stand still had a full stocking of 76,344
trees per acre, so THINAUTO never thinned. The official program instead
crashes at line 74 in another test, where it adds to the unset totals.

**Suggested fix:** zero the totals, use `TPRED(4)` and `1.0/RSD`, and
distribute miscellaneous trees once. A test stand of 849 trees per acre then had
a full stocking of 825, and THINAUTO thinned it.

### 28. NE red spruce keeps its poor-site coefficients

**Variants:** NE. **Evidence:** mFVS. **Fix:** Used in mFVS. **mFVS:** 96.

`ne/nbolt.f:75-82`. For red spruce with a site index below 35, the code
overwrites the saved `B1`-`B6` tables with black spruce values. Every later red
spruce then uses them, whatever its site. NE projections are not affected,
because VOLUME replaces the method that counts bolts (1) with method 6.

**Suggested fix:** copy the six values into local variables and change those.

### 29. CR's Black Hills crown setting carries over to later stands

**Variants:** CR. **Evidence:** Run. **Fix:** Used in mFVS. **mFVS:** 98.

`fire/cr/fmcrow.f:106`. Forests 203 and 207 set `ISPMAP(13) = 25` in a saved
table. Later stands in other forests keep it.

```fortran
      ISPMAP(13) = 13
      IF ((KODFOR .EQ. 203) .OR. (KODFOR .EQ. 207)) ISPMAP(13) = 25
```

### 30. ORGANON's hemlock curves overwrite each other's coefficients

**Variants:** OC, OP. **Evidence:** mFVS. **Fix:** Used in mFVS. **mFVS:** 90.

`organon/start2.f:723-798`, `organon/whphg.f:16-88`. `SITECV_F_EDIT` and
`SITECV_F` each remember their last site index but share coefficients in
`/SITEFPRM/`. Alternating calls use the other's values. In one test, a height
changed from 24.87 m to 26.74 m. H1 is also an integer in one file and a real
in the other. Test projections did not change.

**Suggested fix:** give each curve its own COMMON block, or save the coefficients
in each height routine, as mFVS does.

### 31. Aspen stem volume uses the wrong species index

**Variants:** western variants that use `fmcroww.f`. **Evidence:** Compiler
(live/dead code); Source (species). **Fix:** Used in mFVS. **mFVS:** 82.

`fire/base/fmcroww.f:424`. NATCRS expects the variant's species number but
receives `SPI`, the crown-equation group. Aspen is group 2, so its volume comes
from whichever species is number 2. The call also passes a LOGICAL (`LDDUM`)
for the one-character live/dead code.

No variant assigns a species to group 2 now, so results are not affected.
`canada/fire/bc/fmcroww.f` passes `SPI` to CFVOL in the same way.

**Suggested fix:** pass the tree's own species number and `'L'`.

### 32. ADDTREES exports the wrong species and can use unset values

**Variants:** AK, CI, EM, IE, KT for the species. All for the rest.
**Evidence:** mFVS. **Fix:** Used in mFVS. **mFVS:** 3, 8, 124.

- `estb/esaddt.f:148-166` counts seedlings by fixed species numbers. The
  Douglas-fir field uses 5 (western hemlock in IE); Douglas-fir is 3. EM and AK
  have further mismatches. `strp/esaddt.f` uses 3 for Douglas-fir but has the
  other fixed numbers.
- `IPYR` (line 58) is unset when fewer than two parameters are given.
- `IKEEP` (line 191) is unset when an earlier file error jumps to label 101. This
  happens whenever the external program writes no `.es2` file.
- The command and file name are built in 250-character variables without a
  length check. A long command writes character 251 (line 120).

**Suggested fix:** choose species by FIA code. Give `IPYR` and `IKEEP` defaults
before use. Cancel a request whose names do not fit.

### 33. Tree-file decay codes come from the previous record

**Variants:** the 22 U.S. variants, for trees read from a file.
**Evidence:** Routine. **Fix:** Used in mFVS. **mFVS:** 12.

`base/intree.f:157-161` corrects the decay code before the tree record is read
from the file. It therefore uses the previous tree's history code, which is
undefined for the first tree. The visible effect appears limited to dead trees
and restart files.

**Suggested fix:** move the correction after the file read, and start each
tree-file record with `DECAYCD(I) = 0`.

### 34. The fuel-model failsafe returns -1

**Variants:** all. **Evidence:** Routine; not seen in a full run.
**Fix:** Used in mFVS. **mFVS:** 14.

`fire/base/fmdyn.f:398-425`, and the same code in `fire/ws/fmshrub.f`. When no
model has weight, the failsafe sets `FMOD(1) = 8` but leaves `FMD = -1`. With
static models, -1 is then copied back to `FMOD(1)`.

**Suggested fix:** add `FMD = 8` to the failsafe block.

### 35. EM board-foot methods 2 and 7 use an unset volume

**Variants:** EM. **Evidence:** mFVS. **Fix:** Used in mFVS. **mFVS:** 97.

`em/bfvol.f:133-173`. `VT` is added to the result without being set. The
BFVOLUME keyword now replaces these methods with 6, so only the API
(`fvsSpeciesAttr`, `bfmeth`) can reach this.

**Suggested fix:** set `VT=0.0` first, as `ie/bfvol.f:117` does.

### 36. IE board-foot methods 3 and 4 misread the log count

**Variants:** IE. **Evidence:** mFVS. **Fix:** Used in mFVS. **mFVS:** 79.

`ie/bfvol.f:74, 203`. `NUMLOG` is REAL here but INTEGER in RXDIBS, so the log
count reads as almost zero. With method 3, a stand's volume was 0 instead of
5,615 board feet per acre. As in entry 35, only the API can reach this.

**Suggested fix:** declare `NUMLOG` INTEGER.

### 119. OC and OP lose sawlog volume and carbon with FIAVBC

**Variants:** OC, OP. **Evidence:** Run (OP). **Fix:** Used in mFVS.
**mFVS:** 141.

In `organon/vols.f:359`, `CUBSAW_CARB = 0` has no index, so each tree clears the sawlog
carbon of all trees. VOLS also never copies `SCF` to `SCFV(I)`, as `ie/vols.f:208` does.
For one inventory, PN and WC report 597 cubic feet and 4.0 tons of sawlog carbon per acre,
and OP reports 0 for both.

**Suggested fix:** use `CUBSAW_CARB(I) = 0`, and add `SCFV(I) = SCF` after `IF(LFIANVB) THEN`
on line 343.

### 135. FMORTMLT ignores a species group

**Variants:** all. **Evidence:** Run (IE). **Fix:** Used in mFVS. **mFVS:** 157.

`fire/base/fmmain.f:84`. Each tree's species is compared with the group's negative number, so the multiplier applies
to no tree.

**Suggested fix:** when `IDSP` is negative, look for `ISP(I)` in `ISPGRP(-IDSP,...)`, as FMSALV does.

### 137. FIAVBC keeps an equation that VOLEQNUM entered first

**Variants:** AK, BM, CA, CI, LS. **Evidence:** Run (all five). **Fix:** Used in mFVS. **mFVS:** 159.

`ak/sitset.f:318`, `bm/sitset.f:281`, `ca/sitset.f:268`, `ci/sitset.f:201`, `ls/sitset.f:419`. For method 10, SITSET sets
the FIA equation only if the species has none. If VOLEQNUM comes before FIAVBC, its equation stays, and FIA volume,
biomass and carbon are calculated with it. The keyword guide says VOLEQNUM has no such effect with FIAVBC.

**Suggested fix:** remove the test of `VEQNNC(ISPC)` from the method 10 branch, as in the other variants.

### 144. CI uses the wrong forest for two reservations

**Variants:** CI. **Evidence:** Run. **Fix:** Used in mFVS. **mFVS:** 164.

`ci/forkod.f:56, 61`. Duck Valley (7721) and Fort Hall (8107) both get `IFOR=3`, Payette (406). The messages and comments
say Boise (402) and Sawtooth (414).

**Suggested fix:** use `IFOR=2` and `IFOR=6`.

### 152. SO white oak growth depends on tree record 27

**Variants:** SO. **Evidence:** Run. **Fix:** Used in mFVS. **mFVS:** 177.

`so/smhtgf.f:234`. The equation for species 27 (`WO`) uses `PCT(I)`, but `I` is the species number in this routine.
Small white oaks therefore use the percentile of tree record 27. In one stand, changing that tree from 5 to
30 inches raised a 1-inch oak's potential 5-year height growth from 0.6 to 10.1 feet.

**Suggested fix:** pass the tree's own percentile from REGENT (`so/regent.f:360, 829`).

### 145. With FIAVBC, OC and OP apply defect differently from other western variants

**Variants:** western U.S. variants. **Evidence:** Run (OC), mFVS (OP, PN).
**Fix:** Used in mFVS. **mFVS:** 168.

`organon/vols.f:452, 537`, `ie/vols.f:424`. With FIAVBC, OC and OP reduce sawlog cubic volume by the board-foot defect and
leave out the cubic defect. The other western variants apply cubic-foot defect to merchantable cubic volume
and keep board-foot defect out of sawlog cubic volume.

**Suggested fix:** use the same FIAVBC defect rules as the other western variants. That is the rule mFVS uses.

### 136. FMORTMLT without a multiplier prevents all fire mortality

**Variants:** U.S. variants. **Evidence:** Run (IE). **Fix:** Used in mFVS. **mFVS:** 158.

`fire/base/fmin.f:2506`. A blank field 2 is used as 0. The FFE guide gives 1.0 as the default.

**Suggested fix:** add `IF(.NOT.LNOTBK(2)) ARRAY(2)=1.0` before line 2501.

### 128. Height calibration uses another tree's growth

**Variants:** CS, LS, NE, ON. **Evidence:** Run (LS). **Fix:** Used in mFVS.
**mFVS:** 150.

`ls/htcalc.f:389`, `canada/on/htcalc.f:362`. For a tree within a foot of the maximum height for
its site, HTCALC returns without setting `HTG1`. REGENT's calibration then uses the growth of the
tree before. In a test with six such trees, the small-tree height factor was 0.31 instead of 1.92.

**Suggested fix:** set `HTG1=0.0` before the test. REGENT already raises it to 0.1 foot.

### 120. Tripling copies biomass and carbon to the wrong record

**Variants:** All. **Evidence:** Source. **Fix:** Used in mFVS.
**mFVS:** 140.

`base/triple.f:94-99` stores six values in record `ITRN` instead of `ITFN`. VOLS
recalculates them before they are used, so results do not change.

**Suggested fix:** use `ITFN`.

---

## Part 3. Restart files

### 37. A resumed run writes FVSSTAND output to `fort.27`

**Variants:** all. **Evidence:** Run (IE). **Fix:** Used in mFVS. **mFVS:** 87.

`vbase/fvsstd.f:117`, `metric/vbase/fvsstd.f:113`, `pg/getstd.f:410`. The
restart file restores `FSTOPEN` as true, so the new process never opens the
`.fst` file. Later records go to `fort.27`.

**Suggested fix:** if `FSTOPEN` is true but unit `KOLIST` is not connected,
reopen the file and append.

### 38. CRNMULT settings are lost after a restart

**Variants:** all. **Evidence:** Run (AK), mFVS (CR, IE, ON). **Fix:** Used in mFVS.
**mFVS:** 91.

`ak/crown.f`. The multipliers, diameter limits and flags are kept in memory but
not in the restart file. The activity is already marked done, so a resumed run
uses 1.0. With CRNMULT for WH (0.5) and YC (1.5) in 2000, stopping and resuming
in 2020 changed every summary row from 2040. In 2090 there were 370 trees per
acre instead of 355.

Other variants keep the settings in local variables in `crown.f`, which are lost
too.

**Suggested fix:** move these arrays to a common block and save them in the restart
file.

### 39. SVS stops after a restart when the fire model is off

**Variants:** reproduced in IE. **Evidence:** Run. **Fix:** Used in mFVS.
**mFVS:** 94.

`fire/ie/fmsfall.f:138`, called from `base/svsnage.f:189`. SVS uses the snag
fall rates in `FALLX`, but PUTSTD and GETSTD save fire data only when the fire
model is active. `FALLX` is zero after a restart, and the code divides by it.
Reproduce with `SVS` and no `FMIN`: stop in 2010 and resume.

**Suggested fix:** call FMPPPUT and FMPPGET when SVS is active (`JSVOUT` is not 0),
as well as when the fire model is.

### 40. The economics restart saves the wrong part of its log arrays

**Variants:** the 22 U.S. variants. **Evidence:** mFVS (IE). **Fix:** Used in mFVS.
**mFVS:** 72.

`pg/ecnput.f:174-177`, `pg/ecnget.f:174-177`. The arrays are dimensioned
`(MAXTRE,MAX_LOGS)`, but `ITRN*MAX_LOGS` consecutive values are saved. That is
log 1 for every tree slot, then part of log 2, and so on, not all logs of the
live trees. Nothing recalculates them before a harvest. The IE economics test, stopped
and resumed in 2064, put 3,562 board feet in one diameter class instead of 3,351.

**Suggested fix:** save `(1:ITRN)` for each log.

### 41. Root-disease reports rely on an unsaved local array

**Variants:** BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS.
**Evidence:** mFVS. **Fix:** Used in mFVS. **mFVS:** 60.

`rd/rdpr.f:67`. `LYAREA` holds last year's diseased area between calls but has
no SAVE, so its value is undefined. It controls report branches and the
reported change in area.

**Suggested fix:** add `SAVE LYAREA`. For correct reports after a restart, also
add it to the restart file.

### 108. Restart files omit other state

**Variants:** all. **Evidence:** mFVS. **Fix:** Used in mFVS. **mFVS:** 131, 132.

`pg/putstd.f`, `pg/getstd.f`. A resumed run loses:

- `PCOM`. In SN, shrub fuel fell from 1.4 to 0.03 tons per acre.
- The stumps in ESHOOT, at stop points 3 to 6. An NE stand had 375 trees per acre in
  2010 instead of 646.
- Part of `IOSUM`. It has 22 columns, but `pg/putstd.f:734` saves 20 for each cycle.
- Dead inventory trees, at stop point 7. Most tests changed from the first cycle, and
  some OP, PN and WC tests crashed. Save their `IMIST` too, or a later stand prints the
  mistletoe ratings of an earlier one.
- `HT2TD` and `LBIRTH`, which the database tree lists print.
- The fertilizer settings in `base/ffert.f`, the budworm years in ESWSBW, `LPERM` in
  AK, `EBAU` in NE, SPCODES labels, `ECOREG`, and the biomass and carbon totals.

`pg/chget.f` leaves the end of `SLSET` as null characters, which breaks the SQL for
`FVS_Cases`. `dbsqlite/dbsppget.f:62-63` marks a connection for reopening with the
value that also means closed, so both databases are always opened.

**Suggested fix:** save these values. Blank `SLSET` before reading it. Use separate
flags for reopening.

### 109. A restart loses the reports of later stands

**Variants:** all. **Evidence:** Run. **Fix:** Used in mFVS. **mFVS:** 135.

`base/genrpt.f:96`, `vbase/sumout.f:104`. Stopped stands share one `_genrpt.txt` file
and one `_RegenRpt.txt` file. The first stand to finish after the restart deletes
them, so later stands lose their fire, mistletoe, climate and establishment reports.
The resumed run also replaces the `.sum` file, which removes the stands that had
already finished.

**Suggested fix:** store each stand's report text in the restart file. Append to the
`.sum` file after a restart.

### 110. Resuming inside a cycle recalculates values that have changed

**Variants:** all. **Evidence:** mFVS (BC), otherwise Source. **Fix:** Used in mFVS.
**mFVS:** 133.

`base/grincr.f:64-77`. This also affects runs that the API stops in memory. In the
first cycle, `OLDFNT` is copied from `FINT` after `FINT` has changed. After a thinning,
`LTRIP` is decided again from the smaller tree list. At stop point 6, `base/gradd.f`
skips the cover model's canopy statistics.

**Suggested fix:** keep `OLDFNT` and `LTRIP` when the restart code is 1 to 4, and call
CVGO when it is 6.

### 111. A stopped stand can make a later stand fail

**Variants:** all. **Evidence:** mFVS (EM). **Fix:** Used in mFVS. **mFVS:** 134.

`vbase/disply.f:62`, `metric/vbase/disply.f`. If a stand stops and a later stand ends
before the stop year, the later one reads the first one's sample trees. The run ends
with FVS19.

**Suggested fix:** rewind `JOTREE` before writing a stand's first record.

### 112. One stand can change the next

**Variants:** as listed. **Evidence:** Run (CRNMULT in IE, young stands in OP), otherwise mFVS. **Fix:** Used in mFVS.
**mFVS:** 127, 128, 130, 138, 142.

- OC, OP: ORGANON rejects every even-aged stand up to 6 years old (`SERROR(6)`) and sets no
  results. FVS then uses what is in the growth, mortality and crown arrays: zeros, or the
  previous stand's values. In OP, a stand planted with 300 trees per acre had 16 after 15
  years, or 33 after another stand. A run of ten cycles crashed.
- All: CLIMDATA does not clear `ATTR_LABELS`. A stand whose climate data has fewer
  attributes than the stand before stops the run.
- All: in a stand's first cycle, DBHDIST returns the previous stand's accretion and mortality.
- All: CRNMULT settings continue into later stands.
- Western variants: without FIAVBC, VOLS never sets `SCFV`. A PN stand that follows a FIAVBC
  stand reported 18,578 cubic feet per acre of sawlog volume instead of 0.
- All: new trees keep the old crown size (`OLDHT`, `OLDCRL`, `OLDCRW`) of the tree that
  had their record before, which slightly changes fuels.

**Suggested fix:** reset these values when a stand or tree record starts. When EXECUTE
returns `IERROR=1`, use FVS growth, as for stands without a major ORGANON species
(`NBIG6=0`).

### 113. Root-disease merchantable volume comes from a work array

**Variants:** those in entry 41. **Evidence:** Run (IE). **Fix:** Used in mFVS.
**mFVS:** 136.

`rd/rdpr.f:213` reads `WK1`, which no longer holds merchantable volume.
`Live_Merch_CuFt` in `FVS_RD_Sum` is wrong.

**Suggested fix:** use `MCFV(I)`.

---

## Part 4. Reports and databases

### 42. Large-fuel consumption is undefined when there is no large fuel

**Variants:** all. **Evidence:** mFVS. **Fix:** Used in mFVS. **mFVS:** 61.

`fire/vbase/fmfout.f:171, 207`, `metric/fire/vbase/fmfout.f:173, 209`. `PGR3` is
set only when there is fuel over 3 inches, but is always reported.

**Suggested fix:** set `PGR3 = 0.0` next to `PDUFF = 0.0`.

### 43. CS and SN potential-fire reports use unset fire types

**Variants:** CS, SN. **Evidence:** mFVS. **Fix:** Used in mFVS. **mFVS:** 102.

`fire/vbase/fmpofl.f:167-216, 300`. These variants skip the crown-fire
calculation, so `CFTYPE` is never set. The event monitor's fire type (POTFTYPE)
is still chosen from it. The database table for these variants has no fire-type
column.

**Suggested fix:** set `CFTYPE(FMOIS) = ' '` and the fire type to 0 in the
CS/SN branch, or choose suitable "not modeled" values.

### 105. Every simulated fire prints a soil heating report

**Variants:** all. **Evidence:** Run (IE). **Fix:** Used in mFVS. **mFVS:** 119.

`fire/vbase/fmsoilheat.f:79-82`. The removal of the report-year variables (#151)
also removed the test that skipped this report unless SOILHEAT was given. FOFEM
now runs and the report is printed for every SIMFIRE.

**Suggested fix:** SOILHEAT already sets `IDSHEAT`, so replace
`if (idsheat.eq.0) call getid(idsheat)` with:

```fortran
      IF (IDSHEAT .EQ. 0) RETURN
```

### 44. Database statements are not released

**Variants:** all. **Evidence:** Routine (FIAVBC writers); mFVS (DBSREFERENCE).
**Fix:** Used in mFVS. **mFVS:** 9, 65, 137.

- `vdbsqlite/dbsreference.f:110-157` prepares a statement for every species but
  releases only the last. Memory grew by about 0.42 MiB per SN stand.
- `dbsqlite/dbs_fiavbc_cutlst.f` and `dbs_fiavbc_atrtls.f` never release theirs.
- `vdbsqlite/dbssumry.f:431` (DBSSUMRY2), its metric copy and DBSCARBBIOSUMRY release only
  the last of two statements in a cycle with a harvest.
- `dbsqlite/dbsmis.f:488` (DBSMIS3) and, in `metric/dbsqlite/dbsmis.f`, lines 644 and 913
  prepare the INSERT again for every row.

**Suggested fix:** call `fsql3_finalize` after each step in DBSREFERENCE and the
summary writers, and before the final Commit in the two FIAVBC writers. Remove
the second prepare from the mistletoe writers.

### 45. A failed database write leaves its transaction open

**Variants:** all. **Evidence:** mFVS. **Fix:** Used in mFVS.
**mFVS:** 66.

Twelve writers return after `Begin;` without ending the transaction:
`dbscmpu`, `dbscuts`, `dbsfmcanpr`, `dbsfmdsnag`, `dbsfmdwcov`, `dbsfmdwvol`,
`dbsfmhrpt`, `dbsfmmort`, `dbscalib`, `dbsecharv`, and two in `dbsmis`. For an
example, see `dbsfmcanpr.f:93-121`. Later rows can be lost when the program
ends. A stand ID containing an apostrophe triggers this, because IDs are
inserted into the SQL text without escaping. DBSCASE blanks apostrophes, but only when
it writes the case row. If a keyword error or warning writes that row before STDIDENT is read,
every later row is lost.

**Suggested fix:** roll back before each early return, if the writer began the
transaction. Double the apostrophes in stand IDs, or bind the IDs as parameters.

### 146. NC repeats a warning about the vegetation reference code

**Variants:** NC. **Evidence:** Run. **Fix:** Used in mFVS. **mFVS:** 165.

`nc/habtyp.f:209-225`. CA and SO test `PCOMX` so that a second call does not repeat the warnings. NC tests `PCOM`, which
never holds `2NDPASS`.

**Suggested fix:** use `PCOMX` in the four tests.

### 46. TT reads its location code from an empty table

**Variants:** TT. **Evidence:** Routine. **Fix:** Used in mFVS. **mFVS:** 11.

`tt/forkod.f:35, 88`. `KFOR` has no values, so `IGL` is undefined. TT does not
use `IGL`, but it is saved in restart files.

**Suggested fix:** add `DATA KFOR/4*1/`.

### 149. ESTAB passes an out-of-bounds species index to DBSTALLY

**Variants:** U.S. variants, reproduced in NE. **Evidence:** mFVS.
**Fix:** Used in mFVS. **mFVS:** 172.

In `ls/estab.f:789`, `strp/estab.f:786`, `estb/estab.f:1598` and `ak/estab.f:2426`, the final call to DBSTALLY passes
species fields indexed by the counter from the completed `DO 222` loop. NE
tries to pass index 109 from 108-element arrays. mFVS reproduces the stop
with bounds checking on the NE regeneration deck. The total row uses
separate totals, so its unused per-species arguments can be valid placeholders.

### 150. AK stops warning about invalid forest codes after a valid one

**Variants:** AK, with more than one stand. **Evidence:** Run.
**Fix:** Used in mFVS. **mFVS:** 173.

`ak/forkod.f:71`. `FORFOUND` and `USEIGL` are initialized in the declaration, so
they keep their values between stands. After a stand with a valid forest code, a
stand with an invalid one gets the default forest (1005) without warning FVS03.

**Suggested fix:** assign both flags at the start of the routine.

---

## Part 5. National Volume Estimator Library

These files belong to
[VolumeLibrary](https://github.com/FMSC-Measurements/VolumeLibrary). They are
the same there at `7ce1fd5`.

### 47. R9HT and R9DIB underflow and stop eastern variants

**Evidence:** Run (SN). **Fix:** Tested here for R9HT;
used in mFVS for R9DIB. **mFVS:** 6.

`r9clark.f:1286` evaluates `(1.0-17.3/totHt)**p`. Just above 17.3 feet with a
large `p`, the result is too small for single precision. SN stops on Stand_CN
`3009010602` in `tests/FVSie/FVS_Data.db`, with ten cycles and the fire model.
R9CUFT (line 1015) already has a guard.

R9DIB has the same power at line 1216, and ordinary trees reach it. In mFVS,
before the fix, trees 5 to 17 feet tall stopped the run for sweetgum and elms in
SN and for shagbark hickory in CS, LS and NE. One 9-inch, 12-foot sweetgum is
enough. `(1-stemHt/TOTHT)**P` in the same statement needs the guard too.

**Suggested fix:** use zero when the result would underflow:

```fortran
      Y = 1.0-17.3/totHt
      IF (Y .GT. 0.0) THEN
        IF (p*DLOG(DBLE(Y)) .LT. DLOG(DBLE(TINY(1.0)))) THEN
          Y = 0.0
        ELSE
          Y = Y**p
        ENDIF
      ELSE
        Y = Y**p
      ENDIF
```

### 48. R8PREPCOEF can return an empty coefficient record

**Evidence:** Routine. **Fix:** Used in mFVS. **mFVS:** 49.

`r8clkdib.f:53`. The routine skips filling `COEFFS` when the species, equation
and area match the previous call's. Those "previous" variables are unsaved
locals, and the caller may have passed a new record. Two calls in a row for
`810CLK0100` with separate records left the second one all zeros.

**Suggested fix:** remove the test and fill the record on every call.

### 49. VOLINITNVB passes an equation with an undefined last character

**Evidence:** mFVS. **Fix:** Used in mFVS. **mFVS:** 51.

`volinit.f:844`. `NVBEQN` has 11 characters, but `NVB_DefaultEq` sets only 10. A
leftover `P` selects planted-stand coefficients. In one test, this changed
loblolly pine dry biomass from 447.6 to 473.4. No effect on FVS output was
found, but direct callers are affected.

**Suggested fix:** set `NVBEQN = ' '` before the call.

### 50. Species codes below 10 return undefined values

**Evidence:** mFVS. **Fix:** Used in mFVS. **mFVS:** 52.

`nsvb.f:1456`. `NVB_RefSpcData` returns with an error flag but leaves its
outputs unset, and `GetRegnWF` (line 1543) ignores the flag.

**Suggested fix:** return species 999's values, as for other unknown codes.

### 51. R1KEMP's cubic sawlog volume uses an unset percentage

**Evidence:** mFVS. **Fix:** Used in mFVS. **mFVS:** 53.

`r1kemp.f:407-410`. The lines that set `NONSAW` are commented out, but it is
still used. `VOL(5)` varied between runs of the same program. FVS does not use
`VOL(5)`.

**Suggested fix:** set `NONSAW = 0`, if no defect is intended.

### 155. R9CUFT's underflow guard leaves gaps

**Evidence:** Routine, mFVS. **Fix:** Used in mFVS. **mFVS:** 179. Added 22 December 2026.

Entry 47 says R9CUFT already has a guard. It does not cover every case. At
NVEL `8ab71d4`, the version that FVS `5fa2d247` uses, `r9clark.f:1015` and
`:1081` set the power to zero only when the base is below 0.005748 and `p` is
above 14, which means trees less than 0.1 ft taller than 17.3 ft. The power
leaves the single-precision range when `p*LOG(1-17.3/totHt)` falls below
`LOG(TINY(1.0))`, about −87.3, and that does not match the guard.

With SN's default equations (`811CLKE...`), elms (970, `p` = 19.2) underflow
up to 17.48 ft and sweetgum (611, `p` = 18.0) up to 17.44 ft. In mFVS, which
has the same statements, SN stopped in R9CUFT for a 5-inch sweetgum 17.42 or
17.45 ft tall and an American elm 17.42 to 17.48 ft tall. Region 9 shagbark
hickory (`p` = 17.1) underflows up to 17.41 ft. The Region 8 Nuttall oak
equation (828, `p` = 21.0) underflows up to 17.59 ft, and the 4-inch and
9-inch coefficient sets with `p` from 13.4 to 14 are never guarded.

A test program called R9CUFT 235,200 times. The calls covered seven coefficient
sets, three diameters, nine lower heights and four upper heights, with total
heights from 0.0001 to 40 ft above 17.3 ft. With the makefile's trap flags,
23,826 calls stop. NVEL `master` at `3d9780d` (17 December) replaces the
guard with `totHt-17.3 .LE. 0.2 .AND. p .GT. 16`, and 15,531 calls still
stop. They include Nuttall oak from 0.2 to 0.29 ft, and every set with `p` of
16 or less close to 17.3 ft. The same height test was added to R9HT and R9DIB
on 10 and 16 December. By the same arithmetic it leaves the same gaps there,
and R9DIB's `(1-stemHt/TOTHT)**P` is still unguarded (Source, not run).

**Suggested fix:** test the range of each power and of its product with the
segment length, as in entry 47. In mFVS this changes no volume in any call
where the old guard did not stop the run.

```fortran
C     BASE**P*XLEN, or zero when the result would underflow
      REAL FUNCTION R9PTRM(BASE,P,XLEN)
      REAL BASE,P,XLEN
      DOUBLE PRECISION T
      R9PTRM = 0.0
      IF (BASE.GT.0.0 .AND. P.GT.0.0) THEN
        T = P*DLOG(DBLE(BASE))
        IF (XLEN.GT.0.0) T = T + MIN(0.0D0,DLOG(DBLE(XLEN)))
        IF (T.LT.DLOG(DBLE(TINY(1.0)))) RETURN
      ENDIF
      R9PTRM = BASE**P*XLEN
      RETURN
      END
```

Then `Y = R9PTRM(1.0-17.3/totHt,p,1.0)`, and
`V2 = T*(U2-L2)+Z*(R9PTRM(1-L2/totHt,p,totHt-L2)-R9PTRM(1-U2/totHt,p,totHt-U2))/(p+1)`.

---

## Part 6. British Columbia and Ontario

Entries 52 and 53 come first, because they prevent any BC or ON run. The other
entries with mFVS evidence were found after those two were repaired there.

### 52. BC and ON do not link

**Variants:** BC, ON. **Evidence:** Run. **Fix:** Tested here. Issue #63 covers
BC.

Add these lines to `bin/FVSbc_sourceList.txt` and `bin/FVSon_sourceList.txt`:

```text
../vdbsqlite/dbsreference.f
../dbsqlite/dbs_fiavbc_atrtls.f
../dbsqlite/dbs_fiavbc_cutlst.f
../dbsqlite/dbs_fiavbc_trls.f
```

BC also needs `../volume/NVEL/wdbkwtdata.inc`.

### 53. BC and ON cannot read keyword files

**Variants:** BC, ON. **Evidence:** Run. **Fix:** Used in mFVS. **mFVS:** 5.

KEYRDR fills 12 fields (since August 2025), but the Canadian readers still
declare 7. The overflow destroys the keyword name, so every record gives FVS01
and the run ends with STOP 20. All three BC and ON test decks fail this way.

**Suggested fix:** declare `ARRAY(12)`, `LNOTBK(12)` and `KARD(12)` in
`canada/bc/initre.f`, `canada/bc/keyopn.f`, `metric/vbase/initre.f`,
`metric/base/ksstag.f`, `metric/clim/clin.f`, `metric/dbsqlite/dbsin.f` and
`metric/newmist/misin.f`.

### Wrong argument lists

| # | Variants | Where | Problem and suggested fix | Evidence | Fix status | mFVS |
|---|---|---|---|---|---|---|
| 54 | BC, ON | `metric/base/intree.f:152` | DBSTREESIN is called with 30 of its 33 arguments. ON crashes reading trees from a database. Add `CULL(I),DECAYCD(I),WDLDSTEM(I)`, and apply the decay-code correction in `base/intree.f` | mFVS | Used in mFVS | 2 |
| 55 | BC, ON | `canada/fire/bc/fmsvol.f:67`, `metric/fire/base/fmdout.f:224` | FMSVL2 has 8 arguments in BC and 10 elsewhere, and both variants mix the two. Use the 10-argument form everywhere | Source | Used in mFVS | 1 |
| 56 | BC, ON | `canada/fire/bc/fmsvol.f:118`, `canada/bc/vols.f:163`, `canada/on/vols.f:160` | CFTOPK is called with 9 of its 10 arguments. Pass a separate zero for the missing `SCF` | Compiler | Used in mFVS | 42, 54 |
| 57 | ON | `fire/base/fmsvol.f:130`, `canada/on/varvol.f:73` | The snag code calls NATCRS with 21 arguments, but ON's version has 13. Call ON's version with its own list | Compiler | Used in mFVS | 55 |
| 58 | ON | `canada/on/varvol.f:129, 154, 177, 224, 241` | R9CLARK is called without its last three arguments and crashes. Add an integer `TLOGS` and two reals | mFVS | Used in mFVS | 68 |
| 59 | ON | `canada/on/varvol.f:312, 388` | Each call passes GVRVOL a flag that its entry point does not receive. Pass a local logical | mFVS | Used in mFVS | 75 |

### Growth, fire and mistletoe

| # | Variants | Where | Problem and suggested fix | Evidence | Fix status | mFVS |
|---|---|---|---|---|---|---|
| 60 | ON | `canada/on/dgf.f:362, 562` | Every tree's growth is converted with the last tree's bark ratio. Keep each tree's `BARK` in an array | Routine | Used in mFVS | 34 |
| 61 | ON | `canada/on/crown.f:118` | CRNMULT never sets `ISPCC`, so its species field is ignored and memory can be overwritten. Add `ISPCC=IFIX(PRM(1))` after OPDONE | mFVS | Used in mFVS | 44 |
| 62 | ON | `canada/fire/on/fmcfmd.f:372` | Planted white pine (70) counts in basal area but not in crown cover. Include it in the crown-cover test | Routine | Used in mFVS | 43 |
| 63 | ON | `fire/ls/fmvinit.f:171-780` | Species 69-72 have no snag classes. Use the values of species 1, 5, 6 and 9 | mFVS | Used in mFVS | 73 |
| 64 | ON | `fire/base/fmsvol.f:141-142` | Snag reports stop with a math error, because `SCF` is unset and trees below minimum DBH have placeholder volumes. For Canadian variants, set `SCF=0`, and `MCF=0` below minimum DBH | mFVS | Used in mFVS | 46 |
| 65 | BC | `canada/newmist/dmnb.f:141` | `NB(0,1)` is used without being set. Add `NB(0,1) = 0.0` | mFVS | Used in mFVS | 59 |
| 66 | BC | `canada/newmist/dmtreg.f:205` | Work arrays are added to before being set. Zero `SprFld` and `IntFld` at entry | mFVS | Used in mFVS | 62 |
| 67 | BC | `metric/newmist/misin.f:1361, 1381, 1384` | DMBCI's WRITE lacks the species code and stops. DMBCA schedules activity 2004 instead of 2010 and tests an unset `IPRMPT`. Add `ISPL`, use 2010 and set `IPRMPT=0` | mFVS | Used in mFVS | 28 |
| 68 | BC | `metric/newmist/misprt.f:492` | `IVAL/5 + MOD(IVAL,5)` does not give 5 cm classes: 4.25 cm goes to class 4 and 5.25 cm to class 1. Use `IFIX((DBH*INtoCM + 0.001)/5.0) + 1`. The 0.001 keeps a tree entered as 5.0 cm in the 5-10 class | Routine | Used in mFVS | 27 |
| 69 | BC | `mistoe/mspppt.f` | The restart file omits the NISI mistletoe state (`DMCOM`), so a resumed run uses the older model. Save `NEWMOD`, the random-number state and other carried values | mFVS | Used in mFVS | 93 |
| 70 | ON | `pg/putstd.f` | The restart file omits `IBASP`, the basal area class for which MORTS last chose its coefficients. A resumed Hardwood test had 706 trees per hectare in 2024 instead of 719. Save `IBASP` | mFVS | Used in mFVS | 70 |
| 71 | BC | `canada/bc/becset.f:1537, 1676` | The output lists height-growth breakpoints, but nothing calls SEILTHG, which applies them. Remove the listing, as mFVS does, or apply them | mFVS | Used in mFVS | 113 |
| 121 | ON | `canada/fire/on/fmcfmd.f:179, 181` | Planted conifers (69-72) are left out of the understory conifer count, and planted white pine (70) out of the fir and pine count. Count them as natural trees | mFVS | Used in mFVS | 143 |

### Units, reports and keywords

| # | Variants | Where | Problem and suggested fix | Evidence | Fix status | mFVS |
|---|---|---|---|---|---|---|
| 72 | BC, ON | `metric/base/evldx.f:77` | Expressions containing numbers fail, because the limit is 7000 while `MAXPRM` is 7999. Use 9000, as `base/evldx.f` does | mFVS | Used in mFVS | 20 |
| 73 | BC, ON | `metric/base/evldx.f:92` onwards | Several event-monitor variables get the wrong unit conversion. [Details below](#entry-73-event-monitor-units) | mFVS | Used in mFVS | 21 |
| 74 | BC, ON | `metric/base/stats.f:207, 252, 342` | The percent sampling error is converted, and the error in units is not. Apply the factor to `SEU` instead of `SEP` | mFVS | Used in mFVS | 23 |
| 75 | BC, ON | `metric/vbase/disply.f:543` | SUMOUT is given 20 rows for a 22-row array, so every cycle after the first is wrong. Pass 22 | Routine | Used in mFVS | 30 |
| 76 | ON | `metric/vdbsqlite/dbssumry.f:114-120, 187` | CREATE and INSERT use different column names, so no summary rows are written. Use one set of names | Routine | Used in mFVS | 31 |
| 77 | BC, ON | `metric/vdbsqlite/dbsstandin.f:749` | A positive basal-area factor is printed with the wrong conversion (4.5 prints as 48.4). Multiply by `FT2pACRtoM2pHA` when it is positive | Routine | Used in mFVS | 32 |
| 78 | BC, ON | `metric/fire/vbase/fmpofl.f:324` | Both database rows use the moderate moisture flag. Test `PRESVL(IDPM,1)` | mFVS | Used in mFVS | 26 |
| 79 | BC, ON | `metric/vbase/fvsstd.f:391` | `TEM(6)` is tested but never set. Zero `TEM` first, as `vbase/fvsstd.f:74` does | mFVS | Used in mFVS | 101 |
| 80 | BC | `canada/bc/sitset.f:306, 311` | After an invalid VOLEQNUM, undefined characters are printed. Set `VOLEQ = '---'` before each VOLEQDEF call | mFVS | Used in mFVS | 47 |
| 81 | ON | `canada/on/sitset.f:589-609` | The last character of `VOLEQ` is undefined, so FVS_InvReference can be empty. Blank `VOLEQ` before setting it | mFVS | Used in mFVS | 114 |
| 82 | ON | `metric/vbase/initre.f:1543, 1615` | MCDEFECT for a species group is labeled "PULPWOOD". Use ON's "GROSS TOTAL VOLUME" wording | mFVS | Used in mFVS | 48 |
| 83 | ON | `canada/on/crown.f:234` | Debug output stops on a format error. Change `2I5,3F10.3` to `3I5,2F10.3` | mFVS | Used in mFVS | 110 |
| 106 | ON | `metric/fire/vbase/fmpofl.f:157` | Potential fires use no fuel model in years without a fire, so flame lengths are zero. Add `'ON'` to the CASE list, as `fire/vbase/fmburn.f` does | mFVS | Used in mFVS | 120 |
| 107 | BC, ON | `canada/bc/vols.f:221`, `canada/on/vols.f:317` | Merchantable volume is zero in summaries and removals, because shared code now reads `MCFV` and these routines set only `WK1`. Set `MCFV(I)=WK1(I)` after the defect correction, and zero `MCFV` for new trees in `metric/strp/estab.f` and `esuckr.f` | mFVS | Used in mFVS | 125 |
| 117 | BC, ON | `metric/dbsqlite/dbsmis.f:450` | `FVS_DM_Stnd_Sum_Metric` gets one row per stand. DBSMIS2 runs `Commit;` without a `Begin;`, and the error turns the table off. Remove the Commit | mFVS | Used in mFVS | 66 |
| 118 | BC | `canada/newmist/misputz.f:103-119` | MISPUT copies mistletoe infections from `DMKLDG`, which nothing fills, so tripled, compressed and moved records lose them. Copy the arrays directly in TRIPLE and COMPRS, and exchange them in TREMOV. Filling `DMKLDG` in MISGET is not enough, because MISPUTZ falls through to MISPUT and would infect new trees | mFVS | Used in mFVS | 139 |
| 122 | ON | `metric/vbase/disply.f:520` | The last mean annual increment adds total standing volume to merchantable removals. Use `IOSUM(5,IKNT)`, as for the other rows | mFVS | Used in mFVS | 144 |
| 124 | BC, ON | `metric/vbase/fvsstd.f` | FVSSTAND prints records of 10,000 to 24,710 trees per hectare as asterisks, because the format is chosen by trees per acre. Compare `P/ACRtoHA` and `DP/ACRtoHA` with the limit | mFVS | Used in mFVS | 146 |
| 125 | BC, ON | `metric/fire/vbase/fmpofl.f:670` | The torching top height cuts the last record to a sum of 40.57 trees per acre, not 40.47. Use 40.47 | Source | Used in mFVS | 147 |
| 126 | BC, ON | `metric/fire/base/fmin.f:2628` | USECFIM stops the run when keywords are echoed, because the real drought code has an `I3` field. Use `F5.0` | mFVS | Used in mFVS | 148 |
| 151 | BC, ON | `fire/cfim/cfim.cpp:212` | A resumed run overwrites `CFIMdebug.txt`. Open it for appending after a restart | mFVS | Used in mFVS | 175 |
| 155 | BC | `canada/bc/becset.f`, COMMON BECREF | Restart files omit `JBECY`, so resumed stands in the MS, ESSF and PP zones lose the mortality adjustment to diameter growth. Save it | mFVS | Used in mFVS | 174 |
| 127 | BC, ON | `fire/cfim/cfim.cpp`, `canada/fire/bc/fmcons.f:256` | USECFIM divides zero by zero when there is no surface fuel, wind or trees, for example after a fire has burned the fuel. Skip the plume model in these cases, and do not let `FFC` go below zero | mFVS | Used in mFVS | 149 |
| 129 | BC, ON | `fire/cfim/cfim.cpp` | USECFIM seeds its random numbers from the clock and keeps `x2` from earlier stands, so identical runs can differ. Fix the seed and reset `x2` on each call | mFVS | Used in mFVS | 151 |
| 131 | BC, ON | `metric/fire/base/fmin.f:2534-2552` | FMORTMLT schedules a multiplier of 1.0 for all diameters, rejects the keyword without both diameter limits, and stops when it is echoed, because format 5410 lacks a comma after `F10.2`. Add the comma, set `PRMS(1)=ARRAY(2)`, convert the limits when they are given, and apply the U.S. defaults | mFVS | Used in mFVS | 153 |
| 138 | BC, ON | `metric/vbase/disply.f:153, 163` | After a thinning, the merchantable removal row prints its species shares with the species codes of the total volume. Use `IOSPMR` | mFVS | Used in mFVS | 160 |
| 139 | ON | `metric/vbase/disply.f:166` | After a thinning, the net volume (NMV) total is the merchantable total. Use `OBFREM(7)`, and add `(OSPBR(I),IOSPBR(I),I=1,4)` to list the species | mFVS | Used in mFVS | 161 |
| 140 | BC | `canada/newmist/misin0.f` | `DMRMIN` is not reset, so MISTPRT without a value uses 0 in the first stand and the previous stand's threshold later. Set `DMRMIN = 1.0`, as in `mistoe/misin0.f` | mFVS | Used in mFVS | 162 |

#### Entry 73: event-monitor units

| Variable | Converted as | What it holds |
|---|---|---|
| `LAT` | Per acre to per hectare | Degrees |
| `BHTWTBA` | Per acre to per hectare | Height in feet |
| `BSCUFT` | Per acre to per hectare | Cubic feet per acre |
| `AMERBIO` | Per acre to per hectare | Tons per acre |
| `CROWNIDX` | Feet to meters | Miles per hour |
| `DBHDIST(a,7)` | Inches to centimeters | A total, not a diameter |
| `SNAGS(1,...)`, `SNAGS(2,...)` | Cubic volume | Trees and basal area per acre |
| `ACORNS(1,...)` | Pounds to kilograms, per hectare | A count per acre |

- `BCCF`, `BSDIMAX`, `BSDI`, `BRDEN` and `BRDEN2` are converted, but their
  after-thinning versions are not.
- These newer variables are not converted at all: `MAI`, `BDBHWTBA`, `BSDI2`,
  `BGMD`, `ADBHWTBA`, `ASDI2`, `AHTWTBA`, `ASCUFT`, `RSCUFT`, `AGMD`, `CRBASEHT`,
  `TORCHIDX` and the stratum heights.
- ON's board-foot variables hold merchantable cubic feet and are not converted.

mFVS reports stand density index per hectare before and after thinning. It does
not convert CCF or relative density.

---

## Part 7. Minor items

### Debug output that prints unset or wrong values

Model results are not affected. The fixes are used in mFVS.

| # | Variants | Where | Problem | mFVS |
|---|---|---|---|---|
| 84 | BC | `canada/bc/dgdriv.f:643` | Reads `LTEM` unset when a species has too few samples. The result is not used | 17 |
| 85 | OC, OP | `oc/dgdriv.f:382`, `op/dgdriv.f:370` | Prints `STATUS`, which is never set | 18 |
| 86 | KT | `kt/cratet.f:414` | Prints `XN` before it is set | 19 |
| 87 | AK, IE, OP, PN, SO, TT, WC | `ak/dgf.f:517`, `ie/dgf.f:526`, `op/dgf.f:475`, `pn/dgf.f:474`, `so/dgf.f:760`, `tt/dgf.f:523`, `wc/dgf.f:441` | Prints crown ratio, BAL or `PFCOMP2` for species that do not set them | 36 |
| 88 | OP, PN, WC | `vwc/morts.f:429, 509, 535`, `op/morts.f:478, 559, 585` | Prints `XCHECK`, `RELDBH1` and `ITODO` when unset | 37 |
| 89 | OP, PN, UT, WC | `op/regent.f:543, 553`, `wc/regent.f:528`, `ut/regent.f:638` | Prints an unset tree or table index during calibration | 39 |
| 90 | OP, PN, WC | `op/htgf.f:435`, `wc/htgf.f:410` | Prints `MAPPHD`, which is never set | 45 |
| 91 | U.S. variants | `vvolume/fvsvol.f:277` and the board-foot equivalent | Prints the retired variable `I1` | 56 |
| 92 | All | `estb/esnutr.f:395`, `strp/esnutr.f:315` | Prints `IDT` unset for automatic tallies | 100 |
| 93 | TT, UT, WS | `tt/crown.f:401`, `ut/crown.f:389`, `ws/crown.f:543` | Prints `HF` instead of `H` for dead trees | 109 |
| 94 | IE | `ie/maical.f:41` | Reads `SITEAR(0)` when no site species is set | 117 |

### Argument mismatches with no known effect

These calls work today but are not valid Fortran. All are repaired in mFVS.

| # | Variants | Where | Problem | mFVS |
|---|---|---|---|---|
| 95 | U.S. variants | `estb/esuckr.f:370`, `strp/esuckr.f:365` | Passes a 2-character label to DBSSPRT, which reads 3 | 77 |
| 96 | All | `base/cutqfa.f:106, 114` | Passes integer `0` for a real height limit. Use `0.` | 78 |
| 97 | BC | `canada/bc/vols.f:229` | Calls ECVOL with 5 arguments; the real routine takes 4 | 80 |
| 98 | All | `base/exfert.f`, `base/exorganon.f`, `base/exmist.f`, `fire/base/excfim.f` and other stubs | Stub argument lists differ from the real routines | 81 |
| 99 | All | `base/opadd.f:47, 266` | `IY(1)` is passed to a routine that expects 41 elements. Declare it `IY(MAXCY1)` | 83 |

### Build, tests and comments

| # | Where | Problem and suggested fix | Fix status | mFVS |
|---|---|---|---|---|
| 100 | `bin/makefile:115, 130-135` | Exported `=` variables are re-evaluated for every command, which makes `-j` builds on Windows almost serial. Use `:=` | Used in mFVS | 69 |
| 101 | `bin/CMakeLists.txt` | Configuring CMake inside `bin/` overwrites `makefile` on Mac and Windows, where file names ignore case. Build in a separate folder | Used in mFVS | 84 |
| 102 | `tests/APImemTables/memtables_ctypes.py:342` | Column names are put in single quotes, so the test compares names instead of values. Use double quotes | Used in mFVS | 57 |
| 103 | MORTS files that declare `BRATIO` without `EXTERNAL` | GNU Fortran 15 and 16 crashed on mFVS's MORTS with `-finit-real=snan`. The official files were not tested. Declare `REAL, EXTERNAL :: BRATIO`. mFVS now imports BRATIO from a module, which also avoids the crash | Proposed | 58 |
| 104 | `fire/nc/fmcrow.f:71` | The comment says coast redwood uses equation 3, but the table uses 19, which looks right. Correct the comment | Proposed | 7 |

### 154. SN's site-setup trace prints a stale status for NVB equations

**Variants:** SN. **Evidence:** Run. **Fix:** Used in mFVS. **mFVS:** 171.

In `sn/sitset.f:644-647`, the method-10 trace prints `ERRFLAG` after `NVBEQDEF`, which has no
status argument. The reported value is unset or left over from a prior NVEL lookup. Omit the
NVEL status for method 10 and keep it on the NVEL lookup trace.

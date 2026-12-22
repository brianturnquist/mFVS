# Found bugs

These are the defects found while modernizing FVS. Source comments and test decks refer to them by number.
All are repaired except the two below. [The table](#repaired-bugs) explains why mFVS results can differ
from upstream FVS.

The full notes, with locations, evidence and test results, are in Git history:
[`5c67c578:FOUND_BUGS.md`](https://github.com/brianturnquist/mFVS/blob/5c67c578/FOUND_BUGS.md).

**New bugs:** use the next number (180). Give the variants, what goes wrong and how you confirmed it. After the
repair, say what changed. If upstream FVS has the bug too, add it to [FVS_BUG_REPORT.md](FVS_BUG_REPORT.md).

## Open

### 63. GNU Fortran does not initialize locals of procedures with ENTRY

A compiler limit that affects only testing. The `-finit-*` flags skip the local variables of any procedure
that contains an ENTRY statement, so they cannot reveal unset variables there.

### 85. The MinGW Fortran runtime can end an R process

On Windows, the first simulation call from R can end the process without a message. The cause is the GNU
Fortran runtime, not FVS. Call `Sys.setlocale("LC_ALL", "C")` in R before loading the library.

## Repaired bugs

"U.S. variants" means all but BC and ON. The last column gives the entries in
[FVS_BUG_REPORT.md](FVS_BUG_REPORT.md). Rows without one are mostly bugs that upstream has since fixed or
that mFVS introduced.

| # | Variants | Defect | Repair | Report |
|---:|---|---|---|---|
| 1 | BC, ON | FMSVL2 had 8 arguments in BC and 10 elsewhere, and callers mixed the two. | One 10-argument form. | 55 |
| 2 | BC, ON | The metric INTREE passed 30 of DBSTREESIN's 33 arguments, so cull, decay and stem data were lost and ON could crash. | All variants use `base/intree.f90`, and correct decay codes the same way. | 54 |
| 3 | AK, CI, EM, IE, KT | ADDTREES counted seedlings by species numbers that are wrong for some variants. | Species are chosen by FIA code. A species the variant lacks is reported as zero. | 32 |
| 4 | CA, OC, WS | Mistletoe height-growth defaults for species 11 and up went into the wrong array. | Upstream's fix was ported. Growth of infected trees changes. |  |
| 5 | BC, ON | The keyword readers had 7-field buffers for a 12-field reader, which overwrote memory and stopped every run. | 12 fields. | 53 |
| 6 | CS, LS, NE, SN | A power in R9HT and R9DIB underflowed and stopped runs, for example with short sweetgum, elm or shagbark hickory. | Terms too small to matter are zero. | 47 |
| 7 | NC | An old comment named the wrong crown equation for coast redwood. | No code change. The table was right. | 104 |
| 8 | All | ESADDT could use an unset year or file flag, and stopped on a bad `.es2` file. | Defaults are set, and a bad file counts as a failed request. | 32 |
| 9 | All | The FIA cut-list and after-treatment writers did not release database statements. | They do. | 44 |
| 10 | 17 U.S. variants, BC, ON | An mFVS merge tallied inventory trees in variants that do not use the tally, which changed restart files. | The tally runs only in AK, CI, EM, IE and KT. |  |
| 11 | TT | The location code came from a table that was never filled. | The code is 1, as in UT. | 46 |
| 12 | All | Decay codes of trees read from a file came from the previous record. | Each record uses its own history code. | 33 |
| 13 | All | BMIN crashed instead of reporting that the pine beetle extension is missing. | It reports error FVS11. | 2 |
| 14 | All | The fuel-model failsafe returned model -1. | It returns model 8. | 34 |
| 15 | CI, EM, IE, UT | The growth limit for tripled records tested the parent record. | It tests the triple. Volume falls 0.1 to 0.2 percent in CI, EM and IE in a 30-year test. | 20 |
| 16 | PN, WC | A missing diameter increment was bounded and then recalculated without the bounds. | The bounds apply last. Listed past growth changes, but projections did not in the tests. | 21 |
| 17 | BC | Calibration read a flag before it was set. Its result was not used. | The flag is gone. | 84 |
| 18 | OC, OP | Debug output printed an unset ORGANON status. | It is no longer printed. | 85 |
| 19 | KT | Height dubbing could reuse another species' error flag, and printed an unset count. | Both are set for each species. | 24, 86 |
| 20 | BC, ON | Expressions containing a number failed. | All variants use the same limit. | 72 |
| 21 | BC, ON | Several event-monitor variables had the wrong unit conversion. | Corrected. Stand density index is per hectare before and after thinning, and CCF and relative density are not converted. | 73 |
| 22 | BC, ON | The free-form conversion left a stray apostrophe in split messages. | Corrected. Upstream was never affected. |  |
| 23 | BC, ON | Sampling statistics converted the percent error instead of the error in units. | Corrected. | 74 |
| 24 | BC, ON | FUELOUT's all-fuels report was never produced. | The report year is tested as in the U.S. variants. |  |
| 25 | BC, ON | BURNREPT's burn-conditions report was never produced. | As for 24. |  |
| 26 | BC, ON | Both rows of the potential-fire conditions table used the moderate moisture flag. | Each row uses its own. | 78 |
| 27 | BC | Mistletoe diameter classes were not in order. | Even 5 cm classes. | 68 |
| 28 | BC | DMBCI stopped when echoed, and DMBCA scheduled the wrong activity. | Both work. | 67 |
| 29 | AK, BC, CI, EM, IE, KT, ON | The sprout report divided by zero when nothing sprouted. | The report shows zero. | 13 |
| 30 | BC, ON | The summary read a 22-row array as 20 rows, so every cycle after the first was wrong. | The real size is passed. | 75 |
| 31 | ON | The summary table's CREATE and INSERT used different column names, so no rows were written. | They agree. Older tables are still accepted. | 76 |
| 32 | BC, ON | A positive basal-area factor was echoed with the wrong conversion (4.5 printed as 48.4). | Corrected. Stored values were right. | 77 |
| 33 | OP, PN, WC | Calibration observation counts were stored by equation instead of species. | Stored by species. Growth changes where a species has enough measurements to calibrate. | 19 |
| 34 | ON | Every tree's growth was converted with the last tree's bark ratio. | Each tree uses its own. Every ON run that grows trees changes slightly. | 60 |
| 35 | WS | The upper limit on diameter growth was never applied. | Applied. In `wst01`, cubic volume in 2090 falls 0.5 percent. | 18 |
| 36 | AK, IE, OP, PN, SO, TT, WC | DGF debug output printed values that some equations never set. | They are set. | 87 |
| 37 | AK, OP, PN, WC | AK could apply FIXMORT mortality that was never scheduled. Some debug output was unset. | AK skips this without a FIXMORT, and the debug values are set. | 17, 88 |
| 38 | EM | A call with the wrong arguments could overwrite stand basal area with a crown ratio. | The arguments match. | 22 |
| 39 | OP, PN, UT, WC | REGENT debug output printed unset indices. | Corrected. | 89 |
| 40 | CS, SN | Fuel-model selection read unset moisture weights, so dry or wet potential-fire moistures stopped the run. | The weights start at zero. | 3 |
| 41 | CS, SN | Average redcedar height was not weighted by trees per acre. | Weighted. Fuel models can change for redcedar stands. | 26 |
| 42 | BC | Snag volume called CFTOPK with 9 of its 10 arguments. | All 10 are passed. | 56 |
| 43 | ON | Planted white pine was left out of pine crown cover. | Counted, which can change the fuel model. | 62 |
| 44 | ON | CRNMULT ignored its species and could overwrite memory. | The species is read. | 61 |
| 45 | OP, PN, WC | HTGF debug output printed a variable that was never set. | Repaired. | 90 |
| 46 | ON | Snag reports stopped with a math error. | Unused sawlog volume is zero, and so is merchantable volume below the minimum DBH. | 64 |
| 47 | BC | After an invalid VOLEQNUM, undefined characters were printed. | The default is `---`. | 80 |
| 48 | ON | MCDEFECT for a species group was labeled pulpwood. | Labeled gross total volume. | 82 |
| 49 | All but BC | NVEL's R8PREPCOEF could skip filling a coefficient record. | It always fills the record. | 48 |
| 50 | CS, LS, NE, ON, SN | The stocking calculation read table row zero for FIA species 299. | It uses the unknown-species row. | 12 |
| 51 | All but BC | VOLINITNVB passed an equation with an undefined last character. | The character is blank. Only direct NVEL callers could see a difference. | 49 |
| 52 | All but BC | NVEL left outputs undefined for species codes below 10. | Species 999's values are returned. | 50 |
| 53 | All but BC | R1KEMP's cubic sawlog volume used an unset percentage. | The percentage is zero. FVS does not use this volume. | 51 |
| 54 | BC, ON | Live-tree volume called CFTOPK with 9 of its 10 arguments. | All 10 are passed. | 56 |
| 55 | ON | The snag code called NATCRS with 21 arguments, but ON's version has 13. | ON's version is called with its own list. | 57 |
| 56 | U.S. variants | FVSVOL debug output printed an unset variable. | Repaired. | 91 |
| 57 | All | The memory-table test compared column names instead of values. | It compares values. | 102 |
| 58 | All | GNU Fortran crashed on MORTS with `-finit-real=snan`. | MORTS imports BRATIO from a module, which avoids the crash. | 103 |
| 59 | BC | The mistletoe model read an unset probability. | It is zero. | 65 |
| 60 | 15 variants with root disease | Last year's diseased area was not saved between calls or in restart files. | Saved in both. | 41 |
| 61 | All | The large-fuel consumption percentage was undefined when there was no large fuel. | It is zero. | 42 |
| 62 | BC | The mistletoe model added to unset work arrays. | They start at zero. | 66 |
| 64 | NE | THINAUTO calculated an implausible full stocking from unset values and wrong densities. | Full stocking is realistic (825 trees per acre in a test stand), so THINAUTO now thins. | 27 |
| 65 | All | DBSREFERENCE did not release a database statement for each species. | It does. | 44 |
| 66 | All | A failed database write left its transaction open. BC and ON lost mistletoe stand summary rows. | Failed writes end their transaction, and the rows are written. | 45, 117 |
| 67 | All | In mFVS, one `make` compiled a changed file without relinking. | One `make` does both. |  |
| 68 | ON | NATCRS left out three of R9CLARK's arguments and crashed. | They are passed. | 58 |
| 69 | All | Parallel Make builds on Windows ran almost serially. | The makefile variables are expanded once. | 100 |
| 70 | BC, ON | Resumed runs differed from full runs. | ON's basal area class is saved. BC's part is 93. | 70 |
| 71 | All | In mFVS, the build failed when Windows briefly locked a new file. | The build helper retries. |  |
| 72 | U.S. variants | The economics restart saved the wrong part of its log arrays. | Every log of the live trees is saved. | 40 |
| 73 | ON | Planted species 69 to 72 had no snag classes. | They use the values of their natural species. | 63 |
| 74 | All | ALSOTRY crashed. | It works. | 1 |
| 75 | ON | The Gevorkiantz volume method passed a flag to an entry that did not receive it, which crashed unoptimized builds. | A local flag is used. | 59 |
| 76 | All | After an invalid COMPUTE name, FVS kept reading the closed keyword file. | It stops reading. | 15 |
| 77 | U.S. variants | The sprout report passed a 2-character label that was read as 3. | 3 characters. Results are unchanged. | 95 |
| 78 | All | CUTQFA passed an integer zero as a real. | A real zero. Results are unchanged. | 96 |
| 79 | IE | Board-foot methods 3 and 4 misread the log count. | Corrected. Board-foot volume changes for these methods. | 36 |
| 80 | BC | VOLS called ECVOL with an old argument list. | Corrected. BC has no economics model, so results are unchanged. | 97 |
| 81 | All | Extension stubs had different arguments from the real routines. | They match. | 98 |
| 82 | Western U.S. variants, BC | Crown weights passed a logical as a live/dead code, and used the crown group as the species. | Both are correct. Results are unchanged. | 31 |
| 83 | All | OPINCR declared the 41-year cycle array with one element. | The full size is declared. | 99 |
| 84 | All | Configuring CMake in `bin/` replaced the makefile on macOS and Windows. | CMake refuses to build there. | 101 |
| 86 | BC | SEILTDG's outputs were declared larger than the arrays passed to it. | The sizes match. |  |
| 87 | All | A resumed run wrote FVSSTAND records to `fort.27`. | They are added to the original file. | 37 |
| 88 | U.S. variants | FERTILIZ stopped the run in a stand without trees. | The species check is skipped. | 5 |
| 89 | All | In mFVS, the Make build kept copies of include files that had been removed. | It deletes them. |  |
| 90 | OC, OP | ORGANON's two hemlock height curves overwrote each other's coefficients. | Each keeps its own. | 30 |
| 91 | All | Restarts lost active CRNMULT settings. | They are saved. | 38 |
| 92 | U.S. variants | FIAVBC wrote before an ecodivision field that had no digits. | Guarded. | 11 |
| 93 | BC | Restarts lost the state of the NISI mistletoe model. | It is saved. | 69 |
| 94 | All | A resumed SVS stand without the fire model divided by zero. | The fire model's state is saved whenever SVS is on. | 39 |
| 95 | OP | Species codes translated to `PB` or `WA` wrote to index zero. | `PB` gives other. White alder gives red alder, and madrone codes give madrone. | 10 |
| 96 | NE | Red spruce kept its poor-site coefficients after one call. | The table is no longer changed. | 28 |
| 97 | EM | Board-foot methods 2 and 7, which only the API can set, used an unset volume. | It starts at zero. | 35 |
| 98 | CR | The Black Hills crown setting carried over to later stands. | It is chosen for each tree. | 29 |
| 99 | CS, LS, ON | Calling CUTSTK itself wrote to a missing argument. | That entry is gone. |  |
| 100 | All | Debug output for automatic regeneration tallies printed an unset date. | It is set. | 92 |
| 101 | BC, ON | FVSSTAND read an unset option for dead trees. | It is zero. | 79 |
| 102 | CS, SN | Potential-fire reports used unset crown-fire types. | The type is blank, and POTTYP is 0. | 43 |
| 103 | All | DEFULMOD without a model number was accepted. | Rejected with FVS04. | 7 |
| 104 | TT | Dead-tree crown ratios could use the wrong point's density. | Each tree uses its own point. | 23 |
| 105 | All | Database text that filled its field was read past the end. | The read is bounded. | 14 |
| 106 | All | SETPTHIN read a point group's name length from the wrong row, and stopped BC and ON. | Corrected. | 9 |
| 107 | AK | A dated VOLUME keyword for a species group stopped the run. | Upstream's change was ported. In every variant, VOLUME and BFVOLUME now apply from the start of the run, and a date is ignored with warning FVS55. |  |
| 108 | All | A species group could contain another group. | Such a member is dropped with FVS29. | 8 |
| 109 | TT, UT, WS | Crown debug output printed an unset height. | It prints the tree's height. | 93 |
| 110 | ON | Crown debug output stopped the run for a top-killed tree. | The format is corrected. | 83 |
| 111 | NE | With MODTYPE, nonstocked stands could read past the initial fuel table. | They use the nonstocked row. | 6 |
| 112 | OC, OP | The run stopped when ORGANON predicted no diameter growth. | The existing lower limit is used. | 4 |
| 113 | BC | The listing showed a height-growth adjustment that was never applied. | The listing is gone. Growth is unchanged. | 71 |
| 114 | ON | FVS_InvReference could be empty with NVEL volume equations. | The rows are written. | 81 |
| 115 | EC | A small-tree diameter check compared a variable with itself. | It uses SO's check. Seedlings that pass 4.5 feet in one cycle can change. | 25 |
| 116 | BC, ON | POTFIRE printed no report. | As for 24. |  |
| 117 | IE | MAICAL debug output read array element zero. | The default species is set first. | 94 |
| 118 | AK | Only the last FIXMORT in a cycle took effect. | All of them do. | 16 |
| 119 | Upstream only | Since `5315d09e`, every simulated fire prints a soil heating report. | Not ported. mFVS prints it only with SOILHEAT. | 105 |
| 120 | ON | Potential fires had no fuel model in years without a fire. | They have one. | 106 |
| 121 | All | The `/=` operator was read as division. | Recognized. | 116 |
| 122 | All | Long database column names were read past the end of their field. | The read is bounded. | 114 |
| 123 | All | A negative species number was accepted without a group. | Rejected with FVS04 or FVS29. | 115 |
| 124 | All | A long ADDTREES command or path could overwrite memory. | The request is canceled. | 32 |
| 125 | BC, ON | Merchantable cubic volume was zero in summaries and removals. | It is reported. | 107 |
| 126 | BC, ON | An mFVS merge cut off the names of the tree, cut and treatment list tables. | The full names are back. Upstream was never affected. |  |
| 127 | All | A new tree kept crown and other values from an earlier tree in its record. | They are cleared. Fuels change slightly. | 112 |
| 128 | OC, OP | When ORGANON rejected a stand, OP used the previous stand's growth. | FVS grows the trees for that cycle. | 112 |
| 129 | BC | The mistletoe tree list started with the previous stand's values. | They start at zero. |  |
| 130 | All | CRNMULT settings continued into later stands. | They are reset. | 112 |
| 131 | All | Restart files left out plant community, stumps, long summary tables and other values. | They are saved. | 108 |
| 132 | All | Restarting from stop point 7 lost the dead trees. | They are saved. | 108 |
| 133 | All | Resuming inside a cycle recalculated values that had changed. | They are kept. | 110 |
| 134 | All | A stopped stand could make a later stand fail. | The scratch file is rewound. | 111 |
| 135 | All | A restart lost the reports of later stands. | Each stand's reports are in the restart file. | 109 |
| 136 | 15 variants with root disease | Reports took merchantable volume from a work array. | They use the tree's merchantable volume. | 113 |
| 137 | All | Five database writers did not release statements. | They do. | 44 |
| 138 | All | Climate attributes, growth distributions and other values continued into the next stand. | They are reset. | 112 |
| 139 | BC | The spatial mistletoe model lost infections when tree records moved. | They move with the tree. | 118 |
| 140 | All | Tripling copied biomass and carbon to the wrong record. | They go to the new record. | 120 |
| 141 | OC, OP | With FIAVBC, sawlog volume and carbon were lost. | They are reported. | 119 |
| 142 | Western U.S. variants | A FIAVBC stand left its sawlog volume to the next stand. | It is cleared. | 112 |
| 143 | ON | Planted conifers were left out of understory counts, which help choose the fuel model. | They are counted. | 121 |
| 144 | ON | The last mean annual increment mixed total and merchantable volume. | It uses merchantable volume. | 122 |
| 145 | U.S. variants | FVSSTAND stopped on a live record of 10,000 or more trees per acre. | The record is written. | 123 |
| 146 | BC, ON | FVSSTAND printed dense records as asterisks. | The format fits. | 124 |
| 147 | BC, ON | Torching used 40.57 trees per acre for top height. | 40.47, or 100 per hectare. | 125 |
| 148 | BC, ON | USECFIM stopped the run when keywords were echoed. | The format is corrected. | 126 |
| 149 | BC, ON | USECFIM stopped without fuel, wind or trees. | These cases are handled. One test set, with a crown base above the tree tops, still stops. | 127 |
| 150 | CS, LS, NE, ON | Height calibration could use another tree's growth. | Growth is zero for trees at their maximum height, which REGENT raises to 0.1 foot. | 128 |
| 151 | BC, ON | USECFIM results depended on the clock and on earlier stands. | The seed is fixed and values are reset. | 129 |
| 152 | All | A fire without intensity or wind stopped the run. | Scorch height is zero. | 130 |
| 153 | BC, ON | FMORTMLT ignored its multiplier and diameter limits. | They are used. | 131 |
| 154 | All | SNAGINIT with a species group stopped the run. | Rejected with FVS04. | 132 |
| 155 | All | SNAGBRK stopped when the second period was not longer than the first. | The second period lasts at least one year. | 133 |
| 156 | All | Five fire keywords overwrote memory when given a species group. | They apply to each species in the group. | 134 |
| 157 | All | FMORTMLT ignored a species group. | It applies to the group. | 135 |
| 158 | U.S. variants | FMORTMLT without a multiplier prevented all fire mortality. | A blank is 1.0. | 136 |
| 159 | AK, BM, CA, CI, LS | FIAVBC kept an equation that VOLEQNUM had entered first. | FIAVBC always sets the FIA equation. | 137 |
| 160 | BC, ON | The removal report listed merchantable volume with the wrong species. | Corrected. | 138 |
| 161 | ON | Net volume removed was the merchantable volume. | Corrected. | 139 |
| 162 | BC | The mistletoe DBH threshold carried over from the previous stand. | It is reset to 1 inch. | 140 |
| 163 | OC, OP | ORGVOLS with ECON used an unset tree number. | It is set. | 141 |
| 164 | CI | Duck Valley and Fort Hall reservations used the Payette forest. | They use Boise and Sawtooth. | 144 |
| 165 | NC | A vegetation code warning was repeated. | Given once. | 146 |
| 166 | CA, NC, OC, SO, TT, UT, WS | A negative habitat number read outside the code list. | Treated as an unknown habitat. | 143 |
| 167 | OP | ORGANON board-foot volume could stop the run for thin, tall trees. | The limiting value is used. | 142 |
| 168 | OC, OP | With FIAVBC, defect was applied differently from the other western variants. | It is applied the same way. | 145 |
| 169 | U.S. variants | A habitat number outside the integer range stopped keyword input. | It follows the usual lookup. | 147 |
| 170 | CR | Negative Region 2 habitat positions were accepted. | Treated as an unknown habitat. | 148 |
| 171 | SN | Debug output printed a stale NVEL status. | It is left out for NVB equations. | 154 |
| 172 | U.S. variants | The establishment total read past the end of its arrays. | It passes the first species' values. Output is unchanged. | 149 |
| 173 | AK | The invalid forest code warning stopped after a valid code. | Every stand is checked. | 150 |
| 174 | BC; all with mistletoe | Restarts lost BC's mortality adjustment row, and the mistletoe rating of dead trees. | Both are saved. Restart files are now format 3. | 155 |
| 175 | BC, ON | A resumed run overwrote `CFIMdebug.txt`. | It adds to the file. | 151 |
| 176 | SO | Planted tree heights used unset arguments. | They are zero. | 153 |
| 177 | SO | White oak growth depended on tree record 27. | Each tree uses its own percentile. `sot01` changes in two stands. | 152 |
| 178 | CA, NC, OC | Since the fuel-model merge of 8 December 2026 (MRG04n), FMCFMD passed FMDYN a section of a named constant, and the temporary copy was written back to read-only storage: with GNU Fortran on Linux, runs that chose fire fuel models stopped with a segmentation fault. | FMDYN takes its read-only arguments as `INTENT(IN)`. Nothing is computed differently. |  |
| 179 | CS, LS, NE, SN | R9CUFT kept NVEL's 2023 underflow guard, which covers only bases below 0.005748 with p above 14. Trees a little more than 17.4 ft tall could still stop the run: in SN with its default equations, sweetgum up to 17.44 ft and elms up to 17.48 ft; with Region 9 equations, shagbark hickory up to 17.41 ft. A Region 8 Nuttall oak equation chosen with VOLEQNUM fails up to 17.59 ft. Found while porting NVEL release 20261210. A test program found 23,826 underflows in 235,200 R9CUFT calls. SN, at production commit `20c747c7`, stopped in R9CUFT for a 5-inch sweetgum 17.42 or 17.45 ft tall and an American elm 17.42 to 17.48 ft tall. | The range test of R9HT and R9DIB (bug 6), applied to each power and to its product with a length. In the same 235,200 calls every volume is unchanged, bit for bit. | 155 |

## Old file names

Older notes and commits use file names from before 8 December 2026:

- Commit `93324025` renamed the `_mod.f90` files outside NVEL. `ie/htgf_ie_mod.f90` is now `ie/htgf_ie.f90`.
- `vbase/crown_family_mod.f90` is now `vbase/crown_shared.f90` if the routine has other implementations.
  Otherwise the name is plain, as in `vbase/sumout.f90`.
- Commit `6c8dfea9` moved ten external wrappers, such as `base/fvs.f90`, to `_ext.f90`.

`git show -M100% --name-status --format= 93324025` lists every rename in the first commit.

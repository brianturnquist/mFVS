# Module migration inventory and ownership

Phase 1 source/design inventory, 17 November 2026. Its source reference is
main `d31a9ff0d0a51e1f0622d0a9b8d431dd310b54c4`, with NVEL
`2503c0de71cb07b7d04c4d2edba38a3ff27237fc`. No simulation procedure, COMMON
declaration, equation, initialization or restart layout changes in this phase.

On 8 December 2026, NAM04 removed `_mod` and `_family` from the file names
outside NVEL, and NAM03 moved ten external wrappers to `_ext.f90`. This
document uses the new names, except in the MOD15 call tables, the first
pilot's design, descriptions of how files were moved, and paths of files
that no longer exist. [FOUND_BUGS.md](FOUND_BUGS.md#old-file-names) explains
how to find a file from its old name.

## Scope and regeneration

The principal migration covered the internal Fortran selected by the 24
per-variant manifests, including metric paths, linked extension stubs,
existing modules and the executable/library adapters. Since SP18 the one
selection is `bin/FVS_sourceList.txt` with `bin/FVS_common_sources.txt`.
GNU Make and GNU CMake are the supported build paths (SP16). Compiler-specific
Windows/Intel aliases and annotations remain compatibility boundaries.
Verify dependency changes on each build path before a migration relies on
it. The [MOD27 reconciliation](#mod27-acceptance-reconciliation) gives the
current counts and the remaining exceptions.

NVEL and ORGANON implementation internals, SQLite, FOFEM and CFIM remain named
library boundaries. Their selected Fortran procedures, shared state and import
sites are indexed, but this principal phase does not rewrite their internals.
The `vorganon`/volume/database/fire adapters on the mFVS side remain in scope.
Standalone NVEL SDK/Visual Studio targets and unselected sources are outside
this migration; a live-manifest exclusion does not authorize their removal.

Make and CMake use one source selection for the executable and shared library.
The clients in `tests/APImemTables` and `tests/APIviaR`, and the C shims in
`base/apisubsc.c`, exercise the public API. `tests/AllCycleActivities` exercises
the executable. Packaging preserves the executable, library and public calling
contracts.

Regenerate or inspect the inventory without retaining a generated archive:

```sh
python3 -B tests/parity/module_inventory.py
python3 -B tests/parity/module_inventory.py --procedure ISTFNB
python3 -B tests/parity/module_inventory.py --common DMMIST
python3 -B tests/parity/module_inventory.py --json
python3 -B tests/parity/test_module_inventory.py
```

The [indexer](tests/parity/module_inventory.py) reads the canonical source lists
and their include lookup view. Each definition has a source/line/scope identity
and a migration family. It records signatures, ENTRY groups,
interfaces, module USE/visibility, DEC ABI annotations, direct calls, known
function references and passed procedures. Each COMMON source layout retains
ordered members, declarations, native include sources, consumers, reference
sites, direct assignments, possible call/I/O mutations and proposed ownership.
SAVE/DATA/declaration-initialized locals, derived types, module objects and
EQUIVALENCE sites are also indexed. Repeated COMMON fragments are joined in
source order; differently named fields in another scope remain separate layouts.

This is a conservative lexical index. CPP alternatives remain visible. PRGPRM
gives storage capacities and the configuration table gives active limits. A possible
mutation is an audit site, not proof of INTENT(OUT). It does not prove alias
safety, branch reachability or readonly DATA tables. The named migration batch
must check those contracts with source inspection and the compiler before it
adds INTENT, changes storage or updates callers. No interfaces are generated
from guessed types. New source roots and unowned COMMON names fail the index.

## Procedure families and compatibility boundaries

The Phase 1 union contained 1,541 selected paths and 1,355 Fortran compilation
sources. It had 2,123 scoped units: 1,903 subroutines, 104 functions, 87 BLOCK
DATA units, 28 modules and one program. There are 366 ENTRY declarations and
31 statement functions. These counts include selected library boundaries and
different native definitions of the same external name.

| Inventory family | Scoped units | Migration treatment |
|---|---:|---|
| MOD09 API | 60 | Executable, command-line, C/Fortran and memory-table adapters; preserve symbols and argument conventions. |
| MOD10 helpers | 4 | Small shared helpers: ISTFNB (MOD07), then 22 leaf helper files in MOD10; ALGEXP moved to MOD11 (see below). |
| MOD11 database | 80 | Input/output bindings and resources, one writer/reader family at a time; procedures in modules since MOD11 (see below). |
| MOD11 input/report/expression | 66 | Keyword readers, reports and expression handling; procedures in modules since MOD11 (see below). |
| MOD12 equations | 487 | Native equation/volume/dispatch families, preserving selected species layouts. |
| MOD13 core | 288 | Stand/cycle control, treatments, tree updates and initialization. |
| MOD13 restart | 22 | Stop/restart adapters and primitive packing; preserve formats. |
| MOD14 extensions | 515 | Separate fire, establishment, sprouts, mistletoe/NISI, root disease, cover, climate, economics and ORGANON adapters. |
| NVEL boundary | 423 | Preserve library internals and their existing module/data contracts. |
| ORGANON boundary | 178 | Preserve library internals, native arrays and persistent helper state. |

MOD08/09/25 are also cross-cutting requirements: a family assignment never
waives ENTRY, callback, exported-symbol or BLOCK DATA work. Expand each family
by named source/routine batches before migration.

Duplicate names across disjoint variant manifests are native implementations,
not duplicate definitions to coalesce. `DGCONS` illustrates an intentional
signature split: the common executable include has no argument, while EM's
include accepts IDTYPE. The index attaches both to the selected DGF host with
their own variant sets. DUBSCR, NATCRS and volume entry contracts likewise
remain selected/native contracts. A module must not unify them by padding or
casting arguments.

Name resolution also distinguishes COMMON/component arrays, local statement
functions and external functions: for example BC's BB coefficient array is
not NVEL's BB function. The real procedure arguments found in the live source
are RANN, ESRANN and SVRANN, passed at 98 sites, all to BACHLO. MOD08a gave
BACHLO's RANGEN dummy the checked interface UNIFORM_DRAW and moved the three
generators into modules, keeping each stream's identity, argument mutation
and draw sequence (see the MOD08 section below). EXMIST's unreachable CBUFF
references were a stub declaration, not a callback; SP08 + MOD14 declared the
buffer as the real routines do (bug 81).
Compiler/runtime calls and CFIM_DRIVER/FM_FOFEM/SQLite calls are named
boundaries in the index.

All existing top-level/ENTRY Fortran symbols are compatibility candidates,
including names not marked DLLEXPORT in source: GNU shared libraries expose
legacy externals without those annotations. Keep external adapters until
MOD09 accounts for their consumers. Preserve C BIND names, DEC aliases, hidden
character lengths, kinds, by-reference/value conventions and exported COMMON
backing storage. The inventory includes 1,317 distinct top-level procedure
names before ENTRY names; that is not a claim that each is a documented API.

### MOD09 API and library boundaries

| Consumer | Contract |
|---|---|
| Executable `MAIN` and embedders | `FVS`, `fvsGetICCode`, command-line and stop/restart entries, and the version/build-info calls. MAIN imports checked interfaces; since MOD13 the FVS and ERRGRO bodies are in FVS_MOD and ERRGRO_MOD, and the external FVS and fvsGetICCode are their wrappers. |
| R, C and other shared-library clients | `Cfvs*` character-pointer adapters and matching Fortran `BIND(C)` entries declared in `base/apisubsc.h`. Fortran callers retain the original external routines and character, array and by-reference conventions. |
| File and in-memory SQLite clients | `fvsSetMemoryTables` and `fvsTable*` exports. The table helpers already have `BIND(C)` interfaces for their SQLite calls. `fvsSetMemoryTables` now imports a checked DBSCLOSE interface. |
| Exported data and supporting libraries | The version entries, SQLite and FOFEM/CFIM exports, and the NVEL/ORGANON boundary. The simulator adapters moved with the database, fire and volume families. No named COMMON export remains. |

`CMDLINE_MOD` owns the GLBLCNTL accessors. `FVS_CONTROL_MOD` owns command
setup, restart and stop-point operations and imports the checked file and
serializer routines. The restart-code and stop-point ENTRY groups retain
their external Fortran adapters in `cmdline_ext.f90`. Since MOD23, `GLBLCNTL_MOD`
holds their shared state and the load-time `fvsRtnCode` value.

`APISUBS_MOD` contains the implementations shared by the Fortran and C
attribute and file adapters. The external adapters preserve their dummy
arguments, character handling and DEC attributes. The C bindings retain
their names and pass-by-reference signatures. See the retained boundary
below for the current wrapper list.

## Shared-state ownership and lifetime

The Phase 1 index found 99 named COMMON blocks in 103 source/scope layouts,
assembled from 116 COMMON statements. DMMIST's fourteen statements appended
one layout. Native dimensions were tied to their selected PRGPRM, and
TAPER and SITEFPRM had separate declaration and alias views.

The owners below are proposed declaration/storage owners. They do not move
initialization into a module declaration. Preserve the existing linked process
storage during the principal migration, and retain the current process/stand/
cycle reset boundaries. A block can mix values with different reset times.
The source index supplies its actual writers and possible mutation sites;
each block batch must resolve member-level resets before moving declarations.

| Proposed owner | Complete COMMON membership |
|---|---|
| MOD22 tree/work (migrated) | ARRAYS, WORKCM |
| MOD23 stand/cycle/input (migrated) | CONTRL, CONCHR, PLOT, PLTCHR, OPCOM, OPCHR, GLBLCNTL, GLBLCNTLC, KEYCOM, CKEYFN, INTREECOM, QFACOM |
| MOD19 reports (migrated) | OUTCOM, OUTCHR, SUMTAB, FVSSTDCM, GENRCM |
| MOD18 screen (migrated) | SCREEN |
| MOD19 visualization (migrated) | SVDATA, SVDEAD, SVRCOM |
| MOD19 database (migrated) | DBSCOM, DBSCHR, DBSTK, DBCHR |
| MOD21 growth/calibration (migrated) | COEFFS, CALCOM, CALDEN, CICOM, HTCAL, MULTCM, PDEN, SSTGMC, STDSTK |
| MOD21 regional/volume (migrated) | BCPLT1, BCPLT2, BECREF, CRCOEFFS, CRCOM, DGCOEFFS, VARCOM, VARCHR, KOTCOM, V23DUB, V2PLOT, SECOM, GGCOM, TAPER, VOLMET, VOLSTD, VOLCHR, FVSVOLCOM |
| MOD21 ORGANON adapter (migrated) | ORGANON |
| MOD20 fire/fuels (migrated) | CFIMCOM, CRBCOM, FMCOM, FMFCOM, FMSVCM, FMBLK2, CWDCOM |
| MOD20 establishment (migrated) | ESCOM2, ESCOMN, ESHAP, ESHAP2, ESHOOT, ESTCOR, ESTREE, ESWSBW |
| MOD20 mistletoe/NISI (migrated) | MISTL, MISTL2, MISTL3, DMBCCM, DMMIST |
| MOD20 root disease (migrated) | PRPDAT, PRPDATD, RDADD, RDARRY, RDCOM, RDCRY, METRIC |
| MOD20 climate (migrated) | CLIMATE, CLIMCHR |
| MOD20 cover (migrated) | CVCOM |
| MOD20 economics (migrated) | ECON, ECON1, ECONSAVE |
| MOD20 other extensions (migrated) | EMCOM, FFCOM, TWIGCOM |
| MOD24 separate RNG streams (migrated) | RANCOM, ESRNCM, DMRNCM, RRANN |
| ORGANON library boundary | SITEFPRM |
| Retired in MOD26 (no includer, no storage) | FMOPCM, HVDNCM |
| Retired in DOR07 (no member referenced) | INFO |

METRIC holds only `LMTRIC`, the root-disease model's metric flag. SP04
deferred it to SP07 as a configuration value, but RDINIT sets it from
`VARACD` for every stand and the root-disease restart saves and restores it,
so it is per-stand root-disease state; its BLOCK DATA value (BC's
`RDBLK1`) only matters before RDINIT runs. MOD20 moved it with the other
root-disease blocks, into METRIC_MOD, which also holds the include's metric
conversion parameters.

PRGPRM, FMPARM and declaration-only parameter definitions form the configuration
layer. Preserve compiled VARIANTCD/LMETRICVAR and every native value/kind/bound;
runtime VARACD is not a substitute before GRINIT. Parameter statements and
derived-type definitions are retained in the include index. DATA alone does
not make a table immutable.

The MOD04 snapshot counted 873 scopes with saved, DATA-initialized or
module-owned objects and 38 scopes with EQUIVALENCE. Persistent local
objects retain their procedure owner and existing process lifetime.
Host-associated state remains attached to its host. The
three mutable NVEL module owners are DEBUG_MOD, R8VLIST and VOLINPUT_MOD;
their imported users/read/write sites are indexed separately. CHARMOD,
CLKCOEF_MOD and MRULES_MOD supply types, rather than mutable instances.
Existing mFVS modules can still use COMMON within their procedures, so an
empty module-global list does not establish a stateless procedure.

Initialization owners include the BLKDAT, CUBRDS, FMCBLK, FMBIOGRP, RDBLK1
and ESBLKD routines that the selected variant's BLKINIT calls once, at
variant selection. Module DATA replaced SVBLKD and DBSBLKD (MOD19), DMBLKD
(MOD20), and KEYWDS and SETGLBLCNTL (MOD23); it is present when the library
loads. MOD25 lists the owners of every migrated block
([MOD25 initialization owners](#mod25-initialization-owners)). Preserve their
linkage and startup timing. GRINIT, keyword
processing and extension initialization own stand setup. Cycle drivers and
extension routines own later updates.
RANSED/RANNGET/RANNPUT and the establishment/SVS/root-disease equivalents
preserve separate seed/reset contracts. Do not replace an initialization
owner with a DATA/default initializer merely because both produce zero in
one test.

Database/file state requires both Fortran and foreign owners. DB_STATE_MOD
and DB_STACK_MOD (formerly DBSCOM/DBSTK, MOD19), CONTRL_MOD and GLBLCNTL_MOD carry
handles, units, case/stand controls and filenames;
`dbsqlite/fvsqlite3.c` owns the process connection/statement arrays dbset and
stmtset. DBSTABLES getters share that statement slot with writers. Preserve
DBSOPEN/DBSCLOSE, stand/case creation, API stop-point access and error cleanup.
CFIM/FOFEM/SQLite private state remains in its named library boundary.

## Aliases, serialization and deferred contracts

GETSTD/PUTSTD alias IOSUM through ROSUM, seeds through two-real buffers,
IDTREE through RDTREE, and WK6 through real/logical/integer work arrays.
The [MOD17 method](#mod17-storage-and-restart-migration) specifies how these
views constrain state moves and how to verify the existing restart stream.

The serializer map also includes `pg/putgetsubs`, cover/economics/fire
GET/PUT pairs, `clim/base/clputget`, `dbsqlite/dbsppget`/`dbsppput`, mistletoe
MSPPGT/MSPPPT, root-disease RDPPGT/RDPPPT and native VARGET/VARPUT. Their actual
primitive transfer calls and buffer arguments are in the procedure index.
Other alias sites include compression/statistics/tree workspaces, label/
expression buffers, BC fitted tables, establishment plot arrays, SVS work
buffers, metric stand input, root-disease seed packing and HTGF tables.
No migration may create a second backing store and synchronize copies.

The corrected reference retains known defects. These are bounded exclusions
or prerequisites for their affected batches, not prerequisites for ISTFNB:

- Bug 66: transaction failure/ownership behavior. Repaired before MOD19
  moved the database state; each batched writer now ends only the
  transaction it began.
- Bugs 52/53 and the remaining R9DIB issue in bug 6: undefined/error inputs in
  the NVEL boundary. Preserve the documented direct-test controls and limits.
- Bug 13 and the remaining undefined/debug paths in bugs 8, 17–19, 36–39,
  45 and 56 (46 and 47 have since been repaired): review the particular
  ENTRY/procedure batch; do not add casts,
  blanket initialization or permissive interfaces to force it through.
- Bug 63: GNU initialization flags miss locals in procedures with ENTRY;
  ordinary output agreement is not a proof that those locals are defined.
- Bug 60 and the other restart gaps were repaired in FIX07. Resumed runs must
  match full runs (`tests/parity/check_restarts.py`).

Deterministic equation/unit/report defects can remain frozen during an
independent structural batch. Its affected paths still need defined,
repeatable comparisons. Record any newly established defect separately.

### MOD17 storage and restart migration

#### One backing store per block

1. Name the block and its declaration owner. Use the current source index to
   find every declaration, alternate view, initializer, writer, reader and
   serializer. Check the actual statements and compiler-selected paths.
   Record the ordered members, kinds, character lengths, dimensions and
   lower bounds. For each view, record which storage elements overlap and
   when they are live. Check documented API consumers, foreign code and
   exported COMMON symbols before changing a link name.
2. Identify the existing initialization and reset points for each member.
   Carry process state through variant selection, stand state through its
   current initialization and restart paths, and scratch storage through
   its current callers. Preserve the storage capacities and the distinct
   active limits from SP05 and SP06. Move assignments with their existing
   initialization owner.
3. Move all consumers together when their views agree. Module-only users
   share one saved declaration. If legacy COMMON users must coexist, the
   module can declare the same named COMMON in the same member order and
   representation. Module and legacy callers then resolve to one linked
   block. Treat a differently named field as a possible alias and trace
   the offsets before moving it. A compiler-rejected overlay stays on the
   original backing store until its entire access path can be converted.
   GNU Fortran rejects EQUIVALENCE with a USE-associated object.
4. Audit both sides of each restart transfer before moving its declaration.
   Record the primitive transfer routine, element count, traversal order,
   guard, and the values consumed by the reader to calculate later counts.
   A temporary serializer buffer can hold the existing bit representation
   for one transfer. The simulation state still has one owner. Preserve the
   reader's write footprint, including on early errors, and the cursor and
   flush behavior. For a signed integer, logical, or seed viewed as real,
   validate the bit representation as well as the resumed result.

#### Restart stream and overlays

`FVS_CONTROL_MOD` writes a native unformatted stream header once, with
the stop code, year, keyword filename length and exactly that many chars.
Each saved stand follows in order. PUTSTD starts its numeric buffer with
120 integer scalars, then the integer arrays, 40 logical scalars and their
arrays, 137 real scalars and the remaining real data. GETSTD restores the
counts before using them for variable-length reads. Preserve the 1024-word
`WK3` buffer, its cursor and the first, continuation and final-transfer
flags at the existing calls. STASH writes whole numeric buffers. DSTASH
uses the saved stream position for the first buffered read when a stand
is reread, then continues in order. After the final numeric flush,
CHPUT/CHGET use a 4096-character buffer. CHWRIT blank-pads the final
character buffer. These records use the build's native representations.
Resume with the same selected variant as the writer.

| Source view | Contract for a later move |
|---|---|
| `OUTCOM_MOD` (`OUTCOM.f90` before MOD19), IOSUM through ROSUM | IOSUM is `INTEGER*4(22,MAXCY1)`. Its real view is `ROSUM(20,MAXCY1)`. Each pair of GETSTD/PUTSTD transfers moves 20 words at `ROSUM(1,I)` for `I=1..ICYC+1`. This is the first `20*(ICYC+1)` consecutive words of IOSUM. Word 21 is IOSUM(21,1), and word 23 is IOSUM(1,2). Keep that prefix and leave the unsaved tail untouched on read. MOD19 moved the view unchanged into OUTCOM_MOD, beside IOSUM. |
| `ARRAYS_MOD` (MOD22), IDTREE through RDTREE | IDTREE is the integer tree ID array. Both serializers transfer its first `ITRN` elements as integers and later repeat those bits through the real alias. Preserve both transfers and their order. |
| `ARRAYS_MOD` (MOD22), WK6 through INTS, LOGICS and REALS | The 120, 40 and 137 elements reuse the start of the same tree-capacity workspace, in successive phases. WK3 is the separate stream buffer. Keep the current workspace owners and audit the last access to each view before changing its use. |
| RNG and primitive packing | `RANN_MOD`, `ESRANN_MOD` and `SVS_STATE_MOD` expose RSEED, ESSEED and SVSED0/1 as two-real-word views of their double-precision seeds. SVSS stays in real scalar slot 108. RDPPPT and RDPPGT pack both double-precision seeds from `RDRANN_MOD`, using SEED0 and SEED1. IF and LF primitives use same-width real/integer or real/logical overlays for individual words. |
| Active slices | Keep the existing counts for `ITRN`, `IPTINV`, `ICYC+1` and the `CFG_*` limits where used. PUTGETSP moves the active species rows of each storage-sized column. PUTGETTR moves the legacy word stream using the active tree count as the column span and the storage tree count as the in-memory stride. |

The numeric extension sequence is VARPUT/VARGET, cover, mistletoe,
root disease, fire, economics, database and climate. XSTORE at
`CFG_MAXPLT` closes the numeric stream. The character pair handles the
base fields and calls database, variant and mistletoe helpers in that
order before the final character. Audit both members of each pair.

| Serializer pair | Branch and layout checks |
|---|---|
| VARPUT/VARGET and VARCHPUT/VARCHGET | Keep their runtime variant dispatch. Preserve the BC character branch and the order of BC plot/coefficient fields. |
| CVPUT/CVGET and MSPPPT/MSPPGT | Cover's logical slot 6 gates the cover pair. Both sides call MISACT before the mistletoe numeric data. Preserve the selected mistletoe character implementation as well. |
| RDPPPT/RDPPGT and FMPPPUT/FMPPGET | Root disease uses logical slot 39 and includes the `RDRANN_MOD` seed words. Fire uses slot 36. GETSTD calls FMSATV with the restored fire flag before reading the fire data. Preserve the fire tree/species extents and snag/SVS object counts. |
| ECNPUT/ECNGET | Preserve the active-species harvest counts and the `ITRN*MAX_LOGS` word prefix of each of the four log arrays. Bug 72 changes that layout if repaired. |
| DBSPPPUT/DBSPPGET and DBSCHPUT/DBSCHGET | Keep the report flags, string lengths and filenames in order. DBSPPGET closes existing connections and restores the reopen signals. DBSCHGET uses the restored strings to reopen resources. Preserve the connection and statement owners. |
| CLPUT/CLGET | GETSTD restores logical slot 38 through CLSETACTV before the climate pair. The active implementation uses the climate-active guard and the recorded year and species counts. Preserve which variants bind the stubs. |

Keep the existing overlays together until their owning batch has a
checked equivalent. OUTCOM_MOD owns the IOSUM prefix view, and MOD22
moved the STATS, compression, establishment and SVS views beside their
backing arrays. STATS still splits its work arrays at `MAXPLT+1` and
`MAXSP+1`. MOD21 resolved BC's TAPER views in LOG_MOD, and the bug 90
repair removed SITEFPRM's differently typed ORGANON views. Defer the remaining local equivalences to their owners.
FIX07 closed the stream gaps and added `RESTART_STATE_MOD`, whose routines
both write and read. Resumed runs must match full runs. Follow the existing restart comparator's UUID
normalization and use exact comparisons with the corrected and immediate
references.

#### MOD18 pilot design

`SCREEN_MOD` in `base/screen.f90` owns the two saved, default-kind
scalars from `/SCREEN/`, `INTEGER JOSCRN` and `LOGICAL LSCRN`. All 32
scopes that use either member import it from the module. The two DB
stand-input scopes had unused includes, which were removed. The new
source is in the canonical Make and CMake selection. The ISTFNB
screen-output fixture imports the module for the current run and takes
the COMMON declaration from the frozen revision for the reference run.

The selected BLKDAT still assigns unit 6 and false at startup. The
U.S., BC and ON INITRE paths implement SCREEN and NOSCREEN. SCREEN
enables output and changes the unit only when a unit is provided.
NOSCREEN disables output while retaining the unit. SUMHED and the two
DISPLY implementations read the settings. PUTSTD and GETSTD keep LSCRN
in logical slot 40. A fresh resume uses the default unit 6 and restores
the screen flag from that slot.

The GNU Phase 7 library exported `screen_` as COMMON data. The documented
API and the in-tree clients have no dependency on that symbol.
The module owns both values directly, and this migration removes the
old data symbol.

For the pilot checkpoint, capture screen output in addition to the
regular deck files. Run IE, BC and ON first, then all 24 defaults against
SP17 and the immediate pre-pilot revision. Save and resume each restart
deck with the two binaries in both directions and use the same-build
resumes as controls. Compare the normalized `.stop` files, generated
reports, typed SQLite results and model exit codes. Include IE `iet01`
with its `iet02` stop, IE `climate`, and the IE/BC/ON near-limit decks.

For a focused screen case, run three otherwise identical IE stands with
`NOTREES`, `NOAUTOES`, inventory year 2000 and two cycles. Begin the stands with
`SCREEN` on unit 76, `NOSCREEN`, and `SCREEN` with no unit, respectively.
Use distinct stand IDs. The continuous run writes only the first and
third headings to unit 76. Stop at point 2 in 2010 and resume in a new
process. The resumed screen rows for the first and third stands go
to unit 6. Compare each mode to its corresponding reference run.
Require the live pilot selection to have one module declaration and
no independent duplicate storage. Rerun the public library checks.

MOD17 evidence on macOS arm64 with GNU Fortran 15.2. The unchanged
Phase 7 model matched SP17 and immediate `cbbd63f6` for all 24 defaults,
including the 29 normalized restart files. The six focused restart
cases above, including the screen case, passed both mixed-build resumes
and both same-build controls. The continuous screen fixture passed on
both builds. A disposable compiler probe reproduced the single-store
SCREEN bridge, detected a planted second store, and checked all 41
IOSUM prefix lengths and the untouched tail when restoring a shorter
prefix. The planted row-stride change failed the control.

#### MOD19 report, visualization and database state

Bug 66 was repaired first, as its own step. `DB_TRANSACTION_MOD`
(`dbsqlite/db_transaction.f90`) gives the 12 batched writers
DB_BEGIN, DB_COMMIT and DB_ROLLBACK, through a checked `BIND(C)` interface to
`fsql3_exec`. A writer commits or rolls back only a transaction its own BEGIN
opened. Each writer still prepares and finalizes its own statements. FIX08 gave
six more writers the same calls and added `DB_TEXT_MOD`, whose `SQL_TEXT` doubles the
quotes in stand IDs.

The state then moved in three groups by the MOD17 method. Each owner module
declares the members of the blocks it replaces, in their original order,
with the same names, types, kinds and dimensions. No named COMMON remains
for these blocks. The modules replace the include files in the canonical
Make and CMake selections.

| Group | Former blocks | Owner | Notes |
|---|---|---|---|
| Reports | OUTCOM, OUTCHR | `OUTCOM_MOD` (`base/outcom.f90`) | Also owns ROSUM, the real view of IOSUM's first 20 rows that GETSTD and PUTSTD declared locally. |
| Reports | SUMTAB | `SUMTAB_MOD` (`base/sumtab.f90`) | Summary history and accumulators. |
| Reports | FVSSTDCM | `FVSSTD_STATE_MOD` (`base/fvsstd_state.f90`) | KOLIST and FSTOPEN. The selected BLKDAT still assigns 27 and false. |
| Reports | GENRCM (inline) | `GENRPT_MOD` | JOSCRT, NRPTS and IFOPN are saved module variables. Only the GENRPT entries use them. |
| Visualization | SVDATA, SVDEAD, SVRCOM | `SVS_STATE_MOD` (`base/svs_state.f90`) | Also owns SVSED0 and SVSED1, the two-real views of the SVS seeds. `DATA NIMAGE/0/` replaces SVBLKD. |
| Database | DBSCOM, DBSCHR | `DB_STATE_MOD` (`dbsqlite/db_state.f90`) | Connection indices, report switches, filenames, string lengths and CASEID. DBSBLKD's five DATA values moved with them. DOR07 removed the unused tree-input buffer. |
| Database | DBSTK, DBCHR | `DB_STACK_MOD` (`dbsqlite/db_stack.f90`) | Subfile names and traversal limits for database stand input. |

Each scope imports only the members it references, including references from
its contained procedures. 226 scopes import the new modules: 42 OUTCOM_MOD,
31 SUMTAB_MOD, 30 FVSSTD_STATE_MOD, 34 SVS_STATE_MOD, 78 DB_STATE_MOD and
11 DB_STACK_MOD. The other 87 includes were in scopes that used no member
and were removed: 82 of OUTCOM, two of SUMTAB, two of the SVS files and one
of DBSCOM. DBSBLKD and SVBLKD were removed, leaving DMBLKD, KEYWDS and
SETGLBLCNTL as the shared BLOCK DATA units.

The module DATA statements give the values the BLOCK DATA units gave at
load time. Nothing resets them on variant selection, as before. GETSTD and
PUTSTD transfer the same members in the same order. They use ROSUM and the
SVSED views through the owner modules. DBSPPPUT/DBSPPGET and
DBSCHPUT/DBSCHGET keep their order and reopen behavior. Connections and
prepared statements stay in `dbsqlite/fvsqlite3.c`. The integer indices in
DB_STATE_MOD are the Fortran handles. The writers' other `fsql3_*` calls
remain implicit foreign calls; giving them checked interfaces is a separate
change.

The Phase 7 library exported these blocks as COMMON data symbols
(`outcom_`, `dbscom_` and the others). The documented API and the in-tree
clients do not use them, and this migration removes them.
`fvsSummary`, `fvsStandIDC` and `fvsSVSDimSizes` import the module members
they read.

The poisoned-storage mode covers only COMMON storage. The eight SVS arrays
sized by a poisoned dimension are no longer covered: HRATE, YHFHTH and
YHFHTS by MAXSP, SVMSAVE by MAXTRE, and X1R1S, X2R2S, Y1A1S and Y2A2S by
MAXPLT. OUTCOM, SUMTAB and the database blocks had no such arrays.

No regression deck writes FVSSTAND output. A two-stand IE fixture was
therefore built from `IECoreOptions.key`. It adds FVSSTAND output, SVS
files, ECHOSUM and database output for the first stand, and rewinds the
tree file for the second stand. Its resumed runs showed bug 87:
FVSSTAND output after a fresh resume goes to `fort.27`. That behavior is
the same in the previous build and in original F77.

#### MOD20 extension state

Before MOD20, `tests/parity/poison_storage.py` was extended to poison the
inactive tails of public module arrays as well as COMMON arrays. It reads
each selected module's specification part. It leaves out private and
parameter arrays, interface dummies and type components. In each
equivalence group it poisons only the first-declared name, so an integer
view cannot replace a real array's signalling NaN. Its fixture plants
module reads as well as COMMON reads. The MOD20 tree poisons the same 364
arrays as `e04c9d7b`. The 143 extension arrays among them are now in modules.

The extension blocks moved by the MOD17 method in eight groups, one owner
module per include file. Each scope imports only the members that it or a
contained procedure references. Members keep their names, types, kinds
and dimensions.

| Group | Former blocks (include) | Owner |
|---|---|---|
| Fire/fuels | FMCOM | `FMCOM_MOD` (`fire/base/fmcom.f90`) |
| | FMFCOM, CRBCOM, CFIMCOM (`FMFCOM.f90`) | `FMFCOM_MOD` (`fire/base/fmfcom.f90`) |
| | FMBLK2 (`FMPROP.f90`) | `FMPROP_MOD` (`fire/base/fmprop.f90`) |
| | FMSVCM | `FMSVCM_MOD` (`fire/base/fmsvcm.f90`); imports MXSVOB from SVS_STATE_MOD |
| | CWDCOM | `CWDCOM_MOD` (`base/cwdcom.f90`); crown-width coefficients |
| Establishment | ESCOM2, ESCOMN, ESHAP, ESHAP2, ESHOOT, ESTCOR, ESTREE, ESWSBW | One `<include>_MOD` each, in `base/` |
| Mistletoe/NISI | MISTL, MISTL2, MISTL3 (`MISCOM.f90`) | `MISCOM_MOD` (`mistoe/miscom.f90`) |
| | DMMIST, DMBCCM (`DMCOM.f90`) | `DMCOM_MOD` (`canada/newmist/dmcom.f90`) |
| Root disease | RDADD | `RDADD_MOD` (`rd/rdadd.f90`) |
| | RDARRY, RDCRY | `RDARRY_MOD`, `RDCRY_MOD` (`rd/`) |
| | RDCOM, PRPDAT, PRPDATD (`RDCOM.f90`) | `RDCOM_MOD` (`rd/rdcom.f90`) |
| | METRIC | `METRIC_MOD` (`base/metric.f90`); also the metric conversion parameters |
| Climate | CLIMATE, CLIMCHR | `CLIMATE_MOD` (`clim/base/climate.f90`) |
| Cover | CVCOM | `CVCOM_MOD` (`covr/cvcom.f90`) |
| Economics | ECON, ECON1 (`ECNCOM.f90`), ECONSAVE (`ECNCOMSAVES.f90`) | `ECON_MOD`, `ECNCOM_MOD`, `ECNCOMSAVES_MOD` (`econ/`) |
| Other | EMCOM, TWIGCOM | `EMCOM_MOD`, `TWIGCOM_MOD` (`base/`) |
| | FFCOM (inline in FFERT_BASE) | Saved module variables of `FFERT_BASE_MOD` |

958 scopes import the new modules. Another 223 includes were in scopes that
used no member and were removed. One include sat in an interface body, ECVOL_IFACE
in `dispatch/execon.f90`, which now imports MAX_LOGS. ECNCOMSAVES_MOD
imports MAX_KEYWORDS from ECNCOM_MOD.

Some storage needed specific handling:

- DMCOM and RDADD also held MOD24's random-number blocks. DMRNCM and RRANN
  stayed in COMMON, in the new includes `canada/newmist/DMRNCM.f90` and
  `rd/RRANN.f90`, used by seven scopes. MOD24 moved them into DMRANN_MOD and
  RDRANN_MOD and deleted both includes.
- DMCOM's SEQUENCE type BIOCONTROL_DESCRIPTION is now defined once in
  DMCOM_MOD and exported by name; its components are not exported. DMBLKD's
  thirteen Shd1 statements and ShdPtr became module DATA, leaving KEYWDS and
  SETGLBLCNTL as the shared BLOCK DATA units.
- CLIMATE.f90 gave array bounds in its COMMON statements. CLIMATE_MOD
  declares them in the type statements and includes PRGPRM.
- ESHAP2_MOD owns integer views of ESB1, PNN, PROB1 and SUMPRB, which
  ESIN_ESTB, ESINIT_CI, ESINIT_ESTB, ESPLT1 and ESPLT2 had declared through
  local EQUIVALENCE statements. Those scopes import the views under their
  former local names, for example `NSTK => SUMPRB_INT`, so their code is
  unchanged. ESIN_STRP and ESINIT_STRP do not include ESHAP2; their
  equivalences are local and stay.
- FMOPCM and HVDNCM are declared in include files that no scope includes, so
  no storage links them. They were left unchanged.

No restart transfer depends on COMMON layout. All 926 transfers of a MOD20
member go through the IF/BF/LF/CH primitives, and each stays within that
member's own storage for the counts the model allows. The serializer pairs
transfer the same values in the same order.
The module inventory now treats a module variable passed as an argument as
data. FMPPGET and FMPPPUT pass FMCOM_MOD's GROW, which shares its name with
a procedure.

No regression deck restarts the cover, root-disease, NISI biocontrol or
fertilizer state. The MOD20 check used four focused decks: IE
`DBReportTest`, an IE two-stand deck with COVER, CANOPY and SHRUBS, BC
`BCBiocontrol`, and `akt01.key` with FERTILIZ in 2000. Each was stopped and
resumed within and across builds. The fertilizer deck needs its tree file
under the keyword file's name. Without trees, the treatment shows bug 88.
FFCOM's treatment date and parameters are not in the restart data, as in
original F77.

#### MOD21 variant-specific state and tables

| Group | Former blocks | Owner |
|---|---|---|
| Growth and calibration | CALCOM, CALDEN, CICOM, COEFFS, HTCAL, MULTCM, PDEN, SSTGMC, STDSTK | One `<include>_MOD` each, in `base/` |
| Regional | GGCOM, KOTCOM, SECOM, VARCOM, VARCHR | `GGCOM_MOD`, `KOTCOM_MOD`, `SNCOM_MOD`, `VARCOM_MOD`, all in `base/` |
| AK crown ratio | CRCOM | `CRCOEF_MOD` (`ak/crcoef.f90`) |
| BC plot and site | BCPLT1, BCPLT2, CRCOEFFS, DGCOEFFS, V23DUB, V2PLOT | `BCPLOT_MOD` (`canada/bc/bcplot.f90`) |
| BC site and volume | BECREF, TAPER, VOLMET | Saved variables in `BECSET_MOD`, `LOG_MOD` and `MIN_MOD`, respectively. All are private except `JBECY`, which restart files hold |
| Volume | VOLSTD, VOLCHR, FVSVOLCOM | `VOLSTD_MOD` (`base/volstd.f90`) and private saved variables in `FVSVOL_VVOLUME_MOD` |
| OC and OP ORGANON adapter | ORGANON | `ORGANON_MOD` (`vorganon/organon.f90`) |

The 17 includes moved to modules with their declarations intact. BC's
derived types keep their SEQUENCE layouts, including the 15-species
components and padding fields. ORGANON's FVS-side arrays keep their
2,000-tree and other fixed native dimensions. Variant BLKDAT and GRINIT
still initialize their existing members. AK's eight DATA statements moved
from CROWN_AK to CRCOEF_MOD, with the four coefficient tables initialized
in native species order and the existing defaults for all storage slots.
The 305 importing scopes use the same backing variables as the writers.

BC's VLM uses LOG's saved HH, which it formerly declared as HT through
TAPER. BC's restart still writes derived-type fields separately and uses
the same active counts. GETSTD/PUTSTD, CHGET/CHPUT and the numeric and
character pairs in VARGET/VARPUT retain their transfers and order.
The library's INFO stayed at the ORGANON boundary until DOR07 removed it.
FIX05 removed SITEFPRM with the repair of [bug 90](FOUND_BUGS.md#90-organons-western-hemlock-curves-overwrite-each-others-cached-coefficients).
AK's active CRNMULT settings remain outside the restart payload, as
documented in [bug 91](FOUND_BUGS.md#91-an-ak-restart-loses-active-crown-ratio-multipliers).

#### MOD22 tree arrays and shared workspaces

`WORKCM_MOD` owns IWORK1 and WORK1–WORK3 for calibration, mortality,
cover and stand visualization. SVCMP1 clears WORK1's integer view before
SVCMP2 records moves and SVCMP3 updates the objects. SVTDEL uses the same
view to flag deleted records. GRINIT, DGDRIV and the other callers keep
their existing initialization and scratch-array writes.

`ARRAYS_MOD` owns the 60 former COMMON members, with the same kinds and
dimensions, including `DAMSEV(6,MAXTRE)` and `HT2TD(MAXTRE,2)`. Tree
input, sorting, compression, tripling and deletion keep the existing
record order and use the active `CFG_MAXTRE` and `CFG_MAXTP1` bounds.
The procedure scopes that need a second view import it by its former
local name.

| Consumer | Shared storage |
|---|---|
| GETSTD, PUTSTD | IDTREE and RDTREE share the full tree array. Both transfers use `ITRN`. The integer, logical and real scalar groups use the first 120, 40 and 137 words of WK6. WK3 stays separate and uses the 1,024-word record size. |
| COMPRS | Five double-precision observations occupy the first ten words of WK6. The observations are consumed before WK6 is reused for distances. |
| ESFLTR, BMSTAGE | Integer sort views of WK5 and, for ESFLTR, WK6. |
| PTBAL | Integer indices in the first `MAXPLT` words of WK6. |
| HTGSTP | OPGET writes WK6 and the TOPKILL and HTGSTOP handling reads words 2 through 6 as scalar parameters. |
| STATS | Each of WK3 and WK4 holds two `MAXPLT` sections, and each of WK5 and WK6 holds two `MAXSP` sections. The active plot and species counts still bound the calculation. |

The alias probe checked addresses, offsets, and integer, real, logical
and double-precision views. The five-dimension poison run covers the
same 364 arrays, including 59 ARRAYS and four WORKCM members. It writes
each backing array once. LBIRTH is logical and retains its previous
exclusion. MOD22 removed the two COMMON data symbols. The executable
and documented shared-library entry points use the new owners.

#### MOD23 stand and cycle control

| Owner | State and initialization |
|---|---|
| `CONTRL_MOD` | CONTRL and CONCHR. GRINIT, INITRE and the keyword readers retain their default and override sites. SET_VARIANT_CONFIG sets `VARACD`, and CHGET restores it from a restart. CHPUT and the reports still use that field. |
| `PLOT_MOD` | PLOT and the former PLTCHR members. Plot attributes and species tables retain their existing writers and active extents. |
| `OPCOM_MOD` | OPCOM and OPCHR. OPINIT still resets the schedule. EVTACT and OPNEWC import the first 80 characters of `WKSTR3` as `RECORD` through a shared EQUIVALENCE view. |
| `GLBLCNTL_MOD` | GLBLCNTL and GLBLCNTLC. The old SETGLBLCNTL value `fvsRtnCode = -1` is present at load time. The command and restart routines retain their other assignments. |
| `KEYCOM_MOD` | KEYCOM. The eight old KEYWDS DATA ranges populate `TABLE` at load time. The variant initializers retain their keyword overrides. |
| `KEYRDR_MOD`, `INTREE_MOD`, `CUTQFA_MOD` | Private saved storage replaces CKEYFN, INTREECOM and QFACOM. KEYFN supplies the next keyword heading, INTREE uses the saved species field, and CUTQFA and CYCQFA share the diameter class workspace. |

GETSTD, PUTSTD, CHGET, CHPUT, VARGET and VARPUT retain their transfer
order, extents and types. MOD23 retained the PLTCHR layout while the FIAVBC
validator could write one byte before ECOREG. Phase 9 repaired the validator
and retired PLTCHR. All users reach the fields through `PLOT_MOD`.
[FIAVBC bug 92](FOUND_BUGS.md#92-fiavbc-writes-before-an-ecodivision-field-that-contains-no-digits)

#### MOD24 random-number streams and saved helpers

| Stream and owner | Initialization, reset and restart |
|---|---|
| Base, `RANN_MOD` (formerly RANCOM) | The 24 BLKDAT routines still set `S0` and `SS`. RANSED retains the last supplied starting seed in `SS`. RANNGET and RANNPUT access `S0`. PUTSTD and GETSTD transfer `S0` through `RSEED(2)` at the same point in the stream. |
| Establishment, `ESRANN_MOD` (formerly ESRNCM) | ESBLKD sets `ESS0` and `ESSS`. The stand initializers reset from `ESSS` through ESRNSD. An explicit reseed changes `ESS0` and leaves the default `ESSS` available for the next reset. `ESSEED(2)` is the restart view of `ESS0`. |
| BC NISI, `DMRANN_MOD` (formerly DMRNCM) | DMINITBC supplies `DMS0` and `DMSS`. The DMSED keyword reseeds this stream through DMRNSD. No restart routine saves this stream or the rest of the NISI state; the mistletoe pair carries only the older `JRAN` field. [Bug 93](FOUND_BUGS.md#93-a-bc-restart-loses-the-nisi-dwarf-mistletoe-model-state) |
| Root disease, `RDRANN_MOD` (formerly RRANN) | RDINIT supplies the stand defaults and RDRANI applies the selected seed. RDPPPT and RDPPGT keep `SS` in real scalar slot 5 and transfer `SEED0(2)` and `SEED1(2)` in their legacy order. |
| Visualization, `SVS_STATE_MOD` (migrated in MOD19) | SVRANN and its ENTRY points continue to use `SVS0`, `SVS1` and `SVSS`, with the existing word views in the stand restart files. |

The stand and root-disease word views remain EQUIVALENCE overlays in their
owners. The serializers use those views directly, so a read updates the
generator's double-precision state without a separate copy or conversion.
BACHLO keeps the same callback interface and advances whichever stream it
receives. Fire and other callers sharing the base stream still call RANN.

MOD24 moved no procedure-local state. Before and after MOD24, the live index
lists the same 870 procedure scopes with SAVE or DATA-initialized locals,
with the same members. The only new module owners are the four streams
above. The COMMON blocks left in the index are FMOPCM, HVDNCM, INFO,
SITEFPRM and the PLTCHR layout kept in PLOT_MOD. GETSED keeps its
clock-seed counter `I4` under local SAVE/DATA with the original value 100.
RDRANP's cached `OLDPRP`
and `CDF` keep their RDCOM_MOD owner from MOD20. The database UUID
generator's saved initialization flag stays local to UUIDGEN. CFIM's
file-scope `idum` and the C library generator it seeds stay inside the CFIM
boundary.

#### MOD25 initialization owners

The 71 modules below own the storage of the 95 SP17 COMMON blocks with
storage. `module_inventory.STATE_OWNERS` records the owner of each block.
The table is generated from the source index:

```sh
python3 -B tests/parity/check_state_images.py --owners
```

| Owner | Former blocks | Load-time DATA | Variant selection | Stand initialization | Restart readers | Other writers |
|---|---|---|---|---|---|---:|
| `ARRAYS_MOD` | ARRAYS |  |  | INITRE_VBASE, INITRE_xx (2) |  | 166 |
| `BCPLOT_MOD` | BCPLT1, BCPLT2, CRCOEFFS, DGCOEFFS, V23DUB, V2PLOT |  | BLKDAT_xx (1) | GRINIT_xx (1) | VARCHGET | 8 |
| `BECSET_MOD` | BECREF |  |  |  |  | 1 |
| `CALCOM_MOD` | CALCOM |  |  | GRINIT_VBASE, GRINIT_xx (20) | GETSTD | 26 |
| `CALDEN_MOD` | CALDEN |  |  |  | GETSTD | 3 |
| `CICOM_MOD` | CICOM |  | BLKDAT_xx (1) | GRINIT_xx (1) |  | 2 |
| `CLIMATE_MOD` | CLIMATE, CLIMCHR |  |  | CLINIT_BASE | CLGET_BASE | 7 |
| `COEFFS_MOD` | COEFFS |  | BLKDAT_xx (24) | GRINIT_VBASE, GRINIT_xx (20), INITRE_VBASE, INITRE_xx (2) | GETSTD | 73 |
| `CONTRL_MOD` | CONCHR, CONTRL |  | BLKDAT_xx (24) | GRINIT_VBASE, GRINIT_xx (20), INITRE_VBASE, INITRE_xx (2) | GETSTD | 112 |
| `CRCOEF_MOD` | CRCOM | 8 |  |  |  | 1 |
| `CUTQFA_MOD` | QFACOM |  |  |  |  | 1 |
| `CVCOM_MOD` | CVCOM |  |  | CVINIT_COVR | CVGET_xx (1) | 10 |
| `CWDCOM_MOD` | CWDCOM |  |  | GRINIT_VBASE, GRINIT_xx (20), INITRE_VBASE, INITRE_xx (2) |  | 0 |
| `DB_STACK_MOD` | DBCHR, DBSTK |  |  | DBINIT | GETSTD | 1 |
| `DB_STATE_MOD` | DBSCHR, DBSCOM | 5 |  | DBSINIT | DBSCHGET, DBSPPGET | 51 |
| `DMCOM_MOD` | DMBCCM, DMMIST | 2 |  | DMINIT, MISIN0_xx (1) |  | 13 |
| `DMRANN_MOD` | DMRNCM |  |  | DMINIT |  | 1 |
| `ECNCOMSAVES_MOD` | ECONSAVE |  |  |  | ECNGET_xx (1) | 7 |
| `ECNCOM_MOD` | ECON1 |  |  | ECINIT_ECON | ECNGET_xx (1) | 10 |
| `ECON_MOD` | ECON |  | BLKDAT_xx (24) | GRINIT_VBASE, GRINIT_xx (20) | GETSTD | 1 |
| `EMCOM_MOD` | EMCOM |  |  |  |  | 2 |
| `ESCOM2_MOD` | ESCOM2 |  | ESBLKD |  |  | 13 |
| `ESCOMN_MOD` | ESCOMN |  | BLKDAT_xx (24) |  | GETSTD | 8 |
| `ESHAP2_MOD` | ESHAP2 |  |  | INIT_ESTABLISHMENT | GETSTD | 5 |
| `ESHAP_MOD` | ESHAP |  | ESBLKD | INIT_ESTABLISHMENT | GETSTD | 19 |
| `ESHOOT_MOD` | ESHOOT |  |  |  |  | 2 |
| `ESRANN_MOD` | ESRNCM |  | ESBLKD |  |  | 1 |
| `ESTCOR_MOD` | ESTCOR |  |  |  |  | 21 |
| `ESTREE_MOD` | ESTREE |  |  |  |  | 18 |
| `ESWSBW_MOD` | ESWSBW |  |  | INIT_ESTABLISHMENT |  | 2 |
| `FFERT_BASE_MOD` | FFCOM |  |  |  |  | 1 |
| `FMCOM_MOD` | FMCOM |  |  | FMINIT, FMVINIT_BASE, FMVINIT_xx (19) | FMPPGET | 93 |
| `FMFCOM_MOD` | CFIMCOM, CRBCOM, FMFCOM |  |  | FMINIT, FMVINIT_BASE, FMVINIT_xx (19) | FMPPGET | 69 |
| `FMPROP_MOD` | FMBLK2 |  | FMBIOGRP, FMCBLK |  |  | 0 |
| `FMSVCM_MOD` | FMSVCM |  |  |  | FMPPGET | 4 |
| `FVSSTD_STATE_MOD` | FVSSTDCM |  | BLKDAT_xx (24) |  | GETSTD | 2 |
| `FVSVOL_VVOLUME_MOD` | FVSVOLCOM |  |  |  |  | 1 |
| `GENRPT_MOD` | GENRCM |  |  |  |  | 1 |
| `GGCOM_MOD` | GGCOM |  | BLKDAT_xx (3) | GRINIT_xx (6) | GETSTD | 8 |
| `GLBLCNTL_MOD` | GLBLCNTL, GLBLCNTLC | 1 |  |  |  | 9 |
| `HTCAL_MOD` | HTCAL |  | BLKDAT_xx (24) | GRINIT_VBASE, GRINIT_xx (20), INITRE_VBASE, INITRE_xx (2) | GETSTD | 4 |
| `INTREE_MOD` | INTREECOM |  |  |  |  | 1 |
| `KEYCOM_MOD` | KEYCOM | 1 |  |  |  | 0 |
| `KEYRDR_MOD` | CKEYFN |  |  |  |  | 1 |
| `KOTCOM_MOD` | KOTCOM |  | BLKDAT_xx (1) |  |  | 3 |
| `LOG_MOD` | TAPER |  |  |  |  | 1 |
| `METRIC_MOD` | METRIC |  | RDBLK1_xx (1) | RDINIT_xx (1) | RDPPGT_xx (1) | 0 |
| `MIN_MOD` | VOLMET |  |  |  |  | 0 |
| `MISCOM_MOD` | MISTL, MISTL2, MISTL3 |  |  | MISIN0_MISTOE, MISIN0_xx (1) | MSPPGT_MISTOE | 34 |
| `MULTCM_MOD` | MULTCM |  |  | GRINIT_VBASE, GRINIT_xx (20) |  | 4 |
| `OPCOM_MOD` | OPCHR, OPCOM |  |  | GRINIT_VBASE, GRINIT_xx (20), OPINIT | GETSTD | 29 |
| `ORGANON_MOD` | ORGANON |  |  | GRINIT_xx (2) |  | 16 |
| `OUTCOM_MOD` | OUTCHR, OUTCOM |  |  | INITRE_VBASE, INITRE_xx (2) | GETSTD | 7 |
| `PDEN_MOD` | PDEN |  | BLKDAT_xx (24) |  | GETSTD | 2 |
| `PLOT_MOD` | PLOT, PLTCHR |  | BLKDAT_xx (24) | GRINIT_VBASE, GRINIT_xx (20), INITRE_VBASE, INITRE_xx (2) | GETSTD | 137 |
| `RANN_MOD` | RANCOM |  | BLKDAT_xx (24) |  |  | 1 |
| `RDADD_MOD` | RDADD |  |  | RDINIT_xx (1) | RDPPGT_xx (1) | 22 |
| `RDARRY_MOD` | RDARRY |  |  | RDINIT_xx (1) |  | 17 |
| `RDCOM_MOD` | PRPDAT, PRPDATD, RDCOM |  | RDBLK1_xx (15) | RDINIT_xx (1) | RDPPGT_xx (1) | 44 |
| `RDCRY_MOD` | RDCRY |  |  | RDINIT_xx (1) |  | 3 |
| `RDRANN_MOD` | RRANN |  |  | RDINIT_xx (1) | RDPPGT_xx (1) | 2 |
| `SCREEN_MOD` | SCREEN |  | BLKDAT_xx (24) | INITRE_VBASE, INITRE_xx (2) | GETSTD | 0 |
| `SNCOM_MOD` | SECOM |  |  | GRINIT_xx (1) |  | 2 |
| `SSTGMC_MOD` | SSTGMC |  |  |  | GETSTD | 3 |
| `STDSTK_MOD` | STDSTK |  |  |  |  | 17 |
| `SUMTAB_MOD` | SUMTAB |  |  | GRINIT_VBASE, GRINIT_xx (20) | GETSTD | 3 |
| `SVS_STATE_MOD` | SVDATA, SVDEAD, SVRCOM | 1 |  | SVINIT | GETSTD | 20 |
| `TWIGCOM_MOD` | TWIGCOM |  |  | GRINIT_xx (1) |  | 1 |
| `VARCOM_MOD` | VARCHR, VARCOM |  | BLKDAT_xx (11) | GRINIT_VBASE, GRINIT_xx (20), INITRE_VBASE, INITRE_xx (2) | GETSTD | 37 |
| `VOLSTD_MOD` | VOLCHR, VOLSTD |  | CUBRDS | GRINIT_VBASE, GRINIT_xx (20), INITRE_VBASE, INITRE_xx (2) | GETSTD | 31 |
| `WORKCM_MOD` | WORKCM |  |  | GRINIT_VBASE, GRINIT_xx (20) |  | 8 |

The columns are lifetimes, in order:

- **Load-time DATA** counts the members that module DATA or a declaration
  initializer sets. These values are present when the library loads, as the
  BLOCK DATA values were in SP17. No member with module DATA is also assigned
  by a selection routine, so the two never conflict.
- **Variant selection** names the routines that the selected BLKINIT calls
  once, from INITIALIZE_VARIANT. Selecting the same variant again does not
  call it, and selecting another is refused, so these values also last for
  the process.
- **Stand initialization** names GRINIT, the INITRE keyword pass and the
  extension initializers that each new stand runs.
- **Restart readers** names the restart routines that assign members
  directly. GETSTD and the extension readers also restore arrays through the
  IFREAD, BFREAD, LFREAD and CHREAD primitives, which the index records as
  possible call mutations rather than assignments.
- **Other writers** counts the remaining scopes that assign members during
  cycles or as call workspace. A module with no initializer column holds
  state that its routines write before reading it, such as CUTQFA_MOD's
  diameter classes, LOG_MOD's taper values and KEYRDR_MOD's keyword heading.
  Its storage starts at zero, as the COMMON storage did.

`check_state_images.py` compares the storage itself with SP17. It builds a
probe into disposable SP17 and working-tree snapshots. On the SP17 side the
probe declares each COMMON from its include file, or from the inline
declarations in the SP17 index. On the working-tree side it imports each
member from its owner module. LOC and SIZEOF give the address and size of
each of the 1,817 members. The 36 private module variables are found in the
library symbol table, and RDRANN_MOD's private S1 is measured through its
public EQUIVALENCE view SEED1. A traced process then hashes every member:

- when the library has loaded, before any call;
- after variant selection;
- after the command line is set;
- after every return from FVS.

Each deck invocation in the 24 `tests/FVSxx` makefiles runs through this
trace in place of the executable, with the makefile's other commands left
as they are. An invocation without `--stoppoint` or `--restart` stops at every
stop point, so the trace covers each stand's initialization, every cycle and
the next stand. Invocations that write or read restart files run without
extra stops, so the restart stream is the same as the program's. SP17 runs
twice; a member that differs between those two runs is masked and listed.

The static part requires one declaration per member in its owner, equal
sizes, no address overlap that SP17 did not have and no exported COMMON
symbol other than PLTCHR, INFO and SITEFPRM. Six names occur in two SP17
blocks: CRAREA (CVCOM and DMMIST), IHTYPE and IPHYS (CVCOM and ESHAP), and
S0, S1 and SS (RANCOM and RRANN). Each block's owner declares its own copy,
as SP17 had separate storage. A declaration of a member's name in any other
module fails the check.

Result, 4 December 2026, on macOS arm64 with GNU Fortran 15.2: all 24
defaults matched SP17 in all 138 deck invocations and 14,585 checkpoints,
about 13.6 MB of state at each. Only DBSCHR's CASEID, the run's UUID, was
masked. Fourteen members are already nonzero at load: the AK crown-ratio
tables, `fvsRtnCode`, the keyword table, DBSBLKD's four values and DMBLKD's
shading tables. 82 first become nonzero at selection, 16 at the command line
and 1,296 during the run. 409 stay zero in every deck.

Four planted changes on IE each failed at the expected point: an AK DATA
value at load, an IE BLKDAT value at selection, an IE GRINIT default at the
first stand return, and a GETSTD restore only in the four resumed
invocations. A second module declaration of JOSCRN failed the static check.

#### MOD26 retired includes and remaining COMMON

FMOPCM and HVDNCM were COMMON declarations for the Parallel Processing
Extension, which is not part of this repository. No scope included them, so
neither library had their storage; FMSNGL supplied only their MXSTND and
NOSTND bounds. MOD26 removed the three includes from the source and include
lists and deleted them. An incremental Make build after the removal compiled
and linked nothing and removed their staged copies from `bin/FVS_buildDir`.

The selected Fortran includes outside NVEL are now PRGPRM, FMPARM and RDPARM,
which declare named constants only. NVEL's `.inc` tables belong to that
library. The named COMMON blocks still in the selection are:

| Block | Owner | Reason |
|---|---|---|
| PLTCHR | `PLOT_MOD` | MOD26 retained the layout because the validator could write before ECOREG. Phase 9 retired it after the FIAVBC fix. [Bug 92](FOUND_BUGS.md#92-fiavbc-writes-before-an-ecodivision-field-that-contains-no-digits) |
| INFO, SITEFPRM | ORGANON library | Library boundary. DOR07 later removed INFO, which nothing referenced. FIX05 removed SITEFPRM with the repair of [bug 90](FOUND_BUGS.md#90-organons-western-hemlock-curves-overwrite-each-others-cached-coefficients). |

The documented API and in-tree clients access these model fields through
their owners. The only exported COMMON symbol is ORGANON's `sitefprm_`.
`test_module_inventory.py` fails if another named COMMON appears, if a
selected include outside NVEL declares a variable, or if a former block's
owner module loses its state. The parity fixtures that compile frozen
includes take them from their archived revisions.

## MOD27 acceptance reconciliation

Reconciled 4 December 2026 at `53d883ae` (NVEL `2503c0de`) for the plan's
acceptance review. Both inventories now describe the one source selection.

**Procedure index.** The canonical selection has 1,626 paths and 3,986
scoped units: 2,518 subroutines, 114 functions, 1,353 modules and one
program, with no BLOCK DATA unit and 364 ENTRY declarations. 700 procedures
are still external (outside any module). 589 of them are NVEL and ORGANON
library code. The other 111 are deliberate:

| External procedures | Count | Reason |
|---|---:|---|
| MOD09 API in `base/apisubs_ext.f90`, `base/cmdline_ext.f90` and `dbsqlite/dbstables.f90` | 44 | Documented Fortran, C and R entry points |
| FVS and fvsGetICCode | 2 | Simulation driver and return-code API |
| BLKINIT_XX and BLKDAT_XX | 48 | The 24 load roots, called through checked interfaces at variant selection |
| FVSSTD, FVSVOL and the six `volume/fvs*_ext.f90` routines | 8 | The SP17 `fvs*` symbol family |
| DBSSPRT, CLSSTK, RXDIBS, ECVOL, NATCRS, OPCYCL, SEILTDG | 7 | Wrappers for 12 calls deferred to bugs 77–80, 82, 83 and 86 |
| EXBM, EVTACT | 2 | ENTRY groups blocked by bugs 13 and 74 |

This matches the [SP18a wrapper table](#sp18a-retained-external-wrappers).
The inventory had filed the three OC/OP implementations that SP12 and SP08
renamed in place under `organon/` (VOLS_ORGANON, GETORGV_ORGANON and
ORGTRIP_ORGANON) as ORGANON library code. They are FVS-side adapters, so
`family()` now assigns them to MOD12 and MOD14; nothing else changed in the
index.

**Implicit calls.** A diagnostic GNU Make build of all sources with
`-Wimplicit-interface` (`make all FVS_FOPT='-O0 -ffp-contract=off
-Wimplicit-interface'` in a disposable tree) reported 2,764 distinct call
sites. 1,404 are inside NVEL and ORGANON and 1,308, in 51 files, call the
SQLite wrapper's `FSQL3_*` routines. The remaining 52 are all listed:

| Group | Sites |
|---|---:|
| Deferred wrapper calls (bugs 77–80, 82, 83, 86) | 12 |
| EXBM and EVTACT ENTRY calls (bugs 13, 74) | 25 |
| Foreign calls: CFIM_DRIVER, FM_FOFEM, R9VOL (5), VOLINITNVB (2), ORGSPC (3), PREPARE, EXECUTE, VOLCAL | 15 |

MOD15's tables list the same sites except VOLS_ORGANON's ORGSPC and VOLCAL
calls, which the misclassification had counted with ORGANON. Line numbers
have since moved by a few lines. No variant-guarded wrapper call remains:
SP18a imported all 54. The object files agree. Apart from library-internal
references, a model object refers to another object's external procedure
only for those calls, the SQLite wrapper and the 24 BLKINIT roots. No model
object calls an API wrapper or one of the `fvs*` symbols.

**State.** The index finds three named COMMON blocks in six layouts:
PLOT_MOD's PLTCHR and ORGANON's INFO and SITEFPRM. Their only exported data
symbols are `pltchr_`, `info_` and `sitefprm_`; the others are module
storage. `STATE_OWNERS` maps every SP17 block to an owner module, and the
inventory tests, the state-image check and the poisoned-storage suite used
it as described in the plan's MOD27 result.

**Phase 9 closure.** Bugs 13 and 74 were repaired and their ENTRY groups
moved to `EXBM_MOD` and `EVTACT_MOD`. Repairs 77–80, 82, 83 and 86 retired
the seven deferred wrappers. The inventory now counts 102 model-side
external procedures, covering the API, load roots and `fvs*` family. The
diagnostic build has 15 model-side implicit call sites at the documented
foreign boundaries, down from 52 at the initial review. The two remaining
named COMMON blocks are ORGANON's INFO and SITEFPRM, with five source layouts.
DOR07 later removed INFO, and FIX05 SITEFPRM (bug 90).
The FIAVBC guard retired `pltchr_` and preserves the existing owners of its
character fields. With the same guard applied to the disposable SP17
reference, the state audit compared all 1,817 members and 14,585 checkpoints
with only CASEID masked. [Phase 9 results](https://github.com/brianturnquist/mFVS/blob/48de2325723647ed202e81fb82314ab0682df42c/MODERNIZATION_PLAN.md#phase-9-acceptance)

## Variant configuration and name collisions (SP01, SP02)

Added 19 November 2026 at `f17ff270`. Both reports come from the same index:

```sh
python3 -B tests/parity/module_inventory.py --configuration [--detail]
python3 -B tests/parity/module_inventory.py --collisions [--detail]
```

The summary form prints the tables below; `--detail` prints every classified
site, implementation, signature, caller and batch as JSON. Like the rest of
the index, both are lexical and conservative: they direct the SP04–SP12
batches to their sites, and each batch still checks the sites it changes.

### SP01: compile-time variant inputs

Seven `PRGPRM` values differ by variant: `MAXSP` (11 to 108), `MAXTRE` (3,000,
4,000, 6,000, with `MAXTP1` = `MAXTRE`+1), `MAXPLT` (200 or 500), `NSPSPE`
(sprouting species, 1 to 87), `MXFRCDS` (forest codes, 20 or 23), and the
identities `VARIANTCD` and `LMETRICVAR`. The audit listed the first five;
`NSPSPE` and `MXFRCDS` are also extents. SP14a separates their native lengths
from shared storage before the manifests converge. Three
includes differ by variant: `PRGPRM` (24 versions), `FMBIOGRP` (3) and
`DGCONS_ENTRY` (2). BLOCK DATA had 87 units under 10 names, five of them
per-variant: BLKDAT ×24, FMCBLK ×21, CUBRDS ×20, RDBLK1 ×15 and ESBLKD ×2.
SP07 turned those 82 units into routines named as SP02 proposed
(`BLKDAT_IE`, `FMCBLK_BASE`, `CUBRDS_WC`, `ESBLKD_STRP`, ...), with their DATA
statements, and the three `FMBIOGRP` DATA statements they include, written as
assignments of the same values. At SP14 each variant's `blkdat_XX.f90`
defines `BLKINIT_XX`. The common `fvsBlockDataInit` entry selects that root
when called by the load-time constructor in `base/blkinit.c`, at the point
when BLOCK DATA values used to take effect. Five single-copy BLOCK DATA units
remained at SP14. MOD19, MOD20 and MOD23 moved KEYWDS, DBSBLKD, SVBLKD,
SETGLBLCNTL and BC's DMBLKD into their state modules.

Every statement that names one of these inputs, or the runtime `VARACD`,
has one kind and a use. The table gives the SP01 counts (4,729 statements
outside `PRGPRM`); 2,766 remained after SP05 and 2,477 after SP06 (see
below):

| Kind | Statements | Uses |
|---|---:|---|
| Active extent | 2,059 | loop bounds (MAXSP 976, MAXTRE 97, MAXPLT 17, NSPSPE 26), call arguments (MAXSP 467, MAXTRE 37), bound checks, array sections, other expressions, and the dead-record start `MAXTP1` (56) |
| Identity test | 1,360 | `VARIANTCD` 510 compile-time tests and 1 declaration (the VARCFG_MOD copy); `LMETRICVAR` 349 and 1; `VARACD` 477 runtime tests, 20 assignments, 2 declarations. SP04 removed the 11 `VARIANTCD` and 5 `LMETRICVAR` parameter expressions |
| Storage dimension | 978 | declarations (MAXSP 686, MAXTRE 230, MAXPLT 42, NSPSPE 10, MXFRCDS 2) and 8 size parameter expressions |
| Initializer | 318 | DATA using MAXSP (278, plus 38 with literal repeat counts), NSPSPE (1) and `VARACD` (1) |

SP05 moved every species active extent to the runtime count `CFG_MAXSP`
(VARCFG_MOD) and every DATA statement that initialises native species slots
to the native count `MAXSP_NATIVE` (PRGPRM); the name `MAXSP` now means
species storage only. Of the 1,735 MAXSP active-extent statements, 13
remain, each deliberately on storage: SSTGHP's own dummy argument (3), the
STATS work-array EQUIVALENCE offsets (1), the metric FMSOUT allocations (7),
the FMSCUT leading dimension (1) and NVEL's local MAXSP in `r8init.f90` (1).
MAXSP initialisers fell from 316 to 137 storage-wide fills (`X/MAXSP*v/`),
and the restart and API flags on MAXSP are gone. The restart transfers of
species-leading arrays go through PUTGETSP_MOD (`pg/putgetsp.f90`).

SP06 did the same for tree records and plots. PRGPRM gained
`MAXTRE_NATIVE` and `MAXPLT_NATIVE`, and VARCFG_MOD the active limits
`CFG_MAXTRE`, `CFG_MAXTP1` and `CFG_MAXPLT`; `MAXTRE`, `MAXTP1` and `MAXPLT`
now mean storage only. Of the 298 tree and plot active-extent statements,
287 moved to the active limits and the two restart transfers of `CROWNWC`
go through PUTGETTR_MOD (`pg/putgettr.f90`). Nine remain, deliberately
on storage: the SSTAGE helpers' dimension dummies and their call arguments
(8) and the STATS EQUIVALENCE offsets (1). Two size parameter expressions,
ESNUTR's compression target `NCLAS` in `estb` and `strp`, became runtime
values, and the economics restart's four log-array transfers, which never
name `MAXTRE`, also go through PUTGETTR_MOD (bug 72). No MAXPLT restart or
API flag remains; the two MAXTRE restart flags are RDTREE's storage
declaration in PUTSTD and GETSTD.

Flags mark the restart serializers (`pg/putstd.f90`, `pg/getstd.f90`: MAXSP
210, MAXPLT 12, MAXTRE 4 statements) and the API adapters (MAXSP 31, MAXTRE 4,
MAXPLT 1). The `VARIANTCD` parameter expressions that were in `vbase/dgf.f90`,
`estb/esaddt.f90`, `estb/esfltr.f90`, `fire/base/fmcba.f90`,
`fire/base/fmsnft.f90` and `vbase/crown_pn.f90`, and the `LMETRICVAR` ones in
`base/evldx.f90`, `base/stats.f90` and `dbsqlite/dbsin.f90` (whose bodies
MOD11 moved into the matching `_mod.f90` files), now read the runtime copies
in VARCFG_MOD (`base/varcfg.f90`, SP04); the inventory test requires
that none return.

Link-time selection: of the files not linked by every variant, 709 hold
alternate implementations of a colliding name, 10 are extension stubs
(`base/ex*.f90` and `fire/base/excfim.f90`, `exhtdbh.f90`), 183
are variant-only code with no name conflict (they simply join the single
program), 120 are NVEL (every variant but BC) and 12 are C/C++ (BC's CFIM).

The counts reconcile with the plan's audit, which counted lines and included
the 24 `PRGPRM` files: `VARIANTCD` 884 code lines in 36 files, plus 48
`PRGPRM` lines, gives the audit's 932 lines in 60 files; `LMETRICVAR` 354 in
62 plus 48 gives 402 in 86; `VARACD` is 589 lines in 123 files in both;
`do ...,MAXSP` is 974 lines in 310 files (audit 972); `do ...,MAXTRE` is 97;
other MAXSP lines are 1,857 (audit about 1,900); DATA statements using MAXSP
are 316 (audit 309, which counted lines); BLOCK DATA is 87 in both.

### SP02: names defined more than once

211 external names (procedures, ENTRY points and named BLOCK DATA) had more
than one definition across the 24 manifests at SP02, with 746 extra
definitions and 957 implementations; the audit estimated 211 and about 750.
After SP07 there are 207: the five BLOCK DATA families are gone, and
`BLKINIT`, one per variant until SP14, is new. After MOD12 + SP10 there are
157: each dispatched equation name has one definition, its dispatcher (see
below), and SP10's remaining 21 are the names it deferred. After SP11 +
MOD14 there are 136: none of SP11's 21 fire names collides any more. After
SP08 + MOD14 there are 52: none of SP08's 84 extension names collides any
more. After SP09 + MOD14 there are 23: none of SP09's 29 establishment names
collides any more (SP02 counted 30; ESBLKD stopped colliding when SP07 gave
its two initializers the names ESBLKD_ESTB and ESBLKD_STRP). After SP12
there is 1: `BLKINIT`, each variant's load-time root. SP14 gave the native
roots distinct names and kept one common `fvsBlockDataInit` entry, closing
the name collision. No name
is defined twice for one variant. The audit's six apparent same-variant
duplicates (CFTOPK in BC/ON, BALMOD in CS/LS/NE, R9CLARK in ON) are explicit
`interface` bodies, not definitions. Module procedures are excluded, since
their module names them at link time.

| Task | Names | Implementations | Kinds |
|---|---:|---:|---|
| SP10 | 72 | 487 | 64 variant equation families and 8 metric twins outside fire and establishment |
| SP11 | 22 | 149 | per-variant fire code, including the metric fire twins |
| SP08 | 84 | 203 | extension stub and real implementation pairs, including FMCANC, FMCFIM and HTDBH |
| SP09 | 30 | 97 | establishment and sprouting alternates, including metric |
| SP12 | 3 | 21 | RDBLK1, VOLS and EM's DGCONS entry |

622 of the 957 implementations keep SAVE/DATA locals, which SP07 and the
dispatchers must keep per implementation. BRATIO has the most callers (85),
then HTCALC (41) and VOLEQDEF (31).

**Batch order.** Levels come from the call graph among colliding names: a
family's level is one more than the highest level it calls. There are no
cycles. `--collisions` prints the full list per task. Levels run 0–3 in
SP10 (level 0 includes BRATIO, CUBRDS, GRINIT, BLKDAT, DUBSCR and the R*_EQN
volume families; INITRE and RCON are at level 3), 0–4 in SP11 (FMPOFL is the
deepest), 0–2 in SP08 and SP12, and 0–5 in SP09, which has no level 2. Within a
level the names do not call each other and can be batched freely.

**Proposed names.** An implementation linked by one variant becomes
`NAME_XX`. A file shared by several variants takes its family tag from the
file name where it has one (`vbase/crown_pn.f90` gives `CRCONS_PN`,
`mistoe/misintca.f90` gives `MISINT_CA`), otherwise `STUB` for `base/ex*.f90`,
`METRIC` for `metric/`, its region directory (`ie/cftopk.f90`, linked by 23
variants, gives `CFTOPK_IE`), or its directory name (`MISTOE`, `RD`, `ECON`,
`ESTB`, `STRP`). A file name tag counts only when it adds a variant or region
code to the name: SP08 + MOD14 found that `clim/base/clputget.f90` and
`mistoe/misputz.f90` gave `CLPUT_GET` and `MISPUT_Z`, so they now take their
directory's tag (`CLPUT_BASE`, `MISPUT_MISTOE`); MOD12 + SP10 and SP11 + MOD14
names are unchanged. NVEL already defines `FORMCL_BM`, `_CA`, `_EC`, `_PN`, `_SO`
and `_WC`, so those six FVS implementations fall back to `FORMCL_FVS_XX`.
No proposed name clashes with another or with an existing name.

**Signature mismatches** (a dispatcher needs one interface): 29 names differ
in argument count, 8 only in rank and 4 in types.

* Argument count: BALMOD (NE 3; CS, LS, ON 6), DUBSCR (2, 5, 6 and 8),
  HTCALC (6, 7, 8, 11 and 14), SMHTGF (5 to 11), LOGS, SICHG, PVREF1, PVREF4,
  FNDAG, VARMRT, NATCRS (ON 13, U.S. 21), DBSSUMRY (metric 28, U.S. 30),
  DGCONS (EM 1, others 0), ten establishment routines between AK and the
  others (ESADVH, ESPADV, ESPREP, ESPSUB, ESPXCS, ESSPRT, ESSUBH, ESTIME,
  ESTOCK, ESTPP, ESXCSH), and stub/real pairs ECVOL, FFIN, MISINF, ORGTAB and
  ORIN.
* Rank only (a stub declares a scalar where the real routine takes an
  array): ECHARV, ECIN, MISCPF, MSCHGET, MSCHPUT, RDESTB, RDPPGT, RDPPPT.
* Types: HABTYP (`character(len=10)` versus BC's `len=20`), GETEQN (ON's
  `len=10` versus `len=11`), FMCFIM (BC's real routine takes a real flame
  height where the `excfim` stub declares an integer) and ESNSPE, where AK's
  `(IFT,PSPE,ITPP,DEBUG,JOSTND)` and the shared `(PSPE,TPPLN,ISER,ITPP,TPP)`
  are unrelated routines that share a name.

A name whose implementations disagree cannot get one dispatcher with the
original interface. Its batch must either give the dispatcher an interface
that covers every caller, as SP02's callers list allows, or keep the
implementations reachable only from callers of the matching variant, as
ON's NATCRS already is through the bug 55 adapter. SP08 + MOD14 ended the
stub mismatches by declaring each stub's arguments as the real routine does
(bug 81); only BC's ECVOL call keeps the old list, on ECVOL's legacy
external (bug 80). SP09 + MOD14 made the twelve establishment mismatches
generic interfaces, as MOD12b did for the equation families: each caller is
an implementation of the matching variant, so each call resolves to its own
argument list (ESNSPE's two five-argument lists are `ESNSPE_ARGS5` and
`ESNSPE_ARGS5_AK`).

### MOD08: ENTRY groups and passed procedures

Added 29 November 2026 at `ae45f35a`:

```sh
python3 -B tests/parity/module_inventory.py --entries [--detail]
```

The 148 procedures with ENTRY statements (366 ENTRY points) each have an
owner batch and a treatment. The report splits each procedure at its ENTRY
statements and follows fall-through and branches (GO TO, computed GO TO,
`ERR=`/`END=`/`EOR=`, arithmetic IF and alternate returns) statement by
statement from each entry. Entries that run each other's code (54 groups) or
share SAVE/DATA locals (30) are coupled; 69 groups are coupled and must move
intact. The other 78 are independent and could be separated, but moving
intact is the default. A dummy argument named on a path from an entry that
does not receive it is flagged. Paths from an entry nothing calls, usually a
host name whose body is the first ENTRY's code, are listed separately (20
groups) as dormant. 45 ENTRY and host names have no internal caller (SVRSED,
GRSTOP, OPDEL2 and OPDEL3 among them); like every external name they stay
until MOD09 accounts for their consumers. DOR04 later removed 16 ENTRY names
with no reference, including these four.

| Owner | Groups | ENTRY points | Contents |
|---|---:|---:|---|
| SP10 | 54 | 66 | colliding equation families (CROWN/CRCONS, HTGF/HTCONS, CUTSTK, VARVOL, FVSVOL...) |
| SP11 | 23 | 32 | per-variant fire (FMCBA and its entries, FMIN, FMSVOL) |
| SP11 + MOD14 (fire) | 3 | 23 | shared fire without a collision: FMCWD, FMEVMON, FMINIT |
| SP08 | 18 | 93 | extension stubs and their real counterparts |
| SP08 (mistletoe) | 1 | 1 | BC's DMRANN, dispatched with the mistletoe batch |
| SP09 | 7 | 15 | establishment and sprouting alternates |
| SP12 | 1 | 2 | DGF, whose DGCONS entries come from the `DGCONS_ENTRY` includes (since SP12: VARVOL and FVSVOL, 2 groups and 8 entries; DGF is MOD13's) |
| MOD12 + SP10 | 4 | 10 | equations without a collision: BECSET, HTONT, VOLONT, FVSHANNBARE |
| MOD13 | 15 | 40 | core: ERRGRO, OPFIND, OPADD, GENRPT, SDICAL, GHEADS, ECVOLS... |
| MOD11 | 7 | 13 | input, expressions and database: EVTACT, EVTSTV, KEYRDR, DBSCASE, DBSIN... |
| MOD09 | 2 | 2 | FVSGETRESTARTCODE and FVSSTOPPOINT |
| MOD14 (stub-only extensions) | 7 | 59 | BM, BR, BW, DFB, DFTM, MPB and BGC stubs, which have no real implementation here |
| MOD08a | 3 | 7 | RANN, ESRANN and SVRANN, now in modules |
| NVEL boundary | 3 | 3 | SF_ZFD3–5 in `f_west.f90`, preserved |

Every group's treatment is `intact` (63 coupled), `intact (separable)` (78),
preserved (NVEL, 3), the include-fragment case (DGF), or blocked by a bug:
EVTACT (bug 74: ALSOTRY's EVALSO reads EVTHEN's `LKECHO`), ON's VARVOL (bug
75: OCFVOL and OBFVOL pass GVRVOL the flag they do not receive) and EXBM
(bug 13). Since SP12 there is no include-fragment group (DGF's entries are
in its source, and DGF is an ordinary coupled group) and VARVOL is no longer
blocked: SP12a repaired bug 75 and SP12c moved the group intact. The
treatments are now `intact` 65, `intact (separable)` 78, preserved 3 and
blocked 2 (EVTACT and EXBM). The other flagged groups were reviewed and move intact: SSTAGE and
FMCWD are guarded by a flag that only the receiving entry sets (FMFLAG,
LPAIR), and SO's SNGCOE reaches FMCBA's dummies only through FFE activities
that cannot exist when it is called. EXMIST's MSCHPUT and MSCHGET named
`CBUFF(1)` in dead code, which made their scalar CBUFF a dummy function to
gfortran; SP08 + MOD14 declared it as the real routines do, `CBUFF(LNCBUF)`
(bug 81), so the group is no longer flagged.
Each decision and its reason is in `ENTRY_REVIEWS` in the indexer, and the
inventory tests require that no group is left for review.

How a batch moves a group, as MOD08a did:

1. Move the procedure verbatim, ENTRY statements included, into
   `<name>_mod.f90`. ENTRY in a module procedure is standard (obsolescent)
   Fortran; gfortran compiles it as before, one shared body with an entry
   point per name, and gives each name its own explicit interface.
2. Add `intent` only where it holds for every entry that receives the dummy.
   RANNGET writes `PASSS0` and RANNPUT reads it, so it has none.
3. Keep every name as an external wrapper in the legacy file, each a separate
   procedure importing `<NAME>_CHECKED`, until MOD09.
4. Have each caller import exactly the names it uses, and remove its own
   `external` and type declarations of them, including declarations that
   nothing uses.
5. Check the invocation order directly: seeds or state set by one entry and
   read by another, against the frozen pre-change sources, through both the
   module and the wrapper.

### MOD10 and MOD11: whole-file module moves

Added 30 November 2026. MOD10 moved 22 leaf helper files and MOD11 74
input, expression, report and database files into modules, one module per
legacy file (see the plan for the batches). Each move follows the MOD07
conventions:

- `dir/name.f90`'s top-level procedures, with their ENTRY points, internal
  procedures, comments, labels and SAVE/DATA locals, move verbatim into
  module `NAME_MOD` in `dir/name_mod.f90`, indented by two columns. A bare
  `end` becomes `end subroutine NAME` or `end function NAME`. No `intent`
  is added, so the bodies stay exactly as they were.
- The legacy file keeps one external wrapper per procedure and ENTRY, with
  the original name, dummy arguments and dummy declarations, forwarding to
  `<NAME>_CHECKED`. Internal procedures get no wrapper.
- Each manifest that selects the legacy file selects the module just before
  it.
- Every calling scope imports exactly the names it uses and loses its own
  `external` and type declarations of them; scopes that only declared a
  moved function lost the declaration too. Calls within one module use host
  association, and an internal procedure imports only names its host does
  not already import.
  MOD09's boundary interfaces for UPCASE, RDPSRT and DBSCLOSE gave way to
  the modules, whose API callers import them directly.

A caller whose call the checked interface rejects keeps the legacy external
until a separate fix: the two U.S. ESUCKR copies pass DBSSPRT a
two-character label it reads as three (bug 77). `DEFERRED` in
`check_module_moves.py` lists them, and the inventory test requires that
they are the only callers without an import.

The family assignment follows the files: the MOD10 helpers are listed in the
indexer's `LEAVES`, and ALGEXP, which reads expressions from the keyword
file, belongs to MOD11. `check_module_moves.py` lists every moved file by
batch and proves that nothing else changed (see
[the parity guidance](tests/parity/README.md#module-moves-mod10-mod11)); the
inventory test requires each moved name's callers to import it.

Deliberately not moved:

- the eight SP10 metric twins in the MOD11 family (INITRE, DISPLY, FVSSTD,
  SUMOUT, DBSSUMRY with DBSSUMRY2, DBSFMPF and DBSSTANDIN), which SP10
  renames and dispatches; they already import the moved procedures;
- EVTACT, blocked by bug 74;
- the BLOCK DATA units KEYWDS and DBSBLKD, which SP07 left for MOD25;
- leaf procedures that belong to another family: RCDSET (return codes,
  MOD13), the stand-visualization geometry helpers SVCROL, SVDFLN, SVLSOL
  and SVONLN (MOD13), SSTGHTPA (in SSTAGE's ENTRY file, MOD13), and the
  equation helpers DGFJUN, DGFCOA, DGFCOB and RXDIBS (moved by MOD12f).

The seven modules that already existed in the MOD11 family (FVSSTDREC_MOD,
INITREKEYS_MOD, INITREVOL_MOD, SUMOUTREC_MOD, DBSFMPFBIND_MOD,
DBSSTANDDESIGN_MOD and DBSSUMRYBIND_MOD) needed no change. SQLite's
`fsql3_*` C functions stay implicit-interface foreign calls (MOD19 kept
them so).

### MOD12 + SP10: per-variant dispatchers

Added 30 November 2026. The equation families that SP02 assigned to SP10 now
reach their implementations through dispatchers that each variant binds at
load (see the plan for the decision and batches):

- Each implementation file `dir/name.f90` of a dispatched name became module
  `NAME_TAG_MOD` in `dir/name_tag_mod.f90`, with NAME and its ENTRY points
  renamed to SP02's proposed `NAME_TAG` (FORMCL's six NVEL clashes take
  `FORMCL_FVS_TAG`). The bodies are the frozen ones, indented by two
  columns; a renamed function keeps its result variable through
  `result(NAME)`. Units in such a file that are not dispatched keep their
  names, and the old file keeps their external wrappers (BC's CRNMD, LOCASE
  and V3HTG).
- Module `HOST_MOD` in `dispatch/host.f90` serves each group of names
  that share implementation files (CUTSTK with AUTSTK and CLSSTK, HTGF with
  HTCONS...). For each name it declares an abstract interface copied from
  the implementations' dummy declarations, a procedure pointer, a binding
  routine `NAME_BIND` and a checked module procedure NAME that forwards every
  dummy, in order, to the bound implementation. `dispatch/host_ext.f90`
  keeps an external procedure NAME with the legacy symbol and argument
  types for callers outside the model and for the deferred callers. It is a
  separate file because a file that uses the module it defines lists that
  `.mod` among its own prerequisites, which Make drops as circular.
- A name whose implementations have different argument lists (BALMOD,
  DBSSUMRY, DUBSCR, FNDAG, HTCALC, LOGS, PVREF1, PVREF4, SICHG, SMHTGF,
  VARMRT) is a generic interface with one specific per argument list,
  `NAME_ARGSn` (`NAME_ARGSn_TAG` when two lists have n arguments), each
  with its own pointer and `NAME_ARGSn_BIND`. Each call resolves to its
  specific at compile time, so shared files such as `vbase/regent.f90` no
  longer need local interface blocks, and a variant binds only the specific
  its implementation has. These names have no legacy external symbol: one
  program cannot export one name with several ABIs. HABTYP's
  implementations differ only in a character length (10, or 20 in BC). Its
  one dispatcher takes `character(len=*)` and calls whichever of
  `HABTYP_LEN10_IMPL` and `HABTYP_LEN20_IMPL` is bound.
- `<variant dir>/bindimpl_xx_mod.f90` holds `BINDIMPL_XX`, which binds every
  dispatched name to the implementation that variant's manifest selects.
  The variant's BLKINIT calls it first, so the dispatchers are bound when
  base/blkinit.c runs BLKINIT at load. Each binding is checked by the
  compiler against the dispatcher's abstract interface. A dispatcher called
  before anything is bound stops through DISPATCH_UNBOUND
  (`dispatch/dispatch.f90`).
- Every manifest selects `dispatch/dispatch.f90` and all dispatchers
  with their `_ext.f90` files (after VARCFG_MOD), and its own binder (before
  `blkdat.f90`). An
  implementation module replaces its file at the same position.
- Callers import the names they use from the dispatchers. The exceptions,
  each listed in `check_equation_dispatch.py`, are `DEFERRED` (CUTQFA's
  CLSSTK calls, bug 78, and IE BFVOL's RXDIBS call, bug 79) and
  `LEFT_EXTERNAL`: 21 calls in shared files, in
  branches guarded by the compile-time variant code, to helpers that only
  some of the file's variants link. An import would need the helper's
  module in every build, which SP14 provides.

MOD12f moved the 63 equation-family files without a name collision, and the
two shared helper files `base/rxdibs.f90` and `vbase/dgfeqs.f90` that MOD10
left for MOD12, by MOD10's method: one module per file, named after the file
or, for the 22 per-variant `cubrds.f90`, after its CUBRDS_XX routine, with
one legacy wrapper per procedure and ENTRY. `check_equation_dispatch.py`
lists them as `WHOLE_FILES`.

Not dispatched (`NOT_DISPATCHED`):
- BLKINIT, the binding point;
- VOLEQDEF, GETVARIANT, FIAVOLEQDEF and the thirteen R*_EQN routines, which
  the U.S. variants take from NVEL's `voleqdef.f90` and BC from an older
  copy, `volume/voleqdef.f90` (SP12);
- NATCRS, OCFVOL, OBFVOL and GETEQN, ENTRY points of ON's VARVOL, which is
  blocked by bug 75 (SP12 also renames ON's 13-argument NATCRS).

SP12 resolved all of these except BLKINIT (see "SP12: remaining collisions").

The indexer resolves a call through a generic interface to its specifics.
It treats a call through a dispatcher's pointer as a `procedure-pointer`
boundary. It reports BINDIMPL's procedure arguments as `bindings`, apart
from the callbacks, and counts a bound implementation as called only when
its dispatched name is called.

### SP11 + MOD14: fire dispatchers and modules

Added 30 November 2026. The fire families follow the MOD12 + SP10 layout
above; `check_equation_dispatch.py --task SP11` checks them against
`e6e1b61f`.

- SP11a and SP11b dispatch all 21 fire names SP02 assigned to SP11 through
  12 dispatchers: FMCBA (with SNGCOE, PNFGS and PNWET), FMCFMD, FMCONS,
  FMCROW, FMCROWW, FMFOUT, FMIN (with FMKEY, FMKEYDMP and FMKEYRDR), FMPOFL
  (with FMPOFL_FMPTRH and FMPOFL_NPROB), FMSFALL, FMSOUT, FMSVOL (with
  FMSVL2) and FMVINIT. Their 93 implementation files, including the
  Canadian fire under `canada/fire/bc` and the metric twins under
  `metric/fire`, became 93 implementation modules. Every name has one
  argument list, so each keeps its legacy external in `_ext.f90`.
- A call between two dispatched names of one file (FMIN to FMKEYRDR and
  FMKEYDMP, FMPOFL to FMPOFL_FMPTRH, FMPOFL_FMPTRH to FMPOFL_NPROB) imports
  the dispatcher, as every other caller does, so the bodies are unchanged.
- FMCBA's other ENTRY points do not collide and keep their names: NIFMHAB
  (BC, IE, KT), CIPVG and CIS9B (CI), ECMOIST (EC) and EMMD (EM). Each
  variant's FMCFMD imports them from its FMCBA implementation module, and
  the legacy `fmcba.f90` keeps their external wrappers.
- FMPOFL_NPROB declares no dummy: `implicit double precision (A-H,O-Z)`
  makes all four DOUBLE PRECISION, and its dispatcher says so. The check
  types undeclared dummies by the unit's IMPLICIT statements.
- MOD14a moved the 21 FMCBLK initializers (SP07's former BLOCK DATA; BC,
  IE and KT share `fire/base/fmcblk.f90`) into `FMCBLK_XX_MOD`, and
  BLKINIT imports them. The three FMBIOGRP includes that the BC, IE and KT
  manifests selected for FMCBLK_BASE became per-variant initializers,
  `FMBIOGRP_BC`, `FMBIOGRP_IE` and `FMBIOGRP_KT` in
  `<fire dir>/fmbiogrp_xx_mod.f90`, each holding the include's assignment
  unchanged. Each variant's BLKINIT calls its own right after FMCBLK_BASE,
  so FMCBLK_BASE no longer depends on the manifest.
- MOD14b moved the other 59 fire files without a name collision (shared
  `fire/base` and `fire/vbase` routines, LS's FMLSFT, NE's FMNEFT and the
  CWHR, FMSHRUB, FMR6FALL, FINDJSS, FINDMOD and FMSNFT helpers) whole, by
  MOD10's method. The three shared fire ENTRY groups, FMCWD, FMEVMON and
  FMINIT, moved intact with them.

Not moved: the SP08 stub/real pairs in the fire tree (`fire/base/excfim.f90`
with BC's `fmcanc.f90` and `fmcfim.f90`, and `fire/base/exhtdbh.f90`), which
SP08 + MOD14 dispatched (below), and the FOFEM and CFIM C and C++
boundaries.

### SP08 + MOD14: extension dispatchers and modules

Added 1 December 2026. The stubbed extensions follow the MOD12 + SP10 layout,
bound per variant (the user's choice, recorded in the plan);
`check_equation_dispatch.py --task SP08` checks them against `dca1cc91`.

- SP08a–i dispatch all 84 names SP02 assigned to SP08 through one dispatcher
  per extension, named after its stub's host routine: EXCLIM (climate, 12
  names), EXCOV (cover, 9), EXECON (economics, 11), EXFERT (fertilization,
  2), EXORGANON (ORGANON, 4), EXRD (root disease, 21), EXMIST (mistletoe,
  22), EXCFIM (Canadian crown fire, FMCANC and FMCFIM) and HTDBH. The 113
  implementation files became 113 modules: the real routines (`_BASE`,
  `_COVR`, `_ECON`, `_RD`, `_MISTOE`, BC's newmist and metric `_BC`,
  `_ORGANON`, `_VORGANON`, the per-variant `MISINT_XX` and `HTDBH_XX`), and
  the stubs. Every name has one argument list, so each keeps its legacy
  external in `_ext.f90`.
- A stub file's host routine is not dispatched. It keeps its name in
  `HOST_STUB_MOD` (`base/exclim_stub.f90`, ..., `fire/base/excfim_stub.f90`),
  its ENTRY points become `NAME_STUB`, and the legacy file keeps the host's
  wrapper (and the cover stub's CVACTV, which nothing calls). HTDBH's stub,
  a plain routine, is `HTDBH_STUB` in `fire/base/htdbh_stub.f90`.
- gfortran compares type, rank, shape and intent when it binds a procedure,
  so each stub ENTRY now declares its arguments as the real routine does
  (bug 81). The edits are declarations, ENTRY dummy lists and dead
  "argument not used" lines; the check lists each as a reviewed edit. The
  econ entries carry the real routines' INTENTs, and its dispatcher includes
  ECNCOM (for MAX_LOGS) only in ECVOL's interface and forwarder, since the
  include declares COMMON blocks.
- BC's VOLS calls ECVOL with an older five-argument list (bug 80); it stays
  on ECVOL's legacy external, listed as `DEFERRED`.
- MISPUTZ's MOD09 boundary interface in FVS_API_LINKS_MOD gave way to its
  dispatcher, as CWCALC's did in MOD12a.
- MOD14c–g moved each extension's 109 other files whole, by MOD10's method:
  BC's climate helpers, the cover routines, ORGANON's `org_intree`, 68 root
  disease files (the per-variant `RDBLK1_XX` initializers among them, which
  BLKINIT imports) and 29 BC newmist files (DMRANN's ENTRY group intact).
- Not moved: `canada/newmist/dmblkd.f90`, still BLOCK DATA; the ORGANON
  library in `organon/` (a boundary; only its FVS-side GETORGV and ORGTRIP
  are dispatched); `organon/vols.f90` (SP12's VOLS); and the stub-only
  extensions (EXBM, EXBGC, EXBRUS, EXBUDL, EXDFB, EXDFTM, EXMPB), which have
  no real implementation and stay with MOD14.

`module_inventory.py --entries` now reports the 19 moved extension groups as
`SP08 + MOD14 (stubbed extensions)`.

### SP09 + MOD14: establishment dispatchers and modules

Added 1 December 2026. The establishment code follows the MOD12 + SP10
layout, bound per variant; `check_equation_dispatch.py` (task `SP09`, the
default) checks it against `2f874ab7`.

- SP09a–c dispatch all 29 establishment names through 22 dispatchers, one
  per file group: ESSPRT with its ENTRY points ESASID, NSPREC, ASSPTN and
  SPRTHT; ESIN with ESNOAU and ESKEY; ESINIT with ESEZCR; and one each for
  ESADVH, ESDLAY, ESFIXH, ESGENT, ESMSGS, ESNSPE, ESNUTR, ESOUT, ESPADV,
  ESPREP, ESPSUB, ESPXCS, ESSUBH, ESTAB, ESTIME, ESTOCK, ESTPP, ESUCKR and
  ESXCSH. The 80 implementation files became 80 modules with SP02's names:
  `_ESTB` and `_STRP` for the two establishment models, `_VESTB` and
  `_VSTRP` for ESSPRT's group, `_METRIC` for BC and ON's ESUCKR, `_VBASE`
  for the CI/IE/KT ESDLAY, `_LS` for the CS/LS/NE ESTAB, and a variant tag
  for a file one variant links (`estb/esadvh.f90`, linked only by KT, gives
  `ESADVH_KT`).
- Twelve names have different argument lists and are generic interfaces
  with no legacy external symbol, as in MOD12b: ESADVH, ESNSPE, ESPADV,
  ESPREP, ESPSUB, ESPXCS, ESTIME, ESTOCK, ESTPP and ESXCSH (AK against the
  other full establishment variants), ESSPRT (`vestb` 5 arguments, `vstrp`
  4) and ESSUBH (AK 7; CS, LS and NE 11; the others 9). ESNSPE's two
  five-argument lists are `ESNSPE_ARGS5` (CI, EM, IE, KT) and
  `ESNSPE_ARGS5_AK`. Each pair of specifics differs in its count of
  logical, integer or real dummies, so every call resolves to one. MOD09's
  API inventory lists no outside consumer of the twelve names.
- MOD14h moved the 10 establishment files without a collision whole, by
  MOD10's method: ESADDT, ESCPRS, ESETPR, ESFLTR, ESPLT1, ESPLT2, ESPRIN and
  ESTUMP, and the former BLOCK DATA initializers ESBLKD_ESTB and
  ESBLKD_STRP (SP07), which each variant's BLKINIT now imports.
- The seven ENTRY groups (ESIN, ESINIT and ESSPRT in their copies) moved
  intact. ESIN's group shares its keyword `TABLE`, which ESKEY reads, and
  ESNOAU clears ESHAP's automatic-tally, ingrowth and sprouting flags; a
  driver comparing every keyword and the flags through the dispatcher, the
  legacy wrapper and the frozen sources matched in IE and BM.
- The two U.S. ESUCKR copies keep their DBSSPRT calls on DBSSPRT's legacy
  external (bug 77, deferred since MOD11g); the inventory test follows them
  into `estb/esuckr_estb_mod.f90` and `strp/esuckr_strp_mod.f90`.
- Not moved: `estb/esrann.f90` and `estb/essize.f90` were already
  modules (MOD08a and earlier).

`module_inventory.py --entries` now reports the 7 moved establishment groups
as `SP09 + MOD14 (establishment)`.

### MOD14: stub-only extensions

Added 1 December 2026; `check_equation_dispatch.py --task MOD14` checks it
as committed (`--candidate d3de4dd3`) against `8fbe63f0`. Seven extensions have no
implementation here, only a stub in `base/` whose host routine's ENTRY
points answer for them. Each has one implementation, so nothing is
dispatched.

- MOD14i moved six of them whole, by MOD10's method: EXBGC_MOD (linked only
  by ON), EXBRUS_MOD, EXBUDL_MOD, EXDFB_MOD, EXDFTM_MOD and EXMPB_MOD in
  `base/ex*_mod.f90`, with their ENTRY groups intact (52 names). The legacy
  files keep the external wrappers, and 16 callers import what they call.
- EXBM stays as it is: its ENTRY group is blocked by bug 13, so its callers
  keep the legacy externals.
- Newmist's DMBLKD stays BLOCK DATA, as KEYWDS, DBSBLKD, SETGLBLCNTL and
  SVBLKD do; its values initialize DMCOM and move with it in MOD20. (MOD20
  moved them into DMCOM_MOD.)
- BGC's keyword slot (114) in the keyword table is blank, so ON's BGCIN
  option is unreachable; the stub's BGCGO, BGCGRO and BGCFVS had no
  callers, and DOR04 removed them.

`module_inventory.py --entries` reports the six moved groups, and EXBM's,
as `MOD14 (stub-only extensions)`.

### SP12: remaining collisions

Added 1 December 2026; `check_equation_dispatch.py` (task `SP12`, the
default) checks the working tree against `d3de4dd3`. SP12 closed the SP02
table except BLKINIT, in five batches:

- SP12a repaired bug 75 (ON's VARVOL passes GVRVOL a local logical for the
  flag its entry lacks), a separate change before the move.
- SP12b gave every variant the same `vbase/dgf.f90`. Its entries are
  `DGCONS` (no argument, 23 variants) and `DGCONS_EM(IDTYPE)` (EM's RCON);
  only EM's code reads IDTYPE. The two `DGCONS_ENTRY` includes are deleted,
  so `PRGPRM` is the only include that still differs by variant.
- SP12c moved the volume ENTRY groups of ON's VARVOL and the U.S. FVSVOL
  intact into VARVOL_ON_MOD (`canada/on/varvol_on.f90`) and
  FVSVOL_VVOLUME_MOD (`vvolume/fvsvol_vvolume.f90`). The hosts keep their
  names and a legacy wrapper, as SP08's stub hosts did; the entries became
  NATCRS_ON, OCFVOL_ON, OBFVOL_ON and GETEQN_ON, and NATCRS_VVOLUME and so on.
  NATCRS_MOD (`dispatch/natcrs.f90`) dispatches NATCRS (the U.S.
  twenty-one-argument contract), OCFVOL, OBFVOL and GETEQN (whose
  implementations differ in two character lengths, 10 and 11, dispatched as
  HABTYP is), and ON's thirteen-argument NATCRS under its own name,
  NATCRS_ARGS13, which has no legacy external. ON's VOLS and the bug 55
  adapter in FMSVOL_BASE call NATCRS_ARGS13; a thirteen-argument call to
  NATCRS is rejected. DOR10 later removed GETEQN, which nothing called. In ON the legacy external NATCRS now has the U.S.
  contract and nothing bound to it; MOD09's inventory lists no outside
  consumer.
- SP12d dispatched VOLS: VOLS_BC, VOLS_ON, VOLS_IE (20 variants) and
  VOLS_ORGANON (OC, OP). FVS and UPDATE import it. BC's deferred ECVOL call
  (bug 80) moved with its VOLS.
- SP12e renamed BC's copy of an older NVEL `voleqdef.f90` into
  VOLEQDEF_BC_MOD (`volume/voleqdef_bc.f90`): VOLEQDEF_BC and its 15
  helpers, GETVARIANT_BC to R10_EQN_BC, including the calls among them,
  which under the old names would reach NVEL's newer routines. (DOR02 and
  DOR10 later removed every helper except R1_EQN_BC.) Its default
  equations differ from NVEL's in about 400 lines. VOLEQDEF_MOD
  (`dispatch/voleqdef_dispatch.f90`) dispatches VOLEQDEF and keeps no legacy
  external, since NVEL owns that symbol; FVS's 25 callers (the 24 SITSET
  routines and INVVOLEQNUM) import it. BC binds VOLEQDEF_BC, and the other
  23 variants bind VOLEQDEF_NVEL (`volume/voleqdef_nvel.f90`), an
  adapter that calls NVEL's VOLEQDEF unchanged. NVEL is now linked into BC
  with the same 146 entries as every other variant (it had 2); BC's own
  model calls never reach it. The 15 helpers are only renamed: nothing outside
  the module calls them.

The checked interfaces rejected one call, present in original F77:
FMCROWW passes NATCRS a LOGICAL for its one-character live/dead code (new
**bug 82**). It stays on NATCRS's legacy external, listed as deferred.

COMMON blocks: the 11 blocks written inline in source files (QFACOM, FFCOM,
GENRCM, INTREECOM, CKEYFN, BECREF, TAPER, VOLMET, INFO, SITEFPRM and
FVSVOLCOM) each belong to one file set, and NVEL declares none. A new
inventory test requires every named COMMON in the union to have one storage
layout (member sizes and shapes); TAPER's two declarations and SITEFPRM's
four differ only in member names, and SITEFPRM's H1 is INTEGER*4 in
`start2.f90` and REAL*4 in `whphg.f90`, the same storage.

BLKINIT stayed per variant at SP12. At SP14 a common `fvsBlockDataInit`
entry selects the native `BLKINIT_XX`. The load-time constructor stays in
place until SP15 moves initialization to variant selection.

### MOD13: core orchestration and restart

Added 2 December 2026. `check_equation_dispatch.py` (task `MOD13`, the
default) compares the completed migration `37d09c95` with `b2d02d82`.
The MOD13 core and restart families had 163 files outside modules. 154 moved
whole by MOD10's method, in seven batches ordered callees first (see the plan): 212
procedures and ENTRY points, with the 16 ENTRY groups (MOD13's 15 and DGF)
intact. Not moved: the seven SP08 stub hosts' legacy files (already
wrappers), EXBM (bug 13) and SVBLKD (BLOCK DATA, MOD25).

- Two module cycles are broken where the call is simplest. CMDLINE_MOD
  calls FILOPN, FILCLOSE, GENRPT, GETSTD and PUTSTD, whose modules import
  its accessors; it keeps calling their legacy externals through
  FVS_API_LINKS_MOD's boundary interfaces, the only ones left there.
  MCNVRT's call to OPLIST's entry OPKEY (OPLIST calls MCNVRT) stays on the
  legacy external.
- REGENT's SITERANGE call (5 variants link it) and MORTS_VBASE's MSBMRT call
  (19) stay external for MOD12's reason, and MOD12's variant-guarded calls
  and CUTQFA's bug 78 call moved with their files.
- The `!DEC$` export attributes of FVS, fvsGetICCode and GENRPT are on the
  external wrappers, which are the exported symbols; no module procedure
  has any. GENRPT's REFERENCE line named two ENTRY dummies; each entry's
  wrapper names its own.
- `base/main.f90` imports FVS and fvsGetICCode, and `base/apisubs_ext.f90`
  SPESRT, OPADD and OPINCR, from their modules.

The checked interfaces rejected one call, present in original F77: OPADD's
entry OPINCR passes OPCYCL the first element of its `IY(1)` dummy for a
41-element array (new **bug 83**, a declaration defect). It stays on
OPCYCL's legacy external, listed as deferred.

### MOD15: procedure-interface closure and SP18a handoff

The MOD03 index at the MOD15 checkpoint, regenerated from the 24 manifests contains 2,274
selected paths and 2,091 Fortran compilation sources with 4,845 scoped units
(3,389 subroutines, 137 functions, 1,313 modules, five BLOCK DATA units and
one program). The 366 ENTRY declarations include the deferred groups and
the NVEL boundary. BLKINIT is the only remaining collision, with one load
root per variant. Its checked zero-argument call to the native `BLKDAT_XX`
retains that initializer's external symbol and its position in the load
sequence. The C constructor uses the `fvsBlockDataInit(void)` prototype
and the 24 roots keep their `BIND(C)` name.

The remaining callers of `fvsGetRtnCode`, `fvsSetRtnCode` and
`fvsGetKeywordFileName` now import from `CMDLINE_MOD`. The inventory test
checks these imports and all 24 load-root interfaces. The external API
adapters retain their MOD09 symbols and ABI directives.

#### Internal calls through legacy wrappers

This is the historical SP18a handoff. Line numbers identify calls in the
MOD15 source. A guarded call remains on its legacy wrapper when a
shared caller is in variants that lack the callee's module. Import the
checked procedure when SP14 converges the source lists and the module is
available in each build. For a cycle, resolve module ordering before
removing the wrapper. The deferred bug sites need their own repairs.

| Reason | Caller file | Callee and line(s) |
|---|---|---|
| Module cycle. The routines import `CMDLINE_MOD`, and `FVS_API_LINKS_MOD` checks the outgoing calls. | `base/cmdline_mod.f90` | FILCLOSE 36, 353. GENRPT 40. FILOPN 191. GETSTD 271, 305. PUTSTD 423. |
| Module cycle. OPLIST calls MCNVRT, whose local interface checks OPKEY. | `base/mcnvrt_mod.f90` | OPKEY 62. |
| Variant selection | `vbase/cratet_mod.f90` | SMHTRG 1076. HTONT 1934, 2950. AVHT40 3327, 3457. |
| Variant selection | `vbase/dgdriv_mod.f90` | SEIMORT 813. |
| Variant selection | `vbase/dgf_mod.f90` | DGFRA 740, 5117, 5790. DGFRWGS 762, 7292. DGFASP 1637, 2680, 3265, 5777, 12652. DGFJUN 1645, 1677, 2666, 3275, 5759, 7277, 12638. DGFCOB 1679. DGFCOA 2693, 3301. RWGSDG 6519. GEMDG 9941. SEILTDG 11812, 11987. |
| Variant selection | `vbase/morts_vbase_mod.f90` | BMTMRT 721. NWCMRT 722. SCOMRT 723. TTMRT 724. UTMRT 725. MSBMRT 852, 3217. |
| Variant selection | `vbase/regent_mod.f90` | SMHGDG 1495, 1509, 1807, 1817. SEISTHG 4672. HTGR5 12938, 13136. SITERANGE 2697, 3159, 6518, 7434, 13946, 14465, 14985, 15794, 16156, 16586. |
| [Bug 77](FOUND_BUGS.md#77-esuckr-passes-dbssprt-a-two-character-species-label-it-reads-as-three) | `estb/esuckr_estb_mod.f90`, `strp/esuckr_strp_mod.f90` | DBSSPRT 343, 349 (ESTB) and 344, 354 (STRP). |
| [Bug 78](FOUND_BUGS.md#78-cutqfa-passes-clsstk-an-integer-as-its-real-lower-height-limit) | `base/cutqfa_mod.f90` | CLSSTK 120, 128. |
| [Bug 79](FOUND_BUGS.md#79-ies-bfvol-reads-rxdibss-integer-log-count-as-a-real) | `ie/bfvol_ie_mod.f90` | RXDIBS 190. |
| [Bug 80](FOUND_BUGS.md#80-bcs-vols-calls-ecvol-with-an-older-five-argument-list) | `canada/bc/vols_bc_mod.f90` | ECVOL 234. |
| [Bug 82](FOUND_BUGS.md#82-fmcroww-passes-natcrs-a-logical-as-its-one-character-livedead-code) | `fire/base/fmcroww_base_mod.f90` | NATCRS 440. |
| [Bug 83](FOUND_BUGS.md#83-opincr-declares-the-cycle-year-array-with-one-element-and-passes-it-as-41) | `base/opadd_mod.f90` | OPCYCL 275. |

The 72 sites comprise eight cycle calls with explicit interfaces, 54
variant-guarded calls (23 caller-file/callee pairs), and ten wrapper calls
deferred for defects. Legacy external symbols remain available for the
documented API and its existing ABI. SP18a decides which other symbols to
retire after accounting for these calls.

#### External ENTRY groups held for defects

These 25 sites reach the original external implementations. They remain
deferred with their groups under the plan's separate-correction rule.

| Defect | Caller file | Callee and line(s) |
|---|---|---|
| [Bug 13](FOUND_BUGS.md#13-bmin-uses-dummy-arguments-belonging-to-a-different-entry), EXBM group | `base/dampro_mod.f90` | BMDAM 73. |
| EXBM | `base/oplist_mod.f90` | BMKEY 331. |
| EXBM | `base/triple_mod.f90` | BMTRIP 119, 147. |
| EXBM | `dbsqlite/dbsin_mod.f90` | BMLNKD 664, 682, 701, 720. |
| EXBM | `vbase/cuts_mod.f90` | BMSLSH 1752. |
| EXBM | `vbase/initre_vbase_mod.f90`, `canada/bc/initre_bc_mod.f90`, `metric/vbase/initre_on_mod.f90` | BMIN 4270 (U.S.), 4262 (BC), 4359 (ON). |
| [Bug 74](FOUND_BUGS.md#74-the-alsotry-keyword-reads-an-echo-flag-that-evalso-does-not-receive), EVTACT group | `base/evif_mod.f90` | EVEND 54. |
| EVTACT | `vbase/initre_vbase_mod.f90` | EVEND 327, 2464. EVTHEN 2446. EVALSO 2456. |
| EVTACT | `canada/bc/initre_bc_mod.f90` | EVEND 327, 2503. EVTHEN 2485. EVALSO 2495. |
| EVTACT | `metric/vbase/initre_on_mod.f90` | EVEND 325, 2533. EVTHEN 2515. EVALSO 2525. |

#### Foreign and indirect calls

| Boundary | Interfaces identified in the selected model sources |
|---|---|
| C shims and load root | `base/apisubsc.h` declares `fvsSetCmdLineC`, `fvsTreeAttrC`, `fvsSpeciesAttrC`, `fvsEvmonAttrC`, `fvsSpeciesCodeC`, `fvsStandIDC`, `fvsUnitConversionC`, `fvsCloseFileC`, `fvsSVSObjDataC` and `fvsFFEAttrsC` for the C wrappers. `base/blkinit.c` declares `fvsBlockDataInit`. MOD09 owns the public boundary. |
| SQLite (`dbsqlite/fvsqlite3.c`) | The implicit calls use `FSQL3_ADDCOLIFABSENT`, `FSQL3_BIND_DOUBLE`, `FSQL3_BIND_INT`, `FSQL3_BIND_TEXT`, `FSQL3_CLOSE`, `FSQL3_COLCNT`, `FSQL3_COLINT`, `FSQL3_COLISNULL`, `FSQL3_COLNAME`, `FSQL3_COLREAL`, `FSQL3_COLTEXT`, `FSQL3_ERRMSG`, `FSQL3_EXEC`, `FSQL3_FINALIZE`, `FSQL3_OPEN`, `FSQL3_PREPARE`, `FSQL3_RESET`, `FSQL3_STEP` and `FSQL3_TABLEEXISTS`. MOD19 kept these calls implicit and left connections and statements with the C wrapper; its transaction helpers bind `FSQL3_EXEC` through `DB_TRANSACTION_MOD`. `dbsqlite/dbstables.f90` already supplies `BIND(C)` interfaces for its memory-table path, including `FSQL3_COLDOUBLE`. |
| FOFEM and CFIM | `FM_FOFEM` in `fire/vbase/fmsoilheat_mod.f90:238` and `CFIM_DRIVER` in `canada/fire/bc/fmcfim_bc_mod.f90:174` use the existing C and C++ library adapters, including the selected DEC aliases. |
| ORGANON | `ORGSPC` in `vbase/cratet_mod.f90:654` and `vbase/dgdriv_mod.f90:392`, `PREPARE` in `vbase/cratet_mod.f90:682`, and `EXECUTE` in `vbase/dgdriv_mod.f90:525` retain the native library calling contracts. |
| NVEL | `R9VOL` in `ls/gvrvol_mod.f90:132,152,161,187,195` and `VOLINITNVB` in `vvolume/fvsvol_vvolume_mod.f90:330,486` retain the native external contracts. `R9CLARK` in `canada/on/varvol_on_mod.f90:168,193,216,263,280` and `VOLEQDEF` in `volume/voleqdef_nvel_mod.f90:43` already have explicit local interfaces. |
| Indirect calls | The ENTRY index finds all 98 random-draw procedure arguments to BACHLO (80 RANN, 7 ESRANN, 11 SVRANN), checked by `UNIFORM_DRAW`. Its three `RANGEN` calls use that interface. The dispatchers have 228 typed procedure pointers, with 4,066 static binding sites across the native binders. The existing migration checker and inventory check the generic specifics, binders and forwarding contracts. |

For a diagnostic build, use a disposable tree containing the main sources
and the selected NVEL revision. For example, from its `bin` directory run
`make FVSie.setup FVS_FOPT='-O0 -ffp-contract=off -Wimplicit-interface'`.
The compiler identifies active call statements, including external function
references. The MOD03 index provides source scopes and variant membership.
Undefined object symbols also identify calls using an explicit interface to
an external wrapper, such as the CMDLINE cycle calls. The selected GNU
builds reported 102 remaining implicit call sites in the model outside
SQLite. The tables account for all of them (54 variant-guarded, ten deferred
wrapper, 25 blocked ENTRY and 13 foreign calls). SQLite accounted for 1,332
sites in 51 files. The 1,406 sites inside NVEL and ORGANON belong to the
supplier implementations defined as boundaries in the MOD03 scope.

The two GNU preprocessing selections exercised all 27 model Fortran
sources with directives. `CMPgcc` selects the GNU C wrappers and SQLite
symbol spellings. The alternate pass omitted `CMPgcc` and defined `_WIN64`
to inspect the other source selection. Native Intel and Windows ABI
qualification remains with MOD06a. The selected Make executable and
library share the audited source lists. The CMake and external-client
boundaries remain those of MOD03 and MOD09.

## Target module layers and first pilot

Arrows mean imports. Callback contracts belong below implementations, and
lifecycle code initializes data owners, keeping the proposed dependencies
acyclic:

```mermaid
flowchart TD
  API[External compatibility adapters] --> Run[Stand and cycle orchestration]
  Run --> IO[Input and reporting]
  Run --> Ext[Extension procedures]
  Run --> Eq[Native equations]
  Ext --> Eq
  Ext --> State[State owners and callback contracts]
  IO --> State
  Eq --> State
  IO --> Helpers[Leaf helpers]
  Eq --> Helpers
  Eq --> Foreign[Foreign-library adapters]
  IO --> Foreign
  Foreign --> State
  State --> Config[Native configuration and types]
```

The MOD07 pilot is **ISTFNB only**, selected by all 24 variants. It is a
default-integer function of one `character(len=*)` argument, with one internal
call at `vbase/sumhed.f90`. It has no includes, callees, ENTRY, COMMON, SAVE,
DATA, RNG or argument writes. ALGSLP was considered but has 164 call sites in
46 source files; it is a later batch.

Use a new `base/istfnb_mod.f90` containing ISTFNB in ISTFNB_MOD, with private
defaults and only ISTFNB public. Update SUMHED with `use ISTFNB_MOD, only:
ISTFNB`, removing its conflicting local type declaration of that name. Keep
`base/istfnb.f90` as the external compatibility wrapper, importing the module
function under a local alias and preserving its integer result and assumed-
length character ABI. Leave ISTLNB, SUMHED's COMMON declarations and its
formatting unchanged. Both sources remain selected in every manifest.

Pilot assessment ran 87,381 direct strings against Fortran VERIFY, including
zero length, blanks, ordinary characters, tabs and NULs, with input preservation
and diagnostic flags. Five title/header cases compiled and ran through the
real SUMHED in all 24 variants; only REVISE was a fixed test stub. Screen
output is not part of the suite's normal file comparison, so MOD07 must retain
a focused SUMHED output check as well as the full corrected/immediate suites.
Add its incompatible-call compiler control during MOD07. No procedure has
been moved and no module or state owner has been implemented in Phase 1.

MOD07 (19 November 2026) carried out this design as written; ISTFNB_MOD's
argument is `intent(in)`, since the function only reads it. The retained
check is `tests/parity/check_istfnb_pilot.py`, which covers the same string
set, seven titles and the compiler control; see the plan for the outcome. The
index's call resolution is lexical: it lists SUMHED's call against both the
module function and the external wrapper, and it does not follow the
wrapper's renamed import. Later batches should not read a second listed
definition as a second implementation without checking the caller's USE.
Since MOD08 the index resolves a renamed import used in a CALL statement
(`call RANN_CHECKED(SEL)` in a wrapper) to the module procedure alone.

### SP18a retained external wrappers

The table lists the forwarding procedures kept at SP18a. Phase 9 retired
the seven rows tied to bug numbers and moved EXBM and EVTACT to checked
modules. The GNU ABI check in `check_api_boundary.py` requires
the SP17 names for the MOD09 boundary, including the Fortran module version
entries, the C bindings, the R adapters and the legacy stop/restart names.

| File | Kept entries | Reason |
|---|---|---|
| `base/fvs_ext.f90`, `base/errgro_ext.f90` | FVS, fvsGetICCode | Simulation driver and return-code API. |
| `base/cmdline_ext.f90` | fvsSetCmdLine, fvsGetStoppointCodes, fvsSetStoppointCodes, fvsGetRestartCode, clearrestartcode, fvsRestart, fvsRestartLastStand, fvsGetKeywordFileName, fvsSetRtnCode, fvsGetRtnCode, fvsStopPoint, getAmStopping, fvsSetCmdLineC | Command, status and restart API, including both original ENTRY pairs. |
| `base/apisubs_ext.f90`, `base/apisubsc.c` | fvsTreeAttr, fvsSpeciesAttr, fvsEvmonAttr, fvsCloseFile, fvsSVSObjData, fvsFFEAttrs and fvsUnitConversion, plus their C bindings and the other `Cfvs*` adapters in `base/apisubsc.h` | Fortran, C and R attribute and file API. |
| `base/variant_selection.f90` and `base/apisubsc.c` | fvsSelectVariantC and CfvsSelectVariant | Runtime default selection for library clients. |
| `dispatch/fvsstd_ext.f90`, `vvolume/fvsvol.f90` and the six `volume/fvs*_ext.f90` wrappers | FVSSTD, FVSVOL, FVSBRUCEDEMARS, FVSHANNBARE, FVSOLDFST, FVSOLDGRO, FVSOLDSEC, FVSSIERRALOG | Preserve the SP17 `fvs*` symbol family for report and volume callers. |
| `dbsqlite/dbssprt.f90` | DBSSPRT | Four ESUCKR label calls, bug 77. |
| `dispatch/cutstk_ext.f90` | CLSSTK | Two CUTQFA lower-height arguments, bug 78. |
| `base/rxdibs.f90` | RXDIBS | IE BFVOL log-count declaration, bug 79. |
| `dispatch/execon_ext.f90` | ECVOL | BC VOLS's five-argument call, bug 80. |
| `dispatch/natcrs_ext.f90` | NATCRS | FMCROWW live/dead argument, bug 82. |
| `base/opcycl.f90` | OPCYCL | OPINCR cycle-year dummy shape, bug 83. |
| `canada/bc/becset.f90` | SEILTDG | Two BC diameter-growth calls using native-size outputs, bug 86. |

The API also includes the ordinary external implementations in
`base/apisubs_ext.f90`, the file/memory-table entries in
`dbsqlite/dbstables.f90` and the version routines in `base/version.f90`.
The Phase 9 diagnostic build verified the remaining boundaries.

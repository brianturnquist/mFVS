"""Compare the merged FMIN, DBSSTANDIN, MISIN and MISIN0 with the routines they replaced.

Each case is a keyword file that the stand keyword reader of a live FVS library
reads twice: once with the original routine bound to a dispatcher, once with
the merged one. The model calls FMIN and DBSSTANDIN directly, so the check brings
back their old dispatchers (DISPATCHED) and compiles the callers against them.
FMIN decks hold generated fire keyword records. DBSSTANDIN decks
query generated SQLite stand tables. MISIN decks hold generated mistletoe records, and
also run MISIN0 before each stand. As in check_initre_family.py, the two runs
must leave the same output files and return codes, and the same bytes in the
library's storage after every stand. With gcov, every executable line of the
merged routines must run, except those in UNREACHABLE.
"""

from __future__ import annotations

import argparse
from array import array
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
import random
import re
import sqlite3
import subprocess
import sys
import tempfile

sys.dont_write_bytecode = True

from check_initre_family import CALIBRATIONS, HASH, UNSTABLE, symbol_table
from compare_outputs import compare_directories
from initre_decks import GROUPS, card
from merged_sources import FLAGS, READERS, ROOT, gcov_command, git_show, provenance

METRIC = ("BC", "ON")
ROUTINES = {"FMIN": ("FMIN", "FMKEY", "FMKEYDMP", "FMKEYRDR"), "DBSSTANDIN": ("DBSSTANDIN",),
            "MISIN": ("MISIN", "MISKEY", "MISIN0")}
MODULES = ("FMIN", "DBSSTANDIN", "MISIN", "MISIN0")
# Readers without a dispatcher since NAM01, and the sources between the driver and their calls.
DISPATCHED = ("FMIN", "DBSSTANDIN")
CALLERS = ("dbsqlite/dbsin_mod.f90", "vbase/initre_family_mod.f90")
NO_MISTLETOE = ("CS", "LS", "NE", "ON", "SN")
HEAD = ["STDIDENT", "PROBE    READER DIRECT PARITY", card("INVYEAR", 2001), card("NUMCYCLE", 2), *GROUPS]

DRIVER = """\
module PROBE_MOD
  use FMIN_MOD, only: FMIN
  use FMIN_BASE_MOD, only: FMIN_BASE
  use FMIN_METRIC_MOD, only: FMIN_METRIC
  implicit none
  character(len=4) :: WHICH
  integer :: LEVEL
  logical :: METRIC
contains
  ! Decks can also read the keywords that only the landscape call accepts.
  subroutine FMIN_PROBE(ICALL,NSP,LKECHO)
    include 'PRGPRM.f90'
    integer :: ICALL
    character(len=4) :: NSP(MAXSP,3)
    logical :: LKECHO
    if (WHICH == 'new') then
       call FMIN(LEVEL,NSP,LKECHO)
    else if (METRIC) then
       call FMIN_METRIC(LEVEL,NSP,LKECHO)
    else
       call FMIN_BASE(LEVEL,NSP,LKECHO)
    end if
  end subroutine FMIN_PROBE
end module PROBE_MOD

program CHECK_READERS
  use PROBE_MOD
  use HASH_STATE, only: OFFSETS, SIZES, SNAPSHOT
  use iso_fortran_env, only: int64
  use VARIANT_SELECTION_MOD, only: FVS_SELECT_VARIANT
  use FVS_CONTROL_MOD, only: fvsSetCmdLine, fvsRestart
  use CMDLINE_MOD, only: fvsGetRtnCode
  use CONTRL_MOD, only: ICL1,LSTART,LFLAG,ICYC,JOSTND
  use INITRE_MOD, only: INITRE
  use FMIN_DISPATCH_MOD, only: FMIN_BIND, FMKEY_BIND, FMKEYDMP_BIND, FMKEYRDR_BIND, FMKEY
  use FMIN_MOD, only: FMKEY_MERGED => FMKEY
  use FMIN_BASE_MOD, only: FMKEY_BASE, FMKEYDMP_BASE, FMKEYRDR_BASE
  use FMIN_METRIC_MOD, only: FMKEY_METRIC, FMKEYDMP_METRIC, FMKEYRDR_METRIC
  use DBSSTANDIN_DISPATCH_MOD, only: DBSSTANDIN_BIND
  use DBSSTANDIN_MOD, only: DBSSTANDIN
  use DBSSTANDIN_VDBSQLITE_MOD, only: DBSSTANDIN_VDBSQLITE
  use DBSSTANDIN_METRIC_MOD, only: DBSSTANDIN_METRIC
  use EXMIST_MOD, only: MISIN_BIND, MISIN0_BIND, MISKEY_BIND, MISKEY
  use MISIN_SHARED_MOD, only: MISIN_SHARED, MISKEY_SHARED
  use MISIN_BC_MOD, only: MISIN_BC, MISKEY_BC
  use MISIN_MISTOE_MOD, only: MISIN_MISTOE, MISKEY_MISTOE
  use MISIN0_SHARED_MOD, only: MISIN0_SHARED
  use MISIN0_BC_MOD, only: MISIN0_BC
  use MISIN0_MISTOE_MOD, only: MISIN0_MISTOE
  implicit none
  character(len=2) :: VARIANT
  character(len=8) :: TEXT
  character(len=1000) :: TABLE
  character(len=*), parameter :: COMMAND = '--keywordfile=probe.key'
  integer :: STATUS,RESTART,UNIT,N,I
  integer(int64) :: BASE
  call get_command_argument(1,VARIANT)
  call get_command_argument(2,WHICH)
  call get_command_argument(3,TABLE)
  call get_command_argument(4,TEXT)
  read(TEXT,*) LEVEL
  METRIC = VARIANT == 'BC' .or. VARIANT == 'ON'
  open(newunit=UNIT,file=TABLE,status='old')
  read(UNIT,*) N
  allocate(OFFSETS(N),SIZES(N))
  read(UNIT,*) (OFFSETS(I),SIZES(I),I = 1,N)
  close(UNIT)
  BASE = loc(ICYC)
  call FVS_SELECT_VARIANT(VARIANT,STATUS)
  if (STATUS /= 0) error stop 'select'
  call FMIN_BIND(FMIN_PROBE)
  if (WHICH == 'new') then
     call FMKEY_BIND(FMKEY_MERGED)
     call DBSSTANDIN_BIND(DBSSTANDIN)
  else if (METRIC) then
     call FMKEY_BIND(FMKEY_METRIC)
     call FMKEYDMP_BIND(FMKEYDMP_METRIC)
     call FMKEYRDR_BIND(FMKEYRDR_METRIC)
     call DBSSTANDIN_BIND(DBSSTANDIN_METRIC)
  else
     call FMKEY_BIND(FMKEY_BASE)
     call FMKEYDMP_BIND(FMKEYDMP_BASE)
     call FMKEYRDR_BIND(FMKEYRDR_BASE)
     call DBSSTANDIN_BIND(DBSSTANDIN_VDBSQLITE)
  end if
  if (all(VARIANT /= ['CS','LS','NE','ON','SN'])) then
     if (WHICH == 'new') then
        call MISIN_BIND(MISIN_SHARED)
        call MISKEY_BIND(MISKEY_SHARED)
        call MISIN0_BIND(MISIN0_SHARED)
     else if (VARIANT == 'BC') then
        call MISIN_BIND(MISIN_BC)
        call MISKEY_BIND(MISKEY_BC)
        call MISIN0_BIND(MISIN0_BC)
     else
        call MISIN_BIND(MISIN_MISTOE)
        call MISKEY_BIND(MISKEY_MISTOE)
        call MISIN0_BIND(MISIN0_MISTOE)
     end if
  end if
  call fvsSetCmdLine(COMMAND,len(COMMAND),STATUS)
  if (STATUS /= 0) error stop 'cmdline'
  call fvsRestart(RESTART)
  call fvsGetRtnCode(STATUS)
  if (STATUS /= 0 .or. RESTART /= 0) error stop 'initial call'
  open(newunit=UNIT,file='probe.state',status='replace',access='stream',form='unformatted')
  do I = 1,merge(56,54,METRIC)
     call FMKEY(I,TEXT)
     write(UNIT) TEXT
  end do
  do I = 1,merge(30,11,VARIANT == 'BC')
     TEXT = ' '
     call MISKEY(I,TEXT)
     write(UNIT) TEXT
  end do
  do I = 1,10
     ICL1 = 0
     LSTART = .true.
     LFLAG = .true.
     ICYC = 0
     call INITRE()
     call fvsGetRtnCode(STATUS)
     write(UNIT) int(STATUS,int64)
     call SNAPSHOT(UNIT,BASE)
     if (STATUS /= 0) exit
  end do
  if (STATUS == 0) error stop 'keyword file did not end'
  close(UNIT)
end program
"""

# Lines that no input reaches.
UNREACHABLE = {
    "call ERRGRO(.true.,6)": "KEYRDR never returns code 1",
    "if (IPRMPT.ne.2) then": "MISIN's IPRMPT is always 0",
    "call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)": "MISIN's IPRMPT is always 0",
    "call ERRGRO (.true.,25)": "MISIN's IPRMPT is always 0",
    "&IPRMPT,IRECNT,ICYC)": "MISIN's IPRMPT is always 0",
    "call ERRGRO (.true.,6)": "FMKEYRDR never returns code 1",
    "call GROHED (IOUT)": "the stand reader has printed the heading",
    "write (IOUT,12)": "the stand reader has printed the heading",
    "LFLAG = .false.": "the stand reader has printed the heading",
    "if (LKECHO)write (JOSTND,51) ADJUSTR(CECOREG(:LENECO)),KODTYP": "SN's HABTYP sets ICL5 to KODTYP",
    **{f"&'(T12,''FIRE MODEL NOT LINKED, {data} IGNORED.'')')": "FMLNKD returns true"
       for data in ("FUELS PHOTO DATA", "FUELS DATA", "SOFT FUELS DATA", "FUEL MODEL")},
}


# ---------------------------------------------------------------- fire decks

def fire_keywords() -> list[str]:
    text = (ROOT / READERS["FMIN"][0]).read_text()
    table = text[text.index("TABLE(KWCNT) = (/"):text.index("contains")]
    return [name.strip() for name in re.findall(r"'([^']*)'", table)]


FIELDS = (None, None, None, 0, 1, 2, 3, 5, 11, 12, 14, 0.5, 0.9, 25.4, 40, 60, 75, 100.5, 150, 999, 1200, -1, -5, 0.00001)


# Handlers in fire/base/fminkeys_mod.f90 that stop on extreme values. Both versions share them.
ORDINARY = {"FUELDCAY": (1, 0.1), "FUELMULT": (1.2, None, 0.8), "PILEBURN": (1, 1, 70, 10, 80),
            "POTFWIND": (30, 10), "POTFTEMP": (30, 20), "DUFFPROD": (1, 0.02)}


def fire_record(rng, name: str) -> list[str]:
    if name in ORDINARY:
        return [card(name, *ORDINARY[name])]
    count = 12 if name in ("FUELINIT", "MOISTURE", "POTFMOIS") else 7
    values = [None if rng.random() < 0.25 else rng.choice(FIELDS) for _ in range(count)]
    values[0] = rng.choice((None, 0, 1, 2, 2005, 3))
    # Most records for these keywords must have valid species, models or classes.
    if name in ("SALVSP", "FMORTMLT", "SNAGFALL", "SNAGBRK", "SNAGDCAY", "FUELPOOL", "SNAGPSFT", "SNAGINIT"):
        values[{"SALVSP": 1, "FMORTMLT": 2}.get(name, 0)] = rng.choice((1, 2, None, 0, "GRP", "ZZ"))
    if name == "FMORTMLT":
        values[1:2] = [rng.choice((None, 0.5, 1.7))]
        values[3:5] = [rng.choice((None, 0, 5, 20)), rng.choice((None, 10, 50, 999))]
    if name in ("SNAGCLAS", "MORTCLAS"):
        values = [rng.choice((None, 0, 5, 12, 30, 36, 60, 95, 999)) for _ in range(7)]
    if name == "FUELMOVE":
        values[1:3] = [rng.choice((None, 0, 3, 6, 11, 12, -1)), rng.choice((None, 2, 6, 11, 4))]
        values[3:7] = [rng.choice((None, None, 0, 0.4, 1, 12.5, -2)) for _ in range(4)]
    if name == "DEFULMOD":
        values[1] = rng.choice((None, 0, 9, 14, 100, 256, 300, 5, 10))
        values[2:7] = [rng.choice((None, None, 0, 0.02, 109, 2000, 3500, -1)) for _ in range(5)]
        extra = "".join(str(rng.choice(("", "", 0, 0.03, 0.2, 1.1, 0.5, "x" if rng.random() < 0.1 else 0.01))).rjust(10)
                        for _ in range(7))
        return [card(name, *values), extra]
    if name == "FUELFOTO":
        values[:2] = [rng.choice((None, 1, 4, 5, 40)), rng.choice((None, 1, "1A", "23"))]
    if name in ("CARBCALC", "FIRECALC", "SOILHEAT", "SNAGSUM"):
        values[0] = rng.choice((None, 0, 1, 2, -1))
    if name == "USECFIM":
        values = [rng.choice((None, None, 0, 5, 80, 300, -3)) for _ in range(7)]
    if name == "CFIMCALC":
        values[:3] = [rng.choice((None, 0, 2, 9)) for _ in range(3)]
    if name in ("SALVSP", "MOISTURE", "SIMFIRE", "FLAMEADJ", "SALVAGE", "PILEBURN", "FUELTRET", "DROUGHT", "FUELMOVE",
                "FUELMODL", "DEFULMOD", "FIRECALC", "FMODLIST", "FMORTMLT") and rng.random() < 0.15:
        return [card(name, 1, parms="PARMS(1,2,3)")] if rng.random() < 0.6 else [card(name, 1, None, parms="PARMS(1,2)")]
    return [card(name, *values)]


def fire_decks(variant: str) -> dict[str, list]:
    decks, names = {}, [n for n in fire_keywords() if n != "END"]
    for number in range(24):
        rng = random.Random(f"{variant}{number}")
        body = [record for _ in range(3) for name in rng.sample(names, len(names)) for record in fire_record(rng, name)]
        decks[f"keywords-{number}/{2 if number % 6 == 5 else 1}"] = [
            *HEAD, "NOTREES", *(["NOECHO"] if number % 4 == 3 else []), "FMIN", *body, "END"]
    comments = ["! skipped", "* echoed", "* again", "", "COMMENT", "text", "END", "NOTAKEY", " SIMFIRE", "simfire   ",
                card("SIMFIRE", 1, parms="parameters"), "MOREOUT", "END"]
    decks["comments/1"] = [*HEAD, "NOTREES", "FMIN", *comments]
    decks["first-keyword/1"] = ["FMIN", *comments, "NOTREES"]
    decks["parms/1"] = [*HEAD, "NOTREES", "FMIN", card("DEFULMOD", 1, parms="PARMS(9,1,2)"),
                        card("DEFULMOD", 1, None, parms="PARMS(9,1)"), "SIMFIRE".ljust(19) + "PARMS(1,2)", "END"]
    decks["landscape/2"] = [*HEAD, "NOTREES", "FMIN", card("LANDOUT", 0, 0, 0), card("LANDOUT", 0, 1, 0, 3, 6, 1), "END"]
    decks["event/1"] = [*HEAD, "NOTREES", "IF", "YEAR GT 2005", "THEN", "FMIN", card("SIMFIRE", 0, 10, 1, 20),
                        card("FMORTMLT", 0, 0.5, 1, 0, 50), card("SIMFIRE", 0, parms="PARMS(10,1,20)"), "END", "ENDIF"]
    decks["eof/1"] = [*HEAD, "NOTREES", "FMIN", "BURNREPT", None]
    decks["eof-comment/1"] = [*HEAD, "NOTREES", "FMIN", "COMMENT", "text", None]
    for name in ("SIMFIRE", "FLAMEADJ", "SALVAGE", "FUELMOVE", "DEFULMOD", "FMORTMLT"):
        decks[f"eof-parms-{name}/1"] = [*HEAD, "NOTREES", "FMIN", card(name, 1, parms="PARMS(1, &"), None]
    # Fill the activity storage, which rejects the last multipliers.
    decks["full/1"] = [*HEAD, "NOTREES", "NOECHO", *[card("THINPRSC", 1, 0.9)] * 3000, "ECHO", "FMIN",
                       card("FMORTMLT", 1, 0.5, 1, 1, 5), card("SIMFIRE", 1), "END"]
    return decks


# --------------------------------------------------------------- stand tables

def columns(variant: str) -> dict[str, tuple]:
    """Column -> possible values. None is NULL."""
    text = (ROOT / READERS["DBSSTANDIN"][0]).read_text()
    real, whole = (None, 0, -3, 0.5, 2.5, 6.2, 7, 55.25, 120, 3000), (None, 0, 1, 2, 5, 9)
    special = {
        "STAND_CN": (None, "", "  123", "9" * 45), "STAND_ID": (None, "", " STAND1", "S" * 30),
        "ECOREGION": (None, "", "  ", "232", "M221", " 231A", "IDFdk1/01", "ICHmw2/01-Ys", "X" * 30, "1234567890", 232),
        "HABITAT": (None, "", "260", " 130", "CDS715", "ABCDEFGHIJKL", 570, "1234567890"), "PV_REF_CODE": (None, 0, 101, 622),
        "REGION": (None, 1, 4, 8), "FOREST": (None, 3, 10, 17), "DISTRICT": (None, 2), "COMPARTMENT": (None, 11),
        "LOCATION": (None, 118, 80106, 915, 403), "INV_YEAR": (None, 1990, 2003), "NUM_PLOTS": (None, 1, 10),
        "NONSTK_PLOTS": (None, 0, 2, 10), "STK_PCNT": (None, 0, 0.8, 85, 150, -1),
        "SITE_SPECIES": (None, "", "DF", " df", "202", "PSME", "19", "ZZZ"), "FOREST_TYPE": (None, 101, 999, 1901, 5),
        "MODEL_TYPE": whole, "PHYSIO_REGION": whole, "STATE": whole, "COUNTY": whole, "STDORGCD": (None, 0, 1),
        "FUEL_MODEL": (None, 8, 10), "PHOTO_REF": (None, 1, 4, 5, 32, 40), "PHOTO_CODE": (None, "", "1A", "12", " 3", "ZZ"),
        "DG_MEASURE": (None, 0, 5, 7.5, -2), "HTG_MEASURE": (None, 0, 5, 7.5, -2), "MORT_MEASURE": (None, 0, 5, 7.5, -2),
        "ELEVATION": (None, 0, 12, 35.5, 900), "ELEVFT": (None, 0, 4200), "SITE_INDEX": (None, 1, 2, 3, 6, 18.5, 65, 110),
        "MAX_BA": (None, 0, 45, 250), "MAX_SDI": (None, 400, 1100), "BRK_DBH": (None, 5, 999),
        "BASAL_AREA_FACTOR": (None, 0, 40, -20), "INV_PLOT_SIZE": (None, 1, 300), "SAM_WT": (None, 11.5),
    }
    names = {n for group in re.findall(r"(?m)^ +case\(('[A-Z_]+'(?:,'[A-Z_]+')*)\)$", text) for n in re.findall(r"\w+", group)}
    names -= {"CA", "NC", "SO", "WS"}
    names |= {n for n in re.findall(r"'(FUEL_\w+) *'", text)} | {"OTHER_COLUMN"}
    return {name: special.get(name, special["HABITAT"] if name == "PV_CODE" else real) for name in sorted(names)}


def stand_database(path: Path, variant: str, number: int) -> None:
    rng = random.Random(f"{variant}{number}")
    options = columns(variant)
    chosen = [n for n in rng.sample(sorted(options), len(options)) if rng.random() < (1.0, 0.7, 0.35)[number % 3]]
    if "ELEVFT" in chosen and number % 2:
        chosen.remove("ELEVFT")
    chosen = chosen or ["AGE"]
    nulls = (0.0, 0.1, 0.4)[number % 3]
    values = [None if rng.random() < nulls else rng.choice(options[n][1:]) for n in chosen]
    with sqlite3.connect(path) as connection:
        connection.execute(f"create table STAND ({','.join(chosen)})")
        connection.execute(f"insert into STAND values ({','.join('?' * len(chosen))})", values)
    connection.close()


def stand_decks(variant: str) -> dict[str, list]:
    def query(sql: str) -> list[str]:
        return ["DATABASE", "DSNIN", "probe.db", "STANDSQL", sql, "ENDSQL", "END"]

    decks = {}
    for number in range(60):
        head = ["NOTREES"] if number % 4 == 0 else [*HEAD, "NOTREES"]
        more = {1: [card("GROWTH", 1, 7.5, 1, 6.5, 5)], 2: ["STANDCN", " 77"], 3: ["NOECHO"],
                4: [card("DESIGN", 40, 300, 5, 8, 2)]}.get(number % 5, [])
        decks[f"stand-{number}/1"] = [*head, *more, *query("SELECT * FROM STAND")]
    decks["stand-error/1"] = ["NOTREES", *query("SELECT * FROM MISSING")]
    decks["stand-empty/1"] = ["NOTREES", *query("SELECT * FROM STAND WHERE 1 = 0")]
    return decks


# ------------------------------------------------------------ mistletoe decks

MISTLETOE = ("MISTMULT", "MISTHMOD", "MISTPREF", "MISTMORT", "MISTPRT", "MISTGMOD", "MISTOFF", "MISTPINF", "MISTABLE")
SPATIAL = ("NEWSPRED", "DMCRTHRD", "DMSED", "DMOPAQ", "DMKTUNE", "DMSTUNE", "DMITUNE", "DMETUNE", "DMLIGHT", "DMDEATH",
           "DMCAP", "DMCLUMP", "DMAUTO", "DMTABLE", "DMOPQMLT", "DMFLOWER", "DMBCI", "DMBCA")


def mistletoe_record(rng, name: str) -> list[str]:
    values = [None if rng.random() < 0.3 else rng.choice((0, 0.5, 1, 1.5, 2, 4, 6, 7, -1)) for _ in range(6)]
    species = rng.choice((None, 0, 1, 2, 3, "ALL", "PL", "DF", "GRP", "ZZ", 99, -2))
    if name in MISTLETOE:
        values[:2] = [rng.choice((None, 0, 1, 2, 2005)), species]
        if name == "MISTPRT":
            values[0] = rng.choice((None, 0, 2.5, 5, -1))
        follow = [" ".join(str(rng.choice((0, 0.5, 0.9, 1, 20))) for _ in range(6))]
        valid = species in (None, 0, 1, 2, 3, "ALL", "GRP", "PL", "DF")
        # A rejected species leaves the supplemental record to be read as a keyword.
        return [card(name, *values), *(follow if name in ("MISTHMOD", "MISTPREF", "MISTGMOD") and valid else [])]
    if name == "DMCRTHRD":
        rows = rng.choice(([(0, 0, 1), (0, 1, 1), (1, 1, 1), (1, 1, 2), (1, 2, 2)], [(0, 0, 1)] * 5))
        return [name, *("".join(str(v).rjust(10) for v in row) for row in rows)]
    if name == "DMSED":
        return [card(name, rng.choice((889347, 17, 3)))]
    if name == "DMLIGHT":
        rows = []
        for step in range(rng.choice((1, 2, 4))):
            x = rng.choice((step / 4, step / 4, step / 4, 1.5, 0))
            rows.append(card("", x, rng.choice((0, 0.5, 1)), None if rng.random() < 0.2 else x, rng.choice((0, 1, 2))))
        return [card(name, species), *rows, *([rng.choice(("-999", " "))] if len(rows) < 4 else [])]
    if name in ("DMCLUMP", "DMAUTO", "DMBCA"):
        values[0] = rng.choice((None, 1, 2, 2005))
        if name == "DMAUTO":
            values[1:3] = [rng.choice((None, 0.4, -0.2, -1)) for _ in range(2)]
        return [card(name, *values)]
    if name == "DMBCI":
        values[:2] = [rng.choice((1, 2, None, 99)), rng.choice((1, 2, 3, "PL"))]
        follow = ["".join(str(rng.choice((0, 10.5, 50, 120, 3))).rjust(10) for _ in range(4)) for _ in range(3)]
        return [card(name, *values), *(follow if values[0] in (1, 2) else [])]
    if name not in ("NEWSPRED", "DMTABLE", "DMOPQMLT"):
        values[0] = species
    return [card(name, *values)]


def mistletoe_decks(variant: str) -> dict[str, list]:
    if variant in NO_MISTLETOE:
        return {}
    # The U.S. variants must reject the keywords of the spatial model.
    decks = {}
    names = [*MISTLETOE, *(SPATIAL if variant == "BC" else ("NEWSPRED", "DMTABLE", "DMCAP"))]
    for number in range(40 if variant == "BC" else 20):
        rng = random.Random(f"{variant}{number}")
        body = [record for _ in range(3) for name in rng.sample(names, len(names)) for record in mistletoe_record(rng, name)]
        decks[f"mistletoe-{number}/1"] = [*HEAD, "NOTREES", *(["NOECHO"] if number % 4 == 3 else []),
                                          *(["DEBUG"] if number % 5 == 4 else []), "MISTOE", *body, "END",
                                          "PROCESS", *HEAD, "NOTREES", "MISTOE", "MISTPRT", "END"]
    decks["mistletoe-eof/1"] = [*HEAD, "NOTREES", "MISTOE", "MISTOFF", None]
    for name in ("MISTHMOD", "MISTPREF", "MISTGMOD", *(("DMLIGHT", "DMBCI") if variant == "BC" else ())):
        decks[f"mistletoe-eof-{name}/1"] = [*HEAD, "NOTREES", "MISTOE", card(name, 1, 1), None]
    decks["mistletoe-blank/1"] = [*HEAD, "NOTREES", "MISTOE", " MISTOFF", "NOTAKEY", "MISTOFF", "END"]
    decks["mistletoe-full/1"] = [*HEAD, "NOTREES", "NOECHO", *[card("THINPRSC", 1, 0.9)] * 4100, "ECHO", "MISTOE",
                                 *(record for name in names for record in mistletoe_record(random.Random(name), name)),
                                 card("DMCLUMP", 1, 2), "END"]
    return decks


DECKS = {"FMIN": fire_decks, "DBSSTANDIN": stand_decks, "MISIN": mistletoe_decks}


def names_written(variant: str) -> int:
    """Keyword names that the driver writes before the first stand."""
    return (56 if variant in METRIC else 54) + (30 if variant == "BC" else 11)


def text(records: list) -> str:
    ending = [] if records[-1] is None else ["PROCESS", "STOP"]
    return "\n".join([*(r for r in records if r is not None), *ending]) + "\n"


# ----------------------------------------------------------------------- runs

def run(exe: Path, library: Path, table: Path, case: Path, variant: str, version: str, name: str, deck: str):
    case.mkdir(parents=True)
    if sys.platform == "darwin" and not (case.parent / "FVS.so").exists():
        (case.parent / "FVS.so").symlink_to(library)
    (case / "probe.key").write_text(deck)
    if name.startswith("stand-"):
        number = name.split("/")[0].split("-")[1]
        stand_database(case / "probe.db", variant, int(number) if number.isdigit() else 0)
    command = [str(exe), variant, version, str(table), name.rsplit("/", 1)[-1]]
    try:
        result = subprocess.run(command, cwd=case, capture_output=True, timeout=60)
    except subprocess.TimeoutExpired:
        result = subprocess.CompletedProcess(command, 124, b"", b"timed out")
    state = case / "probe.state"
    words = array("q", state.read_bytes()) if state.exists() and result.returncode == 0 else array("q")
    return result, words, [p.name for p in case.iterdir() if p.is_file() and p.name not in
                           ("probe.key", "probe.state", "probe.db")]


def compare_case(title: str, launch, case: Path, names: list[str], stable: list[int], first: int):
    (a, old, old_files), (b, new, new_files) = (launch(case / version, version) for version in ("old", "new"))
    if a.returncode or b.returncode:
        return f"{title}: exits {a.returncode} and {b.returncode}\n{(a.stderr + b.stderr).decode(errors='replace')[:1500]}"
    if len(old) != len(new) or old[:first] != new[:first]:
        return f"{title}: the keyword names or the number of stands differ"
    for at in range(first, len(old), len(names) + 1):
        if old[at] != new[at]:
            return f"{title}: return codes {old[at]} and {new[at]}"
        if changed := [names[i] for i in stable if old[at + 1 + i] != new[at + 1 + i]]:
            return f"{title}: changed {', '.join(changed[:8])}"
    compared = compare_directories(case / "old", case / "new", old_files, new_files)
    return None if compared["equal"] else f"{title}: output differs: {compared['errors']}"


def through_dispatcher(text: str) -> str:
    """Import the DISPATCHED readers from the dispatchers that the check brings back."""
    return re.sub(rf"(?m)^(\s*use ({'|'.join(DISPATCHED)}))_MOD\b", r"\1_DISPATCH_MOD", text)


def coverage(build: Path, source: Path) -> list[str]:
    subprocess.run([gcov_command(), "-o", str(build), str(source)], cwd=build, check=True, stdout=subprocess.DEVNULL)
    rows = [row.split(":", 2) for row in (build / f"{source.name}.gcov").read_text().splitlines()]
    missed = [(int(n), code.strip()) for count, n, code in rows if count.strip().startswith("#")]
    ran = sum(count.strip().rstrip("*").isdigit() for count, _, _ in rows)
    skipped = {n for n, code in missed if code in UNREACHABLE}
    skipped |= {n for n, code in missed if code in ("goto 10", "go to 50") and {n - 1, n - 2} & skipped}
    print(f"  {source.name}: {ran} lines ran, {len(skipped)} cannot", flush=True)
    return [f"{source.name}:{n}: not run: {code}" for n, code in missed if n not in skipped]


def check(bin_dir: Path, families: list[str], settings: list[str], variants: list[str]) -> None:
    library = bin_dir / ("FVS.dll" if sys.platform == "win32" else "FVS.so")
    with tempfile.TemporaryDirectory(prefix="mfvs-readers-") as directory:
        work = Path(directory).resolve()
        (work / "hash_state.f90").write_text(HASH)
        (work / "driver.f90").write_text(DRIVER)
        table, sources, everyone = work / "symbols.txt", {}, []
        names = symbol_table(library, table)
        for family in MODULES:
            source, revision = READERS[family]
            rows = provenance(family, source)
            everyone = sorted({*everyone, *(v for _, _, served in rows for v in served)})
            sources[family] = [ROOT / source]
            for _, path, _ in rows:
                (work / Path(path).name).write_text(through_dispatcher(git_show(revision, path)))
                sources[family].append(work / Path(path).name)
        assert len(everyone) == 24
        dispatchers, callers = [], []
        for family in DISPATCHED:
            dispatcher = git_show(READERS[family][1], f"dispatch/{family.lower()}_mod.f90")
            dispatchers.append(work / f"{family.lower()}_dispatch_mod.f90")
            dispatchers[-1].write_text(dispatcher.replace(f"module {family}_MOD", f"module {family}_DISPATCH_MOD"))
        for path in CALLERS:
            original = (ROOT / path).read_text()
            callers.append(work / Path(path).name)
            callers[-1].write_text(through_dispatcher(original))
            assert callers[-1].read_text() != original, path
        selected = [v for v in everyone if not variants or v in variants]
        paths = [p for group in sources.values() for p in group]
        for setting in settings:
            build = work / setting
            build.mkdir()
            if sys.platform == "darwin":
                (build / "FVS.so").symlink_to(library)
            command = ["gfortran", "-g", "-w", "-cpp", f"-I{ROOT / 'common'}", f"-I{ROOT / 'fire/base/common'}",
                       f"-J{build}", f"-I{build}", f"-I{bin_dir / 'FVS_buildDir'}"]
            objects = []
            for path in (work / "hash_state.f90", *dispatchers, *paths, *callers, work / "driver.f90"):
                flags = FLAGS[setting] if path in paths else [f for f in FLAGS[setting] if f != "--coverage"]
                flags = ["-O2", "-fwrapv"] if path.stem == "hash_state" else flags
                objects.append(str(build / (path.stem + ".o")))
                subprocess.run([*command, *flags, "-c", str(path), "-o", objects[-1]], cwd=build, check=True)
            exe = build / "probe"
            subprocess.run([*command, *FLAGS[setting], *objects, str(library), "-o", str(exe)], cwd=build, check=True)

            def launcher(variant, name, deck):
                return lambda case, version: run(exe, library, table, case, variant, version, name, deck)

            width, repeats = len(names) + 1, {}
            for metric, variant in ((False, "IE"), (True, "BC")):
                deck = text(["NOTREES", "FMIN", "END"])
                repeats[metric] = [launcher(variant, "repeat/1", deck)(build / "repeat" / variant / str(n), "old")[1]
                                   for n in range(CALIBRATIONS)]
                if not repeats[metric][0]:
                    raise SystemExit("the original reader failed its calibration run")
            stable = [i for i, name in enumerate(names)
                      if not UNSTABLE.search(name) and re.match(r"__\w+_MOD_|[a-z_0-9]+\.\d+$|equiv", name)
                      and all(r[at + 1 + i] == group[0][at + 1 + i] for metric, group in repeats.items() for r in group
                              for at in range(names_written("BC" if metric else "IE"), len(r), width))]
            for path in build.glob("*.gcda"):
                path.unlink()
            for family in families:
                cases = [(v, n, text(d)) for v in selected for n, d in DECKS[family](v).items()]

                def compare(job):
                    variant, name, deck = job
                    return compare_case(f"{variant} {name}", launcher(variant, name, deck),
                                        build / variant / name.replace("/", "_"), names, stable,
                                        names_written(variant))

                with ThreadPoolExecutor(8) as pool:
                    errors = [error for error in pool.map(compare, cases) if error]
                if errors:
                    raise SystemExit("\n".join(errors[:12] + [f"{len(errors)} of {len(cases)} {family} {setting} cases failed"]))
                print(f"PASS {family} {setting}: {len(cases)} cases, {len(stable)} storage symbols after every stand", flush=True)
                if setting == "gcov" and selected == everyone:
                    for module in (m for m in MODULES if m.rstrip("0") == family):
                        if problems := coverage(build, sources[module][0]):
                            raise SystemExit("\n".join(problems))


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("build_bin", type=Path, help="GNU Make bin directory with FVS.so and FVS_buildDir")
    parser.add_argument("--family", choices=list(ROUTINES), action="append")
    parser.add_argument("--setting", choices=list(FLAGS), action="append", help="use only this build (repeatable)")
    parser.add_argument("--variants", nargs="*", type=str.upper, default=[], help="restrict the defaults")
    args = parser.parse_args()
    check(args.build_bin.resolve(), args.family or list(ROUTINES), args.setting or list(FLAGS), args.variants)


if __name__ == "__main__":
    main()

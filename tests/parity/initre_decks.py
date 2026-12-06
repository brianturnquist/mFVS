"""Keyword decks for check_initre_family.py (MRG03a-c).

Each deck is a list of records read by the original and the shared INITRE.
The same decks go to every default, so BC and ON read the numbers as metric
input. A deck ends with PROCESS and STOP unless it tests another ending.
"""

from __future__ import annotations

# Enough THINQFA and then THINPRSC records to fill the activity storage.
FILL = 1500

# A complete tree record, so the decks do not depend on a default TREEFMT.
TREEFMT = ["TREEFMT", "(I4,I4,F8.1,I2,1X,A3,F6.1,F4.1,F6.1,F4.0,F4.1,I3,6I3,2I3,5I3,F5.0)", ""]


def card(name, *fields, parms=None):
    """A keyword record; PARMS starts in the field after the given ones."""
    text = name.ljust(10) + "".join(" " * 10 if v is None else str(v).rjust(10) for v in fields)
    return text + (parms or "")


def tree(plot, number, species, dbh, height, damage=(0, 0), age=0.0, history=1):
    return (f"{plot:4d}{number:4d}{10.0:8.1f}{history:2d} {species:3s}{dbh:6.1f}{0.0:4.1f}{height:6.1f}"
            f"{0.0:4.0f}{0.0:4.1f}{4:3d}" + "".join(f"{v:3d}" for v in (*damage, 0, 0, 0, 0))
            + "  1  0" + "  0" * 5 + f"{age:5.0f}")


TREES = [tree(1, 1, "202", 10.5, 60.0), tree(1, 2, "122", 6.1, 35.0), tree(2, 1, "202", 0.5, 5.0),
         tree(2, 2, "122", 14.2, 0.0), tree(2, 3, "202", 8.0, 40.0, history=6)]
# Damage code 28 marks a site tree: total or breast-height age, on or off the plot.
SITE_TREES = [tree(1, 10 + n, "202", 12.0 + n, 70.0, (28, n), 50.0) for n in (1, 2, 3, 4)]


def codes(code, species):
    """SPCODES records, 20 four-character codes in each."""
    return [code.ljust(4) * min(20, species - n) for n in range(0, species, 20)]


GROUPS = [card("SPGROUP", "GRP"), "1 2 3", card("PTGROUP", "PTG"), "1 2"]
SPECIES = (None, 1, "GRP", "ZZ")  # all, one, a group and an unknown code
HEAD = ["STDIDENT", "PROBE    INITRE DIRECT PARITY", card("INVYEAR", 2001), card("NUMCYCLE", 2), *GROUPS]


# ------------------------------------------------- MRG03a: input and control

PARMS = ("FIXCW THINAUTO THINBTA THINATA THINBBA THINABA THINPRSC THINDBH THINHT TOPKILL HTGSTOP "
         "MCDEFECT BFDEFECT MINHARV SPECPREF BAIMULT REGDMULT HTGMULT REGHMULT MORTMULT TCONDMLT "
         "FIXMORT RESETAGE CRNMULT YARDLOSS PRUNE FIXDG FIXHTG THINSDI THINCC THINMIST THINRDEN "
         "SETPTHIN THINPT THINRDSL SETSITE THINQFA SPLEAVE CCADJ PRMFROST FERTILIZ").split()


def supplemental():
    """Keywords that read further records, for end-of-file tests."""
    return ["TREEFMT", card("CWEQN", 1), "STDIDENT", card("DEBUG", 0, 1), "SPLABEL", "AGPLABEL", card("COMPUTE", 0),
            card("SPCODES", 1), "SPCODES", "READCORD", "READCORH", "READCORR", "MGMTID", "IF", card("OPEN", 31),
            card("CFVOLEQU", 1), card("BFVOLEQU", 1), "DEFECT", "STANDCN", card("SPGROUP", "EOF"),
            card("PTGROUP", "EOF"), "FMIN", "ESTAB", "COVER", "ECON", "DATABASE", "CLIMATE", "MISTOE"]


def input_decks(variant, species):
    decks = {}
    decks["parms"] = [*HEAD, *(card(n, 1, parms="PARMS(1,2,3)") for n in PARMS)]
    decks["parms-placement"] = [*HEAD, *(card(n, 1, None, parms="PARMS(1,2)") for n in PARMS)]
    decks["parms-syntax"] = [*HEAD, *(card(n, 1, parms="PARMS(1,(2)") for n in PARMS[:8]),
                             card("THINBBA", 1, parms="parms(50, &"), "0.9)"]
    for n in PARMS:
        decks[f"parms-eof-{n}"] = [*HEAD, card(n, 1, parms="PARMS(1, &"), None]
    for n, text in enumerate(supplemental()):
        decks[f"eof-{n}-{text.split()[0]}"] = [*HEAD, text, None]
    decks["eof"] = [*HEAD, "NOTREES", None]
    decks["eof-first"] = [None]
    decks["stop-first"] = ["STOP"]
    decks["stop-in-stand"] = [*HEAD, "NOTREES", "STOP"]
    decks["comments"] = ["", "! skipped", "* echoed", "COMMENT", "text", "END", *HEAD, "* note", "", "NOTREES",
                         "NOECHO", "COMMENT", "quiet", "END", card("CUTEFF", 0.8), "PROCESS", "STOP"]
    # Unknown, blank and retired keywords. A blank name reaches option 114.
    decks["errors"] = [*HEAD, "NOTAKEY", card("xSALVAGE", 1, 0.5), card("", 1, 2), card("", 1, 1), "NOTREES",
                       card("ADDFILE"), card("CLOSE"), card("TIMEINT", 99, 5), card("NUMCYCLE", 99), "ENDIF",
                       "THEN", "ALSOTRY"]
    decks["events"] = [*HEAD, "NOTREES", card("IF", 5), "BBA GT 100", "THEN", card("THINBBA", 0, 60), "ALSOTRY",
                       card("THINDBH", 0, 0, 10), "ENDIF", card("IF"), "(AGE GT 50", "THEN", "ENDIF", "IF",
                       "YEAR GT 2005 AND &", "CYCLE GT 1", card("THEN", parms="PARMS(1)"), card("BAIMULT", 0, 1, 1.1),
                       card("ALSOTRY", parms="PARMS(1)"), card("CUTEFF", 0.7), "IF", "BTPA GT 0", "THEN"]
    decks["events-alternatives"] = [*HEAD, "NOTREES", "IF", "BBA GT 1", "THEN",
                                    *(r for n in range(11) for r in (card("SPECPREF", 0, 1, n + 1), "ALSOTRY")), "ENDIF"]
    decks["compute"] = [*HEAD, "NOTREES", card("COMPUTE", 1), "FIRST = BBA * 2", "BAD = (1 +", "AGE = 1", "END",
                        card("COMPUTE", 0), "SECOND = FIRST + &", "1", "END"]
    decks["compute-stop"] = [*HEAD, card("COMPUTE", 0), "1BAD = 2", "END", "PROCESS", "STOP"]
    decks["addfile"] = [*HEAD, card("OPEN", 31), "probe.add", card("ADDFILE", 31), card("CUTEFF", 0.6), "NOTREES",
                        card("CLOSE", 31, 15), card("CLOSE", 31)]
    # The U.S. reader continues from the unit in field 2 of CLOSE.
    decks["close-to-unit"] = [*HEAD, card("OPEN", 31), "probe.add", card("OPEN", 32), "probe.end", card("CLOSE", 31, 32),
                              card("CUTEFF", 0.6), "NOTREES"]
    decks["open-errors"] = [*HEAD, "NOTREES", "OPEN", "missing", card("OPEN", 32, 0, 9), "missing",
                            card("OPEN", 33, 1, 2), "missing.KCP", card("OPEN", 34, 0, 2), "missing.dat",
                            card("OPEN", 35, 1, 0, 80), "opened.txt", card("ENDFILE", 35), card("REWIND", 35),
                            card("CLOSE", 35), "NOECHO", card("OPEN", 35, 0, 2), "opened.txt", card("CLOSE", 35)]
    decks["debug"] = [*HEAD, "NOTREES", card("DEBUG", 1), card("CUTEFF", 0.9), card("NODEBUG"), card("DEBUG", 2, 1),
                      "INITRE GRINIT", card("THINBBA", 1, 50), card("THINBBA", 1), "NODEBUG", card("DEBUG", 99),
                      "IF", "BBA GT 1", "THEN", card("CUTEFF", 0.5), "ENDIF", "NODEBUG"]
    decks["echo"] = [*HEAD, "NOECHO", card("CUTEFF", 0.9), "ECHO", "NOTREES", "ECHO", "NOECHO", "NOECHO"]
    decks["echo-first"] = ["NOECHO", "NOTREES"]
    decks["stands"] = [*HEAD, "NOTREES", card("THINBBA", 1, 50), card("MORTMSB", 10, -2), "PROCESS",
                       *HEAD, "NOTREES", "PROCESS", "NOTREES", "NOECHO", "PROCESS", "STDIDENT", "", "STOP"]
    # Fill the activity storage, then offer it every scheduled keyword.
    decks["full"] = [*HEAD, "NOTREES", "NOECHO", *[card("THINQFA", 1), "0"] * FILL,
                     *[card("THINPRSC", 1, 0.9)] * FILL, "ECHO", *scheduled()]
    decks["full-groups"] = [*HEAD, "NOTREES", *(r for n in range(31) for r in (card("SPGROUP", f"S{n}"), "1 2 &", "3")),
                            *(r for n in range(31) for r in (card("PTGROUP", f"P{n}"), "1 2 &", "3")),
                            "NOECHO", card("SPGROUP", "X"), "1", card("PTGROUP", "X"), "1"]
    decks["full-groups-eof"] = [*decks["full-groups"][:-3], None]
    decks["full-points-eof"] = [*decks["full-groups"][:-1], None]
    return decks


def scheduled():
    return [card("FIXCW", 1, 1), card("TREELIST", 1), card("THINAUTO", 1), card("THINBBA", 1, 50),
            card("THINPRSC", 1, 0.9), card("THINDBH", 1), card("TOPKILL", 1), card("VOLUME", 1),
            card("VOLUME", 1, 1), card("VOLUME", 1, "GRP"), card("BFVOLUME", 1), card("BFVOLUME", 1, 1),
            card("BFVOLUME", 1, "GRP"), card("MINHARV", 1), card("SPECPREF", 1, 1, 1), card("BAIMULT", 1, 1),
            card("MORTMULT", 1), card("TCONDMLT", 1, 1), card("COMPRESS", 1), card("FIXMORT", 1), card("CUTLIST", 1),
            card("RESETAGE", 1), card("CRNMULT", 1), card("MANAGED", 1), card("YARDLOSS", 1), card("FVSSTAND", 1),
            card("PRUNE", 1), card("FIXDG", 1), card("FIXHTG", 1), card("THINSDI", 1, 50), card("THINCC", 1, 50),
            card("THINMIST", 1), card("THINRDEN", 1, 50), card("SETPTHIN", 1, 1, 1), card("THINPT", 1, 50),
            card("ATRTLIST", 1), card("THINRDSL", 1, 50), card("SETSITE", 1), card("THINQFA", 1), "1",
            card("SPLEAVE", 1, 1), card("CCADJ", 1, 0.5), card("PRMFROST", 1, 1), card("MCDEFECT", 1),
            card("BFDEFECT", 1), card("", 1, 1)]


# ------------------------------------------ MRG03b: inventory and management

def stand_cards():
    return [card("TIMEINT"), card("TIMEINT", 1, 5), card("INVYEAR"), card("DESIGN", 40, 0.01, 7, 2, 1, 2, 0.9),
            card("TFIXAREA", 0.5), card("TFIXAREA"), card("GROWTH", 1, 5, 1, 5, 5), card("GROWTH"),
            card("MGMTID"), "MID1", card("STANDCN"), " 123456", card("LOCATE", 45, 110, 30, 31), "LOCATE",
            card("MANAGED", 0, 0), card("MANAGED", 0, 1), card("MANAGED", 1, 1), card("POINTREF", 1, 101),
            card("POINTREF"), card("CYCLEAT", 2005), card("CYCLEAT"), card("RESETAGE", 1, 10),
            card("SDICALC", 1, 2, 1), card("SDICALC"), card("CCADJ", None, 0.5), "CCADJ", card("CCADJ", 1, 0.6),
            card("RANNSEED", 12345), "RANNSEED", card("NUMTRIP", 1), "NUMTRIP", "NOTRIPLE", card("STATS", 0.1),
            card("STATS", 2), card("DGSTDEV", 0.5), card("DGSTDEV", 2), "DGSTDEV", "STATS", "REWIND", card("SERLCORR", 0.7, 0.4), "SERLCORR",
            card("CUTEFF"), card("STRCLASS", 1), "STRCLASS", card("SVS", 1), card("PRMFROST", 1), card("PRMFROST", None, 1),
            card("PRMFROST", 1, 0), card("BAMAX", 150), "BAMAX"]


def stand_info():
    return [card("STDINFO"), card("STDINFO", None, None, 50, 225, 5, 10), card("STDINFO", None, None, 50, 225, 5, 10, 101,
            "M331", 1), card("STDINFO", None, None, None, None, None, -1, None, "M332A", 5),
            card("STDINFO", 118, 570, 60, 315, 30, 34), card("STDINFO", 99999, "XXXXX"), card("STDINFO", 801, "231A")]


def management_decks(variant, species):
    decks = {}
    records = (species + 7) // 8
    decks["stand"] = [*HEAD, "NOTREES", *stand_cards()]
    decks["stand-info"] = [*HEAD, *stand_info(), "NOTREES"]
    decks["stand-defaults"] = ["NOTREES"]
    decks["stand-identity"] = ["STDIDENT", "", "STDIDENT", "A" * 40 + " TITLE", "STDIDENT", "   ID  TITLE", "NOTREES"]
    for name, design, trees in (("trees", card("DESIGN", 40, 0.01, 7, 2), TREES + SITE_TREES),
                                ("trees-no-design", "NOTRIPLE", TREES),
                                ("trees-nonstocked", card("DESIGN", -40, 0.01, 7, 3, 3), TREES),
                                ("trees-one-nonstocked", card("DESIGN", 40, 0.01, 7, 3, 1), TREES),
                                ("trees-too-many-plots", card("DESIGN", 40, 0.01, 7, 2), TREES + [tree(3, 1, "202", 9, 50)]),
                                ("trees-negative-nonstocked", card("DESIGN", 40, 0.01, 7, 3, -1), TREES),
                                ("trees-overflow", "NOTRIPLE", TREES * 1300),
                                ("trees-none", "NOTRIPLE", []),
                                ("trees-many-points", card("DESIGN", 40, 0.01, 7, 9999), TREES)):
        decks[name] = [*HEAD, design, *TREEFMT, card("SITECODE", 1, 60), card("TREEDATA", 15), *trees, "-999"]
    for n, fields in enumerate(((15, 1, 1, 12), (15, None, None, None, 1), (15, None, 1, None, "GRP"),
                                (15, None, None, None, "ALL"))):
        decks[f"trees-screen-{n}"] = [*HEAD, card("DEFECT", None, None, 1), "", *TREEFMT, card("TREEDATA", *fields),
                                      *TREES, "-999", *TREEFMT, card("SPCODES", 1), "XX"]
    decks["trees-screen-bad"] = [*HEAD, card("TREEDATA", 15, None, None, None, "ZZ"), "NOTREES"]
    decks["trees-file"] = [*HEAD, *TREEFMT, card("DATASCRN", 1, 12, 1), card("DATASCRN", 1, 12, "GRP"),
                           card("DATASCRN", None, None, "ZZ"), "DATASCRN", "NOECHO", card("DATASCRN", 1, 20),
                           card("TREEDATA")]
    decks["trees-two-blocks"] = [*HEAD, "SPCODES", *codes("BBB", species), *TREEFMT, card("TREEDATA", 15), *TREES[:2], "-999", "SPCODES",
                                 *codes("AAA", species), card("TREEDATA", 15), *TREES[2:], "-999"]
    decks["calibration"] = [*HEAD, "NOTREES", *(r for k in ("READCORD", "READCORH", "READCORR")
                            for r in (k, *["       1.1" * 8] * records)), "REUSCORD", "REUSCORH", "REUSCORR",
                            card("CALBSTAT", 13, 4, 4), "CALBSTAT", *(card(k, s, v) for k in ("NOCALIB", "NOHTDREG")
                            for s in SPECIES for v in (None, 1)), card("SPCODES", 1), "ABC", card("SPCODES", "ZZ"),
                            card("SPCODES", "GRP")]
    decks["species"] = [*HEAD, "NOTREES",
                        card("SPGROUP"), "1  2 2 ALL 0 ZZ 999 &", "3 4", card("SPGROUP", "many"),
                        *[" ".join(str(n) for n in range(a, min(a + 30, species + 1))) + " &"
                          for a in range(1, species + 1, 30)], "1",
                        card("PTGROUP"), "1  2 2 0 X &", "3", card("PTGROUP", "many"), " ".join(map(str, range(1, 40))) + " &",
                        " ".join(map(str, range(40, 60)))]
    decks["species-nested-group"] = [*HEAD, "NOTREES", card("SPGROUP", "OUTER"), "GRP 4"]
    decks["site"] = [*HEAD, "NOTREES", *(card("SITECODE", s, v, f) for s in SPECIES for v in (None, 3, 60)
                     for f in (None, 1)), *(card("SDIMAX", s, v, None, None, 5, 99, f) for s in SPECIES
                     for v, f in ((500, 1), (None, None), (300, 0))), "SDIMAX", card("SITECODE", 1, 1)]
    decks["site-group"] = [*HEAD, "NOTREES", card("SITECODE", "GRP", 60)]
    decks["site-all"] = [*HEAD, "NOTREES", card("SITECODE", None, 60)]
    decks["set-site"] = [*HEAD, "NOTREES", "SETSITE", *(card("SETSITE", 1, h, b, s, i, f, d) for s in SPECIES
                         for h, b, i, f, d in ((None, None, None, None, None), (570, 100, 60, 0, 400),
                                               ("XX", None, 60, 1, None)))]
    decks["mortality-msb"] = [*HEAD, "NOTREES", "MORTMSB", card("MORTMSB", 10, -2, 0.8, 1, 50, 1),
                              card("MORTMSB", 10, -2, 0.8, 1, 50, 2), card("MORTMSB", 10, -10, 0.8, 1, 50, 3),
                              card("MORTMSB", -1), card("MORTMSB", 10, -1), card("MORTMSB", 10, -2, 2),
                              card("MORTMSB", 10, -2, 0.8, 60, 50), card("MORTMSB", 10, -2, 0.8, 1, 50, 4), card("MORTMSB", 10, -2, 0.8, -1, -1),
                              card("MORTMSB", 10, -2, 0.8, 50, 50)]
    by_species = []
    for s in SPECIES:
        by_species += [card(k, 1, s, 1.2, 5, 20, 1, 1) for k in ("FIXCW", "BAIMULT", "REGDMULT", "HTGMULT", "REGHMULT",
                       "MORTMULT", "CRNMULT", "FIXDG", "FIXHTG", "TOPKILL", "HTGSTOP", "SPECPREF", "SPLEAVE")]
        by_species += [card(k, None, s) for k in ("FIXCW", "BAIMULT", "MORTMULT", "CRNMULT", "FIXDG", "FIXHTG",
                       "TOPKILL", "HTGSTOP", "SPECPREF", "SPLEAVE")]
        by_species += [card("FIXMORT", 1, s, p, 5, 20, m, o) for p, m, o in ((1.5, 1, 1), (-1, 1, 10), (0.5, 3, 11),
                       (None, None, 20), (0.5, 0, 21), (0.5, 0, 30), (0.5, 0, None))]
        by_species += [card("TREESZCP", s, *v) for v in ((), (30, 0.5, 1, 100), (30, 2), (30, 0.5, 5), (-1,), (30, 0.5, 1, -1))]
        by_species += [card("PRUNE", y, p, 5, q, s, 1, d) for y, p, q, d in ((None, None, None, None), (1, 1, 2, 20))]
    decks["growth-mortality"] = [*HEAD, "NOTREES", *by_species, card("MORTMULT", 1, 1, 0.5, 20, 5), card("FIXMORT"),
                                 card("MORTMULT", 1, 1, 0), card("SPLEAVE", 1, 1, 0), card("SPLEAVE", 1, 1, -1)]
    thin = []
    for k in ("THINBTA", "THINATA", "THINBBA", "THINABA"):
        thin += [card(k), card(k, 1, 50), card(k, 1, 50, 0.9, 1, 20, 5, 100)]
    for s in SPECIES:
        thin += [card(k, 1, 1, 20, 0.9, s, *v) for k in ("THINDBH", "THINHT") for v in ((), (50, 60), (-1, 60), (None, -1))]
        for k in ("THINSDI", "THINCC", "THINRDEN", "THINPT", "THINRDSL"):
            thin += [card(k, 1, 50, e, s, lo, hi, c) for e, lo, hi, c in
                     ((None, None, None, None), (0.9, 1, 20, 1), (0.9, 1, 20, 2), (0, 1, 20, 1), (0.9, 20, 1, 0))]
        thin += [r for target in "012" for r in (card("THINQFA", 1, 1, 20, s, 1.3, 3, 50), target)]
        thin += [card("THINQFA", None, None, None, s), "0"]
    thin += [card(k) for k in ("THINDBH", "THINHT", "THINSDI", "THINCC", "THINRDEN", "THINPT", "THINRDSL", "THINAUTO",
                               "THINPRSC", "THINMIST", "MINHARV", "TCONDMLT", "YARDLOSS", "COMPRESS")]
    thin += [card("THINAUTO", 1, 40, 60, 0.9), card("THINPRSC", 1, 0.9, 2), card("THINPRSC", 1, -1),
             card("THINMIST", 1, 3, 1, 20, 0.8), card("THINMIST", 1, 9, -1), card("THINMIST", 1, 3, 20, 1),
             card("MINHARV", 1, 100, 200, 50, 300, 400), card("TCONDMLT", 1, 1, 1, 1, 1, 1),
             card("YARDLOSS", 1, 0.5, 0.5, 0.5), card("YARDLOSS", 1, 2, -1, 2), card("COMPRESS", 1, 100, 40),
             card("SETPTHIN"), card("SETPTHIN", 1, 1, 1.5), *(card("SETPTHIN", 1, 1, n) for n in range(1, 8))]
    decks["thinning"] = [*HEAD, "NOTREES", *thin]
    decks["thinning-point-group"] = [*HEAD, "NOTREES", card("SETPTHIN", 1, "PTG", 1)]
    return decks


# ------------------------------------------------- MRG03c: extensions, reports

def volume_cards(name, variant):
    cards = []
    for s in SPECIES:
        for date in (None, 1):
            if (name, variant, date, s) == ("VOLUME", "AK", 1, "GRP"):
                continue  # stops the program; see abort
            cards += [card(name, date, s), card(name, date, s, 7, 4, 1, 80, 5, 10, 8, 1), card(name, date, s, 7, 4, 1, 80, 3)]
    return cards


def extension_decks(variant, species):
    decks = {}
    decks["extensions"] = [*HEAD, "NOTREES", "MPB", "DFTM", "WSBW", "BRUST", "DFB", "RRIN", "ANIN", "BMIN",
                           card("FERTILIZ", 1, 200, 0, 0, 1), card("ORGANON"), "END"]
    for name, records in (("FMIN", [card("FUELMODL", 1, 10, 0.5), card("SALVSP", 1, 1, 0), card("SIMFIRE", 1, 10, 1, 70), "NOTKEY", "END"]),
                          ("ESTAB", [card("MINPLOTS", 20), card("PLANT", 1, 1, 100, 90), "NOINGROW", "END"]),
                          ("COVER", ["CANOPY", "NOTKEY", "END"]), ("MISTOE", ["MISTPRT", "NOTKEY", "END"]),
                          ("RDIN", ["RRTYPE           1", "NOTKEY", "END"]), ("ECON", ["STRTECON", "NOTKEY", "END"]),
                          ("CLIMATE", ["NOTKEY", "END"]), ("DATABASE", ["DSNOUT", "Probe.db", "SUMMARY", "NOTKEY", "END"])):
        for echo in ((), ("NOECHO",)):
            decks[f"{name}{'-quiet' if echo else ''}"] = [*HEAD, "NOTREES", *echo, name, *records]
    decks["establishment-off"] = [*HEAD, "NOAUTOES", "NOTREES"]
    coefficients = ["".join(str(n / 10).rjust(10) for n in range(a, a + 7)) for a in (1, 8)]
    crown = "".join(str(n / 10).rjust(10) for n in range(1, 9))
    equations = [r for s in SPECIES for r in (card("CWEQN", s, 5), crown, card("CFVOLEQU", s, 1, 10),
                 *([] if variant not in ("BC", "ON") else coefficients), card("BFVOLEQU", s, 1, 10),
                 *([] if variant not in ("BC", "ON") else coefficients))]
    decks["equations"] = [*HEAD, "NOTREES", *equations]
    defects = [r for skip in (None, 1) for s in SPECIES for kind in (None, 1, 2) for r in (card("DEFECT", kind, s, skip), crown)]
    log = [card(k, s, 0.1, 0.9) for k in ("MCFDLN", "BFFDLN") for s in SPECIES]
    log += [card(k, d, s, 0.1, 0.1, 0.1, 0.1, 0.1) for k in ("MCDEFECT", "BFDEFECT") for s in SPECIES for d in (None, 0, 1)]
    numbers = [card("VOLEQNUM", s) for s in SPECIES]
    decks["defects"] = [*HEAD, "NOTREES", *defects, card("DEFECT", 3), crown, *log]
    decks["volumes"] = [*HEAD, "NOTREES", *volume_cards("VOLUME", variant), *volume_cards("BFVOLUME", variant), *numbers]
    decks["volumes-dated-group"] = [*HEAD, "NOTREES", card("VOLUME", 1, "GRP", 7, 4, 1, 80, 5)]
    if variant not in ("BC", "ON"):
        fields = [(), (0,), (1,), (5,), (1, 1), (0, None, None, 5, 4, 1, 9, 7, 1), (0, None, 1, 5, 4, 1, 9, 7, 1),
                  (0, None, "GRP", 5, 4, 1, 9, 7, 1), (0, None, "ZZ"), (0, None, 1), (0, None, "GRP")]
        for n, values in enumerate(fields):
            decks[f"fiavbc-{n}"] = [*HEAD, "NOTREES", card("FIAVBC", *values)]
        decks["fiavbc-volumes"] = [*HEAD, "NOTREES", "FIAVBC", card("FIAVBC", 1), *volume_cards("VOLUME", variant),
                                   *volume_cards("BFVOLUME", variant), *defects, *log, *numbers]
    else:
        decks["fiavbc-unsupported"] = [*HEAD, "NOTREES", card("FIAVBC", 1)]
    decks["reports"] = [*HEAD, "NOTREES", "ECHOSUM", card("ECHOSUM", 4), "NOSUM", "SCREEN", card("SCREEN", 6), "NOSCREEN",
                        card("ENDFILE"), card("CHEAPO", 11), card("CHEAPO", None, None, None, None, None, 1),
                        *(card("DELOTAB", n) for n in (None, 1, 2, 3, 4, 5)), card("TREELIST"),
                        card("TREELIST", 1, 3, 0, 2, 1, 1, 1), card("CUTLIST"), card("CUTLIST", 1, 3, 0, 2),
                        card("CUTLIST", 1, 3, 0, 2, 0, 1), "ATRTLIST", card("ATRTLIST", 1, 3, 0, 1, 0, 1), "FVSSTAND",
                        card("FVSSTAND", 1, 1), card("FVSSTAND", 1, 2), "SPLABEL", "ALL, SET1", "AGPLABEL", "SET1",
                        card("SVS", 0, 1, 1, 1)]
    decks["model-type"] = [*HEAD, "NOTREES", "MODTYPE", card("MODTYPE", 1, 1, 201), card("MODTYPE", 2, None, 1201),
                           card("MODTYPE", None, None, 9)]
    return decks


NO_COMMA = ("bug 106", "Missing comma between descriptors")
POINT_GROUP = ("bug 106", "Index '-1' of dimension 1 of array 'iptgrp' below lower bound of 1")
NESTED_GROUP = ("bug 108", "Index '-1' of dimension 1 of array 'nsp' below lower bound of 1")


def abort(name, variant, setting):
    """(bug, message) for an inherited defect that stops both readers, or None.

    The bounds errors appear only in the checked build. The others are
    run-time format errors, which need the keyword echo.
    """
    if name.startswith("management/thinning-point-group"):
        if setting == "O0":
            return POINT_GROUP
        return NO_COMMA if variant in ("BC", "ON") and not name.endswith("/noecho") else None
    if name == "management/species-nested-group" and setting == "O0":
        return NESTED_GROUP
    if (name, variant) == ("extensions/volumes-dated-group", "AK"):
        return "bug 107", "Expected INTEGER"
    return None


PACKETS = {"input": input_decks, "management": management_decks, "extensions": extension_decks}


def quiet(records):
    """The same deck with the keyword echo turned off after the header."""
    return [*records[:len(HEAD)], "NOECHO", *records[len(HEAD):]] if records[:len(HEAD)] == HEAD else None


def files(name):
    """Input files that a deck reads besides its keyword file."""
    extra = {}
    if "/addfile" in name or "/close-to-unit" in name:
        extra["probe.add"] = card("CUTEFF", 0.55) + "\n" + card("THINBBA", 1, 70) + "\n"
        extra["probe.end"] = card("CUTEFF", 0.45) + "\nNOTREES\nPROCESS\nSTOP\n"
    if "/trees-file" in name:
        extra["probe.tre"] = "\n".join(TREES) + "\n"
    return extra


def text(records):
    if records[-1] is None:
        return "".join(r + "\n" for r in records[:-1])
    ending = [] if records[-1] == "STOP" else ["PROCESS", "STOP"]
    return "\n".join([*records, *ending]) + "\n"


def decks(variant, species, packets=PACKETS):
    """Name -> keyword file for one default."""
    result = {}
    for packet in packets:
        for name, records in PACKETS[packet](variant, species).items():
            result[f"{packet}/{name}"] = text(records)
            if (other := quiet(records)) and not name.startswith(("eof-", "parms-eof-", "full")):
                result[f"{packet}/{name}/noecho"] = text(other)
    return result

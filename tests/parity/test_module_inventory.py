"""Check the live-source contracts that the MOD03/MOD04 index must retain."""

from pathlib import Path
import re
import unittest

from check_suite import variants_in
from module_inventory import (ENTRY_REVIEWS, LIVE_COMMON, OWNERS, PARAMETER_INCLUDES, ROOT,
                              STATE_BOUNDARY, STATE_OWNERS, build_index, configuration_inventory,
                              entry_inventory, manifest_views, statements)
from poison_storage import ESTABLISHMENT_STORAGE, STORAGE, native_values

# MOD08a: the random-number groups and BACHLO, by module and legacy wrapper file.
RNG_GROUPS = {"RANN_MOD": ("base/rann.f90", ("RANN", "RANSED", "RANNGET", "RANNPUT")),
              "ESRANN_MOD": ("estb/esrann.f90", ("ESRANN", "ESRNSD")),
              "SVRANN_MOD": ("base/svrann.f90", ("SVRANN", "SVRSED", "SVRANNGET", "SVRANNPUT")),
              "BACHLO_MOD": ("base/bachlo.f90", ("BACHLO",))}


class ModuleInventoryChecks(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.index = build_index()
        cls.units = cls.index["units"]
        cls.configuration = configuration_inventory(cls.index)
        cls.entries = entry_inventory(cls.index)

    def unit(self, source: str, name: str) -> dict:
        return next(u for u in self.units if u["source"] == source and u["name"] == name)

    def test_live_sources_have_unique_units_and_families(self) -> None:
        expected = {p for p, f in self.index["files"].items() if p.endswith(".f90") and not f["include"]}
        self.assertEqual({u["source"] for u in self.units}, expected)
        self.assertEqual(len({u["id"] for u in self.units}), len(self.units))
        self.assertTrue(all(u["family"] for u in self.units))

    def test_every_common_layout_has_types_and_a_reviewed_owner(self) -> None:
        for block in self.index["common_layouts"]:
            with self.subTest(block=block["name"], source=block["source"]):
                self.assertTrue(block["proposed_owner"])
                self.assertTrue(all(block["declarations"].values()))

    def test_former_common_state_has_one_module_owner(self) -> None:
        # MOD26: every former COMMON block has one owner module with state;
        # only the documented layouts remain named COMMON.
        live = {b["name"] for b in self.index["common_layouts"]}
        self.assertEqual(live, LIVE_COMMON)
        grouped = set(" ".join(OWNERS.values()).split())
        self.assertEqual(grouped, set(STATE_OWNERS) | STATE_BOUNDARY)
        modules = {m["module"]: m for m in self.index["module_state"]}
        for block, owner in STATE_OWNERS.items():
            with self.subTest(block=block):
                self.assertIn(owner, modules)
                self.assertTrue(modules[owner]["declarations"])
        plot_chars, = [b for b in self.index["common_layouts"] if b["name"] == "PLTCHR"]
        self.assertEqual(plot_chars["scope"].rsplit(":", 1)[1], STATE_OWNERS["PLTCHR"])

    def test_remaining_includes_declare_only_constants(self) -> None:
        # MOD26: outside NVEL, the selected Fortran includes are the parameter
        # layer. A variable or COMMON statement in one would be shared state
        # outside a module.
        selected = {p for p, f in self.index["files"].items() if f["include"]
                    and not p.startswith("volume/NVEL/")}
        self.assertEqual(selected, PARAMETER_INCLUDES)
        for path in sorted(selected):
            code = [line for _, line in statements(path)]
            declared = set()
            for line in code:
                self.assertNotRegex(line, r"(?i)^\s*(common|data|equivalence|save)\b", path)
                match = re.match(r"(?i)^(integer|real|logical|character)\b[^:]*::(.*)", line)
                if match and "parameter" not in match[0].lower():
                    declared |= {name.upper() for name in re.findall(r"([A-Za-z]\w*)", match[2])}
            constants = {m.upper() for line in code
                         for m in re.findall(r"(?i)\b([A-Za-z]\w*)\s*=", line)}
            with self.subTest(include=path):
                self.assertTrue(declared <= constants, sorted(declared - constants))

    def test_common_blocks_have_one_layout_in_the_union(self) -> None:
        # SP12: one program links every variant's sources, so each named
        # COMMON must have one storage layout across the union. The inline blocks
        # each belong to one file set.
        # SITEFPRM (ORGANON) is declared more than once, with other member names
        # and H1 INTEGER*4 where WHPHG has REAL*4, but the same storage. MOD21
        # made TAPER (BC's LOG and VLM), BECREF, VOLMET and FVSVOLCOM module
        # variables of their routines' modules.
        size = {"real": 4, "integer": 4, "logical": 4, "real*8": 8, "doubleprecision": 8}

        def shape(block: dict, member: str) -> tuple:
            text = block["declarations"][member]
            if text.startswith("implicit default "):
                base, dims = text[len("implicit default "):].split("::")[0].strip(), ""
            else:
                # BC's newmist COMMON declares sequence types without "::".
                head, body = text.split("::", 1) if "::" in text else re.match(r"(\w+\s*\([^)]*\))(.*)", text).groups()
                base = head.lower().replace(" ", "")
                item = re.search(r"\b" + member + r"\b\s*(\(([^()]*)\))?", body, re.I)
                dims = (item[2] or "").upper().replace(" ", "")
            base = {"real*4": "real", "integer*4": "integer"}.get(base, base)
            length = re.match(r"character\(len=(\d+)\)", base)
            return (int(length[1]) if length else size.get(base, base), dims)

        layouts: dict = {}
        for block in self.index["common_layouts"]:
            layouts.setdefault(block["name"], []).append(tuple(shape(block, m) for m in block["members"]))
        for name, found in layouts.items():
            with self.subTest(common=name):
                self.assertEqual(len(set(found)), 1, found)
        inline = {b["name"] for b in self.index["common_layouts"] if b["scope"] is not None}
        self.assertEqual(inline, {"INFO", "SITEFPRM", "PLTCHR"})
        # PLOT_MOD is the sole declaration of the retained character layout.
        plot_chars, = [b for b in self.index["common_layouts"] if b["name"] == "PLTCHR"]
        self.assertEqual(plot_chars["source"], "base/plot_mod.f90")
        self.assertEqual(plot_chars["members"],
                         ["CPVREF", "DBCN", "ECOREG", "FIAJSP", "JSP", "MGMID", "NPLT", "NSP", "PLNJSP"])
        validator = self.unit("fiavbc/nvb_region_check_mod.f90", "NVB_REGION_CHECK")["id"]
        self.assertIn(validator, plot_chars["consumers"])
        plot = next(m for m in self.index["module_state"] if m["module"] == "PLOT_MOD")
        access = next(user for user in plot["users"] if user["unit"] == validator)
        self.assertEqual(access["assignments"], ["ECOREG"])
        self.assertEqual({n for n, f in layouts.items() if len(f) > 1}, {"SITEFPRM"})

    def test_native_entry_contracts_remain_separate(self) -> None:
        # SP12: one DGF for every variant. EM's entry, which receives IDTYPE,
        # has its own name; the DGCONS_ENTRY include fragments are gone.
        # MOD13f moved the group intact into DGF_MOD.
        dgf = self.unit("vbase/dgf_mod.f90", "DGF")
        self.assertEqual({e["name"]: e["arguments"] for e in dgf["entries"]},
                         {"DGCONS": [], "DGCONS_EM": ["IDTYPE"]})
        self.assertFalse(any(e.get("source") for e in dgf["entries"]))
        callers = {c["name"] for u in self.units if u["name"] == "RCON_EM" for c in u["calls"]}
        self.assertIn("DGCONS_EM", callers)
        self.assertNotIn("DGCONS", callers)

    def test_types_are_not_mutable_module_objects(self) -> None:
        for name, source in (("CHARMOD", "charmod"), ("CLKCOEF_MOD", "clkcoef_mod"), ("MRULES_MOD", "mrules_mod")):
            self.assertEqual(self.unit(f"volume/NVEL/{source}.f90", name)["persistent_locals"], [])
        debug = next(m for m in self.index["module_state"] if m["module"] == "DEBUG_MOD")
        self.assertIn("DEBUG", debug["declarations"])
        self.assertNotIn("MODEL", debug["declarations"])

    def test_statement_functions_and_entry_dummies_are_scoped(self) -> None:
        logs = self.unit("ak/logs_ak_mod.f90", "LOGS_AK")
        self.assertIn("DIBAHI", {f["name"] for f in logs["statement_functions"]})
        self.assertTrue(any(c["name"] == "DIBAHI" and c["boundary"] == "statement-function" for c in logs["calls"]))
        crown = self.unit("canada/bc/crown_bc_mod.f90", "CRNMD")
        # BB is VARCOM's array (VARCOM_MOD since MOD21), not NVEL's function BB.
        self.assertFalse(any(c["name"] == "BB" for c in crown["calls"]))
        # MOD08 found the mistletoe stub's scalar CBUFF read as an entry-dummy
        # function; SP08 + MOD14 declared it CBUFF(LNCBUF) as the real routines
        # do (bug 81), so CBUFF(1) is now an array element, not a call.
        stub = self.unit("base/exmist_stub_mod.f90", "EXMIST")
        self.assertIn("CBUFF", stub["declarations"])
        self.assertFalse(any(c["name"] == "CBUFF" for c in stub["calls"]))

    def test_zero_argument_and_foreign_calls_are_indexed(self) -> None:
        calls = [c for u in self.units for c in u["calls"]]
        self.assertTrue(any(c["name"] == "PUTSTD" and not c["arguments"] for c in calls))
        self.assertTrue(any(c["name"] == "CFIM_DRIVER" and c["boundary"] == "boundary:CFIM" for c in calls))
        self.assertTrue(any(c["name"] == "FM_FOFEM" and c["boundary"] == "boundary:FOFEM" for c in calls))
        unresolved = [(u["id"], c["name"]) for u in self.units for c in u["calls"]
                      if not c["definitions"] and not c["boundary"]]
        self.assertEqual(unresolved, [])

    def test_pilot_call_uses_the_module_function(self) -> None:
        checked = self.unit("base/istfnb_mod.f90", "ISTFNB")
        self.assertEqual(checked["declarations"]["STRING"], "character(len=*), intent(in) :: STRING")
        self.assertEqual(checked["arguments"], ["STRING"])
        self.assertFalse(checked["persistent_locals"])
        callers = [unit for unit in self.units if any(c["name"] == "ISTFNB" for c in unit["calls"])]
        self.assertEqual([unit["source"] for unit in callers], ["vbase/sumhed_mod.f90"])
        self.assertIn("use ISTFNB_MOD, only: ISTFNB", callers[0]["uses"])

    def test_configuration_sites_are_all_classified(self) -> None:
        # SP01: every statement naming a variant input has one of four kinds.
        kinds = {"storage dimension", "active extent", "identity test", "initializer"}
        self.assertTrue(self.configuration["sites"])
        self.assertTrue(all(site["kind"] in kinds and site["use"] for site in self.configuration["sites"]))
        # SP15: there is one PRGPRM for storage and identity is selected
        # at runtime. The separate variant-table report checks native sizes.
        self.assertEqual({view["PRGPRM.F90"] for view in manifest_views().values()},
                         {"common/PRGPRM.f90"})
        identity = {site["name"] for site in self.configuration["sites"]}
        self.assertTrue({"CFG_VARIANTCD", "CFG_LMETRICVAR"} <= identity)
        self.assertFalse({"VARIANTCD", "LMETRICVAR"} & identity)
        writers = {site["source"] for site in self.configuration["sites"]
                   if site["name"] == "VARACD" and site["use"] == "runtime assignment"}
        self.assertEqual(writers, {"base/varcfg_mod.f90"})
        self.assertEqual(native_values(ROOT / "common/PRGPRM.f90"), STORAGE | ESTABLISHMENT_STORAGE)
        # SP06 moved active bounds to CFG_MAXTRE, CFG_MAXTP1 and CFG_MAXPLT.
        # The SSTAGE calls still pass storage dimensions to their helpers.
        # MOD22 moved the STATS storage offsets and RDTREE to ARRAYS_MOD.
        remaining = {(s["source"], s["name"]) for s in self.configuration["sites"]
                     if s["name"] in ("MAXTRE", "MAXTP1", "MAXPLT") and s["kind"] == "active extent"}
        self.assertEqual(remaining, {("base/sstage_mod.f90", "MAXTRE")})
        offsets = {(s["source"], s["name"]) for s in self.configuration["sites"]
                   if s["use"] == "equivalence offset"}
        self.assertEqual(offsets, {("base/arrays_mod.f90", "MAXPLT"), ("base/arrays_mod.f90", "MAXSP")})
        flagged = {key for key in self.configuration["flagged"] if key.startswith(("MAXTRE", "MAXPLT"))}
        self.assertEqual(flagged, set())

    def test_block_data_initializers_run_from_blkinit(self) -> None:
        # MOD23 moved both remaining BLOCK DATA initializers to their owners.
        # Each native initializer still runs one routine per active family.
        block_data = self.configuration["block_data"]
        self.assertEqual(block_data, {})
        control = self.unit("base/glblcntl_mod.f90", "GLBLCNTL_MOD")
        keywords = self.unit("base/keycom_mod.f90", "KEYCOM_MOD")
        self.assertEqual([d["code"].upper() for d in control["data"]], ["DATA FVSRTNCODE/-1/"])
        self.assertEqual(len(keywords["data"]), 8)
        # MOD19 moved the database and SVS load-time DATA with their state.
        db = self.unit("dbsqlite/db_state_mod.f90", "DB_STATE_MOD")
        svs = self.unit("base/svs_state_mod.f90", "SVS_STATE_MOD")
        self.assertEqual({re.sub(r"\s+", "", d["code"].upper()) for d in db["data"]},
                         {'DATADSNOUT/"FVSOUT.DB"/', 'DATADSNIN/"FVS_DATA.DB"/',
                          "DATAIOUTDBREF/-1/", "DATAIINDBREF/-1/", "DATAIMEMDB/0/"})
        self.assertEqual([d["code"].upper() for d in svs["data"]], ["DATA NIMAGE/0/"])
        # MOD20 moved DMBLKD's thirteen Shd1 blocks and ShdPtr into DMCOM_MOD.
        dm = self.unit("canada/newmist/dmcom_mod.f90", "DMCOM_MOD")
        targets = [re.match(r"DATA\s*\(?\s*(\w+)", d["code"].upper())[1] for d in dm["data"]]
        self.assertEqual(targets, ["SHD1"] * 13 + ["SHDPTR"])
        # SP11 + MOD14: BC, IE and KT also run FMBIOGRP_XX, their biomass
        # groups, which FMCBLK_BASE used to take from an include.
        former = re.compile(r"(BLKDAT|CUBRDS|FMCBLK|FMBIOGRP|RDBLK1|ESBLKD)_\w+$")
        units = self.index["units"]
        called = set()
        for variant in variants_in(ROOT):
            with self.subTest(variant=variant):
                code = variant.upper()
                root, = [u for u in units if u["name"] == f"BLKINIT_{code}"]
                initializers = [call["name"] for call in root["calls"]]
                self.assertEqual(initializers[0], f"BLKDAT_{code}")
                self.assertTrue(all(former.fullmatch(name) for name in initializers))
                families = {name.split("_")[0] for name in initializers}
                self.assertEqual(len(initializers), len(families))
                self.assertLessEqual({"BLKDAT", "FMCBLK", "ESBLKD"}, families)
                self.assertEqual("CUBRDS" in families, variant != "bc")
                self.assertEqual("FMBIOGRP" in families, variant in {"bc", "ie", "kt"})
                called.update(initializers)
        for unit in units:
            if unit["kind"] != "module" and former.match(unit["name"]):
                self.assertFalse(unit["data"], unit["name"])
                self.assertIn(unit["name"], called)

    def test_entry_groups_have_owners_and_treatments(self) -> None:
        # MOD08: every ENTRY group has an owner batch and a treatment. None is
        # left for review, each recorded review explains a group the analysis
        # flags, and a blocked group names the bug that blocks it.
        groups = self.entries["groups"]
        self.assertEqual(self.entries["summary"]["entries"], sum(len(u["entries"]) for u in self.units))
        flagged = {u for u in (c["unit"] for c in self.entries["dummy_calls"]
                               if c["boundary"] == "entry-dummy")}
        keys = set()
        for group in groups:
            key = f"{group['source']}:{group['name']}"
            keys.add(key)
            with self.subTest(group=key):
                self.assertTrue(group["owner"])
                self.assertNotEqual(group["treatment"], "review")
                if group["treatment"].startswith("blocked"):
                    self.assertRegex(group["treatment"], r"^blocked \(bug \d+\)$")
                if key in ENTRY_REVIEWS:
                    self.assertTrue(group["foreign_dummies"] or group["unit"] in flagged, key)
        self.assertLessEqual(set(ENTRY_REVIEWS), keys)
        blocked = {g["name"]: g["treatment"] for g in groups if g["treatment"].startswith("blocked")}
        # SP12 repaired bug 75 and moved ON's VARVOL group intact.
        self.assertEqual(blocked, {"EVTACT": "blocked (bug 74)", "EXBM": "blocked (bug 13)"})
        owners = {g["name"]: (g["owner"], g["treatment"]) for g in groups if g["name"] in ("VARVOL", "FVSVOL")}
        self.assertEqual(owners, {"VARVOL": ("SP12", "intact"), "FVSVOL": ("SP12", "intact")})

    def test_api_restart_entries_retain_external_adapters(self) -> None:
        # MOD09 moves each ENTRY with its host and keeps the four old symbols.
        for host, entry in (("FVSGETRESTARTCODE", "CLEARRESTARTCODE"),
                            ("FVSSTOPPOINT", "GETAMSTOPPING")):
            module = "CMDLINE_MOD" if host == "FVSGETRESTARTCODE" else "FVS_CONTROL_MOD"
            implementation = self.unit(f"base/{module.lower()}.f90", host)
            self.assertEqual({e["name"] for e in implementation["entries"]}, {entry})
            for name in (host, entry):
                wrapper = self.unit("base/cmdline.f90", name)
                self.assertIsNone(wrapper["parent"])
                self.assertIn(f"USE {module}, ONLY: {name}_CHECKED => {name}",
                              [use.upper() for use in wrapper["uses"]])

    def test_callbacks_are_checked_module_procedures(self) -> None:
        # MOD08a: RANN, ESRANN and SVRANN are the only procedures passed as
        # arguments, always to BACHLO. Their groups moved intact into modules;
        # every internal caller imports what it uses, BACHLO's RANGEN has the
        # UNIFORM_DRAW interface, and the legacy files keep only wrappers.
        callbacks = self.entries["callbacks"]
        self.assertEqual({c["callee"] for c in callbacks}, {"BACHLO"})
        self.assertEqual({c["procedure"] for c in callbacks}, {"RANN", "ESRANN", "SVRANN"})
        moved = {g["name"]: g["module"] for g in self.entries["groups"] if g["owner"].startswith("MOD08a")}
        self.assertEqual(moved, {"RANN": "RANN_MOD", "ESRANN": "ESRANN_MOD", "SVRANN": "SVRANN_MOD"})
        bachlo = (ROOT / "base/bachlo_mod.f90").read_text()
        self.assertIn("    procedure(UNIFORM_DRAW) :: RANGEN\n", bachlo)
        self.assertIn("      real, intent(out) :: SEL\n", bachlo)
        by_id = {u["id"]: u for u in self.units}
        module_of = {name: module for module, (_, names) in RNG_GROUPS.items() for name in names}
        homes = {source for source, _ in RNG_GROUPS.values()}
        homes |= {source.replace(".f90", "_mod.f90") for source in homes}
        for module, (source, names) in RNG_GROUPS.items():
            for name in names:
                self.assertEqual(self.unit(source.replace(".f90", "_mod.f90"), names[0])["parent"].split(":")[-1],
                                 module)
        missing = []
        for unit in self.units:
            if unit["source"] in homes:
                continue
            used = {c["name"] for c in unit["calls"]} | {p["procedure"] for p in unit["procedure_arguments"]}
            uses = " ".join(x for h in unit["host_scopes"] for x in by_id[h]["uses"]).upper()
            missing += [(unit["id"], name) for name in sorted(used & set(module_of))
                        if not re.search(module_of[name] + r", ONLY:.*\b" + name + r"\b", uses)]
            self.assertEqual(set(unit["external"]) & set(module_of), set(), unit["id"])
        self.assertEqual(missing, [])

    def test_external_wrappers_are_api_or_deferred(self) -> None:
        deferred = {"CLSSTK", "DBSSPRT", "ECVOL", "NATCRS", "OPCYCL", "RXDIBS", "SEILTDG"}
        wrappers = {unit["name"] for unit in self.units if unit["parent"] is None and
                    any(re.search(r"_CHECKED\s*=>", use, re.I) for use in unit["uses"])}
        self.assertEqual({name for name in wrappers if not name.startswith("FVS")}
                         - {"GETAMSTOPPING", "CLEARRESTARTCODE"}, deferred)

    def test_selected_initializer_interfaces(self) -> None:
        # SP15's selected row points to a checked, zero-argument initializer.
        table = self.unit("base/variant_defaults_mod.f90", "VARIANT_DEFAULTS_MOD")
        interfaces = {item["code"].upper() for item in table["interfaces"]}
        self.assertFalse(any(u["name"].startswith("BINDIMPL_") for u in self.units))
        self.assertNotIn("base/blkinit.c", self.index["files"])
        for code in (v.upper() for v in variants_in(ROOT)):
            name = f"BLKINIT_{code}"
            self.assertIn(f"SUBROUTINE {name}()", interfaces)
            unit, = [unit for unit in self.units if unit["name"] == name]
            self.assertEqual(unit["arguments"], [])
            initializer = f"BLKDAT_{code}"
            actual = [call for call in unit["calls"] if call["name"] == initializer]
            self.assertEqual([call["arguments"] for call in actual], [[]], unit["id"])
            definition = self.unit(unit["source"], initializer)
            self.assertEqual(definition["arguments"], [], definition["id"])
            self.assertIn(f"SUBROUTINE {initializer}()",
                          {item["code"].upper() for item in unit["interfaces"]}, unit["id"])

if __name__ == "__main__":
    unittest.main()

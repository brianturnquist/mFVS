"""Check the live-source contracts that the MOD03/MOD04 index must retain."""

from pathlib import Path
import re
import unittest

from check_module_moves import BATCHES as MOVED_FILES, DEFERRED
import check_equation_dispatch as dispatch
from module_inventory import (ENTRY_REVIEWS, ROOT, build_index, collision_inventory, configuration_inventory,
                              entry_inventory, manifest_views)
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
        cls.collisions = collision_inventory(cls.index)
        cls.configuration = configuration_inventory(cls.index, cls.collisions)
        cls.entries = entry_inventory(cls.index, cls.collisions)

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

    def test_common_blocks_have_one_layout_in_the_union(self) -> None:
        # SP12: one program links every variant's sources, so each named
        # COMMON must have one storage layout across the union. The 11 blocks
        # written inline in source files (not in an include) each belong to
        # one file set; TAPER (BC's LOG and VLM) and SITEFPRM (ORGANON) are
        # declared more than once, with other member names (and SITEFPRM's H1
        # INTEGER*4 where WHPHG has REAL*4) but the same storage.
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
        self.assertEqual(inline, {"QFACOM", "FFCOM", "GENRCM", "INTREECOM", "CKEYFN", "BECREF", "TAPER",
                                  "VOLMET", "INFO", "SITEFPRM", "FVSVOLCOM"})
        self.assertEqual({n for n, f in layouts.items() if len(f) > 1}, {"TAPER", "SITEFPRM"})

    def test_native_entry_contracts_remain_separate(self) -> None:
        # SP12: one DGF for every variant. EM's entry, which receives IDTYPE,
        # has its own name; the DGCONS_ENTRY include fragments are gone.
        # MOD13f moved the group intact into DGF_MOD.
        dgf = self.unit("vbase/dgf_mod.f90", "DGF")
        self.assertEqual(len(dgf["variants"]), 24)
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
        self.assertFalse(any(c["name"] == "BB" for c in crown["calls"]))  # COMMON array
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

    def test_pilot_is_checked_with_an_external_wrapper(self) -> None:
        # MOD07: the checked function lives in ISTFNB_MOD; the external keeps
        # the legacy symbol by importing it; SUMHED, the only internal caller,
        # imports the module function. Neither keeps persistent state.
        checked = self.unit("base/istfnb_mod.f90", "ISTFNB")
        self.assertEqual(checked["parent"], "base/istfnb_mod.f90:8:ISTFNB_MOD")
        self.assertEqual(checked["declarations"]["STRING"], "character(len=*), intent(in) :: STRING")
        wrapper = self.unit("base/istfnb.f90", "ISTFNB")
        self.assertEqual(wrapper["uses"], ["use ISTFNB_MOD, only: ISTFNB_CHECKED => ISTFNB"])
        for pilot in (checked, wrapper):
            self.assertEqual(pilot["family"], "MOD10:helpers")
            self.assertEqual(pilot["arguments"], ["STRING"])
            self.assertEqual(pilot["common"], [])
            self.assertEqual(pilot["persistent_locals"], [])
            self.assertEqual(pilot["entries"], [])
            self.assertEqual(len(pilot["variants"]), 24)
        # MOD11c moved SUMHED itself into SUMHED_MOD.
        sumhed = self.unit("vbase/sumhed_mod.f90", "SUMHED")
        self.assertIn("use ISTFNB_MOD, only: ISTFNB", sumhed["uses"])
        callers = [(u["source"], c) for u in self.units for c in u["calls"] if c["name"] == "ISTFNB"]
        self.assertEqual(len(callers), 1)
        self.assertEqual(callers[0][0], "vbase/sumhed_mod.f90")
        self.assertEqual(callers[0][1]["arguments"], ["ITITLE"])


    def test_configuration_sites_are_all_classified(self) -> None:
        # SP01: every statement naming a variant input has one of four kinds.
        kinds = {"storage dimension", "active extent", "identity test", "initializer"}
        self.assertTrue(self.configuration["sites"])
        self.assertTrue(all(site["kind"] in kinds and site["use"] for site in self.configuration["sites"]))
        # SP11 + MOD14 removed FMBIOGRP and SP12 DGCONS_ENTRY: only PRGPRM still differs by variant.
        self.assertEqual(set(self.configuration["per_variant_includes"]), {"PRGPRM.F90"})
        self.assertLessEqual({"MAXSP_NATIVE", "MAXTRE", "VARIANTCD", "LMETRICVAR"},
                             set(self.configuration["parameters"]))
        # SP04 converted every constant-expression identity test to runtime
        # values in VARCFG_MOD (base/varcfg_mod.f90): none may remain.
        constant = {s["source"] for s in self.configuration["sites"]
                    if s["name"] in ("VARIANTCD", "LMETRICVAR") and s["use"] == "parameter expression"}
        self.assertEqual(constant, set())
        # SP14a: the active table lengths agree with each default, while
        # establishment COMMON uses the same storage bounds in every build.
        tables = (ROOT / "base/native_extents_mod.f90").read_text()
        for variant, view in manifest_views().items():
            prgprm = ROOT / view["PRGPRM.F90"]
            native = native_values(prgprm)
            for name in ("MAXSP", *ESTABLISHMENT_STORAGE):
                table = re.search(rf"\b{name}_{variant.upper()}\s*=\s*(\d+)", tables)
                self.assertIsNotNone(table, (variant, name))
                self.assertEqual(int(table[1]), native[name], (variant, name))
            for name, maximum in ESTABLISHMENT_STORAGE.items():
                self.assertRegex(prgprm.read_text(), rf"\b{name}\s*=\s*{maximum}\b")
        # SP14: every build compiles the same species-indexed tables at the
        # maximum capacity, while the tree-record and plot limits remain native.
        # The PRGPRM files are the manifests' selections, not every copy on
        # disk (build directories hold staged, possibly stale, copies).
        for prgprm in sorted({ROOT / view["PRGPRM.F90"] for view in manifest_views().values()}):
            text = prgprm.read_text(encoding="latin1")
            storage = re.findall(r"parameter\s*\(\s*MAXSP\s*=\s*(\d+)\s*\)", text, re.I)
            native = re.findall(r"parameter\s*\(\s*MAXSP_NATIVE\s*=\s*(\d+)\s*\)", text, re.I)
            self.assertEqual(len(storage), 1, prgprm)
            self.assertEqual(storage, [str(STORAGE["MAXSP"])], prgprm)
            self.assertEqual(len(native), 1, prgprm)
            self.assertLessEqual(int(native[0]), int(storage[0]), prgprm)
            # SP06: the same for the tree-record and plot limits.
            for size in ("MAXTRE", "MAXPLT"):
                storage = re.findall(rf"parameter\s*\(\s*{size}\s*=\s*(\d+)\s*\)", text, re.I)
                native = re.findall(rf"parameter\s*\(\s*{size}_NATIVE\s*=\s*(\d+)\s*\)", text, re.I)
                self.assertEqual(len(storage), 1, (prgprm, size))
                self.assertEqual(native, storage, (prgprm, size))
        # SP06 moved every tree and plot active extent to CFG_MAXTRE,
        # CFG_MAXTP1 and CFG_MAXPLT. Only the reviewed storage uses remain:
        # the SSTAGE helpers' dimension dummies (in SSTAGE_MOD since MOD13e,
        # and in their legacy wrappers) and the STATS EQUIVALENCE (in
        # STATS_MOD since MOD11c).
        remaining = {(s["source"], s["name"]) for s in self.configuration["sites"]
                     if s["name"] in ("MAXTRE", "MAXTP1", "MAXPLT") and s["kind"] == "active extent"}
        self.assertEqual(remaining, {("base/sstage.f90", "MAXTRE"), ("base/sstage_mod.f90", "MAXTRE"),
                                     ("base/stats_mod.f90", "MAXPLT")})
        flagged = {key for key in self.configuration["flagged"] if key.startswith(("MAXTRE", "MAXPLT"))}
        self.assertEqual(flagged, {"MAXTRE restart"})  # RDTREE's storage declaration in PUTSTD/GETSTD

    def test_block_data_initializers_run_from_blkinit(self) -> None:
        # SP07: only the shared BLOCK DATA units remain, each a single copy.
        # Each native initializer still runs one routine per active family.
        block_data = self.configuration["block_data"]
        self.assertEqual(set(block_data), {"DBSBLKD", "DMBLKD", "KEYWDS", "SETGLBLCNTL", "SVBLKD"})
        self.assertTrue(all(len(sources) == 1 for sources in block_data.values()))
        # SP11 + MOD14: BC, IE and KT also run FMBIOGRP_XX, their biomass
        # groups, which FMCBLK_BASE used to take from an include.
        former = re.compile(r"(BLKDAT|CUBRDS|FMCBLK|FMBIOGRP|RDBLK1|ESBLKD)_\w+$")
        units = self.index["units"]
        called = set()
        for variant in sorted(manifest_views()):
            with self.subTest(variant=variant):
                code = variant.upper()
                root, = [u for u in units if u["name"] == f"BLKINIT_{code}"]
                binder, *initializers = [call["name"] for call in root["calls"]]
                self.assertEqual(binder, f"BINDIMPL_{code}")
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

    def test_collision_families_are_consistent(self) -> None:
        # SP02: no name is defined twice for one variant, proposed names are
        # unique and new, and every dependency sits at a lower level unless
        # both are in one call cycle.
        self.assertEqual(self.collisions["same_variant_duplicates"], [])
        self.assertEqual(self.collisions["name_clashes"], [])
        families = {f["name"]: f for f in self.collisions["families"]}
        for family in families.values():
            self.assertIn(family["task"], {"SP08", "SP09", "SP10", "SP11", "SP12", "SP15"})
            self.assertGreater(len({r["source"] for r in family["implementations"]}), 1)
            for dependency in family["depends_on"]:
                self.assertTrue(families[dependency]["level"] < family["level"]
                                or dependency in family["cycle"], (family["name"], dependency))
        # SP14 gave the native load-time roots distinct names.
        self.assertEqual(families, {})
        # NVEL already defines FORMCL_BM, so the FVS implementation took the
        # fallback name when MOD12 + SP10 moved it.
        self.assertEqual(self.unit("bm/formcl_fvs_bm_mod.f90", "FORMCL_FVS_BM")["parent"].split(":")[-1],
                         "FORMCL_FVS_BM_MOD")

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
            implementation = self.unit("base/cmdline_mod.f90", host)
            self.assertEqual({e["name"] for e in implementation["entries"]}, {entry})
            for name in (host, entry):
                wrapper = self.unit("base/cmdline.f90", name)
                self.assertIsNone(wrapper["parent"])
                self.assertIn(f"USE CMDLINE_MOD, ONLY: {name}_CHECKED => {name}",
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
                wrapper = self.unit(source, name)
                self.assertIsNone(wrapper["parent"])
                self.assertTrue(wrapper["uses"][0].startswith(f"use {module}, only: {name}_CHECKED => {name}"))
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

    def test_moved_helpers_and_input_procedures_are_imported(self) -> None:
        # MOD10/MOD11: each moved file's procedures live in <NAME>_MOD, the
        # legacy file keeps one forwarding wrapper per name, and every caller
        # outside the module imports exactly what it calls and declares none of
        # it itself. The module and wrapper are each selected wherever the
        # legacy file was. Callers whose call the checked interface rejects
        # stay on the legacy external until their bug is fixed (DEFERRED).
        by_id = {u["id"]: u for u in self.units}
        views = manifest_views()
        # MOD15 closed the remaining internal calls to these CMDLINE accessors.
        module_of = {name: "CMDLINE_MOD" for name in ("FVSGETRTNCODE", "FVSSETRTNCODE", "FVSGETKEYWORDFILENAME")}
        homes = {"base/cmdline.f90", "base/cmdline_mod.f90"}
        for batch, paths in MOVED_FILES.items():
            for path in paths:
                module = Path(path).stem.upper() + "_MOD"
                module_file = path[:-4] + "_mod.f90"
                homes |= {path, module_file}
                names = {u["name"] for u in self.units if u["source"] == module_file
                         and u["kind"] in ("subroutine", "function") and u["parent"].endswith(":" + module)}
                names |= {e["name"] for u in self.units if u["source"] == module_file for e in u["entries"]}
                wrappers = {u["name"] for u in self.units if u["source"] == path and u["parent"] is None}
                self.assertEqual(wrappers, names, path)
                for name in names:
                    self.assertNotIn(name, {f["name"] for f in self.collisions["families"]}, name)
                    module_of[name] = module
                    wrapper = self.unit(path, name)
                    self.assertEqual(wrapper["uses"][0], f"use {module}, only: {name}_CHECKED => {name}")
                for variant, view in views.items():
                    self.assertEqual(Path(path).name.upper() in view, Path(module_file).name.upper() in view,
                                     (variant, path))
        missing = []
        for unit in self.units:
            if unit["source"] in homes and unit["source"].endswith("_mod.f90"):
                same = {n for n, m in module_of.items() if m == Path(unit["source"]).stem.upper()}
            else:
                same = set()
            if unit["source"] in homes and not unit["source"].endswith("_mod.f90"):
                continue
            used = {c["name"] for c in unit["calls"]} - same
            uses = " ".join(x for h in unit["host_scopes"] for x in by_id[h]["uses"]).upper()
            missing += [(unit["id"], name) for name in sorted(used & set(module_of))
                        if not re.search(module_of[name] + r", ONLY:.*\b" + name + r"\b", uses)]
            self.assertEqual(set(unit["external"]) & set(module_of), set(), unit["id"])
        deferred = sorted((source.split(":")[0], name) for source, name in missing)
        # SP09 + MOD14 moved the two U.S. ESUCKR copies, and with them their
        # deferred DBSSPRT calls (bug 77), into ESUCKR_ESTB_MOD and ESUCKR_STRP_MOD.
        moved = {"estb/esuckr.f90": "estb/esuckr_estb_mod.f90", "strp/esuckr.f90": "strp/esuckr_strp_mod.f90"}
        if not (ROOT / "estb/esuckr.f90").exists():
            expected = sorted((moved.get(path, path), name) for path, name in DEFERRED)
        else:
            expected = sorted(DEFERRED)
        self.assertEqual(deferred, expected, missing)

    def test_native_load_time_initializer_interfaces(self) -> None:
        # The shared C entry selects the same native root and zero-argument
        # interface for each build. Each root calls its own BLKDAT.
        root, = [unit for unit in self.units if unit["name"] == "BLKINIT"]
        variants = {v.upper() for v in manifest_views()}
        self.assertEqual({name.upper() for name in root["variants"]}, variants)
        source = (ROOT / root["source"]).read_text()
        choices = re.findall(r"case \('([A-Z]{2})'\)\s+call BLKINIT_([A-Z]{2})\(\)", source)
        self.assertEqual(sorted(choices), [(code, code) for code in sorted(variants)])
        interfaces = {item["code"].upper() for item in root["interfaces"]}
        for code in sorted(variants):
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

    def test_equation_families_are_dispatched_and_imported(self) -> None:
        # MOD12 + SP10 (equations), SP11 + MOD14 (fire), SP08 + MOD14
        # (stubbed extensions) and SP09 + MOD14 (establishment): every
        # dispatched name is defined once, by its dispatcher (an external
        # wrapper, or a generic with no external), so it is no longer a
        # collision family; the SP10, SP11, SP08 and SP09 families left are
        # each task's deferred ones. Every
        # caller of a dispatched name, or of a procedure MOD12f or MOD14 moved
        # into a module, imports it, except the reviewed DEFERRED and
        # LEFT_EXTERNAL calls.
        tasks = dispatch.TASKS.values()
        resolved = {n for spec in tasks for names in spec["batches"].values() for n in names}
        families = {f["name"]: f for f in self.collisions["families"]}
        self.assertEqual(resolved & set(families), set())
        # A task's deferred names are left until a later task resolves them
        # (SP12 resolved MOD12 + SP10's NVEL and VARVOL names). SP14 closed
        # the last collision when it retained one constructor entry point.
        later = {n for spec in tasks for n in spec.get("resolves", ())} | {"BLKINIT"}
        for spec in tasks:
            left = {n for n, f in families.items() if f["task"] == spec["plan_task"]}
            self.assertLessEqual(left, set(spec["not_dispatched"]), spec["label"])
        self.assertEqual(set().union(*(spec["not_dispatched"] for spec in tasks)) - later, set(families))
        # NVEL's helpers are only renamed (BC's copies); ON's 13-argument
        # NATCRS is dispatched under its own name.
        dispatched = resolved - {n for spec in tasks for n in spec.get("renamed_only", ())}
        dispatched |= {n for spec in tasks for n in spec.get("own_names", ())}
        by_id = {u["id"]: u for u in self.units}
        module_of = {}
        for unit in self.units:
            if unit["source"].startswith("dispatch/") and unit["kind"] == "module":
                for name in dispatched:
                    if any(u["parent"] == unit["id"] and (u["name"] == name or u["name"].startswith(name + "_"))
                           for u in self.units) or re.search(r"\binterface " + name + r"\b",
                                                             " ".join(d["code"] for d in unit["interfaces"])):
                        if (ROOT / unit["source"]).read_text().count(f"public :: ") and \
                                re.search(r"public ::[^\n]*\b" + name + r"\b", (ROOT / unit["source"]).read_text()):
                            module_of[name] = unit["name"]
        self.assertEqual(set(module_of), dispatched)
        homes = {}
        for path in (p for spec in tasks for files in spec["whole"].values() for p in files):
            # The legacy file's first wrapper names the module it forwards to.
            if not (ROOT / path).is_file():
                # SP14 gave colliding wrapper filenames a directory suffix.
                old = Path(path)
                path = str(old.with_stem(f"{old.stem}_{old.parent.name}"))
            wrapper = next(u for u in self.units if u["source"] == path and u["parent"] is None)
            module = re.match(r"use (\w+), only:", wrapper["uses"][0])[1].upper()
            module_file = str(Path(path).parent / f"{module[:-4].lower()}_mod.f90")
            for unit in self.units:
                if unit["source"] == module_file and unit["parent"] and unit["parent"].endswith(f":{module}"):
                    module_of[unit["name"]] = module
                    homes[unit["name"]] = module_file
                    module_of.update({e["name"]: module for e in unit["entries"]})
                    homes.update({e["name"]: module_file for e in unit["entries"]})
        missing = []
        for unit in self.units:
            if unit["source"].startswith("dispatch/") or unit["source"].startswith("volume/NVEL/"):
                continue
            uses = " ".join(x for h in unit["host_scopes"] for x in by_id[h]["uses"]).upper()
            for call in unit["calls"]:
                name = call["name"]
                if name not in module_of or call["boundary"] or homes.get(name) == unit["source"]:
                    continue
                if unit["source"] == homes.get(name, "").replace("_mod.f90", ".f90"):
                    continue    # the legacy wrapper itself
                if not re.search(module_of[name] + r", ONLY:.*\b" + name + r"\b", uses):
                    missing.append((unit["source"], name))
        expected = set()
        for spec in tasks:
            expected |= set(spec["deferred"]) | set(spec["left_external"]) | set(spec.get("boundary_calls", ()))
        # A deferred call moves with its file (SP12 moved BC's VOLS, and its
        # bug 80 ECVOL call, into VOLS_BC_MOD); entries for files that no
        # longer exist are superseded by the later task's entry, and so are
        # entries for a legacy file a later whole-file move left holding only
        # wrappers (MOD13 moved CUTQFA, DGF, REGENT... with MOD12's calls).
        wrappers = {p for spec in tasks for files in spec["whole"].values() for p in files}
        expected = {(path, name) for path, name in expected
                    if (ROOT / path).exists() and path not in wrappers}
        self.assertEqual(sorted(set(missing)), sorted(expected))


if __name__ == "__main__":
    unittest.main()

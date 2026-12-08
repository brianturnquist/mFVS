"""Check the MRG01 similarity report's normalization and family rules."""

import unittest

from variant_similarity import build_report, family_key, is_data, normalize


class Normalization(unittest.TestCase):
    def test_literals_are_masked_by_type_and_kind(self) -> None:
        cases = {
            "x = 0.5*y + 2.0D0": "X = #R*Y + #D",
            "z = .5e-3_DP + 1.E5 + 2E3 + 3d0": "Z = #R_DP + #R + #R + #D",
            "i = 10_8 + 7": "I = #I_8 + #I",
        }
        for source, expected in cases.items():
            with self.subTest(source=source):
                self.assertEqual(normalize(source), expected)

    def test_dotted_operators_end_integer_literals(self) -> None:
        self.assertEqual(normalize("if (a.eq.1.and.b.ge.2.) z = 1"),
                         "IF (A.EQ.#I.AND.B.GE.#R) Z = #I")

    def test_sign_belongs_to_literal_only_in_value_context(self) -> None:
        self.assertEqual(normalize("x = -0.5*y"), "X = #R*Y")
        self.assertEqual(normalize("x = y - 0.5"), "X = Y - #R")
        self.assertEqual(normalize("data X/1.,-2.,3*0.0/"), "DATA X/#R,#R,#I*#R/")
        self.assertEqual(normalize("if (k .lt. -1) x = f(a, -2)"), "IF (K .LT. #I) X = F(A, #I)")

    def test_identifiers_strings_and_formats_are_not_masked(self) -> None:
        self.assertEqual(normalize("x2 = a1*b_3"), "X2 = A1*B_3")
        self.assertEqual(normalize("call HTGF_IE('IE 1.5', 3)"), "CALL HTGF_<T>('IE 1.5', #I)")
        self.assertEqual(normalize("format(1X,F10.2,'a1')"), "FORMAT(1X,F10.2,'a1')")

    def test_variant_and_directory_tags_are_masked(self) -> None:
        self.assertEqual(normalize("use HTGF_IE_MOD, only: HTGF_IE, MAXSP_TABLE"),
                         "USE HTGF_<T>_MOD, ONLY: HTGF_<T>, MAXSP_TABLE")
        self.assertEqual(normalize("call FMIN_METRIC"), normalize("call FMIN_BASE"))


class Classification(unittest.TestCase):
    def test_tables_are_data(self) -> None:
        for statement in ("data X/1.,2./",
                          "real, parameter :: Q(3) = [1.0, 2.0, 3.0]",
                          "integer :: N = 4",
                          "ICTRAN(1:MAXSP_TABLE) = [integer :: 0, 1]",
                          "C(:,1:MAXSP_TABLE) = reshape([real :: 0.0, spread(0.0,1,7)], shape(C(:,1:MAXSP_TABLE)))",
                          "L(1:3) = (/.TRUE.,.FALSE.,.TRUE./)"):
            with self.subTest(statement=statement):
                self.assertTrue(is_data(statement))

    def test_computations_are_logic(self) -> None:
        for statement in ("X = 0.0", "X = [A, 1.0]", "X(1:2) = [real :: 1.0, 2.0]*Y",
                          "real :: X(MAXSP)", "if (X == 1.0) Y = 2.0"):
            with self.subTest(statement=statement):
                self.assertFalse(is_data(statement))

    def test_family_keys(self) -> None:
        self.assertEqual(family_key("ie/htgf_ie_mod.f90"), ("htgf", "ie"))
        self.assertEqual(family_key("metric/fire/base/fmin_metric_mod.f90"), ("fmin", "metric"))
        self.assertEqual(family_key("fire/sn/fmcblk_mod.f90"), ("fmcblk", ""))
        self.assertEqual(family_key("base/exrd_stub_mod.f90"), ("exrd_stub", ""))


class LiveReport(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.report = build_report()

    def test_families_are_disjoint_and_measured(self) -> None:
        paths = [m["path"] for f in self.report["families"] for m in f["implementations"]]
        paths += [s["path"] for s in self.report["singletons"]]
        self.assertEqual(len(paths), len(set(paths)))
        self.assertEqual(len(paths), self.report["candidates"])
        for family in self.report["families"]:
            with self.subTest(family=family["family"]):
                self.assertGreater(len(family["implementations"]), 1)
                self.assertTrue(0.0 <= family["absent_fraction"] <= family["max_absent_fraction"] <= 1.0)
                self.assertLessEqual(family["distinct_logic"], family["logic"])

    def test_no_dispatcher_stub_or_wrapper_is_a_candidate(self) -> None:
        paths = {m["path"] for f in self.report["families"] for m in f["implementations"]}
        paths |= {s["path"] for s in self.report["singletons"]}
        self.assertFalse({p for p in paths if p.startswith("dispatch/") or "_stub" in p})
        self.assertNotIn("vvolume/fvsvol.f90", paths)
        self.assertIn("vvolume/fvsvol_vvolume_mod.f90", paths)

    def test_dispatched_names_join_their_files(self) -> None:
        families = {f["family"]: f for f in self.report["families"]}
        self.assertIn("fvsvol+varvol", families)

    def test_merged_families_are_listed_not_measured(self) -> None:
        merged = {m["family"]: m for m in self.report["merged"]}
        self.assertEqual(len(merged["ecocls"]["variants"]), 9)
        self.assertEqual(len(merged["cubrds"]["variants"]), 23)
        self.assertEqual(merged["fmbiogrp"]["variants"], ["BC", "IE", "KT"])
        self.assertEqual(len(merged["fmcblk"]["variants"]), 24)
        self.assertEqual(len(merged["blkdat"]["variants"]), 23)
        self.assertEqual(merged["htgf"]["variants"], ["CA", "OC", "OP", "PN", "WC"])
        self.assertEqual(merged["esadvh"]["variants"], ["IE", "KT"])
        for name in ("esdlay", "espsub", "espxcs", "esxcsh"):
            self.assertEqual(merged[name]["variants"], ["CI", "EM", "IE", "KT"], name)
        self.assertEqual(len(merged["estab"]["variants"]), 19)
        self.assertEqual(merged["fmcfmd"]["variants"], ["CA", "NC", "OC", "WS"])
        self.assertEqual(len(merged["fmcons"]["variants"]), 23)
        self.assertNotIn("SO", merged["fmcons"]["variants"])
        self.assertEqual(len(merged["cutstk"]["variants"]), 23)
        self.assertNotIn("NE", merged["cutstk"]["variants"])
        measured = self.report["families"] + self.report["singletons"]
        blkdat = next(m for m in self.report["singletons"] if m["family"] == "blkdat")
        self.assertEqual(blkdat["variants"], ["CR"])
        self.assertEqual(len(merged), 68)
        paths = {m["path"] for found in measured for m in found.get("implementations", [found])}
        self.assertFalse({m["path"] for m in merged.values()} & paths)
        # MRG03 merges only the implementations within the 15% limit. The
        # others (PVREF1_IE, MISINT_CR) stay measured for MRG04, but never
        # for a variant that the merged module serves.
        for found in measured:
            for name in found["family"].split("+"):
                if name in merged:
                    served = {v for m in found.get("implementations", [found]) for v in m["variants"]}
                    self.assertFalse(served & set(merged[name]["variants"]), name)

if __name__ == "__main__":
    unittest.main()

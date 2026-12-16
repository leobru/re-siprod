import importlib.util
import sys
import tempfile
import unittest
from pathlib import Path


ROOT = Path(__file__).resolve().parents[1]
MODULE_PATH = ROOT / "tools" / "siprod_decompile.py"
SPEC = importlib.util.spec_from_file_location("siprod_decompile", MODULE_PATH)
siprod = importlib.util.module_from_spec(SPEC)
assert SPEC.loader is not None
sys.modules["siprod_decompile"] = siprod
SPEC.loader.exec_module(siprod)


class InventoryTests(unittest.TestCase):
    def test_parse_inventory_preserves_aliases_and_converted_names(self):
        entries = siprod.parse_inventory(ROOT / "siprod.list")
        by_name = {entry.name: entry for entry in entries}

        self.assertIn("SCHEMA", by_name)
        self.assertEqual(by_name["SCHEMA"].size_octal, "01011")
        self.assertEqual(by_name["SCHEMA"].convname, "SCHEMA")

        self.assertIn("*W24*", by_name)
        self.assertEqual(by_name["*W24*"].convname, "#W24#")

        self.assertEqual(by_name["RNSYMB"].alias_of, "RSYMB")
        self.assertEqual(by_name["RNSYMB"].canonical, "RSYMB")

    def test_name_conversion_handles_dtran_rules(self):
        self.assertEqual(siprod.convname("*W24*"), "#W24#")
        self.assertEqual(siprod.convname("GAK/4"), "GAK_4")


class DtranParserTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ir = siprod.parse_dtran(siprod.module_dtran_path("SCHEMA"))

    def test_extracts_schema_sections(self):
        self.assertEqual(self.ir.module, "SCHEMA")
        self.assertTrue(any(block["name"] == "*REGIM*" and block["size"] == 16 for block in self.ir.lc_blocks))
        self.assertIn("TOPAGE", self.ir.subps)
        self.assertIn("ENDPG", self.ir.subps)
        self.assertGreater(len(self.ir.equs), 20)

    def test_extracts_calls_and_data_regions(self):
        calls = [call["target"] for call in self.ir.calls]
        self.assertIn("START", calls)
        self.assertIn("TOPAGE", calls)
        self.assertIn("ENDPG", calls)
        self.assertGreaterEqual(len(self.ir.branches), 20)
        self.assertTrue(any(item["label"] == "/0711B" for item in self.ir.data))
        self.assertTrue(any(item["label"] == "*0711B" for item in self.ir.bss))

    def test_c_prefixed_module_labels_are_not_comments(self):
        ir = siprod.parse_dtran(siprod.preprocess_dtran(siprod.module_dtran_path("CHAPAG")))

        self.assertEqual(ir.module, "CHAPAG")
        self.assertEqual(ir.lines[0].label, "CHAPAG")

    def test_utc_empty_operand_pairs_are_folded_before_inference(self):
        ir = siprod.parse_dtran(ROOT / "TEST3.deftn")

        instructions = [(line.opcode, line.operand) for line in ir.lines]
        self.assertIn(("XTA", "*FOO*"), instructions)
        self.assertIn(("ATX", "*FOO*"), instructions)
        self.assertNotIn(("UTC", "*FOO*"), instructions)


class GeneratorTests(unittest.TestCase):
    def test_annotated_literals_render_as_values(self):
        self.assertEqual(siprod.annotated_literal("*0121B.=I101"), "101")
        self.assertEqual(siprod.annotated_literal("*0121B.=R3.5"), "3.5")
        self.assertEqual(siprod.annotated_literal("*0137B.=6H    4G"), "'    4G'")
        self.assertEqual(siprod.annotated_literal("*0241B.=6H*ST   "), "'*ST   '")
        self.assertIsNone(siprod.annotated_literal("*0121B"))

        ir = siprod.DtranIR(
            module="CONST",
            source="CONST.deftn",
            lines=[
                siprod.ParsedLine(1, " CONST:,NAME,DTRAN", label="CONST", opcode="NAME", operand="DTRAN"),
                siprod.ParsedLine(2, " 7,BAS,*0010B", index="7", opcode="BAS", operand="*0010B"),
                siprod.ParsedLine(3, " *0001B:,XTA,*0010B", label="*0001B", opcode="XTA", operand="*0010B"),
                siprod.ParsedLine(4, " ,A+X,*0011B.=I5", opcode="A+X", operand="*0011B.=I5"),
                siprod.ParsedLine(5, " ,ATX,*0010B", opcode="ATX", operand="*0010B"),
            ],
            bss=[{"label": "*0010B", "size": 1, "line": 6}],
            base_registers=[{"register": "7", "base": "*0010B", "line": 2}],
        )
        siprod.infer_local_variables(ir)
        source, _notes = siprod.generate_fortran(ir)
        self.assertIn("      L_1 = L_1 + 5", source)

    def test_schema_generation_keeps_seed_skeleton(self):
        ir = siprod.parse_dtran(ROOT / "SCHEMA.deftn")
        source, notes = siprod.generate_fortran(ir)

        self.assertIn("      subroutine SCHEMA", source)
        self.assertIn("      common/regim/regim(16)", source)
        self.assertIn("      call TOPAGE", source)
        self.assertIn("      call ENDPG", source)
        self.assertTrue(source.rstrip().endswith("      end"))
        self.assertIn("SCHEMA Recovery Notes", notes)

    def test_integer_sample_recovers_locals_and_operations(self):
        ir = siprod.parse_dtran(ROOT / "TEST.deftn")
        source, notes = siprod.generate_fortran(ir)

        self.assertEqual(ir.base_registers, [{"register": "7", "base": "*0021B", "line": 4}])
        self.assertEqual([local["name"] for local in ir.local_variables], ["L_1", "L_2", "L_3"])
        self.assertIn("      integer L_1, L_2, L_3", source)
        self.assertIn("      L_1 = L_1 + L_2", source)
        self.assertIn("      L_2 = L_2 - L_3", source)
        self.assertIn("      L_3 = L_3 * L_1", source)
        self.assertIn("      L_1 = L_2 / L_3", source)
        self.assertIn("Base registers: R7=*0021B", notes)

    def test_base_relative_operands_preserve_constants_without_bas_directive(self):
        with tempfile.NamedTemporaryFile("w", suffix=".dtran", delete=False) as handle:
            path = Path(handle.name)
            handle.write(
                "\n".join(
                    [
                        " LIT:,NAME,DTRAN  /01.06.84/",
                        " 14,VTM,*0001B",
                        " ,UJ,*0010B",
                        " *0001B:7,XTA,1B",
                        " 7,A+X,2",
                        " 7,ATX,",
                        " *0010B:7,VTM,*0020B",
                        " ,ITS,13",
                        " ,ITS,",
                        " 10,UJ,",
                        " *0020B:,BSS,1",
                        " *0021B:,INT,5",
                        " *0022B:,LOG,7777",
                        " ,END,",
                    ]
                )
            )
        try:
            ir = siprod.parse_dtran(path)
        finally:
            path.unlink()
        source, _notes = siprod.generate_fortran(ir)

        self.assertEqual(
            [(line.index, line.opcode, line.operand) for line in ir.lines[3:6]],
            [(None, "XTA", "*0021B"), (None, "A+X", "*0022B"), (None, "ATX", "*0020B")],
        )
        self.assertIn("      integer L_1", source)
        self.assertIn("      L_1 = 5 + 7777B", source)

    def test_base_relative_offsets_without_b_suffix_are_decimal(self):
        self.assertEqual(siprod.parse_base_relative_offset("10"), 10)
        self.assertEqual(siprod.parse_base_relative_offset("10B"), 8)

    def test_wtc_indirect_store_recovers_common_array_reference(self):
        with tempfile.NamedTemporaryFile("w", suffix=".dtran", delete=False) as handle:
            path = Path(handle.name)
            handle.write(
                "\n".join(
                    [
                        " WTCIND:,NAME,DTRAN  /01.06.84/",
                        " *REGIM*:,LC,16",
                        " 7,BAS,*0020B",
                        " *0001B:7,XTA,1",
                        " ,WTC,*0020B",
                        " 1,VTM,",
                        " 1,UTC,*REGIM*-1",
                        " ,ATX,",
                        " *0020B:,BSS,1",
                        " *0021B:,INT,1",
                        " ,END,",
                    ]
                )
            )
        try:
            ir = siprod.parse_dtran(path)
        finally:
            path.unlink()
        source, _notes = siprod.generate_fortran(ir)

        self.assertIn("      common/regim/regim(16)", source)
        self.assertIn("      regim(L_1) = 1", source)

    def test_skipped_instruction_invalidates_accumulator(self):
        ir = siprod.DtranIR(
            module="STALE",
            source="STALE.deftn",
            lines=[
                siprod.ParsedLine(1, " STALE:,NAME,DTRAN", label="STALE", opcode="NAME", operand="DTRAN"),
                siprod.ParsedLine(2, " 7,BAS,*0010B", index="7", opcode="BAS", operand="*0010B"),
                siprod.ParsedLine(3, " ,XTA,*0010B", opcode="XTA", operand="*0010B"),
                siprod.ParsedLine(4, " ,ASN,64", opcode="ASN", operand="64"),
                siprod.ParsedLine(5, " ,ATX,*0010B", opcode="ATX", operand="*0010B"),
            ],
            bss=[{"label": "*0010B", "size": 1, "line": 6}],
            base_registers=[{"register": "7", "base": "*0010B", "line": 2}],
        )
        siprod.infer_local_variables(ir)
        source, _notes = siprod.generate_fortran(ir)

        self.assertNotIn("      L_1 = L_1", source)

    def test_complex_integer_sample_shows_stack_temporaries(self):
        ir = siprod.parse_dtran(ROOT / "EXPR.deftn")
        source, notes = siprod.generate_fortran(ir)

        self.assertEqual(ir.base_registers, [{"register": "7", "base": "*0031B", "line": 4}])
        self.assertEqual(
            [(local["label"], local["name"], local["offset"]) for local in ir.local_variables],
            [
                ("*0031B", "L_1", 0),
                ("*0032B", "L_2", 1),
                ("*0033B", "L_3", 2),
                ("*0034B", "L_4", 3),
                ("*0035B", "L_5", 4),
                ("*0036B", "L_6", 5),
                ("*0037B", "L_7", 6),
            ],
        )
        self.assertIn("      L_1 = L_4 + L_5", source)
        self.assertIn("      L_2 = L_6 - L_7", source)
        self.assertIn("      L_3 = L_1 * L_2", source)
        self.assertIn("      L_1 = L_3 + L_4", source)
        self.assertIn("      L_2 = L_5 - L_6", source)
        self.assertIn("      L_7 = L_1 / L_2", source)
        self.assertIn("      L_1 = L_4 * L_5 + L_3", source)
        self.assertIn("      L_5 = -L_6 / L_7 + L_1", source)
        self.assertIn("Inferred locals: L_1=*0031B", notes)

    def test_call_sample_recovers_argument_addresses_and_bss_sizes(self):
        ir = siprod.parse_dtran(ROOT / "TEST2.deftn")
        source, notes = siprod.generate_fortran(ir)

        self.assertEqual(siprod.find_frame_base(ir), "20")
        self.assertEqual(ir.local_frame_size, 13)
        self.assertEqual(
            [(local["label"], local["name"], local["size"]) for local in ir.local_variables],
            [
                ("*0020B", "L_1", 1),
                ("*0021B", "L_2", 1),
                ("*0022B", "L_3", 1),
                ("*0023B", "L_4", 10),
            ],
        )
        self.assertEqual(
            ir.call_arguments,
            [
                {
                    "target": "FOO",
                    "line": 17,
                    "args": [
                        {"label": "*0023B", "name": "L_4", "line": 10, "size": 10},
                        {"label": "*0021B", "name": "L_2", "line": 12, "size": 1},
                        {"label": "*0020B", "name": "L_1", "line": 14, "size": 1},
                    ],
                }
            ],
        )
        self.assertIn("      integer L_1, L_2, L_3, L_4(10)", source)
        self.assertIn("      L_1 = L_2 + L_3", source)
        self.assertIn("      call FOO(L_4, L_2, L_1)", source)
        self.assertIn("Local frame BSS size: 13", notes)
        self.assertIn("FOO(L_4[10], L_2[1], L_1[1])", notes)

    def test_pildyk_call_recovers_indirect_and_literal_arguments(self):
        ir = siprod.parse_dtran(siprod.preprocess_dtran(siprod.module_dtran_path("PILDYK")))

        self.assertEqual(
            ir.call_arguments,
            [
                {
                    "target": "RSYMB",
                    "line": 21,
                    "args": [
                        {"label": "*0037B", "name": "ARG_5", "line": 11, "size": 1},
                        {"label": "*0031B", "name": "6", "line": 14, "size": None},
                        {"label": "*0033B", "name": "ARG_1", "line": 16, "size": 1},
                        {"label": "*0032B", "name": "L_2", "line": 19, "size": 1},
                    ],
                }
            ],
        )

    def test_common_sample_recovers_common_members_and_indexing(self):
        ir = siprod.parse_dtran(ROOT / "TEST3.deftn")
        source, notes = siprod.generate_fortran(ir)

        self.assertEqual(
            ir.common_blocks,
            [
                {
                    "label": "*FOO*",
                    "name": "foo",
                    "size": 13,
                    "members": [
                        {"label": "*FOO*", "name": "foo_1", "offset": 0, "size": 1},
                        {"label": "GAK/2", "name": "foo_2", "offset": 1, "size": 1},
                        {"label": "GAK/3", "name": "foo_3", "offset": 2, "size": 1},
                        {"label": "GAK/4", "name": "foo_4", "offset": 3, "size": 10},
                    ],
                }
            ],
        )
        self.assertIn("      common/foo/foo(13)", source)
        self.assertIn("      foo(1) = foo(1) + foo(2)", source)
        self.assertIn("      foo(2) = foo(3) - foo(2)", source)
        self.assertIn("      foo(3) = foo(3) * foo(1)", source)
        self.assertIn("      foo(1) = foo(2) / foo(foo(1) + 3)", source)
        self.assertIn("Inferred COMMON foo (*FOO*)", notes)

    def test_analyze_module_uses_degak_preprocessed_common_labels(self):
        ir = siprod.analyze_module("TEST3")
        source, _notes = siprod.generate_fortran(ir)

        self.assertIn("/build/degak/TEST3.degak.deftn", ir.source)
        self.assertEqual(
            [member["label"] for member in ir.common_blocks[0]["members"]],
            ["*FOO*", "*FOO*+1", "*FOO*+2", "*FOO*+3"],
        )
        self.assertIn("      foo(1) = foo(2) / foo(foo(1) + 3)", source)

    def test_common_array_reference_rendering(self):
        refs = {
            "GAK/4": siprod.Reference(label="GAK/4", name="foo", size=10, kind="array_slice", base_label="GAK/4", index=4, offset=3),
            "*FOO*+3": siprod.Reference(
                label="*FOO*+3", name="foo", size=10, kind="array_slice", base_label="GAK/4", index=4, offset=3
            ),
            "GAK/4+2": siprod.Reference(
                label="GAK/4+2", name="foo", size=10, kind="array_element", base_label="GAK/4", index=6, offset=5
            ),
            "*FOO*+3+2": siprod.Reference(
                label="*FOO*+3+2", name="foo", size=10, kind="array_element", base_label="GAK/4", index=6, offset=5
            ),
        }
        ref = refs["GAK/4"]
        elem = siprod.Reference(
            label="GAK/4+2", name="foo", size=10, kind="array_element", base_label="GAK/4", index=6, offset=5
        )

        self.assertEqual(siprod.render_ref(ref), "foo(4)")
        self.assertEqual(siprod.render_ref(ref, argument=True), "foo(4)")
        self.assertEqual(siprod.render_ref(elem), "foo(6)")
        self.assertEqual(
            siprod.render_indexed_array_ref(ref, siprod.Reference(label="*FOO*", name="foo", kind="array_element", index=1)),
            "foo(foo(1) + 3)",
        )
        self.assertEqual(siprod.resolve_reference("GAK/9.GAK/4+2", refs), "GAK/4+2")
        self.assertEqual(siprod.resolve_reference("*FOO*+3.*FOO*+3", refs), "*FOO*+3")

    def test_loop_sample_recovers_do_loop_and_one_based_array_indexing(self):
        ir = siprod.parse_dtran(ROOT / "TEST4_LOOP.deftn")
        source, _notes = siprod.generate_fortran(ir)

        self.assertTrue(any(item["label"] == "*0025B" and item["size"] == 101 for item in ir.bss))
        self.assertIn("      dimension A(100)", source)
        self.assertIn("      do 10 L_2 = 1, 100, 2", source)
        self.assertIn("      call FOO(A(L_2))", source)
        self.assertIn("   10 continue", source)

    def test_if_sample_recovers_formal_arguments_and_logical_if(self):
        ir = siprod.parse_dtran(ROOT / "TEST4.deftn")
        source, notes = siprod.generate_fortran(ir)

        self.assertEqual(
            ir.formal_arguments,
            [
                {"label": "*0020B", "name": "ARG_1", "offset": 0, "line": 20},
                {"label": "*0021B", "name": "ARG_2", "offset": 1, "line": 19},
            ],
        )
        self.assertIn("      subroutine TEST4(ARG_1, ARG_2)", source)
        self.assertIn("      if (ARG_1 .gt. ARG_2) call FOO", source)
        self.assertIn("Formal arguments: ARG_1=*0020B, ARG_2=*0021B", notes)

    def test_if_variants_recover_goto_and_assignment_forms(self):
        ir = siprod.parse_dtran(ROOT / "IFVARS.deftn")
        source, notes = siprod.generate_fortran(ir)

        self.assertEqual([arg["name"] for arg in ir.formal_arguments], ["ARG_1", "ARG_2", "ARG_3"])
        self.assertIn("      subroutine IFVARS(ARG_1, ARG_2, ARG_3)", source)
        self.assertIn("      if (ARG_1 .gt. ARG_2) go to 20", source)
        self.assertIn("      ARG_3 = ARG_1", source)
        self.assertIn("      go to 30", source)
        self.assertIn("   20 ARG_3 = ARG_2", source)
        self.assertIn("   30 if (ARG_1 .eq. ARG_2) ARG_3 = 0", source)
        self.assertIn("      if (ARG_1 .lt. ARG_2) ARG_3 = ARG_3 + 1", source)
        self.assertIn("Formal arguments: ARG_1=*0050B, ARG_2=*0051B, ARG_3=*0052B", notes)


if __name__ == "__main__":
    unittest.main()

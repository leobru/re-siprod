import importlib.util
import sys
import tempfile
import unittest
from pathlib import Path


ROOT = Path(__file__).resolve().parents[1]
DECOMPILE_PATH = ROOT / "tools" / "siprod_decompile.py"
EMIT_PATH = ROOT / "tools" / "siprod_emit_c.py"

DECOMPILE_SPEC = importlib.util.spec_from_file_location("siprod_decompile", DECOMPILE_PATH)
siprod = importlib.util.module_from_spec(DECOMPILE_SPEC)
assert DECOMPILE_SPEC.loader is not None
sys.modules["siprod_decompile"] = siprod
DECOMPILE_SPEC.loader.exec_module(siprod)

EMIT_SPEC = importlib.util.spec_from_file_location("siprod_emit_c", EMIT_PATH)
emit = importlib.util.module_from_spec(EMIT_SPEC)
assert EMIT_SPEC.loader is not None
sys.modules["siprod_emit_c"] = emit
EMIT_SPEC.loader.exec_module(emit)


class CEmitterTests(unittest.TestCase):
    def parse_temp(self, text: str):
        with tempfile.NamedTemporaryFile("w", suffix=".dtran", delete=False) as handle:
            path = Path(handle.name)
            handle.write(text)
        try:
            return siprod.parse_dtran(path)
        finally:
            path.unlink()

    def test_wtc_and_utc_emit_pending_effective_address_operations(self):
        ir = self.parse_temp(
            "\n".join(
                [
                    " WTCIND:,NAME,DTRAN",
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

        source = emit.CEmitter(ir).emit_source()

        self.assertIn("b6_wtc_ptr(cpu, &L_1);", source)
        self.assertIn("b6_utc_ptr(cpu, &regim[0]);", source)
        self.assertIn("b6_atx_word(cpu, NULL);", source)

    def test_x_minus_a_distinguishes_reverse_subtract_from_unary_minus(self):
        ir = siprod.DtranIR(
            module="SUB",
            source="SUB.deftn",
            lines=[
                siprod.ParsedLine(1, " SUB:,NAME,DTRAN", label="SUB", opcode="NAME", operand="DTRAN"),
                siprod.ParsedLine(2, " *0001B:,X-A,*0020B", label="*0001B", opcode="X-A", operand="*0020B"),
                siprod.ParsedLine(3, " ,X-A,", opcode="X-A", operand=""),
            ],
            bss=[{"label": "*0020B", "size": 1, "line": 4}],
        )

        source = emit.CEmitter(ir).emit_source()

        self.assertIn("b6_x_minus_a_word(cpu", source)
        self.assertIn("b6_x_minus_a_unary(cpu);", source)

    def test_colon_prefixed_index_is_treated_as_modifier_register(self):
        ir = siprod.DtranIR(
            module="COLON",
            source="COLON.deftn",
            lines=[
                siprod.ParsedLine(1, " COLON:,NAME,DTRAN", label="COLON", opcode="NAME", operand="DTRAN"),
                siprod.ParsedLine(2, " :7,XTA,25", index=":7", opcode="XTA", operand="25"),
            ],
        )

        source = emit.CEmitter(ir).emit_source()

        self.assertIn("b6_xta_word(cpu, NULL);", source)

    def test_schema_harness_is_generated_with_runtime_header(self):
        ir = siprod.parse_dtran(siprod.module_dtran_path("SCHEMA"))
        emitter = emit.CEmitter(ir)

        header = emitter.emit_runtime_header()
        source = emitter.emit_source()
        harness = emitter.emit_harness()

        self.assertIn("typedef struct b6_cpu", header)
        self.assertIn("void siprod_schema", source)
        self.assertIn("int main(void)", harness)
        self.assertIn("siprod_schema(&cpu)", harness)
        self.assertIn("b6_trap", source)

    def test_runtime_accumulator_uses_ntr_mode_for_arithmetic(self):
        header = emit.CEmitter(siprod.DtranIR(module="ACC", source="ACC.dtran")).emit_runtime_header()

        self.assertIn("typedef union b6_acc", header)
        self.assertIn("int64_t i;", header)
        self.assertIn("double d;", header)
        self.assertIn("b6_acc acc;", header)
        self.assertIn("int ntr_mode;", header)
        self.assertIn("return cpu->ntr_mode & 1;", header)
        self.assertIn("cpu->ntr_mode = mode;", header)
        self.assertIn("if (b6_integer_mode(cpu))", header)
        self.assertIn("cpu->acc.d += b6_word_double(rhs);", header)
        self.assertIn("static inline b6_word b6_acc_word(const b6_cpu *cpu) {\n    return b6_w48(cpu->acc.i);\n}", header)
        self.assertIn("static inline int b6_acc_is_zero(const b6_cpu *cpu) {\n    return cpu->acc.i == 0;\n}", header)
        self.assertIn("static inline void b6_load_word_to_acc(b6_cpu *cpu, b6_word value) {\n    cpu->acc.i = b6_s48(value);\n}", header)

    def test_pildyk_uses_inferred_arguments_and_local_storage(self):
        ir = siprod.parse_dtran(siprod.preprocess_dtran(siprod.module_dtran_path("PILDYK")))
        emitter = emit.CEmitter(ir)

        header = emitter.emit_header()
        source = emitter.emit_source()
        harness = emitter.emit_harness()

        self.assertIn("void siprod_pildyk(b6_cpu *cpu, b6_word *ARG_1_ptr", header)
        self.assertIn("b6_word *ARG_5_ptr", header)
        self.assertIn("static B6_UNUSED b6_word L_2;", source)
        self.assertIn("static B6_UNUSED b6_word C_0031B = 6;", source)
        self.assertIn("b6_wtc_ptr(cpu, ARG_2_ptr);", source)
        self.assertIn("b6_xta_word(cpu, NULL);", source)
        self.assertIn("b6_atx_word(cpu, &L_2);", source)
        self.assertIn(
            "void siprod_rsymb(b6_cpu *cpu, b6_word *ARG_1_ptr, b6_word *ARG_2_ptr, b6_word *ARG_3_ptr, b6_word *ARG_4_ptr);",
            header,
        )
        self.assertIn(
            "B6_WEAK void siprod_rsymb(b6_cpu *cpu, b6_word *ARG_1_ptr, b6_word *ARG_2_ptr, b6_word *ARG_3_ptr, b6_word *ARG_4_ptr)",
            source,
        )
        self.assertIn("siprod_rsymb(cpu, ARG_5_ptr, &C_0031B, ARG_1_ptr, &L_2);", source)
        self.assertNotIn("b6_stx", source)
        self.assertNotIn("cpu->m[14] = (int64_t)(intptr_t)&L_2", source)
        self.assertNotIn("b6_vjm_stub(cpu, \"PILDYK\", \"RSYMB\");\n    /* ,NTR,3 */", source)
        self.assertNotIn("ADDR_ARG", source)
        self.assertNotIn("mem_words", source)
        self.assertIn("b6_word ARG_1 = 0;", harness)
        self.assertIn("siprod_pildyk(&cpu, &ARG_1", harness)


if __name__ == "__main__":
    unittest.main()

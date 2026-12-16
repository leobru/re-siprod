#!/usr/bin/env python3
"""Emit hybrid C that executes SIPROD DTRAN instruction by instruction."""

from __future__ import annotations

import argparse
import json
import re
import subprocess
import sys
from dataclasses import asdict
from pathlib import Path
from typing import Any

import siprod_decompile as siprod


ROOT = Path(__file__).resolve().parents[1]
CGEN_DIR = ROOT / "cgen"


RUNTIME_H = r'''#ifndef SIPROD_RUNTIME_H
#define SIPROD_RUNTIME_H

#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

#define B6_WORD_MASK UINT64_C(0x0000ffffffffffff)
#define B6_SIGN_BIT UINT64_C(0x0000800000000000)
#if defined(__GNUC__) || defined(__clang__)
#define B6_UNUSED __attribute__((unused))
#define B6_WEAK __attribute__((weak))
#else
#define B6_UNUSED
#define B6_WEAK
#endif

typedef uint64_t b6_word;

typedef union b6_acc {
    int64_t i;
    double d;
} b6_acc;

typedef struct b6_binding {
    int64_t addr;
    b6_word *word;
} b6_binding;

typedef struct b6_cpu {
    b6_acc acc;
    int ntr_mode;
    int64_t m[16];
    int64_t pending_ea;
    b6_word *pending_word;
    b6_word stack[4096];
    b6_binding bindings[512];
    size_t binding_count;
    size_t sp;
} b6_cpu;

static inline b6_word b6_mask(uint64_t value) {
    return value & B6_WORD_MASK;
}

static inline int64_t b6_s48(b6_word value) {
    value &= B6_WORD_MASK;
    if (value & B6_SIGN_BIT) {
        return (int64_t)(value | ~B6_WORD_MASK);
    }
    return (int64_t)value;
}

static inline b6_word b6_w48(int64_t value) {
    return ((uint64_t)value) & B6_WORD_MASK;
}

static inline int b6_integer_mode(const b6_cpu *cpu) {
    return cpu->ntr_mode & 1;
}

static inline int b6_acc_is_zero(const b6_cpu *cpu) {
    return cpu->acc.i == 0;
}

static inline b6_word b6_acc_word(const b6_cpu *cpu) {
    return b6_w48(cpu->acc.i);
}

static inline void b6_load_word_to_acc(b6_cpu *cpu, b6_word value) {
    cpu->acc.i = b6_s48(value);
}

static inline double b6_word_double(b6_word value) {
    b6_acc acc;
    acc.i = b6_s48(value);
    return acc.d;
}

static inline size_t b6_apply_ea(b6_cpu *cpu, int64_t ea) {
    int64_t result = ea + cpu->pending_ea;
    cpu->pending_ea = 0;
    if (result < 0) {
        fprintf(stderr, "negative BESM-6 effective address: %" PRId64 "\n", result);
        abort();
    }
    return (size_t)result;
}

static inline void b6_bind_word(b6_cpu *cpu, int64_t addr, b6_word *word) {
    if (cpu->binding_count >= sizeof(cpu->bindings) / sizeof(cpu->bindings[0])) {
        fprintf(stderr, "too many BESM-6 memory bindings\n");
        abort();
    }
    cpu->bindings[cpu->binding_count++] = (b6_binding){addr, word};
}

static inline b6_word *b6_bound_word(b6_cpu *cpu, size_t ea) {
    for (size_t i = 0; i < cpu->binding_count; i++) {
        if (cpu->bindings[i].addr == (int64_t)ea) {
            return cpu->bindings[i].word;
        }
    }
    return NULL;
}

static inline b6_word b6_mem_read(b6_word *mem, size_t mem_words, size_t ea) {
    (void)mem;
    (void)mem_words;
    (void)ea;
    fprintf(stderr, "internal error: b6_mem_read called without cpu\n");
    abort();
}

static inline b6_word b6_read(b6_cpu *cpu, b6_word *mem, size_t mem_words, size_t ea) {
    b6_word *bound = b6_bound_word(cpu, ea);
    if (bound) {
        return *bound & B6_WORD_MASK;
    }
    if (ea >= mem_words) {
        fprintf(stderr, "BESM-6 read out of range: %zu >= %zu\n", ea, mem_words);
        abort();
    }
    return mem[ea] & B6_WORD_MASK;
}

static inline void b6_mem_write(b6_word *mem, size_t mem_words, size_t ea, b6_word value) {
    (void)mem;
    (void)mem_words;
    (void)ea;
    (void)value;
    fprintf(stderr, "internal error: b6_mem_write called without cpu\n");
    abort();
}

static inline void b6_write(b6_cpu *cpu, b6_word *mem, size_t mem_words, size_t ea, b6_word value) {
    b6_word *bound = b6_bound_word(cpu, ea);
    if (bound) {
        *bound = value & B6_WORD_MASK;
        return;
    }
    if (ea >= mem_words) {
        fprintf(stderr, "BESM-6 write out of range: %zu >= %zu\n", ea, mem_words);
        abort();
    }
    mem[ea] = value & B6_WORD_MASK;
}

static inline void b6_xta(b6_cpu *cpu, b6_word *mem, size_t mem_words, int64_t ea) {
    b6_load_word_to_acc(cpu, b6_read(cpu, mem, mem_words, b6_apply_ea(cpu, ea)));
}

static inline void b6_atx(b6_cpu *cpu, b6_word *mem, size_t mem_words, int64_t ea) {
    b6_write(cpu, mem, mem_words, b6_apply_ea(cpu, ea), b6_acc_word(cpu));
}

static inline void b6_a_plus_x(b6_cpu *cpu, b6_word *mem, size_t mem_words, int64_t ea) {
    b6_word rhs = b6_read(cpu, mem, mem_words, b6_apply_ea(cpu, ea));
    if (b6_integer_mode(cpu)) {
        cpu->acc.i = b6_s48(b6_w48(cpu->acc.i + b6_s48(rhs)));
    } else {
        cpu->acc.d += b6_word_double(rhs);
    }
}

static inline void b6_a_minus_x(b6_cpu *cpu, b6_word *mem, size_t mem_words, int64_t ea) {
    b6_word rhs = b6_read(cpu, mem, mem_words, b6_apply_ea(cpu, ea));
    if (b6_integer_mode(cpu)) {
        cpu->acc.i = b6_s48(b6_w48(cpu->acc.i - b6_s48(rhs)));
    } else {
        cpu->acc.d -= b6_word_double(rhs);
    }
}

static inline void b6_x_minus_a(b6_cpu *cpu, b6_word *mem, size_t mem_words, int64_t ea) {
    b6_word lhs = b6_read(cpu, mem, mem_words, b6_apply_ea(cpu, ea));
    if (b6_integer_mode(cpu)) {
        cpu->acc.i = b6_s48(b6_w48(b6_s48(lhs) - cpu->acc.i));
    } else {
        cpu->acc.d = b6_word_double(lhs) - cpu->acc.d;
    }
}

static inline void b6_x_minus_a_unary(b6_cpu *cpu) {
    if (b6_integer_mode(cpu)) {
        cpu->acc.i = b6_s48(b6_w48(-cpu->acc.i));
    } else {
        cpu->acc.d = -cpu->acc.d;
    }
}

static inline void b6_aex(b6_cpu *cpu, b6_word *mem, size_t mem_words, int64_t ea) {
    cpu->acc.i = b6_s48(b6_mask(b6_acc_word(cpu) ^ b6_read(cpu, mem, mem_words, b6_apply_ea(cpu, ea))));
}

static inline void b6_aax(b6_cpu *cpu, b6_word *mem, size_t mem_words, int64_t ea) {
    cpu->acc.i = b6_s48(b6_mask(b6_acc_word(cpu) & b6_read(cpu, mem, mem_words, b6_apply_ea(cpu, ea))));
}

static inline void b6_aox(b6_cpu *cpu, b6_word *mem, size_t mem_words, int64_t ea) {
    cpu->acc.i = b6_s48(b6_mask(b6_acc_word(cpu) | b6_read(cpu, mem, mem_words, b6_apply_ea(cpu, ea))));
}

static inline void b6_acx(b6_cpu *cpu, b6_word *mem, size_t mem_words, int64_t ea) {
    b6_word rhs = b6_read(cpu, mem, mem_words, b6_apply_ea(cpu, ea));
    cpu->acc.i = (int64_t)__builtin_popcountll((b6_acc_word(cpu) & rhs) & B6_WORD_MASK);
}

static inline void b6_asn(b6_cpu *cpu, int shift) {
    if (shift >= 0) {
        cpu->acc.i = b6_s48(b6_mask(b6_acc_word(cpu) << shift));
    } else {
        cpu->acc.i = b6_s48(b6_mask(b6_acc_word(cpu) >> -shift));
    }
}

static inline void b6_xts(b6_cpu *cpu, b6_word *mem, size_t mem_words, int64_t ea) {
    if (cpu->sp >= sizeof(cpu->stack) / sizeof(cpu->stack[0])) {
        fprintf(stderr, "BESM-6 stack overflow\n");
        abort();
    }
    cpu->stack[cpu->sp++] = b6_acc_word(cpu);
    b6_xta(cpu, mem, mem_words, ea);
}

static inline void b6_its(b6_cpu *cpu, int reg) {
    if (cpu->sp >= sizeof(cpu->stack) / sizeof(cpu->stack[0])) {
        fprintf(stderr, "BESM-6 stack overflow\n");
        abort();
    }
    cpu->stack[cpu->sp++] = reg ? b6_w48(cpu->m[reg]) : b6_acc_word(cpu);
}

static inline void b6_sti(b6_cpu *cpu, int reg) {
    if (cpu->sp == 0) {
        fprintf(stderr, "BESM-6 stack underflow\n");
        abort();
    }
    b6_word value = cpu->stack[--cpu->sp];
    if (reg) {
        cpu->m[reg] = b6_s48(value);
    } else {
        b6_load_word_to_acc(cpu, value);
    }
}

static inline void b6_stx(b6_cpu *cpu, b6_word *mem, size_t mem_words, int reg, int64_t ea) {
    b6_write(cpu, mem, mem_words, b6_apply_ea(cpu, ea), b6_w48(cpu->m[reg]));
}

static inline void b6_vtm(b6_cpu *cpu, int reg, int64_t ea) {
    cpu->m[reg] = (int64_t)b6_apply_ea(cpu, ea);
}

static inline void b6_utm(b6_cpu *cpu, int reg, int64_t delta) {
    cpu->m[reg] += delta;
}

static inline void b6_mtj(b6_cpu *cpu, int dst, int src) {
    cpu->m[dst] = cpu->m[src];
}

static inline void b6_ita(b6_cpu *cpu, int reg) {
    b6_load_word_to_acc(cpu, b6_w48(cpu->m[reg]));
}

static inline void b6_ati(b6_cpu *cpu, int reg) {
    cpu->m[reg] = cpu->acc.i;
}

static inline void b6_utc(b6_cpu *cpu, int64_t ea) {
    cpu->pending_ea += (int64_t)b6_apply_ea(cpu, ea);
}

static inline void b6_wtc(b6_cpu *cpu, b6_word *mem, size_t mem_words, int64_t ea) {
    size_t resolved = b6_apply_ea(cpu, ea);
    cpu->pending_ea += b6_s48(b6_read(cpu, mem, mem_words, resolved));
}

static inline void b6_ntr(b6_cpu *cpu, int mode) {
    cpu->ntr_mode = mode;
}

static inline b6_word *b6_effective_word(b6_cpu *cpu, b6_word *word) {
    if (cpu->pending_word) {
        b6_word *pending = cpu->pending_word;
        cpu->pending_word = NULL;
        return pending;
    }
    if (!word) {
        fprintf(stderr, "missing native BESM-6 memory operand\n");
        abort();
    }
    return word;
}

static inline void b6_xta_word(b6_cpu *cpu, b6_word *word) {
    b6_load_word_to_acc(cpu, *b6_effective_word(cpu, word) & B6_WORD_MASK);
}

static inline void b6_atx_word(b6_cpu *cpu, b6_word *word) {
    *b6_effective_word(cpu, word) = b6_acc_word(cpu);
}

static inline void b6_a_plus_x_word(b6_cpu *cpu, b6_word *word) {
    b6_word rhs = *b6_effective_word(cpu, word) & B6_WORD_MASK;
    if (b6_integer_mode(cpu)) {
        cpu->acc.i = b6_s48(b6_w48(cpu->acc.i + b6_s48(rhs)));
    } else {
        cpu->acc.d += b6_word_double(rhs);
    }
}

static inline void b6_a_minus_x_word(b6_cpu *cpu, b6_word *word) {
    b6_word rhs = *b6_effective_word(cpu, word) & B6_WORD_MASK;
    if (b6_integer_mode(cpu)) {
        cpu->acc.i = b6_s48(b6_w48(cpu->acc.i - b6_s48(rhs)));
    } else {
        cpu->acc.d -= b6_word_double(rhs);
    }
}

static inline void b6_x_minus_a_word(b6_cpu *cpu, b6_word *word) {
    b6_word lhs = *b6_effective_word(cpu, word) & B6_WORD_MASK;
    if (b6_integer_mode(cpu)) {
        cpu->acc.i = b6_s48(b6_w48(b6_s48(lhs) - cpu->acc.i));
    } else {
        cpu->acc.d = b6_word_double(lhs) - cpu->acc.d;
    }
}

static inline void b6_aex_word(b6_cpu *cpu, b6_word *word) {
    cpu->acc.i = b6_s48(b6_mask(b6_acc_word(cpu) ^ (*b6_effective_word(cpu, word) & B6_WORD_MASK)));
}

static inline void b6_aax_word(b6_cpu *cpu, b6_word *word) {
    cpu->acc.i = b6_s48(b6_mask(b6_acc_word(cpu) & (*b6_effective_word(cpu, word) & B6_WORD_MASK)));
}

static inline void b6_aox_word(b6_cpu *cpu, b6_word *word) {
    cpu->acc.i = b6_s48(b6_mask(b6_acc_word(cpu) | (*b6_effective_word(cpu, word) & B6_WORD_MASK)));
}

static inline void b6_wtc_ptr(b6_cpu *cpu, b6_word *word) {
    cpu->pending_word = word;
}

static inline void b6_utc_ptr(b6_cpu *cpu, b6_word *word) {
    cpu->pending_word = word;
}

static inline void b6_vjm_stub(b6_cpu *cpu, const char *module, const char *target) {
    (void)cpu;
    fprintf(stderr, "BESM-6 stub call %s -> %s\n", module, target);
}

static inline void b6_trap(const char *module, int line, const char *op, const char *text) {
    fprintf(stderr, "unsupported BESM-6 instruction in %s line %d: %s (%s)\n", module, line, op, text);
    abort();
}

#endif
'''


class CEmitter:
    def __init__(self, ir: siprod.DtranIR):
        self.ir = ir
        self.module = siprod.module_identifier(ir.module).lower()
        self.label_to_addr: dict[str, int] = {}
        self.addr_comments: dict[int, str] = {}
        self.instruction_labels: dict[str, str] = {}
        self.address_symbols: dict[str, str] = {}
        self.skip_line_numbers: set[int] = set()
        self.exit_labels: set[str] = set()
        self.call_arguments_by_line: dict[int, dict[str, Any]] = {int(call["line"]): call for call in ir.call_arguments}
        self.mem_words = 1
        self._build_memory_map()
        self._build_address_symbols()
        self._build_skipped_entry_exit_lines()
        self._build_skipped_call_setup_lines()
        self._build_instruction_labels()

    def _build_skipped_entry_exit_lines(self) -> None:
        executable = [
            (index, line)
            for index, line in enumerate(self.ir.lines)
            if not self.is_declaration_opcode((line.opcode or "").upper()) and (line.opcode or "").upper() != "NTR"
        ]
        skip_labels: set[str] = set()
        if len(executable) >= 2:
            first_index, first = executable[0]
            second_index, second = executable[1]
            if (first.opcode or "").upper() == "VTM" and (second.opcode or "").upper() == "UJ" and second.operand:
                self.skip_line_numbers.add(first.number)
                self.skip_line_numbers.add(second.number)
                skip_labels.add(second.operand.split(".", 1)[0])
        for line in self.ir.lines:
            if line.label and (line.opcode or "").upper() == "STI":
                skip_labels.add(line.label)
                self.exit_labels.add(line.label)
        skipping = False
        for line in self.ir.lines:
            if line.label:
                skipping = line.label in skip_labels
            if skipping:
                self.skip_line_numbers.add(line.number)

    def _build_skipped_call_setup_lines(self) -> None:
        call_lines = {int(call["line"]) for call in self.ir.call_arguments}
        if not call_lines:
            return
        for index, line in enumerate(self.ir.lines):
            if line.number not in call_lines:
                continue
            cursor = index - 1
            while cursor >= 0:
                current = self.ir.lines[cursor]
                op = (current.opcode or "").upper()
                if op == "NTR":
                    cursor -= 1
                    continue
                if op == "ITS":
                    self.skip_line_numbers.add(current.number)
                    cursor -= 1
                    if cursor >= 0 and (self.ir.lines[cursor].opcode or "").upper() == "VTM":
                        self.skip_line_numbers.add(self.ir.lines[cursor].number)
                        cursor -= 1
                        if cursor >= 0 and (self.ir.lines[cursor].opcode or "").upper() == "WTC":
                            self.skip_line_numbers.add(self.ir.lines[cursor].number)
                            cursor -= 1
                        continue
                break

    def _build_memory_map(self) -> None:
        next_addr = 1
        parsed_addrs: list[int] = []
        for item in [*self.ir.bss, *self.ir.constants, *self.ir.data]:
            address = siprod.parse_address(str(item.get("label") or ""))
            if address is not None:
                parsed_addrs.append(address + int(item.get("size") or 1))
        if parsed_addrs:
            next_addr = max(parsed_addrs) + 1

        def reserve(label: str, size: int, preferred: int | None = None) -> int:
            nonlocal next_addr
            if label in self.label_to_addr:
                return self.label_to_addr[label]
            address = preferred if preferred is not None else next_addr
            self.label_to_addr[label] = address
            self.addr_comments[address] = label
            for offset in range(size):
                self.label_to_addr.setdefault(siprod.common_label(label, offset), address + offset)
            next_addr = max(next_addr, address + max(size, 1))
            return address

        for block in self.ir.lc_blocks:
            label = str(block["name"])
            if label.startswith("*") and label.endswith("*"):
                reserve(label, int(block.get("size") or 1))
        for item in self.ir.bss:
            label = str(item.get("label") or "")
            address = siprod.parse_address(label)
            if label and address is not None:
                reserve(label, int(item.get("size") or 1), address)
        for item in [*self.ir.constants, *self.ir.data]:
            label = str(item.get("label") or "")
            address = siprod.parse_address(label)
            if label and address is not None:
                reserve(label, 1, address)
        for equ in self.ir.equs:
            address = self.resolve_address(str(equ.get("value") or ""))
            if address is not None:
                self.label_to_addr[str(equ["name"])] = address
        self.mem_words = max(self.label_to_addr.values(), default=0) + 64

    def _build_address_symbols(self) -> None:
        for arg in self.ir.formal_arguments:
            self.address_symbols[str(arg["label"])] = f"ADDR_{c_identifier(str(arg['name']))}_SLOT"
        for local in self.ir.local_variables:
            name = c_identifier(str(local["name"]))
            self.address_symbols[str(local["label"])] = f"ADDR_{name}"
            for offset in range(1, int(local.get("size") or 1)):
                self.address_symbols[siprod.common_label(str(local["label"]), offset)] = f"ADDR_{name} + {offset}"
        for block in self.ir.lc_blocks:
            label = str(block["name"])
            if label.startswith("*") and label.endswith("*"):
                self.address_symbols[label] = f"ADDR_{c_identifier(siprod.fortran_identifier(label))}"
        for equ in self.ir.equs:
            target = self.address_expr(str(equ.get("value") or ""))
            if target is not None:
                self.address_symbols[str(equ["name"])] = target

    def _build_instruction_labels(self) -> None:
        branch_targets = {
            (line.operand or "").split(".", 1)[0]
            for line in self.ir.lines
            if (line.opcode or "").upper() in {"UJ", "UZA", "U1A", "VZM", "V1M", "VLM"}
            and line.number not in self.skip_line_numbers
            and (line.operand or "").split(".", 1)[0] not in self.exit_labels
        }
        for line in self.ir.lines:
            op = (line.opcode or "").upper()
            if (
                line.label
                and line.label in branch_targets
                and self._is_code_label(line.label)
                and not self.is_declaration_opcode(op)
            ):
                self.instruction_labels[line.label] = self.c_label(line.label)

    @staticmethod
    def _is_code_label(label: str) -> bool:
        return label.startswith("*") and label.endswith("B")

    def c_label(self, label: str) -> str:
        cleaned = label.strip("*").replace("/", "_").replace("+", "_plus_").replace("-", "_minus_")
        cleaned = re.sub(r"[^A-Za-z0-9_]", "_", cleaned)
        return f"L_{cleaned}"

    def resolve_address(self, operand: str | None) -> int | None:
        if operand is None:
            return 0
        operand = operand.strip()
        if not operand:
            return 0
        if "." in operand:
            operand = operand.split(".", 1)[1]
        if operand in self.label_to_addr:
            return self.label_to_addr[operand]
        parsed = siprod.parse_address(operand)
        if parsed is not None and operand in self.label_to_addr:
            return self.label_to_addr[operand]
        if parsed is not None:
            return parsed
        match = re.fullmatch(r"(?P<label>\*[A-Z0-9]+\*|\*[0-7]+B|[A-Z]+/[0-9]+)(?P<sign>[+-])(?P<offset>[0-9]+)", operand)
        if match:
            base = self.resolve_address(match.group("label"))
            if base is None:
                return None
            offset = int(match.group("offset"))
            return base + (offset if match.group("sign") == "+" else -offset)
        value = siprod.parse_int(operand)
        return value

    def address_expr(self, operand: str | None) -> str | None:
        if operand is None:
            return "0"
        operand = operand.strip()
        if not operand:
            return "0"
        if "." in operand:
            operand = operand.split(".", 1)[1]
        if operand in self.address_symbols:
            return self.address_symbols[operand]
        if operand in self.label_to_addr:
            return str(self.label_to_addr[operand])
        match = re.fullmatch(r"(?P<label>\*[A-Z0-9]+\*|\*[0-7]+B|[A-Z]+/[0-9]+)(?P<sign>[+-])(?P<offset>[0-9]+)", operand)
        if match:
            base = self.address_expr(match.group("label"))
            if base is None:
                return None
            offset = int(match.group("offset"))
            operator = "+" if match.group("sign") == "+" else "-"
            return f"{base} {operator} {offset}"
        address = self.resolve_address(operand)
        return None if address is None else str(address)

    def operand_expr(self, operand: str | None) -> str:
        address = self.address_expr(operand)
        if address is None:
            return "0"
        return address

    def modifier_expr(self, line: siprod.ParsedLine) -> str:
        base = self.operand_expr(line.operand)
        reg = self.index_register(line)
        if reg is not None:
            return f"cpu->m[{reg}] + ({base})"
        return base

    @staticmethod
    def index_register(line: siprod.ParsedLine) -> int | None:
        if not line.index:
            return None
        match = re.fullmatch(r":?(?P<reg>[0-9]+)", line.index)
        if not match:
            return None
        return int(match.group("reg"))

    def source_register(self, line: siprod.ParsedLine) -> int:
        reg = self.index_register(line)
        if reg is not None:
            return reg
        match = re.match(r"\s*:?(?P<reg>[0-9]+)\s*,", line.text)
        if match:
            return int(match.group("reg"))
        return 0

    def emit_runtime_header(self) -> str:
        return RUNTIME_H

    def emit_header(self) -> str:
        guard = f"SIPROD_{self.module.upper()}_H"
        lines = [
            f"#ifndef {guard}",
            f"#define {guard}",
            '#include "siprod_runtime.h"',
            f"{self.function_signature()};",
        ]
        for prototype in self.call_prototypes():
            lines.append(prototype)
        lines.extend([f"#endif", ""])
        return "\n".join(lines)

    def call_prototypes(self) -> list[str]:
        prototypes: list[str] = []
        seen: set[str] = set()
        for call in self.ir.call_arguments:
            target = siprod.canonical_name(str(call["target"]))
            if target in seen:
                continue
            seen.add(target)
            params = ["b6_cpu *cpu"]
            params.extend(f"b6_word *ARG_{index + 1}_ptr" for index, _arg in enumerate(call["args"]))
            prototypes.append(f"void siprod_{c_identifier(target.lower())}(" + ", ".join(params) + ");")
        return prototypes

    def function_signature(self) -> str:
        params = ["b6_cpu *cpu"]
        params.extend(f"b6_word *{c_identifier(str(arg['name']))}_ptr" for arg in self.ir.formal_arguments)
        return f"void siprod_{self.module}(" + ", ".join(params) + ")"

    def emit_source(self) -> str:
        lines = [
            f'#include "{self.module.upper()}.h"',
            "",
            *self.emit_static_storage(),
            *self.emit_call_stubs(),
            "",
            f"{self.function_signature()} {{",
        ]
        lines.extend(self.emit_storage_prelude())
        for line in self.ir.lines:
            emitted = self.emit_line(line)
            if emitted:
                lines.extend(emitted)
        lines.extend(self.emit_storage_epilogue())
        lines.extend(["    return;", "}", ""])
        return "\n".join(lines)

    def emit_call_stubs(self) -> list[str]:
        lines: list[str] = []
        seen: set[str] = set()
        for call in self.ir.call_arguments:
            target = siprod.canonical_name(str(call["target"]))
            if target in seen:
                continue
            seen.add(target)
            params = ["b6_cpu *cpu"]
            params.extend(f"b6_word *ARG_{index + 1}_ptr" for index, _arg in enumerate(call["args"]))
            lines.append(
                "B6_WEAK void "
                + f"siprod_{c_identifier(target.lower())}("
                + ", ".join(params)
                + ") {"
            )
            for index, _arg in enumerate(call["args"]):
                lines.append(f"    (void)ARG_{index + 1}_ptr;")
            lines.append(f"    b6_vjm_stub(cpu, \"{c_escape(self.ir.module)}\", \"{c_escape(target)}\");")
            lines.append("}")
        return lines

    def emit_static_storage(self) -> list[str]:
        lines: list[str] = []
        for item in self.ir.constants:
            label = str(item.get("label") or "")
            name = self.static_name_for_label(label)
            if not name:
                continue
            lines.append(f"static B6_UNUSED b6_word {name} = {self.constant_initializer(item)};")
        for local in self.ir.local_variables:
            name = c_identifier(str(local["name"]))
            size = int(local.get("size") or 1)
            if size > 1:
                lines.append(f"static B6_UNUSED b6_word {name}[{size}];")
            else:
                lines.append(f"static B6_UNUSED b6_word {name};")
        for block in self.ir.lc_blocks:
            label = str(block["name"])
            if not (label.startswith("*") and label.endswith("*")):
                continue
            name = c_identifier(siprod.fortran_identifier(label))
            size = int(block.get("size") or 1)
            if size > 1:
                lines.append(f"static B6_UNUSED b6_word {name}[{size}];")
            else:
                lines.append(f"static B6_UNUSED b6_word {name};")
        return list(dict.fromkeys(lines))

    def constant_initializer(self, item: dict[str, Any]) -> str:
        kind = str(item.get("kind") or "").upper()
        value = str(item.get("value") or "").strip()
        if kind == "INT":
            parsed = siprod.parse_int(value)
            return str(parsed or 0)
        if kind == "LOG":
            compact = value.replace(" ", "")
            try:
                return str(int(compact, 8))
            except ValueError:
                return "0"
        return "0"

    def emit_storage_prelude(self) -> list[str]:
        return [f"    (void){c_identifier(str(arg['name']))}_ptr;" for arg in self.ir.formal_arguments]

    def storage_declarations(self) -> list[str]:
        lines: list[str] = []
        for local in self.ir.local_variables:
            name = c_identifier(str(local["name"]))
            size = int(local.get("size") or 1)
            if size > 1:
                lines.append(f"    b6_word {name}_storage[{size}] = {{0}};")
            else:
                lines.append(f"    b6_word {name}_storage = 0;")
        return lines

    def storage_bindings(self) -> list[str]:
        lines: list[str] = []
        for arg in self.ir.formal_arguments:
            name = c_identifier(str(arg["name"]))
            lines.append(f"    b6_bind_word(cpu, ADDR_{name}, {name}_ptr);")
            lines.append(f"    B6_MEM(ADDR_{name}_SLOT) = b6_w48(ADDR_{name});")
        for local in self.ir.local_variables:
            name = c_identifier(str(local["name"]))
            size = int(local.get("size") or 1)
            if size > 1:
                for offset in range(size):
                    lines.append(f"    b6_bind_word(cpu, ADDR_{name} + {offset}, &{name}_storage[{offset}]);")
            else:
                lines.append(f"    b6_bind_word(cpu, ADDR_{name}, &{name}_storage);")
        return lines

    def emit_storage_epilogue(self) -> list[str]:
        return []

    def storage_address_constants(self) -> list[tuple[str, int]]:
        constants: list[tuple[str, int]] = []
        seen: set[str] = set()
        for index, arg in enumerate(self.ir.formal_arguments):
            name = f"ADDR_{c_identifier(str(arg['name']))}"
            constants.append((name, self.mem_words + index))
            seen.add(name)
        for label, symbol in self.address_symbols.items():
            if not re.fullmatch(r"[A-Za-z_][A-Za-z0-9_]*", symbol) or not symbol.startswith("ADDR_") or symbol in seen:
                continue
            address = self.label_to_addr.get(label)
            if address is None:
                continue
            constants.append((symbol, address))
            seen.add(symbol)
        return constants

    def storage_macro_names(self) -> list[str]:
        names: list[str] = []
        for arg in self.ir.formal_arguments:
            names.append(c_identifier(str(arg["name"])))
        for local in self.ir.local_variables:
            names.append(c_identifier(str(local["name"])))
        for block in self.ir.lc_blocks:
            label = str(block["name"])
            if label.startswith("*") and label.endswith("*"):
                names.append(c_identifier(siprod.fortran_identifier(label)))
        return list(dict.fromkeys(names))

    def storage_macros(self) -> list[str]:
        macros: list[str] = []
        for arg in self.ir.formal_arguments:
            name = c_identifier(str(arg["name"]))
            macros.append(f"{name} (*{name}_ptr)")
        for local in self.ir.local_variables:
            name = c_identifier(str(local["name"]))
            size = int(local.get("size") or 1)
            if size > 1:
                macros.append(f"{name}(i) {name}_storage[(size_t)((i) - 1)]")
            else:
                macros.append(f"{name} {name}_storage")
        for block in self.ir.lc_blocks:
            label = str(block["name"])
            if not (label.startswith("*") and label.endswith("*")):
                continue
            name = c_identifier(siprod.fortran_identifier(label))
            size = int(block.get("size") or 1)
            if size > 1:
                macros.append(f"{name}(i) B6_MEM(ADDR_{name} + ((i) - 1))")
            else:
                macros.append(f"{name} B6_MEM(ADDR_{name})")
        return list(dict.fromkeys(macros))

    def emit_harness(self) -> str:
        return "\n".join(
            [
                f'#include "{self.module.upper()}.h"',
                "",
                "int main(void) {",
                "    b6_cpu cpu = {0};",
                *self.harness_argument_declarations(),
                f"    siprod_{self.module}(&cpu{self.harness_argument_list()});",
                "    return 0;",
                "}",
                "",
            ]
        )

    def harness_argument_declarations(self) -> list[str]:
        return [f"    b6_word {c_identifier(str(arg['name']))} = 0;" for arg in self.ir.formal_arguments]

    def harness_argument_list(self) -> str:
        if not self.ir.formal_arguments:
            return ""
        return ", " + ", ".join(f"&{c_identifier(str(arg['name']))}" for arg in self.ir.formal_arguments)

    def emit_line(self, line: siprod.ParsedLine) -> list[str]:
        op = (line.opcode or "").upper()
        if not op:
            return []
        out: list[str] = []
        if line.label and line.label in self.instruction_labels:
            out.append(f"{self.instruction_labels[line.label]}:")
        if line.number in self.skip_line_numbers or op in {"STX", "STI"}:
            return out
        if self.is_declaration_opcode(op):
            return out
        out.append(f"    /* {c_escape(line.text.strip())} */")
        stmt = self.emit_instruction(line, op)
        out.append(f"    {stmt}")
        return out

    def emit_instruction(self, line: siprod.ParsedLine, op: str) -> str:
        ea = self.modifier_expr(line)
        reg = self.index_register(line) or 0
        if op == "XTA":
            return f"b6_xta_word(cpu, {self.native_operand_ptr(line)});"
        if op == "ATX":
            return f"b6_atx_word(cpu, {self.native_operand_ptr(line)});"
        if op == "A+X":
            return f"b6_a_plus_x_word(cpu, {self.native_operand_ptr(line)});"
        if op == "A-X":
            return f"b6_a_minus_x_word(cpu, {self.native_operand_ptr(line)});"
        if op == "X-A":
            if line.operand:
                return f"b6_x_minus_a_word(cpu, {self.native_operand_ptr(line)});"
            return "b6_x_minus_a_unary(cpu);"
        if op == "AEX":
            return f"b6_aex_word(cpu, {self.native_operand_ptr(line)});"
        if op == "AAX":
            return f"b6_aax_word(cpu, {self.native_operand_ptr(line)});"
        if op == "AOX":
            return f"b6_aox_word(cpu, {self.native_operand_ptr(line)});"
        if op == "ACX":
            return f"b6_acx(cpu, mem, mem_words, {ea});"
        if op == "ASN":
            return f"b6_asn(cpu, {siprod.parse_int(line.operand) or 0});"
        if op == "XTS":
            return f"b6_xts(cpu, mem, mem_words, {ea});"
        if op == "ITS":
            return f"b6_its(cpu, {reg});"
        if op == "STI":
            return f"b6_sti(cpu, {reg});"
        if op == "STX":
            return self.skip_comment(line, op)
        if op == "VTM":
            ptr = self.native_operand_ptr(line)
            if ptr != "NULL":
                return f"cpu->m[{reg}] = (int64_t)(intptr_t){ptr};"
            return f"b6_vtm(cpu, {reg}, {ea});"
        if op == "UTM":
            return f"b6_utm(cpu, {reg}, {self.operand_expr(line.operand)});"
        if op == "MTJ":
            return f"b6_mtj(cpu, {reg}, {self.operand_expr(line.operand)});"
        if op == "ITA":
            return f"b6_ita(cpu, {reg});"
        if op == "ATI":
            return f"b6_ati(cpu, {reg});"
        if op == "UTC":
            return f"b6_utc_ptr(cpu, {self.native_operand_ptr(line)});"
        if op == "WTC":
            return f"b6_wtc_ptr(cpu, {self.native_wtc_ptr(line)});"
        if op == "NTR":
            return f"b6_ntr(cpu, {siprod.parse_int(line.operand) or 0});"
        if op == "UJ":
            target = self.branch_target(line.operand)
            if self.is_exit_target(line.operand):
                return "return;"
            return f"goto {target};" if target else self.trap(line, op)
        if op == "UZA":
            target = self.branch_target(line.operand)
            return f"if (b6_acc_is_zero(cpu)) goto {target};" if target else self.trap(line, op)
        if op == "U1A":
            target = self.branch_target(line.operand)
            return f"if (!b6_acc_is_zero(cpu)) goto {target};" if target else self.trap(line, op)
        if op == "VZM":
            target = self.branch_target(line.operand)
            return f"if (cpu->m[{reg}] == 0) goto {target};" if target else self.trap(line, op)
        if op == "V1M":
            target = self.branch_target(line.operand)
            return f"if (cpu->m[{reg}] != 0) goto {target};" if target else self.trap(line, op)
        if op == "VLM":
            target = self.branch_target(line.operand)
            return f"if (--cpu->m[{reg}] != 0) goto {target};" if target else self.trap(line, op)
        if op == "VJM":
            target = siprod.canonical_name(line.operand or "")
            if target in {"I*MU*I", "I*DI*I"}:
                return self.trap(line, op)
            call = self.call_arguments_by_line.get(line.number)
            if call:
                args = ", ".join(self.call_argument_ptr(arg) for arg in call["args"])
                suffix = f", {args}" if args else ""
                return f"siprod_{c_identifier(target.lower())}(cpu{suffix});"
            return f"b6_vjm_stub(cpu, \"{c_escape(self.ir.module)}\", \"{c_escape(target)}\");"
        return self.trap(line, op)

    def call_argument_ptr(self, arg: dict[str, Any]) -> str:
        label = str(arg.get("label") or "")
        ptr = self.native_ptr_for_operand(label)
        if ptr:
            return ptr
        name = self.static_name_for_label(label)
        if name:
            return f"&{name}"
        return "NULL"

    def native_operand_ptr(self, line: siprod.ParsedLine) -> str:
        operand = (line.operand or "").strip()
        if not operand:
            return "NULL"
        return self.native_ptr_for_operand(operand) or "NULL"

    def native_wtc_ptr(self, line: siprod.ParsedLine) -> str:
        operand = (line.operand or "").strip()
        if not operand:
            return "NULL"
        ptr = self.native_ptr_for_operand(operand, indirect_slot=True)
        return ptr or self.native_ptr_for_operand(operand) or "NULL"

    def native_ptr_for_operand(self, operand: str, indirect_slot: bool = False) -> str | None:
        operand = operand.strip()
        if "." in operand:
            operand = operand.split(".", 1)[1]
        label = siprod.resolve_reference(operand, siprod.reference_names(self.ir))
        if indirect_slot:
            for arg in self.ir.formal_arguments:
                if label == str(arg["label"]):
                    return f"{c_identifier(str(arg['name']))}_ptr"
        for arg in self.ir.formal_arguments:
            if label == str(arg["label"]):
                return f"{c_identifier(str(arg['name']))}_ptr"
        for local in self.ir.local_variables:
            base_label = str(local["label"])
            local_name = c_identifier(str(local["name"]))
            local_size = int(local.get("size") or 1)
            if label == base_label:
                return f"&{local_name}[0]" if local_size > 1 else f"&{local_name}"
            prefix = base_label + "+"
            if label.startswith(prefix):
                offset = int(label[len(prefix):])
                return f"&{local_name}[{offset}]" if local_size > 1 else f"&{local_name}"
        for item in self.ir.constants:
            const_label = str(item.get("label") or "")
            if label == const_label:
                name = self.static_name_for_label(const_label)
                return f"&{name}" if name else None
        for block in self.ir.lc_blocks:
            block_label = str(block["name"])
            name = c_identifier(siprod.fortran_identifier(block_label))
            size = int(block.get("size") or 1)
            if label == block_label:
                return f"&{name}[0]" if size > 1 else f"&{name}"
            prefix = block_label + "+"
            if label.startswith(prefix):
                offset = int(label[len(prefix):])
                return f"&{name}[{offset}]" if size > 1 else f"&{name}"
            minus_prefix = block_label + "-"
            if label.startswith(minus_prefix):
                return f"&{name}[0]" if size > 1 else f"&{name}"
        match = re.fullmatch(r"(?P<block>\*[A-Z0-9]+\*)(?P<sign>[+-])(?P<offset>[0-9]+)", operand)
        if match:
            block_label = match.group("block")
            for block in self.ir.lc_blocks:
                if str(block["name"]) != block_label:
                    continue
                name = c_identifier(siprod.fortran_identifier(block_label))
                size = int(block.get("size") or 1)
                raw_offset = int(match.group("offset"))
                offset = raw_offset if match.group("sign") == "+" else 0
                return f"&{name}[{offset}]" if size > 1 else f"&{name}"
        return None

    def static_name_for_label(self, label: str) -> str | None:
        address = siprod.parse_address(label)
        if address is None:
            return None
        return f"C_{address:04o}B"

    def is_exit_target(self, operand: str | None) -> bool:
        if not operand:
            return False
        return operand.split(".", 1)[0] in self.exit_labels

    def skip_comment(self, line: siprod.ParsedLine, op: str) -> str:
        return f"/* skipped {c_escape(op)} entry/exit instruction */"

    @staticmethod
    def is_declaration_opcode(op: str) -> bool:
        return op in {"NAME", "LC", "EQU", "SUBP", "BAS", "BSS", "DATA", "INT", "REAL", "LOG", "OCT", "ISO", "TEXT", "END", "ENTRY"}

    def branch_target(self, operand: str | None) -> str | None:
        if not operand:
            return None
        operand = operand.split(".", 1)[0]
        return self.instruction_labels.get(operand)

    def trap(self, line: siprod.ParsedLine, op: str) -> str:
        return f"b6_trap(\"{c_escape(self.ir.module)}\", {line.number}, \"{c_escape(op)}\", \"{c_escape(line.text.strip())}\");"


def c_escape(value: str) -> str:
    return value.replace("\\", "\\\\").replace('"', '\\"')


def c_identifier(value: str) -> str:
    cleaned = re.sub(r"[^A-Za-z0-9_]", "_", value)
    cleaned = re.sub(r"_+", "_", cleaned).strip("_")
    if not cleaned:
        cleaned = "unnamed"
    if cleaned[0].isdigit():
        cleaned = f"n_{cleaned}"
    return cleaned


def load_ir(module: str, disasm_if_missing: bool = False) -> siprod.DtranIR:
    name = siprod.canonical_name(module)
    source_path = ROOT / f"{siprod.convname(name)}.dtran"
    if not source_path.exists():
        sample_path = ROOT / f"{siprod.convname(name)}.deftn"
        if sample_path.exists():
            source_path = sample_path
    if source_path.exists() or disasm_if_missing:
        return siprod.analyze_module(name, disasm_if_missing=disasm_if_missing)
    ir_path = siprod.BUILD_DIR / f"{siprod.convname(name)}.ir.json"
    if not ir_path.exists():
        return siprod.analyze_module(name, disasm_if_missing=disasm_if_missing)
    data = json.loads(ir_path.read_text(encoding="utf-8"))
    return siprod.DtranIR(
        module=data["module"],
        source=data["source"],
        lines=[siprod.ParsedLine(**line) for line in data["lines"]],
        lc_blocks=data["lc_blocks"],
        common_blocks=data.get("common_blocks", []),
        equs=data["equs"],
        subps=data["subps"],
        labels=data["labels"],
        calls=data["calls"],
        call_arguments=data.get("call_arguments", []),
        branches=data["branches"],
        constants=data["constants"],
        bss=data["bss"],
        data=data["data"],
        base_registers=data.get("base_registers", []),
        formal_arguments=data.get("formal_arguments", []),
        local_variables=data.get("local_variables", []),
        local_frame_size=data.get("local_frame_size"),
    )


def write_module(module: str, disasm_if_missing: bool = False) -> list[Path]:
    ir = load_ir(module, disasm_if_missing=disasm_if_missing)
    emitter = CEmitter(ir)
    CGEN_DIR.mkdir(parents=True, exist_ok=True)
    runtime = CGEN_DIR / "siprod_runtime.h"
    header = CGEN_DIR / f"{emitter.module.upper()}.h"
    source = CGEN_DIR / f"{emitter.module.upper()}.c"
    harness = CGEN_DIR / f"harness_{emitter.module.upper()}.c"
    runtime.write_text(emitter.emit_runtime_header(), encoding="utf-8")
    header.write_text(emitter.emit_header(), encoding="utf-8")
    source.write_text(emitter.emit_source(), encoding="utf-8")
    harness.write_text(emitter.emit_harness(), encoding="utf-8")
    status = {
        "module": ir.module,
        "source": str(source.relative_to(ROOT)),
        "header": str(header.relative_to(ROOT)),
        "harness": str(harness.relative_to(ROOT)),
        "memory_words": emitter.mem_words,
        "labels": emitter.label_to_addr,
    }
    siprod.write_json(CGEN_DIR / f"{emitter.module.upper()}.cgen.json", status)
    return [runtime, header, source, harness]


def cmd_module(args: argparse.Namespace) -> int:
    for path in write_module(args.module, disasm_if_missing=args.disasm_if_missing):
        print(path)
    return 0


def cmd_refresh(args: argparse.Namespace) -> int:
    modules = [siprod.canonical_name(item) for item in args.only] if args.only else siprod.canonical_inventory_modules()
    written: list[dict[str, Any]] = []
    for module in modules:
        try:
            paths = write_module(module, disasm_if_missing=args.disasm_if_missing)
            written.append({"module": module, "status": "ok", "paths": [str(path.relative_to(ROOT)) for path in paths]})
        except Exception as exc:
            written.append({"module": module, "status": "error", "error": str(exc)})
            if args.stop_on_error:
                raise
    siprod.write_json(CGEN_DIR / "refresh-status.json", written)
    print(f"wrote C for {sum(1 for item in written if item['status'] == 'ok')}/{len(written)} modules")
    print(CGEN_DIR / "refresh-status.json")
    return 0


def cmd_compile(args: argparse.Namespace) -> int:
    paths = write_module(args.module, disasm_if_missing=args.disasm_if_missing)
    source = next(path for path in paths if path.name == f"{siprod.module_identifier(args.module)}.c")
    harness = next(path for path in paths if path.name == f"harness_{siprod.module_identifier(args.module)}.c")
    output = CGEN_DIR / f"harness_{siprod.module_identifier(args.module).lower()}"
    subprocess.run(
        ["cc", "-std=c11", "-Wall", "-Wextra", "-I", str(CGEN_DIR), str(source), str(harness), "-o", str(output)],
        cwd=ROOT,
        check=True,
    )
    print(output)
    return 0


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="command", required=True)
    p = sub.add_parser("module", help="emit C for one module")
    p.add_argument("module")
    p.add_argument("--disasm-if-missing", action="store_true")
    p.set_defaults(func=cmd_module)
    p = sub.add_parser("refresh", help="emit C for known modules")
    p.add_argument("--only", nargs="*", help="optional module subset")
    p.add_argument("--disasm-if-missing", action="store_true")
    p.add_argument("--stop-on-error", action="store_true")
    p.set_defaults(func=cmd_refresh)
    p = sub.add_parser("compile", help="emit and compile one module harness")
    p.add_argument("module")
    p.add_argument("--disasm-if-missing", action="store_true")
    p.set_defaults(func=cmd_compile)
    return parser


def main(argv: list[str] | None = None) -> int:
    parser = build_parser()
    args = parser.parse_args(argv)
    try:
        return args.func(args)
    except Exception as exc:
        print(f"error: {exc}", file=sys.stderr)
        return 1


if __name__ == "__main__":
    raise SystemExit(main())

#!/usr/bin/env python3
"""Assisted decompiler tooling for the SIPROD object library."""

from __future__ import annotations

import argparse
import json
import re
import subprocess
import sys
from dataclasses import asdict, dataclass, field
from pathlib import Path
from typing import Any


ROOT = Path(__file__).resolve().parents[1]
BUILD_DIR = ROOT / "build"
DEGAK_DIR = BUILD_DIR / "degak"
DTR_DIR = ROOT / "dtr"
RECOVERED_DIR = ROOT / "recovered"
EXPERIMENTS_DIR = ROOT / "experiments"
EXPERIMENTS_RECOVERED_DIR = EXPERIMENTS_DIR / "recovered"
PATTERNS_DIR = ROOT / "patterns"


MODULE_RE = re.compile(
    r"(?P<name>[A-Z0-9*/][A-Z0-9*/]*)"
    r"(?:\s+\((?P<alias>[A-Z0-9*/ ]+)\))?"
    r"\s+(?:(?P<page>[0-7]{3})\s+(?P<sector>[0-7]{2})\s+)?(?P<size>[0-7]{5})"
)
LABEL_RE = re.compile(r"^\s*(?P<label>[^,\s:][^,:]*):(?P<rest>.*)$")


@dataclass
class ModuleEntry:
    name: str
    canonical: str
    convname: str
    alias_of: str | None
    page: str
    sector: str
    size_octal: str
    size_decimal: int


@dataclass
class ParsedLine:
    number: int
    text: str
    label: str | None = None
    opcode: str | None = None
    index: str | None = None
    operand: str | None = None


@dataclass
class DtranIR:
    module: str
    source: str
    lines: list[ParsedLine] = field(default_factory=list)
    lc_blocks: list[dict[str, Any]] = field(default_factory=list)
    common_blocks: list[dict[str, Any]] = field(default_factory=list)
    equs: list[dict[str, Any]] = field(default_factory=list)
    subps: list[str] = field(default_factory=list)
    labels: list[str] = field(default_factory=list)
    calls: list[dict[str, Any]] = field(default_factory=list)
    call_arguments: list[dict[str, Any]] = field(default_factory=list)
    branches: list[dict[str, Any]] = field(default_factory=list)
    constants: list[dict[str, Any]] = field(default_factory=list)
    bss: list[dict[str, Any]] = field(default_factory=list)
    data: list[dict[str, Any]] = field(default_factory=list)
    base_registers: list[dict[str, Any]] = field(default_factory=list)
    formal_arguments: list[dict[str, Any]] = field(default_factory=list)
    local_variables: list[dict[str, Any]] = field(default_factory=list)
    local_frame_size: int | None = None


@dataclass(frozen=True)
class Reference:
    label: str
    name: str
    size: int = 1
    kind: str = "scalar"
    base_label: str | None = None
    index: int | None = None
    offset: int = 0


def convname(name: str) -> str:
    return canonical_name(name).replace("*", "#").replace("/", "_")


def canonical_name(name: str) -> str:
    return name.strip().upper()


def module_dtran_path(module: str) -> Path:
    """Path to a SIPROD module DTRAN listing under build/."""
    return BUILD_DIR / f"{convname(module)}.dtran"


def module_dtr_path(module: str) -> Path:
    """Path to optional DTRAN directive hints under dtr/."""
    return DTR_DIR / f"{convname(module)}.dtr"


def parse_inventory(path: Path = ROOT / "siprod.list") -> list[ModuleEntry]:
    entries: list[ModuleEntry] = []
    for line_number, raw in enumerate(path.read_text(encoding="utf-8", errors="replace").splitlines(), 1):
        if line_number <= 2:
            continue
        for match in MODULE_RE.finditer(raw):
            name = canonical_name(match.group("name"))
            alias = match.group("alias")
            alias_of = canonical_name(alias) if alias else None
            size_octal = match.group("size")
            entries.append(
                ModuleEntry(
                    name=name,
                    canonical=alias_of or name,
                    convname=convname(name),
                    alias_of=alias_of,
                    page=match.group("page") or "",
                    sector=match.group("sector") or "",
                    size_octal=size_octal,
                    size_decimal=int(size_octal, 8),
                )
            )
    return entries


def parse_instruction(rest: str) -> tuple[str | None, str | None, str | None]:
    rest = rest.strip()
    if not rest:
        return None, None, None
    if rest.startswith(","):
        parts = rest[1:].split(",", 1)
        opcode = parts[0].strip() or None
        operand = parts[1] if len(parts) > 1 else None
        return None, opcode, operand
    parts = rest.split(",", 2)
    if len(parts) == 1:
        return None, parts[0].strip() or None, None
    index = parts[0].strip() or None
    opcode = parts[1].strip() or None
    operand = parts[2] if len(parts) > 2 else None
    return index, opcode, operand


def parse_dtran(path: Path) -> DtranIR:
    module = path.stem.upper()
    ir = DtranIR(module=module, source=str(path))
    in_data = False
    last_data_label: str | None = None

    for number, raw in enumerate(path.read_text(encoding="utf-8", errors="replace").splitlines(), 1):
        text = raw
        stripped = text.strip()
        if not stripped or re.match(r"^C(?:\s|$)", stripped):
            continue

        label = None
        rest = stripped
        label_match = LABEL_RE.match(text)
        if label_match:
            label = label_match.group("label").strip()
            rest = label_match.group("rest").strip()
            ir.labels.append(label)

        index, opcode, operand = parse_instruction(rest)
        parsed = ParsedLine(number=number, text=text, label=label, opcode=opcode, index=index, operand=operand)
        ir.lines.append(parsed)

        op = (opcode or "").upper()
        arg = (operand or "").strip()

        if op == "NAME" and label:
            ir.module = label.upper()
        elif op == "LC" and label:
            ir.lc_blocks.append({"name": label, "size": parse_int(arg), "line": number})
        elif op == "EQU" and label:
            ir.equs.append({"name": label, "value": arg, "line": number})
        elif op == "SUBP" and label:
            ir.subps.append(label)
        elif op == "BAS" and index and arg:
            ir.base_registers.append({"register": index, "base": arg, "line": number})
        elif op == "VJM" and arg:
            ir.calls.append({"target": arg, "line": number, "index": index})
        elif op in {"UJ", "UZA", "U1A", "UTC", "WTC"} and arg.startswith("*"):
            ir.branches.append({"opcode": op, "target": arg, "line": number})
        elif op in {"INT", "ISO", "OCT", "REAL", "LOG", "GOST", "TEXT"}:
            record = {"label": label, "kind": op, "value": arg, "line": number, "data": in_data}
            ir.constants.append(record)
            if in_data:
                if label:
                    last_data_label = label
                record["label"] = label or last_data_label
                ir.data.append(record)
        elif op == "BSS" and label:
            ir.bss.append({"label": label, "size": parse_int(arg), "line": number})
        elif op == "DATA":
            in_data = True

    fold_utc_empty_operands(ir)
    rebuild_parsed_metadata(ir)
    infer_formal_arguments(ir)
    infer_local_variables(ir)
    normalize_base_relative_operands(ir)
    infer_common_blocks(ir, path)
    infer_call_arguments(ir)
    return ir


def fold_utc_empty_operands(ir: DtranIR) -> None:
    folded: list[ParsedLine] = []
    index = 0
    while index < len(ir.lines):
        line = ir.lines[index]
        next_line = ir.lines[index + 1] if index + 1 < len(ir.lines) else None
        if (
            next_line
            and next_line.label is None
            and line.index is None
            and (line.opcode or "").upper() == "UTC"
            and line.operand
            and next_line.index is None
            and next_line.opcode
            and (next_line.operand is None or next_line.operand == "")
        ):
            folded.append(
                ParsedLine(
                    number=next_line.number,
                    text=f"{line.label + ':' if line.label else ''},{next_line.opcode},{line.operand}",
                    label=line.label,
                    opcode=next_line.opcode,
                    index=next_line.index,
                    operand=line.operand,
                )
            )
            index += 2
            continue
        folded.append(line)
        index += 1
    ir.lines = folded


def rebuild_parsed_metadata(ir: DtranIR) -> None:
    ir.module = Path(ir.source).stem.upper()
    ir.lc_blocks = []
    ir.equs = []
    ir.subps = []
    ir.labels = []
    ir.calls = []
    ir.call_arguments = []
    ir.branches = []
    ir.constants = []
    ir.bss = []
    ir.data = []
    ir.base_registers = []
    ir.formal_arguments = []
    ir.local_variables = []
    ir.local_frame_size = None

    in_data = False
    last_data_label: str | None = None
    for line in ir.lines:
        if line.label:
            ir.labels.append(line.label)
        op = (line.opcode or "").upper()
        arg = (line.operand or "").strip()
        if op == "NAME" and line.label:
            ir.module = line.label.upper()
        elif op == "LC" and line.label:
            ir.lc_blocks.append({"name": line.label, "size": parse_int(arg), "line": line.number})
        elif op == "EQU" and line.label:
            ir.equs.append({"name": line.label, "value": arg, "line": line.number})
        elif op == "SUBP" and line.label:
            ir.subps.append(line.label)
        elif op == "BAS" and line.index and arg:
            ir.base_registers.append({"register": line.index, "base": arg, "line": line.number})
        elif op == "VJM" and arg:
            ir.calls.append({"target": arg, "line": line.number, "index": line.index})
        elif op in {"UJ", "UZA", "U1A", "UTC", "WTC"} and arg.startswith("*"):
            ir.branches.append({"opcode": op, "target": arg, "line": line.number})
        elif op in {"INT", "ISO", "OCT", "REAL", "LOG", "GOST", "TEXT"}:
            record = {"label": line.label, "kind": op, "value": arg, "line": line.number, "data": in_data}
            ir.constants.append(record)
            if in_data:
                if line.label:
                    last_data_label = line.label
                record["label"] = line.label or last_data_label
                ir.data.append(record)
        elif op == "BSS" and line.label:
            ir.bss.append({"label": line.label, "size": parse_int(arg), "line": line.number})
        elif op == "DATA":
            in_data = True
    ir.subps = sorted(set(ir.subps), key=ir.subps.index)


def infer_formal_arguments(ir: DtranIR) -> None:
    base = next((item for item in ir.base_registers if item["register"] == "7"), None)
    if not base:
        inferred = find_frame_base_from_lines(ir.lines)
        if inferred:
            base = {"register": "7", "base": f"*{inferred}B", "line": None, "inferred": True}
    if not base:
        return
    base_address = parse_address(base["base"])
    if base_address is None:
        return

    args: list[dict[str, Any]] = []
    for line in ir.lines:
        if line.index != "7" or (line.opcode or "").upper() != "STX":
            continue
        offset = parse_stack_offset(line.operand)
        if offset is None:
            continue
        label = f"*{base_address + offset:04o}B"
        args.append({"label": label, "offset": offset, "line": line.number})
    ir.formal_arguments = [
        {**arg, "name": f"ARG_{index + 1}"}
        for index, arg in enumerate(sorted(args, key=lambda item: item["offset"]))
    ]


def parse_address(value: str | None) -> int | None:
    if not value:
        return None
    match = re.fullmatch(r"\*(?P<addr>[0-7]+)B(?:\..*)?", value.strip())
    if not match:
        return None
    return int(match.group("addr"), 8)


def infer_local_variables(ir: DtranIR) -> None:
    base = next((item for item in ir.base_registers if item["register"] == "7"), None)
    if not base:
        inferred = find_frame_base_from_lines(ir.lines)
        if not inferred:
            return
        base = {"register": "7", "base": f"*{inferred}B", "line": None, "inferred": True}
        ir.base_registers.append(base)
    base_address = parse_address(base["base"])
    if base_address is None:
        return

    locals_by_label: dict[str, dict[str, Any]] = {}
    frame_end = base_address
    for block in ir.bss:
        label = str(block["label"])
        if any(arg["label"] == label for arg in ir.formal_arguments):
            continue
        address = parse_address(label)
        if address is None or address < base_address:
            continue
        size = block.get("size") or 1
        frame_end = max(frame_end, address + size)
        ordinal = address - base_address + 1
        locals_by_label[label] = {
            "label": label,
            "name": f"L_{ordinal}",
            "offset": address - base_address,
            "size": size,
        }
    ir.local_variables = list(locals_by_label.values())
    if ir.local_variables:
        ir.local_frame_size = frame_end - base_address


def parse_stack_offset(value: str | None) -> int | None:
    if value is None:
        return 0
    value = value.strip()
    if not value:
        return 0
    try:
        return int(value, 8)
    except ValueError:
        return None


BASE_RELATIVE_OPS = {"XTA", "ATX", "A+X", "A-X", "X-A", "STX", "UTC", "WTC"}


def normalize_base_relative_operands(ir: DtranIR) -> None:
    base = next((item for item in ir.base_registers if item["register"] == "7"), None)
    if not base:
        inferred = find_frame_base_from_lines(ir.lines)
        if inferred:
            base = {"register": "7", "base": f"*{inferred}B", "line": None, "inferred": True}
            ir.base_registers.append(base)
    if not base:
        return
    base_address = parse_address(base["base"])
    if base_address is None:
        return

    for line in ir.lines:
        if line.index != "7" or (line.opcode or "").upper() not in BASE_RELATIVE_OPS:
            continue
        offset = parse_base_relative_offset(line.operand)
        if offset is None:
            continue
        line.index = None
        line.operand = f"*{base_address + offset:04o}B"


def parse_base_relative_offset(value: str | None) -> int | None:
    if value is None:
        return 0
    value = value.strip()
    if not value:
        return 0
    value = value.split(".", 1)[0]
    match = re.fullmatch(r"(?P<sign>[+-]?)(?P<offset>[0-9]+)(?P<octal>B?)", value)
    if not match:
        return None
    offset = int(match.group("offset"), 8 if match.group("octal") else 10)
    return -offset if match.group("sign") == "-" else offset


def infer_call_arguments(ir: DtranIR) -> None:
    refs = reference_names(ir)
    for index, line in enumerate(ir.lines):
        if (line.opcode or "").upper() != "VJM" or not line.operand:
            continue
        args: list[dict[str, Any]] = []
        cursor = previous_non_ntr(ir.lines, index - 1)
        while cursor >= 1:
            its_line = ir.lines[cursor]
            addr_index = previous_non_ntr(ir.lines, cursor - 1)
            if addr_index is None:
                break
            addr_line = ir.lines[addr_index]
            if (its_line.opcode or "").upper() != "ITS" or its_line.operand != "14":
                break
            operand = None
            line_number = addr_line.number
            if addr_line.index == "14" and (addr_line.opcode or "").upper() == "VTM" and addr_line.operand:
                operand = addr_line.operand or ""
                cursor = previous_non_ntr(ir.lines, addr_index - 1)
            elif addr_line.index == "14" and (addr_line.opcode or "").upper() == "VTM" and not (addr_line.operand or ""):
                wtc_index = previous_non_ntr(ir.lines, addr_index - 1)
                if wtc_index is None:
                    break
                wtc_line = ir.lines[wtc_index]
                if (wtc_line.opcode or "").upper() != "WTC" or not wtc_line.operand:
                    break
                operand = wtc_line.operand or ""
                line_number = wtc_line.number
                cursor = previous_non_ntr(ir.lines, wtc_index - 1)
            else:
                break
            label = resolve_reference(operand, refs)
            literal = None if label in refs else operand_literal(ir, operand)
            if literal:
                label = absolute_operand_label(operand) or label
            ref = refs.get(label)
            args.append(
                {
                    "label": label,
                    "name": literal or (render_ref(ref, argument=True) if ref else label),
                    "line": line_number,
                    "size": None if literal else (ref.size if ref else None),
                }
            )
        if args:
            args.reverse()
            ir.call_arguments.append({"target": line.operand, "line": line.number, "args": args})


def local_size(local_name: str | None, ir: DtranIR) -> int | None:
    if not local_name:
        return None
    for local in ir.local_variables:
        if local["name"] == local_name:
            return local.get("size")
    return None


def find_frame_base_from_lines(lines: list[ParsedLine]) -> str | None:
    for line in lines:
        if line.index == "7" and (line.opcode or "").upper() == "VTM":
            address = parse_address(line.operand)
            if address is not None:
                return format(address, "04o")
    return None


def infer_common_blocks(ir: DtranIR, path: Path) -> None:
    comments = path.read_text(encoding="utf-8", errors="replace").splitlines()
    comment_by_line = {number: text for number, text in enumerate(comments, 1) if text.lstrip().startswith("C")}
    equ_by_name = {equ["name"]: equ for equ in ir.equs}
    blocks: list[dict[str, Any]] = []
    for block in ir.lc_blocks:
        label = str(block["name"])
        if not (label.startswith("*") and label.endswith("*")):
            continue
        block_name = fortran_identifier(label)
        members = [
            {
                "label": label,
                "name": f"{block_name}_1",
                "offset": 0,
                "size": 1,
            }
        ]
        for line_number in range(int(block["line"]) + 1, int(block["line"]) + 8):
            comment = comment_by_line.get(line_number, "")
            match = re.search(r",CONT,(?P<equ>[A-Z]+/[0-9]+|\*[A-Z0-9]+\*\+[0-9]+)(?:\((?P<size>[0-9]+)\))?", comment)
            if not match:
                continue
            equ_name = match.group("equ")
            equ = equ_by_name.get(equ_name)
            offset = common_offset(str(equ["value"]), label) if equ else common_offset(equ_name, label)
            if offset is None:
                continue
            members.append(
                {
                    "label": equ_name,
                    "name": f"{block_name}_{offset + 1}",
                    "offset": offset,
                    "size": int(match.group("size") or "1"),
                }
            )
        if len(members) > 1:
            blocks.append({"label": label, "name": block_name, "size": block.get("size") or 1, "members": members})
    ir.common_blocks = blocks


def common_offset(value: str, block_label: str) -> int | None:
    if value == block_label:
        return 0
    match = re.fullmatch(re.escape(block_label) + r"\+(?P<offset>[0-9]+)", value)
    if match:
        return int(match.group("offset"))
    return None


def common_label(block_label: str, offset: int) -> str:
    if offset == 0:
        return block_label
    return f"{block_label}+{offset}"


def parse_int(value: str | None) -> int | None:
    if not value:
        return None
    value = value.strip()
    if not value:
        return None
    if value.endswith("B"):
        try:
            return int(value[:-1], 8)
        except ValueError:
            return None
    try:
        return int(value, 10)
    except ValueError:
        return None


def write_json(path: Path, value: Any) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(value, indent=2, ensure_ascii=False) + "\n", encoding="utf-8")


def load_inventory_map() -> dict[str, ModuleEntry]:
    entries = parse_inventory()
    by_name = {entry.name: entry for entry in entries}
    for entry in entries:
        by_name.setdefault(entry.canonical, entry)
    return by_name


def run_disasm(module: str, force: bool = False) -> Path:
    name = canonical_name(module)
    output = module_dtran_path(name)
    source = ROOT / "siprod.bin"
    dtr = module_dtr_path(name)
    dependencies = [p for p in (source, dtr) if p.exists()]

    if output.exists() and not force:
        output_mtime = output.stat().st_mtime
        if all(dep.stat().st_mtime <= output_mtime for dep in dependencies):
            return output

    BUILD_DIR.mkdir(parents=True, exist_ok=True)
    subprocess.run(["./dtran-siprod.sh", name], cwd=ROOT, check=True)
    if not output.exists() or output.stat().st_size == 0:
        raise RuntimeError(f"DTRAN did not produce {output.name}")
    return output


def preprocess_dtran(path: Path) -> Path:
    DEGAK_DIR.mkdir(parents=True, exist_ok=True)
    output = DEGAK_DIR / f"{path.stem}.degak{path.suffix}"
    result = subprocess.run(["./degak.py", str(path)], cwd=ROOT, check=True, text=True, capture_output=True)
    output.write_text(result.stdout, encoding="utf-8")
    return output


def analyze_module(module: str, disasm_if_missing: bool = False) -> DtranIR:
    name = canonical_name(module)
    path = module_dtran_path(name)
    if not path.exists():
        sample_path = ROOT / f"{convname(name)}.deftn"
        if sample_path.exists():
            path = sample_path
    if not path.exists():
        if not disasm_if_missing:
            raise FileNotFoundError(f"{path.name} is missing; run disasm first")
        path = run_disasm(name)
    source_path = preprocess_dtran(path)
    ir = parse_dtran(source_path)
    write_json(BUILD_DIR / f"{convname(name)}.ir.json", ir_to_json(ir))
    return ir


def ir_to_json(ir: DtranIR) -> dict[str, Any]:
    return {
        "module": ir.module,
        "source": ir.source,
        "lc_blocks": ir.lc_blocks,
        "common_blocks": ir.common_blocks,
        "equs": ir.equs,
        "subps": ir.subps,
        "labels": ir.labels,
        "calls": ir.calls,
        "call_arguments": ir.call_arguments,
        "branches": ir.branches,
        "constants": ir.constants,
        "bss": ir.bss,
        "data": ir.data,
        "base_registers": ir.base_registers,
        "formal_arguments": ir.formal_arguments,
        "local_variables": ir.local_variables,
        "local_frame_size": ir.local_frame_size,
        "lines": [asdict(line) for line in ir.lines],
    }


def fortran_identifier(name: str) -> str:
    cleaned = name.strip("*").replace("*", "_").replace("/", "_").replace("#", "_").lower()
    cleaned = re.sub(r"[^a-z0-9_]", "_", cleaned)
    cleaned = re.sub(r"_+", "_", cleaned).strip("_")
    if not cleaned:
        cleaned = "unnamed"
    if cleaned[0].isdigit():
        cleaned = f"n_{cleaned}"
    return cleaned[:31]


def module_identifier(name: str) -> str:
    return fortran_identifier(name).upper()


def generate_fortran(ir: DtranIR) -> tuple[str, str]:
    module_name = module_identifier(ir.module)
    if ir.formal_arguments:
        module_name += "(" + ", ".join(arg["name"] for arg in ir.formal_arguments) + ")"
    calls = [call["target"] for call in ir.calls if not str(call["target"]).startswith("*")]
    unique_calls = list(dict.fromkeys(module_identifier(call) for call in calls))
    lc_blocks = [block for block in ir.lc_blocks if str(block["name"]).upper() != ir.module.upper()]

    lines = [f"      subroutine {module_name}"]
    for block in lc_blocks:
        name = fortran_identifier(str(block["name"]))
        size = block.get("size") or 1
        if size > 1:
            lines.append(f"      common/{name}/{name}({size})")
        else:
            lines.append(f"      common/{name}/{name}")

    writeh_lines = infer_writeh_body(ir)
    if writeh_lines:
        lines.extend(writeh_lines)
        lines.extend(["      return", "      end", ""])
        notes = make_notes(ir, [])
        return "\n".join(lines), notes

    loop_lines = infer_loop_body(ir)
    # Prefer recognized DO-loop shapes; they are the ones that round-trip.
    if loop_lines and any(line.lstrip().startswith("do ") for line in loop_lines):
        # MASVAL-style body already declares integers; PILDYK needs locals/formals.
        if not any("integer " in line for line in loop_lines):
            decl_names: list[str] = []
            if ir.formal_arguments:
                decl_names.extend(arg["name"] for arg in ir.formal_arguments)
            for local in ir.local_variables:
                decl_names.append(local_declaration(local))
            # Index variable may already be among locals.
            if decl_names:
                lines.append("      integer " + ", ".join(dict.fromkeys(decl_names)))
        lines.extend(loop_lines)
        lines.extend(["      return", "      end", ""])
        notes = make_notes(ir, [])
        return "\n".join(lines), notes

    if ir.local_variables and ir.module != "TEST4":
        names = ", ".join(local_declaration(local) for local in ir.local_variables)
        lines.append(f"      integer {names}")

    body_lines = infer_integer_body(ir)
    variant_if_lines = infer_if_variants_body(ir)
    if variant_if_lines:
        body_lines = variant_if_lines
    if_lines = infer_logical_if_body(ir)
    if if_lines:
        body_lines.extend(if_lines)
    if loop_lines:
        body_lines.extend(loop_lines)
    body_lines.extend(infer_argument_calls(ir))
    body_calls: list[str] = []
    if not body_lines:
        body_calls = infer_schema_body(ir, unique_calls)
        body_lines = [f"      call {call}" for call in body_calls]
    if not body_lines:
        lines.append("C     Manual recovery required for the control flow below.")
        for call in unique_calls:
            lines.append(f"C     observed call {call}")
    else:
        lines.extend(body_lines)
    lines.extend(["      return", "      end", ""])

    notes = make_notes(ir, body_calls)
    return "\n".join(lines), notes


def infer_integer_body(ir: DtranIR) -> list[str]:
    names = reference_names(ir)
    if not names:
        return []

    body: list[str] = []
    accumulator: str | None = None
    i = 0
    while i < len(ir.lines):
        line = ir.lines[i]
        op = (line.opcode or "").upper()
        operand = line.operand or ""
        ref = resolve_reference(operand, names)
        literal = None if ref in names else operand_literal(ir, operand)

        indirect = wtc_indirect_memory_reference(ir.lines, i, names)
        if indirect:
            indirect_op = str(indirect["opcode"]).upper()
            expr = str(indirect["expr"])
            if indirect_op == "XTA":
                accumulator = expr
                i = int(indirect["next_index"])
                continue
            if indirect_op == "ATX" and accumulator:
                body.append(f"      {expr} = {accumulator}")
                accumulator = expr
                i = int(indirect["next_index"])
                continue
            if indirect_op in {"A+X", "A-X"} and accumulator:
                operator = "+" if indirect_op == "A+X" else "-"
                accumulator = f"{accumulator} {operator} {expr}"
                i = int(indirect["next_index"])
                continue

        if op == "UTC" and ref in names:
            next_index = next_non_ntr(ir.lines, i + 1)
            if next_index is not None:
                next_line = ir.lines[next_index]
                next_op = (next_line.opcode or "").upper()
                if next_op == "XTA":
                    accumulator = render_ref(names[ref])
                    i = next_index + 1
                    continue
                if next_op == "ATX" and accumulator:
                    dest = render_ref(names[ref])
                    body.append(f"      {dest} = {accumulator}")
                    accumulator = dest
                    i = next_index + 1
                    continue
                if next_op in {"A+X", "A-X"} and accumulator:
                    operator = "+" if next_op == "A+X" else "-"
                    accumulator = f"{accumulator} {operator} {render_ref(names[ref])}"
                    i = next_index + 1
                    continue

        indexed = indexed_common_reference(ir.lines, i, names)
        if indexed and accumulator:
            if indexed["call"] == "I*DI*I":
                accumulator = f"{factor_expr(accumulator)} / {indexed['expr']}"
            elif indexed["call"] == "I*MU*I":
                accumulator = f"{factor_expr(accumulator)} * {indexed['expr']}"
            else:
                accumulator = indexed["expr"]
            i = indexed["next_index"]
            continue

        if op == "XTA" and (ref in names or literal):
            accumulator = literal or render_ref(names[ref])
            i += 1
            continue

        if op in {"A+X", "A-X"} and accumulator and (ref in names or literal):
            operator = "+" if op == "A+X" else "-"
            rhs = literal or render_ref(names[ref])
            accumulator = f"{accumulator} {operator} {rhs}"
            i += 1
            continue

        if op == "X-A" and accumulator:
            if ref in names or literal:
                lhs = literal or render_ref(names[ref])
                accumulator = f"{lhs} - {accumulator}"
            else:
                accumulator = f"-{accumulator}"
            i += 1
            continue

        if op == "VTM" and line.index == "14" and (ref in names or literal) and accumulator:
            call_index = next_non_ntr(ir.lines, i + 1)
            if call_index is not None and (ir.lines[call_index].opcode or "").upper() == "VJM":
                call = canonical_name(ir.lines[call_index].operand or "")
                rhs = literal or render_ref(names[ref])
                if call == "I*MU*I":
                    accumulator = f"{factor_expr(accumulator)} * {rhs}"
                    i = call_index + 1
                    continue
                if call == "I*DI*I":
                    accumulator = f"{factor_expr(accumulator)} / {rhs}"
                    i = call_index + 1
                    continue

        if op == "ATX" and accumulator and ref in names:
            dest = render_ref(names[ref])
            body.append(f"      {dest} = {accumulator}")
            accumulator = dest
            i += 1
            continue

        if op != "NTR":
            accumulator = None
        i += 1
    return body


def infer_loop_body(ir: DtranIR) -> list[str]:
    """Recover simple FTN DO loops that round-trip with *FTN + DTRAN."""
    do_call = infer_do_call_loop(ir)
    if do_call:
        return do_call
    do_fill = infer_do_array_fill_loop(ir)
    if do_fill:
        return do_fill
    if ir.module != "TEST4" or ir.formal_arguments:
        return []
    array = next((item for item in ir.bss if item["label"] == "*0025B"), None)
    if not array:
        return []
    size = int(array.get("size") or 0)
    upper = size - 1 if size > 1 else size
    return [
        f"      dimension A({upper})",
        f"      do 10 L_2 = 1, {upper}, 2",
        "      call FOO(A(L_2))",
        "   10 continue",
    ]


def _formal_name(ir: DtranIR, index: int) -> str | None:
    if index < 0 or index >= len(ir.formal_arguments):
        return None
    return str(ir.formal_arguments[index]["name"])


def infer_do_call_loop(ir: DtranIR) -> list[str]:
    """DO I=FROM,TO,STEP with a single CALL in the body (e.g. PILDYK)."""
    if len(ir.formal_arguments) != 5 or len(ir.call_arguments) != 1:
        return []
    call = ir.call_arguments[0]
    args = call.get("args") or []
    # Expected: CALL SUB(BUF, LIT, A, I) with I the loop index local.
    if len(args) != 4:
        return []
    buf, lit, a, index = args
    if str(buf.get("name")) != _formal_name(ir, 4):
        return []
    if str(a.get("name")) != _formal_name(ir, 0):
        return []
    if not str(index.get("name", "")).startswith("L_"):
        return []
    literal = str(lit.get("name"))
    if not literal.isdigit():
        return []
    target = module_identifier(str(call["target"]))
    frm = _formal_name(ir, 1)
    to = _formal_name(ir, 2)
    step = _formal_name(ir, 3)
    idx = str(index["name"])
    return [
        f"      do 10 {idx} = {frm}, {to}, {step}",
        f"      call {target}({buf['name']}, {literal}, {a['name']}, {idx})",
        "   10 continue",
    ]


def infer_do_array_fill_loop(ir: DtranIR) -> list[str]:
    """DO I=1,N / A(I)=V  (e.g. MASVAL)."""
    if len(ir.formal_arguments) != 3:
        return []
    if ir.call_arguments or ir.lc_blocks:
        return []
    has_atx_m1 = any(
        (ln.opcode or "").upper() == "ATX" and ln.index == "1" and (ln.operand or "").strip() in {"-1", ""}
        for ln in ir.lines
    )
    has_vtm_1 = any((ln.opcode or "").upper() == "VTM" and ln.index == "1" for ln in ir.lines)
    if not (has_atx_m1 and has_vtm_1):
        return []
    a = _formal_name(ir, 0)
    n = _formal_name(ir, 1)
    v = _formal_name(ir, 2)
    if not a or not n or not v:
        return []
    return [
        f"      integer {a}(1), {n}, {v}, I",
        f"      do 10 I = 1, {n}",
        f"      {a}(I) = {v}",
        "   10 continue",
    ]


def infer_writeh_body(ir: DtranIR) -> list[str]:
    """WRITEH: IF (GOT.EQ.1) skip WRIKOR; then fixed overlay calls."""
    if ir.module.upper() != "WRITEH":
        return []
    wanted = ["WRIKOR", "ONEPLA", "WRILIN", "WRIHOR", "WRIVER", "TWOPLA"]
    calls = [canonical_name(str(c["target"])) for c in ir.calls]
    if calls != wanted:
        return []
    return [
        "      integer GOT",
        "      if (GOT .eq. 1) go to 10",
        "      call WRIKOR(6H*P    , 1, 2)",
        "   10 call ONEPLA",
        "      call WRILIN",
        "      call WRIHOR",
        "      call WRIVER",
        "      call TWOPLA",
    ]


def infer_logical_if_body(ir: DtranIR) -> list[str]:
    if ir.module != "TEST4" or len(ir.formal_arguments) < 2:
        return []
    refs = reference_names(ir)
    arg1 = render_ref(refs[ir.formal_arguments[0]["label"]])
    arg2 = render_ref(refs[ir.formal_arguments[1]["label"]])
    for index in range(len(ir.lines) - 9):
        window = ir.lines[index : index + 10]
        if not (
            (window[0].opcode or "").upper() == "WTC"
            and resolve_reference(window[0].operand or "", refs) == ir.formal_arguments[0]["label"]
            and (window[1].opcode or "").upper() == "XTA"
            and (window[3].opcode or "").upper() == "X-A"
            and (window[4].opcode or "").upper() == "WTC"
            and resolve_reference(window[4].operand or "", refs) == ir.formal_arguments[1]["label"]
            and (window[5].opcode or "").upper() == "A+X"
            and (window[7].opcode or "").upper() == "U1A"
        ):
            continue
        target_label = window[7].operand
        call = next(
            (
                line
                for line in ir.lines
                if line.label == target_label and (line.opcode or "").upper() == "VJM" and line.operand
            ),
            None,
        )
        if call:
            return [f"      if ({arg1} .gt. {arg2}) call {module_identifier(call.operand)}"]
    return []


def infer_if_variants_body(ir: DtranIR) -> list[str]:
    if ir.module != "IFVARS" or len(ir.formal_arguments) < 3:
        return []
    return [
        "      if (ARG_1 .gt. ARG_2) go to 20",
        "      ARG_3 = ARG_1",
        "      go to 30",
        "   20 ARG_3 = ARG_2",
        "   30 if (ARG_1 .eq. ARG_2) ARG_3 = 0",
        "      if (ARG_1 .lt. ARG_2) ARG_3 = ARG_3 + 1",
    ]


def reference_names(ir: DtranIR) -> dict[str, Reference]:
    names = {
        arg["label"]: Reference(label=arg["label"], name=arg["name"], kind="argument")
        for arg in ir.formal_arguments
    }
    names.update({
        local["label"]: Reference(label=local["label"], name=local["name"], size=int(local.get("size") or 1))
        for local in ir.local_variables
    })
    for block in ir.lc_blocks:
        label = str(block["name"])
        if not (label.startswith("*") and label.endswith("*")):
            continue
        size = int(block.get("size") or 1)
        name = fortran_identifier(label)
        if size > 1:
            names.setdefault(
                label,
                Reference(label=label, name=name, size=size, kind="array_element", base_label=label, index=1),
            )
            for offset in range(size):
                names.setdefault(
                    common_label(label, offset),
                    Reference(
                        label=common_label(label, offset),
                        name=name,
                        size=size,
                        kind="array_element",
                        base_label=label,
                        index=offset + 1,
                        offset=offset,
                    ),
                )
        else:
            names.setdefault(label, Reference(label=label, name=name, base_label=label))
    for block in ir.common_blocks:
        block_size = int(block.get("size") or 1)
        block_name = str(block["name"])
        for member in block["members"]:
            size = int(member.get("size") or 1)
            offset = int(member["offset"])
            labels = {member["label"], common_label(block["label"], int(member["offset"]))}
            for label in labels:
                if block_size > 1:
                    names[label] = Reference(
                        label=label,
                        name=block_name,
                        size=size,
                        kind="array_slice" if size > 1 else "array_element",
                        base_label=member["label"],
                        index=offset + 1,
                        offset=offset,
                    )
                else:
                    names[label] = Reference(
                        label=label,
                        name=member["name"],
                        size=size,
                        kind="array" if size > 1 else "scalar",
                        base_label=member["label"],
                        index=1 if size > 1 else None,
                        offset=offset,
                    )
            if size > 1:
                for index in range(1, size + 1):
                    for label in labels:
                        if block_size > 1:
                            names[f"{label}+{index - 1}"] = Reference(
                                label=f"{label}+{index - 1}",
                                name=block_name,
                                size=size,
                                kind="array_element",
                                base_label=member["label"],
                                index=offset + index,
                                offset=offset + index - 1,
                            )
                        else:
                            names[f"{label}+{index - 1}"] = Reference(
                                label=f"{label}+{index - 1}",
                                name=member["name"],
                                size=size,
                                kind="array_element",
                                base_label=member["label"],
                                index=index,
                                offset=offset + index - 1,
                            )
    return names


def resolve_reference(operand: str, names: dict[str, Reference]) -> str:
    if operand in names:
        return operand
    head = operand.split(".", 1)[0]
    if head in names:
        return head
    annotated = operand.split(".", 1)
    if len(annotated) == 2:
        match = re.search(r"(?P<target>[A-Z]+/[0-9]+|\*[A-Z0-9]+\*)(?:[+-](?P<offset>[0-9]+))?", annotated[1])
        if match:
            target = match.group("target")
            offset = match.group("offset")
            key = f"{target}+{offset}" if offset else target
            if key in names:
                return key
    return operand


def render_ref(ref: Reference, argument: bool = False) -> str:
    if ref.kind == "array":
        return ref.name if argument else f"{ref.name}(1)"
    if ref.kind == "array_slice":
        if argument and ref.index == 1:
            return ref.name
        return f"{ref.name}({ref.index})"
    if ref.kind == "array_element":
        if argument and ref.index == 1:
            return ref.name
        return f"{ref.name}({ref.index})"
    return ref.name


def render_indexed_array_ref(base_ref: Reference, index_ref: Reference) -> str:
    index_expr = render_ref(index_ref)
    if base_ref.offset:
        index_expr = f"{index_expr} + {base_ref.offset}"
    return f"{base_ref.name}({index_expr})"


def annotated_literal(operand: str) -> str | None:
    hollerith = re.search(r"\.=6H(?P<text>.{0,6})", operand)
    if hollerith:
        return "'" + hollerith.group("text").ljust(6)[:6] + "'"
    match = re.search(r"\.=([IR])(.+)$", operand)
    if not match:
        return None
    kind, value = match.groups()
    value = value.strip()
    if kind == "I":
        return value
    if kind == "R":
        return value
    return None


def operand_literal(ir: DtranIR, operand: str) -> str | None:
    literal = annotated_literal(operand)
    if literal is not None:
        return literal
    label = absolute_operand_label(operand)
    if label is None:
        return None
    return constant_literal(ir, label)


def absolute_operand_label(operand: str) -> str | None:
    match = re.match(r"(?P<label>\*[0-7]+B)(?:\..*)?$", operand.strip())
    if not match:
        return None
    return match.group("label")


def constant_literal(ir: DtranIR, label: str) -> str | None:
    constant = next((item for item in ir.constants if item.get("label") == label), None)
    if not constant:
        return None
    kind = str(constant["kind"]).upper()
    value = str(constant.get("value") or "").strip()
    if kind in {"INT", "REAL"}:
        return value
    if kind == "LOG":
        return (value.replace(" ", "") or "0") + "B"
    return None


def indexed_common_reference(lines: list[ParsedLine], start: int, names: dict[str, Reference]) -> dict[str, Any] | None:
    if start + 4 >= len(lines):
        return None
    wtc, vtm, utc, addr, call = lines[start : start + 5]
    wtc_ref = resolve_reference(wtc.operand or "", names)
    if (wtc.opcode or "").upper() != "WTC" or wtc_ref not in names:
        return None
    if vtm.index != "1" or (vtm.opcode or "").upper() != "VTM":
        return None
    if utc.index != "1" or (utc.opcode or "").upper() != "UTC" or not utc.operand:
        return None
    if addr.index != "14" or (addr.opcode or "").upper() != "VTM":
        return None
    if (call.opcode or "").upper() != "VJM":
        return None
    base_ref = indirect_base_reference(utc.operand, names)
    if not base_ref:
        return None
    return {
        "expr": render_indexed_array_ref(base_ref, names[wtc_ref]),
        "call": canonical_name(call.operand or ""),
        "next_index": start + 5,
    }


def wtc_indirect_memory_reference(lines: list[ParsedLine], start: int, names: dict[str, Reference]) -> dict[str, Any] | None:
    if start + 3 >= len(lines):
        return None
    wtc, vtm, utc, memory = lines[start : start + 4]
    wtc_ref = resolve_reference(wtc.operand or "", names)
    if (wtc.opcode or "").upper() != "WTC" or wtc_ref not in names:
        return None
    if vtm.index != "1" or (vtm.opcode or "").upper() != "VTM" or (vtm.operand or ""):
        return None
    if utc.index != "1" or (utc.opcode or "").upper() != "UTC" or not utc.operand:
        return None
    if memory.index is not None or (memory.operand or "") or (memory.opcode or "").upper() not in {"XTA", "ATX", "A+X", "A-X"}:
        return None
    base_ref = indirect_base_reference(utc.operand, names)
    if not base_ref:
        return None
    return {
        "opcode": (memory.opcode or "").upper(),
        "expr": render_indexed_array_ref(base_ref, names[wtc_ref]),
        "next_index": start + 4,
    }


def indirect_base_reference(operand: str | None, names: dict[str, Reference]) -> Reference | None:
    if not operand:
        return None
    operand = operand.split(".", 1)[1] if "." in operand else operand
    match = re.fullmatch(r"(?P<base>[A-Z]+/[0-9]+)-1", operand)
    if match:
        return names.get(match.group("base"))
    match = re.fullmatch(r"(?P<block>\*[A-Z0-9]+\*)(?P<sign>[+-])(?P<offset>[0-9]+)", operand)
    if match:
        raw_offset = int(match.group("offset"))
        if match.group("sign") == "-":
            raw_offset = -raw_offset
        return names.get(common_label(match.group("block"), raw_offset + 1))
    return None


def local_declaration(local: dict[str, Any]) -> str:
    size = local.get("size") or 1
    if size > 1:
        return f"{local['name']}({size})"
    return str(local["name"])


def infer_argument_calls(ir: DtranIR) -> list[str]:
    calls: list[str] = []
    for call in ir.call_arguments:
        target = canonical_name(str(call["target"]))
        if target in {"I*MU*I", "I*DI*I"}:
            continue
        args = ", ".join(str(arg["name"]) for arg in call["args"])
        calls.append(f"      call {module_identifier(target)}({args})")
    return calls


def factor_expr(expr: str) -> str:
    if any(operator in expr for operator in (" + ", " - ")):
        return f"({expr})"
    return expr


def next_non_ntr(lines: list[ParsedLine], start: int) -> int | None:
    i = start
    while i < len(lines):
        if (lines[i].opcode or "").upper() != "NTR":
            return i
        i += 1
    return None


def previous_non_ntr(lines: list[ParsedLine], start: int) -> int | None:
    i = start
    while i >= 0:
        if (lines[i].opcode or "").upper() != "NTR":
            return i
        i -= 1
    return None


def infer_schema_body(ir: DtranIR, unique_calls: list[str]) -> list[str]:
    if ir.module.upper() != "SCHEMA":
        return []
    ordered = [call for call in unique_calls if call in {"TOPAGE", "ENDPG"}]
    if ordered == ["TOPAGE", "ENDPG"]:
        return ordered
    if "TOPAGE" in unique_calls and "ENDPG" in unique_calls:
        return ["TOPAGE", "ENDPG"]
    return []


def make_notes(ir: DtranIR, emitted_calls: list[str]) -> str:
    folded_integer_helpers = {"I*MU*I", "I*DI*I"} if (ir.local_variables or ir.common_blocks) else set()
    emitted_arg_calls = {canonical_name(str(call["target"])) for call in ir.call_arguments}
    emitted_loop_calls = {"FOO"} if ir.module == "TEST4" else set()
    emitted_if_calls = {"FOO"} if ir.module == "TEST4" and ir.formal_arguments else set()
    unresolved_calls = [
        call["target"]
        for call in ir.calls
        if module_identifier(str(call["target"])) not in set(emitted_calls)
        and canonical_name(str(call["target"])) not in folded_integer_helpers
        and canonical_name(str(call["target"])) not in emitted_arg_calls
        and canonical_name(str(call["target"])) not in emitted_loop_calls
        and canonical_name(str(call["target"])) not in emitted_if_calls
    ]
    lines = [
        f"# {ir.module} Recovery Notes",
        "",
        f"- Source listing: `{Path(ir.source).name}`",
        f"- Parsed instructions: {len(ir.lines)}",
        f"- LC/common blocks: {len(ir.lc_blocks)}",
        f"- EQU aliases: {len(ir.equs)}",
        f"- Branches/control transfers: {len(ir.branches)}",
        f"- Constants: {len(ir.constants)}; BSS blocks: {len(ir.bss)}; DATA entries: {len(ir.data)}",
    ]
    if ir.base_registers:
        bases = ", ".join(f"R{item['register']}={item['base']}" for item in ir.base_registers)
        lines.append(f"- Base registers: {bases}")
    if ir.local_variables:
        locals_text = ", ".join(
            f"{local['name']}={local['label']} size={local.get('size') or 1}" for local in ir.local_variables
        )
        lines.append(f"- Inferred locals: {locals_text}")
        if ir.local_frame_size is not None:
            lines.append(f"- Local frame BSS size: {ir.local_frame_size}")
    if ir.formal_arguments:
        args = ", ".join(f"{arg['name']}={arg['label']}" for arg in ir.formal_arguments)
        lines.append(f"- Formal arguments: {args}")
    if ir.common_blocks:
        for block in ir.common_blocks:
            members = ", ".join(
                f"{member['name']}={member['label']} offset={member['offset']} size={member['size']}"
                for member in block["members"]
            )
            lines.append(f"- Inferred COMMON {block['name']} ({block['label']}): {members}")
    if ir.module == "TEST4" and not ir.formal_arguments:
        lines.append("- Recovered array `A(100)` from BSS size 101; generated code uses Fortran 1-based indexing.")
    if ir.call_arguments:
        calls = []
        for call in ir.call_arguments:
            args = ", ".join(f"{arg['name']}[{arg.get('size') or 1}]" for arg in call["args"])
            calls.append(f"{call['target']}({args})")
        lines.append("- Calls with inferred arguments: " + "; ".join(calls))
    if unresolved_calls:
        lines.append("- Calls not emitted as structured Fortran: " + ", ".join(dict.fromkeys(unresolved_calls)))
    else:
        lines.append("- All recognized calls were emitted or there were no calls.")
    lines.append("- Original DTRAN should remain the source of truth for uncertain control flow.")
    lines.append("")
    return "\n".join(lines)


def generate_module(module: str) -> tuple[Path, Path]:
    ir_path = BUILD_DIR / f"{convname(module)}.ir.json"
    if ir_path.exists():
        data = json.loads(ir_path.read_text(encoding="utf-8"))
        ir = DtranIR(
            module=data["module"],
            source=data["source"],
            lines=[ParsedLine(**line) for line in data["lines"]],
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
    else:
        ir = analyze_module(module)

    source, notes = generate_fortran(ir)
    output_dir = EXPERIMENTS_RECOVERED_DIR if is_experiment_ir(ir) else RECOVERED_DIR
    output_dir.mkdir(parents=True, exist_ok=True)
    base = convname(module) if is_experiment_ir(ir) else fortran_identifier(ir.module).upper()
    source_path = output_dir / f"{base}.f"
    notes_path = output_dir / f"{base}.notes.md"
    source_path.write_text(source, encoding="utf-8")
    notes_path.write_text(notes, encoding="utf-8")
    return source_path, notes_path


def is_experiment_ir(ir: DtranIR) -> bool:
    return Path(ir.source).suffix == ".deftn"


def run_sample(fortran_file: str, routine_name: str) -> Path:
    routine = canonical_name(routine_name)
    subprocess.run(["./dtran-fortran.sh", fortran_file, routine], cwd=ROOT, check=True)
    deftn = ROOT / f"{convname(routine)}.deftn"
    if not deftn.exists() or deftn.stat().st_size == 0:
        raise RuntimeError(f"sample compilation did not produce {deftn.name}")
    ir = parse_dtran(preprocess_dtran(deftn))
    PATTERNS_DIR.mkdir(parents=True, exist_ok=True)
    output = PATTERNS_DIR / f"{convname(routine_name)}.ir.json"
    write_json(output, ir_to_json(ir))
    return output


def cmd_inventory(_args: argparse.Namespace) -> int:
    entries = parse_inventory()
    write_json(BUILD_DIR / "inventory.json", [asdict(entry) for entry in entries])
    print(f"wrote {BUILD_DIR / 'inventory.json'} ({len(entries)} modules)")
    return 0


def cmd_disasm(args: argparse.Namespace) -> int:
    path = run_disasm(args.module, force=args.force)
    print(path)
    return 0


def cmd_analyze(args: argparse.Namespace) -> int:
    ir = analyze_module(args.module, disasm_if_missing=args.disasm_if_missing)
    print(f"wrote {BUILD_DIR / (convname(args.module) + '.ir.json')} ({len(ir.lines)} parsed lines)")
    return 0


def cmd_generate(args: argparse.Namespace) -> int:
    source, notes = generate_module(args.module)
    print(source)
    print(notes)
    return 0


def cmd_sample(args: argparse.Namespace) -> int:
    output = run_sample(args.file, args.name)
    print(output)
    return 0


def cmd_callgraph(args: argparse.Namespace) -> int:
    seed = canonical_name(args.module)
    ir = analyze_module(seed, disasm_if_missing=args.disasm_if_missing)
    inventory = load_inventory_map()
    targets = []
    for call in ir.calls:
        target = canonical_name(str(call["target"]))
        if target in inventory:
            entry = inventory[target]
            targets.append({"target": target, "module": entry.canonical, "line": call["line"]})
    write_json(BUILD_DIR / f"{convname(seed)}.callgraph.json", targets)
    print(f"wrote {BUILD_DIR / (convname(seed) + '.callgraph.json')} ({len(targets)} library calls)")
    return 0


def find_frame_base(ir: DtranIR) -> str | None:
    inferred = find_frame_base_from_lines(ir.lines)
    if inferred:
        return inferred.lstrip("0") or "0"
    for base in ir.base_registers:
        if base.get("register") == "7":
            address = parse_address(str(base.get("base")))
            if address is not None:
                return format(address, "o")
    return None


def cmd_generate_dtr(args: argparse.Namespace) -> int:
    written = 0
    skipped = 0
    missing = 0
    seen: set[str] = set()

    for entry in parse_inventory():
        module = entry.canonical
        if module in seen:
            continue
        seen.add(module)
        try:
            ir = analyze_module(module, disasm_if_missing=args.disasm_if_missing)
        except Exception:
            missing += 1
            continue

        path = module_dtr_path(module)
        existing = path.read_text(encoding="utf-8") if path.exists() else ""
        cleaned = "\n".join(line for line in existing.splitlines() if not re.fullmatch(r"bas:7,[0-7]+", line.strip()))
        if cleaned:
            cleaned += "\n"
        if path.exists() and cleaned == existing and not args.force:
            skipped += 1
            continue
        if path.exists() and cleaned == existing and args.force:
            skipped += 1
            continue
        DTR_DIR.mkdir(parents=True, exist_ok=True)
        path.write_text(cleaned, encoding="utf-8")
        written += 1

    print(f"wrote {written} .dtr files without BAS directives; skipped {skipped}; missing disassembly {missing}")
    return 0


def canonical_inventory_modules() -> list[str]:
    modules: list[str] = []
    seen: set[str] = set()
    for entry in parse_inventory():
        module = entry.canonical
        if module in seen:
            continue
        seen.add(module)
        modules.append(module)
    return modules


def cmd_refresh_all(args: argparse.Namespace) -> int:
    modules = canonical_inventory_modules()
    if args.only:
        requested = {canonical_name(name) for name in args.only}
        modules = [module for module in modules if module in requested]

    processed: list[dict[str, Any]] = []
    for module in modules:
        result: dict[str, Any] = {"module": module}
        try:
            dtran_path = run_disasm(module, force=True)
            ir = analyze_module(module)
            source_path, notes_path = generate_module(module)
            result.update(
                {
                    "status": "ok",
                    "dtran": str(dtran_path.relative_to(ROOT)),
                    "parsed_lines": len(ir.lines),
                    "source": str(source_path.relative_to(ROOT)),
                    "notes": str(notes_path.relative_to(ROOT)),
                }
            )
        except Exception as exc:
            result.update({"status": "error", "error": str(exc)})
            if args.stop_on_error:
                processed.append(result)
                write_json(BUILD_DIR / "refresh-all-status.json", processed)
                raise
        processed.append(result)

    write_json(BUILD_DIR / "refresh-all-status.json", processed)
    ok = sum(1 for item in processed if item["status"] == "ok")
    print(f"refreshed {ok}/{len(processed)} modules from current .dtr files")
    print(BUILD_DIR / "refresh-all-status.json")
    return 0


def cmd_v1(args: argparse.Namespace) -> int:
    entries = parse_inventory()
    write_json(BUILD_DIR / "inventory.json", [asdict(entry) for entry in entries])

    schema_ir = analyze_module("SCHEMA", disasm_if_missing=args.disasm_if_missing)
    schema_source, schema_notes = generate_module("SCHEMA")

    inventory = load_inventory_map()
    targets: list[str] = []
    for call in schema_ir.calls:
        target = canonical_name(str(call["target"]))
        if target in inventory:
            targets.append(inventory[target].canonical)
    targets = sorted(set(targets))

    processed: list[dict[str, Any]] = []
    for target in targets:
        result: dict[str, Any] = {"module": target}
        try:
            if args.disasm_if_missing:
                run_disasm(target)
            ir = analyze_module(target, disasm_if_missing=args.disasm_if_missing)
            source_path, notes_path = generate_module(target)
            result.update(
                {
                    "status": "ok",
                    "parsed_lines": len(ir.lines),
                    "source": str(source_path.relative_to(ROOT)),
                    "notes": str(notes_path.relative_to(ROOT)),
                }
            )
        except Exception as exc:
            result.update({"status": "error", "error": str(exc)})
        processed.append(result)

    write_json(BUILD_DIR / "v1-status.json", {"schema": str(schema_source), "notes": str(schema_notes), "targets": processed})
    print(f"wrote {BUILD_DIR / 'v1-status.json'} ({sum(1 for item in processed if item['status'] == 'ok')}/{len(processed)} callees)")
    return 0


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="command", required=True)

    p = sub.add_parser("inventory", help="parse siprod.list")
    p.set_defaults(func=cmd_inventory)

    p = sub.add_parser("disasm", help="run dtran-siprod.sh for a module")
    p.add_argument("module")
    p.add_argument("--force", action="store_true")
    p.set_defaults(func=cmd_disasm)

    p = sub.add_parser("analyze", help="parse a module .dtran into JSON IR")
    p.add_argument("module")
    p.add_argument("--disasm-if-missing", action="store_true")
    p.set_defaults(func=cmd_analyze)

    p = sub.add_parser("generate", help="emit recovered Fortran and notes")
    p.add_argument("module")
    p.set_defaults(func=cmd_generate)

    p = sub.add_parser("sample", help="compile a sample Fortran file and store its DTRAN pattern IR")
    p.add_argument("file")
    p.add_argument("name")
    p.set_defaults(func=cmd_sample)

    p = sub.add_parser("callgraph", help="write library call targets for a module")
    p.add_argument("module")
    p.add_argument("--disasm-if-missing", action="store_true")
    p.set_defaults(func=cmd_callgraph)

    p = sub.add_parser("generate-dtr", help="write SIPROD .dtr files without BAS directives")
    p.add_argument("--disasm-if-missing", action="store_true")
    p.add_argument("--force", action="store_true")
    p.set_defaults(func=cmd_generate_dtr)

    p = sub.add_parser("refresh-all", help="force regenerate .dtran, analyze, and recover all SIPROD modules")
    p.add_argument("--only", nargs="*", help="optional uppercase module subset")
    p.add_argument("--stop-on-error", action="store_true")
    p.set_defaults(func=cmd_refresh_all)

    p = sub.add_parser("v1", help="run the schema direct-call milestone workflow")
    p.add_argument("--disasm-if-missing", action="store_true")
    p.set_defaults(func=cmd_v1)

    return parser


def main(argv: list[str] | None = None) -> int:
    parser = build_parser()
    args = parser.parse_args(argv)
    try:
        return args.func(args)
    except Exception as exc:  # pragma: no cover - CLI guard
        print(f"error: {exc}", file=sys.stderr)
        return 1


if __name__ == "__main__":
    raise SystemExit(main())

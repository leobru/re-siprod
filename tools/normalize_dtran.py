#!/usr/bin/env python3
"""Normalize DTRAN listings for round-trip comparison.

Strips unstable DTRAN decorations (comments, GAK/GAL EQU aliases, banner dates,
`.annotation` suffixes on addresses) so two listings of the same object compare equal.
"""

from __future__ import annotations

import argparse
import re
import sys
from pathlib import Path

ALIAS_DEF_RE = re.compile(r"^\s*(?P<name>G[A-Z]{2}/\d+):,EQU,(?P<value>\S+)", re.I)
ALIAS_USE_RE = re.compile(r"\bG[A-Z]{2}/\d+\b", re.I)


def strip_annotations(operand: str) -> str:
    """Turn `GAK/2.*WHO*+1` / `*0031B.=I6` into a stable memory/literal token."""
    if ".*" in operand:
        left, _, right = operand.partition(".")
        if right.startswith("*") or re.match(r"[0-7]+B", right):
            operand = right
        elif ALIAS_USE_RE.fullmatch(left.strip()):
            operand = right
    if ".=" in operand:
        operand = operand.split(".=", 1)[0]
    return operand


def expand_aliases(text: str, aliases: dict[str, str]) -> str:
    def repl(match: re.Match[str]) -> str:
        name = match.group(0).upper()
        return aliases.get(name, match.group(0))

    prev = None
    while prev != text:
        prev = text
        text = ALIAS_USE_RE.sub(repl, text)
    return text


def normalize_line(raw: str, aliases: dict[str, str], *, strip_ntr_mode: bool) -> str | None:
    s = raw.rstrip()
    if not s.strip():
        return None
    if s.lstrip().startswith("C"):
        return None
    if ",NAME," in s and "DTRAN" in s:
        return re.sub(r"DTRAN\s+/[0-9.]+/", "DTRAN", s)
    if ALIAS_DEF_RE.match(s):
        return None

    if ":" in s[:28]:
        label, rest = s.split(":", 1)
        label = label + ":"
    else:
        label, rest = "", s

    rest = expand_aliases(rest.strip(), aliases)
    # Strip trailing DTRAN literal annotations (.=I6, .=6H(//,19, ...) before splitting commas.
    rest = re.sub(r"\.=.*$", "", rest)
    parts = rest.split(",")
    rest = ",".join(strip_annotations(p) if i else p for i, p in enumerate(parts))
    rest = re.sub(r"(\*[A-Za-z0-9*/]+(?:\+\d+)?)\.\1", r"\1", rest)
    rest = re.sub(r"([,*][A-Za-z0-9*/+]+)\.\*[A-Za-z0-9*/+]+", r"\1", rest)
    # Optional: drop RAU mode loads that differ across FTN patch levels.
    if strip_ntr_mode and re.fullmatch(r",NTR,(?:3|22B)", rest.replace(" ", "")):
        return None
    # Stable whitespace: drop leading indentation only.
    body = rest.lstrip()
    if label:
        return f"{label.strip()}{body}".rstrip() if body else label.strip()
    return body


def normalize(text: str, *, strip_ntr_mode: bool = False) -> str:
    aliases: dict[str, str] = {}
    for raw in text.splitlines():
        m = ALIAS_DEF_RE.match(raw.rstrip())
        if m:
            aliases[m.group("name").upper()] = m.group("value")
    changed = True
    while changed:
        changed = False
        for name, value in list(aliases.items()):
            new = strip_annotations(expand_aliases(value, aliases))
            if new != value:
                aliases[name] = new
                changed = True

    out: list[str] = []
    for raw in text.splitlines():
        line = normalize_line(raw, aliases, strip_ntr_mode=strip_ntr_mode)
        if line is not None:
            out.append(line)
    return "\n".join(out) + ("\n" if out else "")


def main(argv: list[str]) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("input", type=Path)
    parser.add_argument("-o", "--output", type=Path)
    parser.add_argument(
        "--strip-ntr-mode",
        action="store_true",
        help="drop NTR,3 / NTR,22B (FTN RAU mode; varies by compiler patch)",
    )
    args = parser.parse_args(argv)
    text = normalize(
        args.input.read_text(encoding="utf-8", errors="replace"),
        strip_ntr_mode=args.strip_ntr_mode,
    )
    if args.output:
        args.output.write_text(text, encoding="utf-8")
    else:
        sys.stdout.write(text)
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))

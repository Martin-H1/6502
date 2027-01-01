#!/usr/bin/env python3
"""Collapse runs of identical fill bytes in da65 output into .res directives.

Usage: python compact.py image.s   (rewrites the file in place)
"""
import re
import sys

MIN_RUN = 4

# optional label, then "brk" or ".byte $xx[,$xx...]", then an optional comment
LINE = re.compile(
    r"^(?P<label>\w+:)?\s+"
    r"(?:(?P<brk>brk)|\.byte\s+(?P<data>\$[0-9A-F]{2}(?:,\$[0-9A-F]{2})*))"
    r"\s*(?:;.*)?$",
    re.IGNORECASE,
)


def parse(line):
    """Return (label, value, count) for a fill line, otherwise None."""
    m = LINE.match(line.rstrip("\r\n"))
    if not m:
        return None
    values = ["$00"] if m["brk"] else m["data"].upper().split(",")
    if len(set(values)) != 1:
        return None
    return m["label"] or "", values[0], len(values)


def compact(lines):
    out = []
    run, label, value, count = [], "", None, 0

    def flush():
        if count >= MIN_RUN:
            out.append(f"{label:<8}.res    {count}, {value}\n")
        else:
            out.extend(run)

    for line in lines:
        p = parse(line)
        # A label in mid-run must survive, so it starts a new run
        if p and run and not p[0] and p[1] == value:
            run.append(line)
            count += p[2]
            continue
        flush()
        if p:
            run, (label, value, count) = [line], p
        else:
            run, label, value, count = [], "", None, 0
            out.append(line)
    flush()
    return out


if __name__ == "__main__":
    path = sys.argv[1]
    with open(path) as f:
        result = compact(f.readlines())
    with open(path, "w") as f:
        f.writelines(result)

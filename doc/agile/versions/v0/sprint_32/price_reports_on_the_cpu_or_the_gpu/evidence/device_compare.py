#!/usr/bin/env python3
"""Price one ORE input package on several devices and compare the figures.

usage: device_compare.py <engine_dir> <input_dir> <work_dir> [variant ...]

Variants: cpu (the package as it stands), dp (OpenCL, double), sp (OpenCL, single).
Only ExternalComputeDevice and the precision flag differ between the variants.
"""
import csv
import json
import os
import re
import shutil
import subprocess
import sys
import time
from collections import Counter
from pathlib import Path

OPENCL = "OpenCL/NVIDIA CUDA/NVIDIA GeForce RTX 2080 Ti"
DEVICE_RE = re.compile(r'([ \t]*)<Parameter name="ExternalComputeDevice">[^<]*</Parameter>')
DOUBLE = "UseDoublePrecisionForExternalCalculation"
KEYS = ("TradeId", "TradeType", "NettingSetId", "IsPar", "Factor", "Factor_1", "Factor_2",
        "Currency", "BaseCurrency", "ScenarioLabel", "Scenario", "FlowType", "CashflowNo", "LegNo",
        "Date", "Time", "Counterparty")
FILES = ("npv.csv", "sensitivity.csv", "scenario.csv", "xva.csv", "stresstest.csv",
         "cashflow.csv", "flows.csv", "var.csv")


def set_device(path, variant):
    text = path.read_text()
    if variant == "cpu":
        if "OpenCL/" in text or "CUDA/" in text:
            raise SystemExit(f"{path} names a GPU, so the CPU run would price on it")
        return len(DEVICE_RE.findall(text))
    if DOUBLE in text:
        raise SystemExit(f"{path} states a precision already")

    def swap(match):
        pad = match.group(1)
        flag = "true" if variant == "dp" else "false"
        return (f'{pad}<Parameter name="ExternalComputeDevice">{OPENCL}</Parameter>\n'
                f'{pad}<Parameter name="{DOUBLE}">{flag}</Parameter>')

    text, count = DEVICE_RE.subn(swap, text)
    if count == 0:
        raise SystemExit(f"{path} names no ExternalComputeDevice, so {variant} would price on the CPU")
    path.write_text(text)
    return count


def run(engine_dir, source, work, variant):
    job = work / variant
    if job.exists():
        shutil.rmtree(job)
    shutil.copytree(source, job / "Input")
    (job / "Output").mkdir()
    blocks = set_device(job / "Input" / "pricingengine.xml", variant)
    exe = engine_dir / json.loads((engine_dir / "manifest.json").read_text())["executable"]
    env = dict(os.environ, TZ="UTC")
    start = time.monotonic()
    with open(job / "engine.log", "w") as log:
        code = subprocess.run([str(exe), "Input/ore.xml"], cwd=job, env=env, stdout=log,
                              stderr=subprocess.STDOUT).returncode
    wall = time.monotonic() - start
    ore_log = job / "Output" / "log.txt"
    text = ore_log.read_text(errors="replace") if ore_log.exists() else ""
    levels = Counter(re.findall(r"^(ERROR|ALERT|CRITICAL)", text, re.M))
    print(f"{variant}: exit {code}, {wall:.1f} s, device blocks {blocks}, log {dict(levels)}", flush=True)
    return job, code


def number(text):
    try:
        return float(text)
    except ValueError:
        return None


def load(path):
    with open(path, newline="") as handle:
        rows = list(csv.reader(handle))
    header = [h.lstrip("#") for h in rows[0]]
    keys = [i for i, h in enumerate(header) if h in KEYS]
    table = {}
    seen = Counter()
    for row in rows[1:]:
        key = tuple(row[i] for i in keys)
        seen[key] += 1
        table[key + (seen[key],)] = row
    return header, keys, table


def compare(base_dir, cand_dir):
    for name in FILES:
        base, cand = base_dir / "Output" / name, cand_dir / "Output" / name
        if not base.exists() and not cand.exists():
            continue
        if not base.exists() or not cand.exists():
            print(f"  {name}: only one side wrote it")
            continue
        header, keys, left = load(base)
        _, _, right = load(cand)
        common = left.keys() & right.keys()
        print(f"  {name}: rows {len(left)} and {len(right)}, only in base {len(left.keys() - right.keys())},"
              f" only in candidate {len(right.keys() - left.keys())}")
        for i, column in enumerate(header):
            if i in keys:
                continue
            pairs = [(k, number(left[k][i]), number(right[k][i])) for k in common]
            pairs = [p for p in pairs if p[1] is not None and p[2] is not None]
            if not pairs:
                continue
            size = sum(abs(a) for _, a, _ in pairs)
            gap = sum(abs(a - b) for _, a, b in pairs)
            moved = sum(1 for _, a, b in pairs if a != b)
            worst = max(pairs, key=lambda p: abs(p[1] - p[2]))
            share = f"{100 * gap / size:.4f}%" if size else "n/a"
            print(f"    {column}: moved {moved}/{len(pairs)}, sum|diff| {gap:.4f} of {size:.2f} ({share}),"
                  f" worst {worst[1]} -> {worst[2]} at {worst[0][:-1]}")


def main():
    engine_dir, source, work = (Path(a).resolve() for a in sys.argv[1:4])
    variants = sys.argv[4:] or ["cpu", "dp", "sp"]
    portfolio = (source / "portfolio.xml").read_text()
    print("trade types:", dict(Counter(re.findall(r"<TradeType>([^<]+)</TradeType>", portfolio))))
    jobs = {}
    for variant in variants:
        job, code = run(engine_dir, source, work, variant)
        if code == 0:
            jobs[variant] = job
    for variant in variants:
        if variant != "cpu" and "cpu" in jobs and variant in jobs:
            print(f"## {variant} against cpu")
            compare(jobs["cpu"], jobs[variant])


if __name__ == "__main__":
    main()

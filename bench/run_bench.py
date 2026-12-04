#!/usr/bin/env python3
"""Benchmark runner for Aver.

Runs every bench/*.av program on one or more Aver VM binaries (and, for
comparison, the matching bench/python/*.py program on Python interpreters),
checks each program's output against its .out file, and reports wall time
and peak memory.

    python3 bench/run_bench.py                     # bin/aver, 5 runs each
    python3 bench/run_bench.py --vm bin/aver --vm bin/aver-nojit
    python3 bench/run_bench.py --python pypy --python python3 -k nbody
    python3 bench/run_bench.py --jit-stats --json results.json
    python3 bench/run_bench.py --baseline results.json   # compare to a saved run

Each implementation gets one warm-up run (not timed) and then --runs timed
runs; the table shows the median wall time and the peak resident memory.
Times are whole-process, so they include VM startup and JIT warm-up.
"""

import argparse
import json
import os
import statistics
import subprocess
import sys
import tempfile
import threading
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
BENCH = ROOT / "bench"


class Impl:
    """One thing to benchmark: an Aver VM binary or a Python interpreter."""

    def __init__(self, kind, path):
        self.kind = kind  # "aver" or "python"
        self.path = path
        self.label = Path(path).name if kind == "aver" else "py:" + Path(path).name


def find_averc():
    for candidate in (
        os.environ.get("AVERC"),
        ROOT / "compiler" / "_build" / "default" / "main.exe",
        ROOT / "bin" / "averc",
    ):
        if candidate and Path(candidate).is_file():
            return str(candidate)
    sys.exit("run_bench: compiler not found; run `make compiler` or set AVERC")


def run_once(cmd, timeout, env=None):
    """Run cmd; return (stdout, returncode, wall seconds, peak RSS in KB)."""
    with tempfile.TemporaryFile() as out:
        start = time.perf_counter()
        proc = subprocess.Popen(cmd, stdout=out, stderr=subprocess.DEVNULL, env=env)
        timer = threading.Timer(timeout, proc.kill)
        timer.start()
        _, status, usage = os.wait4(proc.pid, 0)  # per-process rusage
        wall = time.perf_counter() - start
        timed_out = not timer.is_alive()
        timer.cancel()
        proc.returncode = 0  # reaped by wait4; stop Popen from waiting again
        if timed_out:
            return None, None, None, None
        out.seek(0)
        stdout = out.read().decode("utf-8", "replace")
    code = os.WEXITSTATUS(status) if os.WIFEXITED(status) else -os.WTERMSIG(status)
    return stdout, code, wall, usage.ru_maxrss


JIT_FIELDS = {
    "Tracing": "traces",
    "Total # of loops": "loops",
    "Total # of bridges": "bridges",
}


def jit_stats(cmd, timeout):
    """Run once with PYPYLOG=jit-summary and extract the main counters."""
    with tempfile.NamedTemporaryFile(suffix=".log") as log:
        env = dict(os.environ, PYPYLOG="jit-summary:" + log.name)
        run_once(cmd, timeout, env)
        text = Path(log.name).read_text(errors="replace")
    stats = {"aborts": 0}
    for line in text.splitlines():
        # e.g. "Tracing:\t9\t0.005" or "abort: trace too long:\t0"
        name, _, rest = line.rpartition(":")
        values = rest.split()
        if not values:
            continue
        if name in JIT_FIELDS:
            stats[JIT_FIELDS[name]] = int(values[0])
            if name == "Tracing" and len(values) > 1:
                stats["tracing_s"] = float(values[1])
        elif name.startswith("abort"):
            stats["aborts"] += int(values[0])
    return stats


def benchmark(name, impls, args, averc, tmp):
    expected = (BENCH / (name + ".out")).read_text()
    bytecode = os.path.join(tmp, name + ".avb")
    subprocess.run([averc, "--output", bytecode, str(BENCH / (name + ".av"))], check=True)
    results = {}
    for impl in impls:
        if impl.kind == "aver":
            cmd = [impl.path, bytecode]
        else:
            script = BENCH / "python" / (name + ".py")
            cmd = [impl.path, str(script)]
        times, rss, error = [], [], None
        for i in range(args.runs + 1):
            stdout, code, wall, maxrss = run_once(cmd, args.timeout)
            if stdout is None:
                error = "timeout"
                break
            if code != 0 or stdout != expected:
                error = "exit %d" % code if code != 0 else "wrong output"
                break
            if i > 0:  # the first run is a warm-up
                times.append(wall)
                rss.append(maxrss)
        result = {"error": error}
        if not error:
            result.update(
                median_s=statistics.median(times),
                min_s=min(times),
                stdev_s=statistics.stdev(times) if len(times) > 1 else 0.0,
                runs_s=times,
                max_rss_kb=max(rss),
            )
            if args.jit_stats and impl.kind == "aver":
                result["jit"] = jit_stats(cmd, args.timeout)
        results[impl.label] = result
    return results


def format_cell(result, reference):
    if result.get("error"):
        return result["error"].upper()
    cell = "%.3fs %4.0fMB" % (result["median_s"], result["max_rss_kb"] / 1024)
    if reference and not reference.get("error") and reference is not result:
        cell += " %5.2fx" % (result["median_s"] / reference["median_s"])
    return cell


def print_table(all_results, impls, args):
    labels = [impl.label for impl in impls]
    width = max(len("benchmark"), *(len(name) for name in all_results)) + 2
    header = "benchmark".ljust(width) + "".join(label.ljust(26) for label in labels)
    print(header)
    print("-" * len(header))
    for name, results in all_results.items():
        reference = results[labels[0]]
        row = name.ljust(width)
        row += "".join(format_cell(results[label], reference).ljust(26) for label in labels)
        print(row)
        if args.jit_stats:
            for label in labels:
                jit = results[label].get("jit")
                if jit:
                    print(
                        " " * width
                        + "%s: %d traces (%.3fs), %d loops, %d bridges, %d aborts"
                        % (label, jit.get("traces", 0), jit.get("tracing_s", 0.0),
                           jit.get("loops", 0), jit.get("bridges", 0), jit["aborts"])
                    )
    if len(labels) > 1:
        print("\nratios are median time relative to %s" % labels[0])


def compare(all_results, baseline_path, threshold):
    """Print changes against a saved --json file; return True on regression."""
    baseline = json.loads(Path(baseline_path).read_text())["results"]
    regressed = False
    print("\nchange vs %s (threshold %.0f%%):" % (baseline_path, threshold * 100))
    for name, results in all_results.items():
        for label, result in results.items():
            old = baseline.get(name, {}).get(label)
            if not old or old.get("error") or result.get("error"):
                continue
            change = result["median_s"] / old["median_s"] - 1
            mark = ""
            if change > threshold:
                mark, regressed = "  REGRESSION", True
            elif change < -threshold:
                mark = "  improved"
            jit_note = ""
            if "jit" in result and "jit" in old and result["jit"]["aborts"] > old["jit"]["aborts"]:
                jit_note, regressed = "  more JIT aborts", True
            print("  %-16s %-14s %+6.1f%%%s%s" % (name, label, change * 100, mark, jit_note))
    return regressed


def main():
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    parser.add_argument("-k", "--filter", help="only benchmarks whose name contains this")
    parser.add_argument("-n", "--runs", type=int, default=5, help="timed runs (default 5)")
    parser.add_argument("--vm", action="append", default=[],
                        help="Aver VM binary to run (repeatable; default bin/aver)")
    parser.add_argument("--python", action="append", default=[],
                        help="Python interpreter to run the reference versions with (repeatable)")
    parser.add_argument("-t", "--timeout", type=float, default=300, help="seconds per run")
    parser.add_argument("--jit-stats", action="store_true",
                        help="also collect JIT trace/abort counts (PYPYLOG=jit-summary)")
    parser.add_argument("--json", help="write results to this file")
    parser.add_argument("--baseline", help="compare against a file written by --json")
    parser.add_argument("--threshold", type=float, default=0.10,
                        help="relative slowdown counted as a regression (default 0.10)")
    args = parser.parse_args()

    vms = args.vm or [os.environ.get("AVER_VM_BIN") or str(ROOT / "bin" / "aver")]
    impls = []
    for vm in vms:
        if not Path(vm).is_file():
            sys.exit("run_bench: no VM binary at %s (build it with `make jit install`)" % vm)
        impls.append(Impl("aver", vm))
    impls += [Impl("python", p) for p in args.python]
    # Disambiguate implementations with the same file name (e.g. two builds
    # of bin/aver) by prefixing their parent directory.
    labels = [impl.label for impl in impls]
    for impl in impls:
        if labels.count(impl.label) > 1:
            impl.label = Path(impl.path).resolve().parent.name + "/" + impl.label
    if len(set(impl.label for impl in impls)) != len(impls):
        sys.exit("run_bench: the same implementation was given twice")

    names = sorted(p.stem for p in BENCH.glob("*.av"))
    if args.filter:
        names = [n for n in names if args.filter in n]
    if not names:
        sys.exit("run_bench: no benchmarks match")

    averc = find_averc()
    all_results = {}
    with tempfile.TemporaryDirectory(prefix="averbench-") as tmp:
        for name in names:
            print("running %s ..." % name, file=sys.stderr)
            all_results[name] = benchmark(name, impls, args, averc, tmp)

    print_table(all_results, impls, args)
    failed = any(r.get("error") for results in all_results.values() for r in results.values())

    if args.json:
        Path(args.json).write_text(json.dumps(
            {"runs": args.runs, "implementations": [i.path for i in impls], "results": all_results},
            indent=2))
    regressed = compare(all_results, args.baseline, args.threshold) if args.baseline else False
    sys.exit(1 if failed or regressed else 0)


if __name__ == "__main__":
    main()

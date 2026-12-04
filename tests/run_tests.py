#!/usr/bin/env python3
"""Golden-output test runner for Aver.

Every ``*.av`` file under the test roots (``tests/`` and ``examples/`` by
default) is a test case:

* It is compiled with ``averc``.
* If the source contains a ``// expect-error: <text>`` comment, compilation
  must fail and ``<text>`` must appear in the compiler's output.
* Otherwise compilation must succeed, the bytecode is run on the VM
  (untranslated, under the Python 2 interpreter from ``.env``), the exit code
  must be 0 (or the value of a ``// expect-exit: <n>`` comment), stdout must
  match the ``.out`` file next to the source, and stderr must contain the text
  of any ``// expect-stderr: <text>`` comment. An optional ``.in`` file is fed
  to stdin.

Known failures and skipped cases are listed in ``tests/known_failures.txt``.
A known failure that starts passing is reported as XPASS and fails the run, so
the entry gets removed once the bug is fixed.

Configuration comes from ``.env`` (written by ``./configure``); the
environment variables AVERC, PYTHON and PYPY_SRC override it, and AVER_VM_DIR
runs a different copy of the VM sources (default: vm/). AVER_VM_BIN runs a
translated VM binary (e.g. bin/aver) instead of the Python sources.
"""

import argparse
import concurrent.futures
import difflib
import os
import re
import subprocess
import sys
import tempfile
import threading
from dataclasses import dataclass
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
DEFAULT_ROOTS = [ROOT / "tests", ROOT / "examples"]
KNOWN_FAILURES = ROOT / "tests" / "known_failures.txt"
MAX_OUTPUT = 4 * 1024 * 1024  # bytes per stream

# Runs vm/main.py as __main__ with a raised recursion limit: the interpreter
# recurses once per Aver call, which overflows CPython/PyPy's default limit
# long before the translated binary would. Much higher than 10000 and PyPy
# runs out of C stack (segfault) before raising RecursionError.
VM_BOOTSTRAP = (
    "import sys, runpy; sys.setrecursionlimit(10000); "
    "sys.argv = sys.argv[1:]; sys.path.insert(0, %r); "
    "runpy.run_path(sys.argv[0], run_name='__main__')"
)

DIRECTIVE = re.compile(r"//\s*(expect-error|expect-exit|expect-stderr):\s*(.*?)\s*$", re.M)


@dataclass
class Config:
    averc: str
    python: str
    pypy_src: str
    timeout: float


@dataclass
class Result:
    path: Path
    status: str  # PASS FAIL XFAIL XPASS SKIP
    detail: str = ""


def read_env_file():
    env = {}
    path = ROOT / ".env"
    if path.exists():
        for line in path.read_text().splitlines():
            key, sep, value = line.partition("=")
            if sep:
                env[key.strip()] = value.strip()
    return env


def load_config(timeout):
    env = read_env_file()
    averc = os.environ.get("AVERC") or str(
        ROOT / "compiler" / "_build" / "default" / "main.exe"
    )
    python = os.environ.get("PYTHON") or env.get("PYTHON")
    pypy_src = os.environ.get("PYPY_SRC")
    if not pypy_src and env.get("RPYTHON"):
        # RPYTHON points at <pypy_src>/rpython/bin/rpython
        pypy_src = str(Path(env["RPYTHON"]).parents[2])

    problems = []
    if not Path(averc).is_file():
        problems.append("compiler not built: %s (run `make compiler`)" % averc)
    if not python:
        problems.append("no Python 2 interpreter: set PYTHON or run ./configure")
    if not pypy_src or not (Path(pypy_src) / "rpython").is_dir():
        problems.append("RPython not found: set PYPY_SRC or run ./configure")
    if problems:
        sys.exit("run_tests: " + "\n           ".join(problems))
    return Config(averc, python, pypy_src, timeout)


def load_known_failures():
    """Parse lines of the form `<path> xfail|skip: <reason>`."""
    known = {}
    if not KNOWN_FAILURES.exists():
        return known
    for n, line in enumerate(KNOWN_FAILURES.read_text().splitlines(), 1):
        line = line.split("#", 1)[0].strip()
        if not line:
            continue
        m = re.match(r"(\S+)\s+(xfail|skip):\s*(.*)$", line)
        if not m:
            sys.exit("%s:%d: malformed entry: %s" % (KNOWN_FAILURES, n, line))
        path = (ROOT / m.group(1)).resolve()
        if not path.exists():
            sys.exit("%s:%d: no such test: %s" % (KNOWN_FAILURES, n, m.group(1)))
        known[path] = (m.group(2), m.group(3))
    return known


def relative(path):
    return str(path.relative_to(ROOT))


def diff(expected, actual, limit=40):
    lines = list(
        difflib.unified_diff(
            expected.splitlines(),
            actual.splitlines(),
            "expected",
            "actual",
            lineterm="",
        )
    )
    if len(lines) > limit:
        lines = lines[:limit] + ["... (%d more lines)" % (len(lines) - limit)]
    return "\n".join(lines)


@dataclass
class Completed:
    returncode: int
    stdout: str
    stderr: str
    truncated: bool


def run(cmd, cfg, input="", env=None):
    """Run cmd; return Completed, or None on timeout.

    Output beyond MAX_OUTPUT bytes per stream kills the process, so a runaway
    program (or the VM's debug trace) cannot exhaust memory.
    """
    proc = subprocess.Popen(
        cmd,
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        env=env,
    )
    captured = {}
    truncated = threading.Event()

    def drain(name, stream):
        chunks, size = [], 0
        for chunk in iter(lambda: stream.read(65536), b""):
            if size < MAX_OUTPUT:
                chunks.append(chunk)
                size += len(chunk)
            elif not truncated.is_set():
                truncated.set()
                proc.kill()
        captured[name] = b"".join(chunks)[:MAX_OUTPUT].decode("utf-8", "replace")

    readers = [
        threading.Thread(target=drain, args=("stdout", proc.stdout)),
        threading.Thread(target=drain, args=("stderr", proc.stderr)),
    ]
    for reader in readers:
        reader.start()
    try:
        proc.stdin.write(input.encode())
        proc.stdin.close()
    except BrokenPipeError:
        pass
    try:
        proc.wait(timeout=cfg.timeout)
    except subprocess.TimeoutExpired:
        proc.kill()
        proc.wait()
        for reader in readers:
            reader.join()
        return None
    for reader in readers:
        reader.join()
    return Completed(
        proc.returncode, captured["stdout"], captured["stderr"], truncated.is_set()
    )


def check(path, cfg, update):
    """Run one test; return (ok, detail). Never raises for test failures."""
    source = path.read_text()
    directives = dict(DIRECTIVE.findall(source))
    expect_error = directives.get("expect-error")
    expect_exit = int(directives.get("expect-exit", "0"))
    expect_stderr = directives.get("expect-stderr")

    with tempfile.TemporaryDirectory(prefix="avertest-") as tmp:
        bytecode = os.path.join(tmp, "out.avb")
        compiled = run([cfg.averc, "--output", bytecode, str(path)], cfg)
        if compiled is None:
            return False, "compiler timed out"
        compiler_output = compiled.stdout + compiled.stderr
        compile_ok = compiled.returncode == 0 and os.path.exists(bytecode)

        if expect_error is not None:
            if compile_ok:
                return False, "expected compile error %r, but it compiled" % expect_error
            if expect_error not in compiler_output:
                return False, "expected compile error %r, got:\n%s" % (
                    expect_error,
                    compiler_output.strip(),
                )
            return True, ""

        if not compile_ok:
            return False, "compile failed (exit %d):\n%s" % (
                compiled.returncode,
                compiler_output.strip(),
            )

        stdin_path = path.with_suffix(".in")
        stdin = stdin_path.read_text() if stdin_path.exists() else ""
        env = dict(os.environ, PYTHONPATH=cfg.pypy_src)
        if os.environ.get("AVER_VM_BIN"):
            command = [os.environ["AVER_VM_BIN"], bytecode]
        else:
            vm = Path(os.environ.get("AVER_VM_DIR") or ROOT / "vm").resolve()
            command = [
                cfg.python, "-c", VM_BOOTSTRAP % str(vm), str(vm / "main.py"), bytecode
            ]
        executed = run(
            command,
            cfg,
            input=stdin,
            env=env,
        )
        if executed is None:
            return False, "VM timed out after %ss" % cfg.timeout

    expected_path = path.with_suffix(".out")
    if update and executed.returncode == expect_exit and not executed.truncated:
        expected_path.write_text(executed.stdout)
    if not expected_path.exists():
        return False, "missing expected output %s (use --update)" % relative(
            expected_path
        )

    problems = []
    if executed.truncated:
        problems.append("VM killed after writing more than %d bytes" % MAX_OUTPUT)
    elif executed.returncode != expect_exit:
        problems.append("VM exited %d, expected %d" % (executed.returncode, expect_exit))
        if executed.stderr.strip():
            problems.append(executed.stderr.strip().splitlines()[-1])
    if expect_stderr is not None and expect_stderr not in executed.stderr:
        problems.append(
            "expected %r on stderr, got: %s" % (expect_stderr, executed.stderr.strip())
        )
    expected = expected_path.read_text()
    if executed.stdout != expected:
        problems.append(diff(expected, executed.stdout))
    return not problems, "\n".join(problems)


def run_test(path, cfg, known, update):
    kind, reason = known.get(path, (None, None))
    if kind == "skip":
        return Result(path, "SKIP", reason)
    # Never overwrite expectations of known failures from their wrong output.
    ok, detail = check(path, cfg, update and kind is None)
    if kind == "xfail":
        return Result(path, "XPASS" if ok else "XFAIL", reason)
    return Result(path, "PASS" if ok else "FAIL", detail)


def collect(args):
    roots = [Path(a).resolve() for a in args.paths] or DEFAULT_ROOTS
    tests = []
    for root in roots:
        if root.is_file():
            tests.append(root)
        else:
            tests.extend(sorted(root.rglob("*.av")))
    if args.filter:
        tests = [t for t in tests if args.filter in relative(t)]
    return tests


def main():
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    parser.add_argument("paths", nargs="*", help="test files or directories")
    parser.add_argument("-k", "--filter", help="only run tests whose path contains this")
    parser.add_argument("-j", "--jobs", type=int, default=os.cpu_count() or 1)
    parser.add_argument("-t", "--timeout", type=float, default=120)
    parser.add_argument("-v", "--verbose", action="store_true", help="show every result")
    parser.add_argument(
        "--update",
        action="store_true",
        help="write .out files from actual VM output (not for known failures)",
    )
    args = parser.parse_args()

    cfg = load_config(args.timeout)
    known = load_known_failures()
    tests = collect(args)
    if not tests:
        sys.exit("run_tests: no tests found")

    counts = dict.fromkeys(["PASS", "FAIL", "XFAIL", "XPASS", "SKIP"], 0)
    with concurrent.futures.ThreadPoolExecutor(args.jobs) as pool:
        futures = [pool.submit(run_test, t, cfg, known, args.update) for t in tests]
        for future in futures:
            r = future.result()
            counts[r.status] += 1
            if r.status in ("FAIL", "XPASS") or args.verbose:
                print("%-5s %s" % (r.status, relative(r.path)))
                if r.status == "XPASS":
                    print("      now passes; remove it from tests/known_failures.txt")
                elif r.detail and (r.status == "FAIL" or args.verbose):
                    for line in r.detail.splitlines():
                        print("      " + line)

    print(", ".join("%d %s" % (n, s.lower()) for s, n in counts.items() if n))
    sys.exit(1 if counts["FAIL"] or counts["XPASS"] else 0)


if __name__ == "__main__":
    main()

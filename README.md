# Aver

Aver is a strongly and statically typed language with support for generics.

The [language reference](docs/language.md) describes the syntax, types and semantics, with examples and the current limitations.

Developed during my final year project for King's College London under supervision from Dr Laurence Tratt.

## Build

Aver's compiler is written in OCaml which generates bytecode for a VM built using RPython.

A unix system is recommended for compiling and running this project as pypy and rpython have pre-built binaries with support for unix systems.

### Compiler

OCaml 5.5 or later, Dune 3 and Menhir.

Follow the instructions at [https://ocaml.org/docs/installing-ocaml] to install opam, then create a switch with the required tools:

```sh
opam switch create aver-5.5 ocaml-base-compiler.5.5.2
eval $(opam env --switch=aver-5.5)
opam install dune menhir
```

### VM

Python2 and [RPython](https://rpython.readthedocs.io/en/latest/).

#### Installing RPython

To use RPython you need the PyPy source which includes the RPython framework. Obtaining the source can be done by cloning the mercurial repository using the following commands:

```sh
$ cd <path_to>
$ hg clone https://foss.heptapod.net/pypy/pypy
$ export PYPY_SRC=<path_to>/pypy
```

RPython may require `libffi` and `pkg-config` which can be installed via your architecture's package manager
e.g.

```sh
$ sudo apt install libffi-dev pkg-config
```

---

Once all frameworks and tools have been installed, run the following commands to configure environment variables to a local file and build the compiler and the non-JIT optimised version of the interpreter:

```sh
./configure
make
```

To build the interpreter with JIT run the following command:

```sh
make jit
```

## Install

Install the built binaries to a single directory, `bin/`, at the root of this project where you'll find the compiler, `averc`, and bytecode interpreters `aver{-nojit}`.

```sh
make install
```

## Tests

```sh
make test
```

This builds the compiler and runs `tests/run_tests.py`, which compiles every `.av` file under `tests/` and `examples/` and runs it on the untranslated VM (using the Python and RPython paths from `.env`), so no RPython translation is needed.

- Expected stdout lives next to each source as `<name>.out` (and optional stdin as `<name>.in`).
- A `// expect-error: <text>` comment makes a test expect a compile error containing `<text>`; `// expect-exit: <n>` expects a non-zero VM exit code, and `// expect-stderr: <text>` requires `<text>` on stderr.
- `tests/known_failures.txt` lists tests that currently fail (`xfail`) or are skipped. A listed test that starts passing fails the run, so remove its entry once the bug is fixed.
- `python3 tests/run_tests.py -k <substring> -v` runs a subset; `--update` rewrites `.out` files from actual output; `AVER_VM_DIR=<dir>` runs another copy of the VM sources, and `AVER_VM_BIN=bin/aver` runs the suite against a translated VM binary.

## Benchmarks

```sh
make jit install   # the benchmarks need a translated VM in bin/
make bench
```

`bench/` holds 19 programs, each tuned to run for roughly 0.5–1.5 s on the JIT build:

- From the Computer Language Benchmarks Game: `binary_trees`, `fannkuch`, `nbody`, `spectral_norm`.
- From Are We Fast Yet: `list`, `permute`, `queens`, `towers`.
- Classic: `ackermann`, `game_of_life`, `interpreter` (a register machine written in Aver), `mandelbrot`, `matrix_multiply`, `quicksort`, `sieve`, `tak`.
- Microbenchmarks: `call_overhead`, `field_updates`, `loop_arith`.

Where Aver lacks a feature, the programs work around it (Newton's method for `sqrt`, float counters instead of int-to-float conversion, separate variables instead of arrays of structs); each file's header comment says how. Every program has an expected `.out` file and a Python version in `bench/python/` that prints exactly the same output, for comparison runs.

`bench/run_bench.py` checks each program's output, does one untimed warm-up run, then reports the median wall time and peak memory of `-n` timed runs (default 5). Times cover the whole process, including startup and JIT warm-up.

```sh
python3 bench/run_bench.py --vm bin/aver --vm bin/aver-nojit   # compare builds
python3 bench/run_bench.py --python pypy --python python3      # add Python baselines
python3 bench/run_bench.py -k nbody --jit-stats                # traces, loops, aborts
python3 bench/run_bench.py --json before.json                  # save results ...
python3 bench/run_bench.py --baseline before.json              # ... and compare later
```

With `--baseline`, a benchmark more than 10% slower (`--threshold`), or with more JIT aborts than before, counts as a regression and the runner exits with status 1. `make bench BENCH_ARGS="..."` passes options through.

## Usage

Compile a `.av` file into bytecode by running the following command:

```sh
averc <file>.av
```

Run a compiled bytecode file using the following command:

### Without JIT optimisation:

```sh
aver-nojit <file>.avb
```

### With JIT optimisation:

```sh
aver <file>.avb
```

#### Tuning the JIT

`aver --jit PARAMS <file>.avb` sets RPython JIT parameters as comma-separated `name=value` pairs, for example `--jit threshold=500,retrace_limit=5`; `--jit off` disables the JIT and `--jit default` restores RPython's defaults. The `AVER_JIT` environment variable takes the same string and is applied before `--jit`. Aver's own default is `retrace_limit=3`, which lets the JIT avoid re-boxing values read from `int`/`float`/`bool` arrays when execution moves between compiled code paths.

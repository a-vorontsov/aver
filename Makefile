default: build

.PHONY: compiler vm test bench
.SILENT: clean

build: compiler vm

compiler:
	@cd compiler && make

vm: compiler
	@cd vm && make

jit: compiler
	@cd vm && make jit

test: compiler
	@python3 tests/run_tests.py

bench: compiler
	@python3 bench/run_bench.py $(BENCH_ARGS)

install:
	@cd compiler && make install
	@cd vm && make install

clean:
	@cd compiler && make clean
	@cd vm && make clean
	@rm -rf ./bin

# Lucid test framework (ltf)

`ltf.py` runs Lucid programs against expected output traces, or validates a compiled target against the interpreter.

## Usage

The easiest way to run the suite is through `make`:

```sh
make test-ltf                 # check expected outputs on the interpreter
make test-ltf-dpdk            # check expected outputs and validate dpdk against interp
make test-ltf-dpdk-container  # same, running DPDK in the docker/dpdk container
```

You can also invoke `ltf.py` directly to run a single case or a filtered subset of a suite:

```sh
./test/ltf/ltf.py run PROGRAM.dpt CASE.json [--test T] [--validate T]
./test/ltf/ltf.py suite examples/lucidcc test/ltf/cases [--test T] [--validate T]
```

There are two check modes:

- `--validate T`: compares the output of Lucid programs run in the interpreter, against the output of Lucid programs compiled by the target backend. Both output packets and `printf` lines must match. For validate, a test case only has to define inputs. 
- `--test T`: checks the output of Lucid programs compiled by the given target against expected outputs defined in the test cases. 

Packet comparison checks raw wire bytes per port in order; timestamps are ignored.


## Targets

- `interp`: the Lucid interpreter (`dpt`).
- `dpdk`: compiles the program with `lucidcc --dpdk`, runs its output using `net_af_packet` over veth pairs. This requires DPDK to run.

### Other arguments and options

- `--container`: to run tests in the `docker/dpdk` image, if you don't have DPDK. 
- `--dpt`, `--lucidencode`, and `--lucidcc`: paths for these Lucid toolchain binaries, ltf looks for them in the repo root by default.
- Multiple targets: the `T` target argument can also be a list of targets.
- `--work DIR`: save intermediate data to the given DIR, do not delete it when completed.


## Test cases

A test case is a single-node interpreter spec, the same as Lucid has always used, where the `events` block lists inputs. An optional `expected` block gives a map of expected outputs per port:

```json
{
  "max time": 10000000,
  "topology": {"nodes": {"0": {"ports": {"196": {"type": "recirc"}}}}, "links": []},
  "events": [
    {"name": "do_install", "args": [42, 7], "locations": ["0:1"], "timestamp": 0},
    {"name": "do_query", "args": [42], "locations": ["0:1"], "timestamp": 1000000}
  ],
  "expected": {
    "1": [ {"name": "query_result", "args": [42, 7, 1]} ]
  }
}
```

In a suite, `<prog>.json` in the cases directory runs against `<prog>.dpt` in the programs directory.

You can run multiple tests on a single program by adding a suffix to the jsons, i.e., all the test case files with the pattern `<prog>[.<variant>].json` will run against `<prog>.dpt`.


## Limitations

Control commands (`Table.install`, etc.) are not supported in `ltf` test cases. Trigger table operations from regular events instead (see `examples/lucidcc/tables_install.dpt`).

Only the `dpdk` target is currently supported. Other targets from the c backend, such as for raw sockets, and the tofino backend, need to be integrated.

## Layout

- `ltf.py`: the test runner.
- `run_dpdk_test.py`: internal helper invoked by `ltf.py` to run the `dpdk` target.
- `cases/`: test case JSON specs.
- `_work/<case>/`: untracked staging directory containing `encoded/` (`lucidEncode` output) and `<target>/` (`out_<port>.pcap`, `prints.txt`, and raw tool output).

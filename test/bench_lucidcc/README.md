# lucidcc benchmarks

Benchmarks the throughput of Lucid programs compiled with `lucidcc --dpdk`.

Inputs come from a single-node interpreter spec and are split into per-port pcaps fed into DPDK `net_pcap` devices. Preload ports play once (for setup events); all other ports loop endlessly at max rate.

Runs directly on the host by default, which requires Linux with DPDK and root/sudo (e.g., inside `docker/dev`). Pass `--container` to run inside the `docker/dpdk` image instead.

## Usage

*(from repo root)*

```sh
./test/bench_lucidcc/bench.py examples/lucidcc/ethswaprefl.dpt test/bench_lucidcc/workloads/ethswaprefl.json
```

Full options:

```sh
./test/bench_lucidcc/bench.py PROGRAM.dpt WORKLOAD [--preload-port P ...] [--warmup S] [--duration S] [--label L] [--out results.jsonl] [--container]
```

- `WORKLOAD` is an interpreter spec (`.json`):
  - timestamps are ignored
  - each port's events become an input pcap
  - `--preload-port P` injects port `P` once (setup); all other ports loop
- after the run, the harness verifies that every preload packet was received
- each run prints a summary and, with `--out`, appends one JSON row (program, workload, label, rx/tx/recirc pkt/s, min/max rx, and any drops)
- `--container` runs DPDK in the `docker/dpdk` container instead of on the host

## Layout

- `bench.py`: the benchmark harness (`lucidEncode` → `lucidcc --dpdk` → run → average `--stats` rates after warm-up).
- `run_dpdk.py`: internal executor copied into the work dir by `bench.py`.
- `workloads/`: sample specs for `ethswaprefl`, `ethswaprefl_table`, and `tables_install`.
- `benchmarks/<campaign>/`: multi-run benchmark campaigns that drive `bench.py` (e.g., `benchmarks/table_size/`).
- `_work/<program>-<workload>/`: untracked staging directory (build, encoded pcaps, switch logs).

## Notes

- Replayed ports can hold at most 4096 frames (limited by the mbuf pool).
- Every non-recirculation port declared in the spec's topology is bound so outputs traverse the tx path. Declare output-only ports as unconnected links, e.g. `"3": {"type": "link"}`.


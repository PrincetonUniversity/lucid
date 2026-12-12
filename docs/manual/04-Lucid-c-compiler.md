# Compiling to C

`./lucidcc prog.dpt --dpdk --build prog_build` compiles the Lucid program `prog.dpt` into a C project in the `prog_build` directory (`lucidprog.c`, a `Makefile`, and a copy of the source in `src/`). Passing `-o prog.c` instead of `--build` writes just the generated C file.

### Drivers

`lucidcc` packages the compiled program with a packet I/O driver selected by flag:

- `--dpdk` (primary driver): compiles against DPDK (`make -C prog_build` produces `build/lucidprog`). Runs a single-core `rx -> dispatch -> tx` pipeline using `rte_ring`s and mbufs, with support for asynchronous and delayed events, exact-match hash tables, and early-drop backpressure. Runtime options (passed after DPDK EAL's `--`):
  - `--port PROG:DPDK`: bind Lucid port number `PROG` to DPDK port id `DPDK` (unbound DPDK ports map to their own id).
  - `--idle-exit MS`: exit after `MS` milliseconds with no rx, tx, or recirculation activity.
  - `--stats S`: print rx/tx/recirc packet rates to stderr every `S` seconds.
- `--lpcap` (default): compiles against `libpcap` (`gcc -O2 -o lucidprog lucidprog.c -lpcap`) for deterministic offline replay in virtual time. Run with `./lucidprog --interface PORT:IN.pcap:OUT.pcap [--latency-ns N]`.
- `--rawsock` (experimental): runs on live Linux `AF_PACKET` or macOS `BPF` interfaces (`./lucidprog --interface PORT:IFNAME`). Does not yet implement backpressure.

In all drivers, program `printf` output goes to stdout and driver messages/counters go to stderr.

### C backend restrictions

1. Integers may be at most 64 bits wide (`int<n>` for `n <= 64`).
2. Event parameters must be scalar (`int` or `bool`), must total whole bytes, and any parameter crossing a byte boundary must start or end on one. For payload events (`Payload.t`), the parser must leave the packet cursor on a byte boundary at `Payload.parse`.
3. `Event.delay` is only supported directly inside a `generate` statement, not stored in an `event` variable.
4. `generate_ports` (multicast), saturating arithmetic (`|+|`, `|-|`), bit concatenation (`^`), `PairArray`, and `Counter` are not yet supported.
5. `hash` with seeds other than `1` (identity hash) or `checksum` uses a backend-specific placeholder hash.
6. Unlike the Tofino backend, `lucidcc` does not generate a `globals.json` or separate control-plane interface; table installs, updates, and removes are performed directly from event handlers in the program itself.
7. Generated programs are currently single-threaded.

### Docker containers

Two Docker images are provided for building and running DPDK-compiled programs without installing DPDK on the host:

- **`docker/dev`**: full Lucid development environment (OCaml, Lucid toolchain, and DPDK 24.03). Pull or build the image and open a shell with the repo mounted:
  ```sh
  ./docker/dev/dockercmd.sh pull    # or: build
  ./docker/dev/dockercmd.sh enter ./
  ```
- **`docker/dpdk`**: minimal amd64 image containing only DPDK 24.03 and virtual-interface tools (`net_pcap`, `net_af_packet`, `net_tap`), used by `make test-ltf-dpdk-container` and `bench.py --container`. Build once and run commands in a mounted directory:
  ```sh
  docker build --platform linux/amd64 -t lucid-dpdk docker/dpdk
  ./docker/dpdk/run.sh prog_build make
  ```

### Examples, tests, and benchmarks

- Example programs live in `examples/lucidcc/`.
- End-to-end tests and interpreter-equivalence validation use `test/ltf/` (`make test-ltf-dpdk`, or `make test-ltf-dpdk-container` if DPDK is not installed locally).
- Throughput benchmarks live in `test/bench_lucidcc/`.

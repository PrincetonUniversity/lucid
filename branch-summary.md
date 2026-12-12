# 26.6.c-refactor branch notes

This branch improves `lucidcc`, the Lucid to C compiler, from a prototype 
with many bugs, no tests, and poor performance, to a usable (beta stage) compiler. 
The main include support for background and delayed events, 
efficient exact-match tables, and a testing framework for 
validating equivalence of interpreter and compiler output. 

There are also *many* improvements and bug fixes to the C compiler.


## Testing instructions

1. clone the repo; cd in

```
git clone https://github.com/princetonuniversity/lucid
cd lucid
```
2. switch to this branch

```
git checkout 26.6.c-refactor
```
3. build or pull the lucid dev docker container. Build may take ~20 minutes to build ocaml + z3 + etc

```
./docker/dev/dockercmd.sh build
```
or 

```
./docker/dev/dockercmd.sh pull
```

4. Spawn and enter the container, build lucid 
(note the path argument at the end that mounts the repo in the container) 

```
./docker/dev/dockercmd.sh enter ./
cd lucid
make
```

*Note: On Linux, you may have write issues if your user id is not 1000 (`id -u`). In that case, you can try running `chmod -R a+rwX .` from the root of the lucid repo before starting.*

5. Test the new C compiler (inside the container, from the `lucid` directory)

Compile and run some programs with async and delayed events. 
`examples/lucidcc/delay.dpt` uses delayed events, and `examples/lucidcc/scanloop.dpt` 
has a background event that recirculates forever alongside packet processing. 
Each command runs the program in the interpreter and as a compiled DPDK binary, 
then checks that the two outputs match:

```bash
./test/ltf/ltf.py suite examples/lucidcc test/ltf/cases -k delay --test interp,dpdk --validate dpdk
./test/ltf/ltf.py suite examples/lucidcc test/ltf/cases -k scanloop --test interp,dpdk --validate dpdk
```
expected output: 
```
PASS  delay [interp]
PASS  delay [dpdk]
PASS  delay [dpdk = interp]
-----
3 passed, 0 failed
```

- Run simple benchmarks to compare table implementations (about 1 minute):

```bash
./test/bench_lucidcc/benchmarks/table_size/run.py --sizes 0,256,4096 --warmup 1 --duration 2
```
expected output (exact numbers will vary, the important part is the constant performance of the exact table as entries increases, vs the ternary which slows down): 
```
traffic: miss
 entries      exact pkt/s    ns/pkt   +ns vs 0    ternary pkt/s    ns/pkt   +ns vs 0
       0        3,585,848     278.9        0.0        3,541,267     282.4        0.0
     256        3,490,754     286.5        7.6        2,350,688     425.4      143.0
    4096        3,466,969     288.4        9.6          396,532    2521.9     2239.5
```

- Try out the new testing and benchmark harnesses. The full test suite 
  (1-2 minutes) and a single throughput benchmark:

```bash
make test-ltf-dpdk
```
expected output: 
```
53 passed, 0 failed
```

```bash
./test/bench_lucidcc/bench.py examples/lucidcc/ethswaprefl.dpt test/bench_lucidcc/workloads/ethswaprefl.json
```
```
bench: ethswaprefl-ethswaprefl: rx 3,591,029 pkt/s (min 3,526,597, max 3,612,743), tx 3,591,029 pkt/s, recirc 0 pkt/s
```






## Core Lucid features
A number of core features were missing from `lucidcc`, which this branch added.

- **Multi event generation.** The C compiler now generates code that 
  supports handlers that generate multiple events, by tracking an output list of 
  events.
-  **Asynchronous event generation.** Compiled programs now 
  support asynchronous processing of generated events, useful for, e.g., 
  background data-structure maintenence.
- **Delayed events.** Compiled programs also support delayed events, 
  like the interpreter. Delaying an event schedules it for handling in the 
  future. The generated c code uses a calendar queue for delayed events. 
- **Backpressure / early drops.** Compiled programs run in a pipeline 
  of stages (anticipating future multi-core support). Under load, the pipeline drops 
  packets in 2 specific queues: the input queue to the NIC and the recirculation queue.
  This prevents livelock type scenarios and also prevents overly-aggresive use of 
  recirculation from stalling the data path. There are other reasonable policies, so this should become configurable once we've looked at them more.
- **Missing builtins.** Added `Sys.time()` (per-event timestamp set by the 
  driver) and standard IP checksums (currently expressed as `hash<16>(checksum, ...)`).
- **Records for event args and globals.** Records can now be used as event 
  arguments and for custom data structures built from Arrays and Tables.
- **`Payload.t`** event args (unparsed packet payload) now supported. 
- **Custom-width ints** Custom-width ints, `int<n>`, are now 
  stored in the smallest C int type that fits, and operations that can overflow 
  are automatically masked. 
- **Timestamps** The DPDK driver now calculates nanosecond timestamps, 
  at packet arrival, consistent with the interpreter and tofino targets.


## Testing
This branch improves Lucid's testing framework for `lucidcc` development. It adds:
  1. code generation tests, in `test/lucidcc`, check that C generated by `lucidcc`
     matches expected copies. Expected copies should be updated whenever it is intended. 
  2. expected output and compiler validation tests with `test/ltf/ltf.py`. It compares 
     the output of a compiled program to a test case or the interpreter's output. Test 
     cases are defined in the existing interpreter specification file format. 
  3. compiled program benchmarking with `test/bench_lucidcc/bench.py`. This uses DPDK 
     in a container (or bare metal) to benchmark throughput of a test case injected 
     into DPDK through a pcap network device. 
- This branch also adds the `docker/dpdk` image, a minimal DPDK container.


## Match-action table improvements
This branch significantly improves the functionality and performance of match action tables.
- Added remove and update operations to match-action tables.
- Renamed the existing Table data structure to TernaryTable, and added a new Table with exact
  match semantics. Exact tables are much faster.
- Added support for the new exact and ternary match-action tables to the interpreter and tofino
  backends. The tofino backend currently converts both types of tables to ternary tables. 
- Benchmarked `lucidcc`'s exact and ternary match-action tables, see `test/bench_lucidcc/benchmarks/table_size/run.py`.


## Drivers
- The branch refactors generated code into: 
  1) a runtime library of data structures and builtins; 
  2) per-program event structs, handler functions, and other user code; 
  3) a fixed-function "driver" pipeline for runtime operations such as 
     packet cloning and recirculation. All drivers have the same general 
     shape: parsing -> handling -> replication -> deparsing.
- There are 3 drivers: pcap, raw_socket, and dpdk.
  - **pcap.** The pcap driver is intended for deterministic offline testing. It handles input and events (possibly recirculated) in timestamp order. `--latency-ns` sets how much recirculation latency to add.
  - **dpdk.** The DPDK implementation uses rte_rings, embeds event structures into 
    mbufs, and deparses packets in place. This is the primary C driver, it implements 
    the full asynchronous event generation and early drop semantics. 
  - **raw socket.** The raw socket driver is experimental for cases where DPDK cannot 
    be supported. It runs on any AF_PACKET (Linux) or BPF (macOS) interface. 
    It introduces simple packet buffer with a slab allocator and ring-buffer 
    queues. It has worse performance than the DPDK driver and does not yet implement 
    the early drop / backpressure.


## Fixes
- **Tables miss.** Misses in table entries did not run the 
  default action, they matched the first empty entry which triggered action 0.
- **Exact tables.** Exact table install incorrectly used its 
  key as its mask. 
- **Network-byte ordering.** Header fields now parsed and 
  serialized in network byte order; sub-byte bitfields correctly packed.
- **Output packet length.** With previous PCAP driver, 
  caplen of emitted packets was always 0; dpdk driver had other len-related 
  issues. Both fixed.
- **Undefined behavior.** Removed numerous sources of undefined 
  behavior in generated C code: pointer-cast type punning; 
  unaligned loads and store; and incorrectly calculated event container sizes.
- **Unsupported feature detection.** Features the backend doesn't 
  yet support (multicast, saturating arithmetic, bit concat, certain field layouts, 
  int types wider than 64 bits) now cause compiler errors instead of incorrect C code. 
- **Smaller issues.** Fixed C operator precedence and `mod` name 
  collision; bit-aligned hash calc semantics; fixed numerous printf and formatter 
  bugs; set correct port on event recirculate; fixed bugs in hash implementation.
- **Support large internal values** Fixed a bug causing compiler    
  crash for values larger than 63 bits.


## Compiler codebase improvements
- **IR simplification.** Generalized the C backend's intermediate representation, 
  so that it could represent Lucid programs with value semantics and abstract 
  builtins as used in the interpreter IR and also Lucid programs with reference 
  semantics that can be translated directly to C. 
- **Extensibility.** In the first half of the C compiler's pipeline, the 
  code has no pointers and passes data by value. C-specific transformations 
  happen only after a certain point. The aim is that a backend to other languages 
  besides C will eventually be able to re-use the first half of the current C backend. 
- **Type and form checking improvements.** The C compiler's type and form checking 
  passes have many improvements to catch bugs in transformation passes. 
- **A smaller IR.** Design improvements and code cleanup allowed the backend 
  to shrink from about 7,800 to 6,700 lines while gaining the features above. (DOUBLE CHECK THIS AFTER FINAL UPDATES)


## Also on this branch (not C backend)
- Frontend fixes: module interfaces check global type declarations against their full definitions; record elimination also removes global user type declarations.
- Table.install_ternary was removed, because there are now ternary tables.
- Installing to a full table causes the interpreter to warn, not halt.



## Limitations
- Not yet supported: saturating arithmetic, bit concatenation, and integers wider than 64 bits.
- `hash` (other than `checksum`) has target-dependent behavior.


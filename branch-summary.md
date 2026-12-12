# 26.6.c-refactor branch release notes

This branch improves `lucidcc`, the Lucid to C compiler, from a prototype with many bugs, no tests, and poor performance, to a usable (beta stage) compiler. 

The main include support for background and delayed events, efficient exact-match tables, and a testing framework for validating equivalence of interpreter and compiler output. There are also *many* improvements and bug fixes to the C compiler.

## Testing instructions

Below are instructions for setting up a container to use `lucidcc` in, and pointers to tests that highlight features this release. The container requires ~5GB of drive space and everything below should take <10 minutes. 

### Setup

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
*Note: If you're on a shared machine, you may have write issues if your user id is not 1000 (`id -u`). If this happens, try running `chmod -R a+rwX .` from the root of the lucid repo before continuing.*

### Testing examples with updated lucidcc

The `examples/lucidcc` directory is a suite of test programs for the lucidcc backend. Most programs have test cases in `test/ltf/cases/` and can be 
tested automatically with Lucid's test framework. Try out a few examples, 
in particular with async and delayed events, two of the major features added to `lucidcc` in this release. `examples/lucidcc/delay.dpt` uses delayed events, and `examples/lucidcc/scanloop.dpt` has a background event that recirculates forever alongside packet processing. 

Inside the `lucid_dev` container, from the `lucid` directory, use ltf to run test cases like this:

```
./test/ltf/ltf.py run --test dpdk examples/lucidcc/delay.dpt test/ltf/cases/delay.json --work delay_out
```

The output should tell you that the test passed:

```bash
ubuntu@d341ccb8bffc:~/lucid$ ./test/ltf/ltf.py run --test dpdk examples/lucidcc/delay.dpt test/ltf/cases/delay.json --work delay_out
ltf: running 1 case(s) on dpdk ...
PASS  delay [dpdk]
-----
1 passed, 0 failed
```

You can also inspect the compiler and the outputs of the test run in the work directory. In the pcap output log for `delay.dpt`, you can see the delays at 1ms and 2.25ms intervals added to the copies of the packets sent out: 
```bash
ubuntu@d341ccb8bffc:~/lucid$ ls delay_out/
dpdk  encoded  run_dpdk_test.log  run_dpdk_test.py
ubuntu@d341ccb8bffc:~/lucid$ ls delay_out/dpdk
build  out_1.pcap  ports.json  prints.txt  result.json  switch.stderr  switch.stdout
ubuntu@d341ccb8bffc:~/lucid$ tcpdump -r delay_out/dpdk/out_1.pcap -ttttt
reading from file delay_out/dpdk/out_1.pcap, link-type EN10MB (Ethernet), snapshot length 262144
 00:00:00.000000 00:00:00:00:00:02 (oui Ethernet) 802.1B I > 00:00:00:00:00:01 (oui Ethernet) Null Information, send seq 0, rcv seq 0, Flags [Command], length 6
	0x0000:  0002 0000 0064                           .....d
 00:00:00.000998 00:00:00:00:00:02 (oui Ethernet) 802.1B I > 00:00:00:00:00:01 (oui Ethernet) Null Information, send seq 0, rcv seq 0, Flags [Command], length 6
	0x0000:  0002 0000 0065                           .....e
 00:00:00.001998 00:00:00:00:00:02 (oui Ethernet) 802.1B I > 00:00:00:00:00:01 (oui Ethernet) Null Information, send seq 0, rcv seq 0, Flags [Command], length 6
	0x0000:  0002 0000 0066                           .....f
 00:00:00.002496 00:00:00:00:00:02 (oui Ethernet) 802.1B I > 00:00:00:00:00:01 (oui Ethernet) Null Information, send seq 0, rcv seq 0, Flags [Command], length 6
	0x0000:  0002 0000 0000                           ......
 00:00:00.003496 00:00:00:00:00:02 (oui Ethernet) 802.1B I > 00:00:00:00:00:01 (oui Ethernet) Null Information, send seq 0, rcv seq 0, Flags [Command], length 6
	0x0000:  0002 0000 0001                           ......
 00:00:00.004496 00:00:00:00:00:02 (oui Ethernet) 802.1B I > 00:00:00:00:00:01 (oui Ethernet) Null Information, send seq 0, rcv seq 0, Flags [Command], length 6
	0x0000:  0002 0000 0002                           ......
```
You can also look at the input to the test in `delay_out/encoded/in_1.pcap`.

Similarly try scanloop:
```
./test/ltf/ltf.py run --test dpdk examples/lucidcc/scanloop.dpt test/ltf/cases/scanloop.json --work scanloop_out
```
### Benchmarking the exact-match table

The exact match table uses hashing instead of scanning to provide expected constant lookup times, rather than lookup times that increase linearly with table length. You can benchmark the difference on your machine with the following benchmark script (run from inside the container):

```
./test/bench_lucidcc/benchmarks/table_size/run.py --sizes 0,256,4096 --warmup 1 --duration 2
```

The output will tell you what it's running and report a summary table at the end.

```bash
ubuntu@d341ccb8bffc:~/lucid$ tcpdump -r delay_out/encoded/in_1.pcap -ttttt
reading from file delay_out/encoded/in_1.pcap, link-type EN10MB (Ethernet), snapshot length 65535
 00:00:00.000000 00:00:00:00:00:02 (oui Ethernet) > 00:00:00:00:00:01 (oui Ethernet) Null Information, send seq 0, rcv seq 0, Flags [Response], length 6
	0x0000:  0001 0000 0000                           ......
ubuntu@d341ccb8bffc:~/lucid$ ./test/bench_lucidcc/benchmarks/table_size/run.py --sizes 0,256,4096 --warmup 1 --duration 2
bench: ethswaprefl_table-table_0_miss: rx 3,802,799 pkt/s (min 3,799,443, max 3,806,155), tx 3,802,799 pkt/s, recirc 0 pkt/s
bench: ethswaprefl_ternary_table-table_0_miss: rx 3,806,440 pkt/s (min 3,743,346, max 3,869,534), tx 3,806,440 pkt/s, recirc 0 pkt/s
bench: ethswaprefl_table-table_256_miss: rx 3,758,290 pkt/s (min 3,757,792, max 3,758,789), tx 3,758,290 pkt/s, recirc 0 pkt/s
bench: ethswaprefl_ternary_table-table_256_miss: rx 2,527,664 pkt/s (min 2,511,660, max 2,543,668), tx 2,527,664 pkt/s, recirc 0 pkt/s
bench: ethswaprefl_table-table_4096_miss: rx 3,729,082 pkt/s (min 3,716,076, max 3,742,089), tx 3,729,082 pkt/s, recirc 0 pkt/s
bench: ethswaprefl_ternary_table-table_4096_miss: rx 426,387 pkt/s (min 424,261, max 428,513), tx 426,387 pkt/s, recirc 0 pkt/s

traffic: miss
 entries      exact pkt/s    ns/pkt   +ns vs 0    ternary pkt/s    ns/pkt   +ns vs 0
       0        3,802,799     263.0        0.0        3,806,440     262.7        0.0
     256        3,758,290     266.1        3.1        2,527,664     395.6      132.9
    4096        3,729,082     268.2        5.2          426,387    2345.3     2082.6

(rows appended to /home/ubuntu/lucid/test/bench_lucidcc/benchmarks/table_size/_work/results.jsonl)
```

The summary table at the end should clearly show that the ternary table quickly become a bottleneck after a few hundred entries, and the exact table does not.


### Running the full test harness

You can run the full test harness with: 

```
make test-ltf-dpdk
``` 

This takes a few minutes and runs 3 kinds of tests on the 25 lucidcc test programs. The 3 kinds of tests are: 

- `[interp]` -- run the program in the interpreter, check that output matches expected
- `[dpdk]` -- run the compiled dpdk program, check that output matches expected
- `[dpdk = interp]` -- run the program in the interpreter, record the output, run the compiled dpdk program, check that interpreted and compiled program output match.

The output should look something like: 
```bash
ubuntu@d341ccb8bffc:~/lucid$ make test-ltf-dpdk
dune build src/bin/interpMain.exe
cp -f _build/default/src/bin/interpMain.exe dpt        
dune build src/bin/lucidp4t.exe
cp -f _build/default/src/bin/lucidp4t.exe dptc         
dune build src/bin/lucidcc.exe
cp -f _build/default/src/bin/lucidcc.exe lucidcc       
dune build src/bin/lucidSwitch.exe
cp -f _build/default/src/bin/lucidSwitch.exe lucidSwitch
dune build src/bin/lucidEncode.exe
cp -f _build/default/src/bin/lucidEncode.exe lucidEncode
python3 ./test/ltf/ltf.py suite examples/lucidcc test/ltf/cases --test interp,dpdk --validate dpdk
ltf: running 25 case(s) on dpdk ...
PASS  BloomFilter [dpdk = interp]
PASS  NAT [dpdk = interp]
PASS  bigints [dpdk = interp]
PASS  bitfields [interp]
PASS  bitfields [dpdk]
PASS  bitfields [dpdk = interp]
# ... many tests elided ...
-----
53 passed, 0 failed

```

## More detailed release notes

### Core Lucid features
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
  recirculation from stalling the data path. Future updates will investigate other policies.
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

### Match-action table improvements
This branch significantly improves the functionality and performance of match action tables.
- Added remove and update operations to match-action tables.
- Renamed the existing `Table` data structure to`TernaryTable`, and added a new `Table` with exact
  match semantics and expected constant lookup time.
- Added support for the new exact and ternary match-action tables to the interpreter and tofino
  backends.  
- Benchmarked `lucidcc`'s exact and ternary match-action tables, see `test/bench_lucidcc/benchmarks/table_size/run.py`.

### Testing infrastructure 
This branch introduces 3 tools for testing `lucidcc`:
  1. Expected output and compiler validation tests with `test/ltf/ltf.py`. It compares 
     the output of a compiled program to a test case or the interpreter's output. Test 
     cases are defined in the existing interpreter specification file format. This is the 
     primary utility for testing and validating `lucidcc`.
  2. Code generation tests, in `test/lucidcc`, check that C generated by `lucidcc`
     matches expected copies. This is for regression testing internal compiler 
     refactoring that should not change output.
  3. Compiled program benchmarking with `test/bench_lucidcc/bench.py`. This uses DPDK 
     in a container (or bare metal) to benchmark throughput of a test case injected 
     into DPDK through a pcap network device. This is for testing performance optimizations.
- This branch also adds the `docker/dpdk` image, a minimal DPDK container.

### Drivers
`lucidcc` generates three kinds of code: fixed libraries, that are always the same; program-specific code (the translation of the Lucid program); and platform-specific boilerplace, to get packets in and out of the program code. 

This branch refactored the `lucidcc` backend to produce the platform-specific boilerplate as "drivers", where each driver supports a different packet IO library. There are currently 3 different drivers for `lucidcc`, the dpdk driver is currently the primary focus. 
  - **dpdk.** The DPDK implementation uses rte_rings, embeds event structures into 
    mbufs, and deparses packets in place. This is the primary C driver, it implements 
    the full asynchronous event generation and early drop semantics. 
  - **raw socket.** The raw socket driver is experimental for cases where DPDK cannot 
    be supported. It runs on any AF_PACKET (Linux) or BPF (macOS) interface. 
    It introduces simple packet buffer with a slab allocator and ring-buffer 
    queues. It has worse performance than the DPDK driver and does not yet implement 
    the early drop / backpressure.
  - **pcap.** The pcap driver is intended for deterministic offline testing. It handles input and events (possibly recirculated) in timestamp order. `--latency-ns` sets how much recirculation latency to add.


### Fixes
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


### Compiler codebase improvements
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


### Also on this branch (not C backend)
- Frontend fixes: module interfaces check global type declarations against their full definitions; record elimination also removes global user type declarations.
- Table.install_ternary was removed, because there are now ternary tables.
- Installing to a full table causes the interpreter to warn, not halt.


## Limitations
- The tofino backend currently uses TCAM for exact tables. It should be updated to use SRAM.
- The tofino backend and old interpreter tests don't use the new Lucid test framework yet.
- lucidcc does not yet support these specific operations: saturating arithmetic, bit concatenation, and integers wider than 64 bits.
- `hash` (other than `checksum`) has target-dependent behavior.
- `lucidcc` generates single threaded code, and has not been optimized. These will come in a future update.


#!/usr/bin/env python3
# Generate input and expected-output pcaps (with nanosecond timestamps) into _pcaps/
# for test_pcap.py's virtual-clock tests.
import glob
import os

from driverlib import PCAPS, write_pcap, lucid_frame

def test_case(name, ins, outs, out_times=None):
    """out_times: the outputs' departure times (ns), when the test checks them"""
    write_pcap(os.path.join(PCAPS, name + ".in.pcap"), ins)
    write_pcap(os.path.join(PCAPS, name + ".expected.pcap"), outs, out_times)

# start clean: test_pcap.py runs every case it finds in _pcaps/
os.makedirs(PCAPS, exist_ok=True)
for f in glob.glob(os.path.join(PCAPS, "*.pcap")):
    os.remove(f)

# delay.dpt (tags: ping=1, out=2): ping(0) emits out(100..102) immediately at
# 0, 1, 2 ms and delayed out(0..2) 2.5 ms after each ping.
delay_outs = [lucid_frame(2, x) for x in [100, 101, 102, 0, 1, 2]]
test_case("delay", [lucid_frame(1, 0)], delay_outs,
    [0, 1000000, 2000000, 2500000, 3500000, 4500000])
# Same run with --latency-ns 600: undelayed outputs shift by 600 ns;
# delayed outputs (2.5 ms > 600 ns) are unchanged.
test_case("delay_latency600", [lucid_frame(1, 0)], delay_outs,
    [600, 1000600, 2000600, 2500000, 3500000, 4500000])

print("wrote pcap test cases to", PCAPS)

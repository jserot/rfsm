#!/usr/bin/env python3
# Prints the successive values of the signals of a VCD file whose (last) name component is given
# Usage: vcdvals.py file.vcd [signed] name ...
#   Values of multi-bit signals are printed as unsigned, or as signed (two's complement) if "signed" is given
import sys, re

def load(fname, names, signed):
    ids = {}   # VCD id -> (name, width)
    vals = {n: [] for n in names}
    for line in open(fname):
        line = line.strip()
        m = re.match(r'\$var\s+\S+\s+(\d+)\s+(\S+)\s+(\S+)', line)
        if m:
            name = m.group(3).split('.')[-1].split('[')[0]
            if name.lower() in names and m.group(2) not in ids:
                ids[m.group(2)] = (name.lower(), int(m.group(1)))
            continue
        m = re.match(r'b([01xXzZuU]+) (\S+)', line)
        if m and m.group(2) in ids:
            n, w = ids[m.group(2)]
            bits = m.group(1)
            if re.search('[^01]', bits): v = bits
            else:
                v = int(bits, 2)
                if signed and len(bits) == w and bits[0] == '1' and w > 1: v -= 1 << w
            vals[n].append(v)
            continue
        if line and line[0] in '01xXzZuU' and line[1:] in ids:
            n, _ = ids[line[1:]]
            vals[n].append(line[0])
    return vals

args = sys.argv[1:]
f = args.pop(0)
signed = bool(args) and args[0] == 'signed'
if signed: args.pop(0)
names = [a.lower() for a in args]
vals = load(f, names, signed)
for n in names:
    vs = vals[n]
    # Drop repeated values (some simulators dump unchanged values)
    out = [v for i, v in enumerate(vs) if i == 0 or v != vs[i-1]]
    print(' '.join(str(v) for v in out))

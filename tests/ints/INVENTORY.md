# Semantics of integers : inventory of the divergences (rfsmc 2.3.2)

Obtained with `./run.sh` (rfsm interpreter, GHDL with and without `-vhdl_numeric_std`, SystemC 2.3.0).
`sim` gives the values actually computed by the interpreter (read in the `-sim_trace 1` output);
the VCD file written by the interpreter may truncate them (see below).

| Test | Case | sim | VHDL (numeric_std) | VHDL (integer) | SystemC |
|------|------|-----|--------------------|----------------|---------|
| t01 | `int<3>` counter, `c:=c+1` | no wrap (8, 9, ...) | wraps (0, 1, ...) | no wrap | wraps |
| t02 | `a+b>255`, `a=200`, `b=100` on 8 bits | true (no wrap) | false (wraps at each operation) | true | true (wraps only on assignment) |
| t03 | `int<4>`, `c:=c-1` from 0 | -1, -2, ... | 15, 14, ... | -1, -2, ... | 15, 14, ... |
| t04 | `o:=c*c` on 8 bits | 256, 289, ... | 0, 33, ... | 256, 289, ... | 0, 33, ... |
| t05 | `c:=c<<1` on 8 bits | 256, 512, ... | 0 | invalid VHDL (`shift_left` on integer) | 0 |
| t06 | `a::int<8>` with `a=300` (int<16>) | 300 (the cast only changes the type) | 44 | 300 | 44 |
| t07 | `int<0:9>` incremented beyond 9 | 10, 11 (no check) | 10 (no check, `integer` without range) | 10 | 10, 11 |
| t08 | `(i+1)-1` with `i=9`, `int<0:9>` | 9 | 9 | 9 | 9 |
| t09 | unsized `int`, `k:=k*256` | 2^32, 2^40, ... (63 bits) | 0 after 2^24 (32 bits, no error) | same | 0 (32 bits) |
| t10 | `(0-7)%3` | -1 | 2 (`%` translated as VHDL `mod`) | 2 | -1 |
| t11 | `(0-7)/2` | -3 | -3 | -3 | -3 |
| t12 | `k>>1`, `k[0]` on an unsized `int` | ok | invalid VHDL | invalid VHDL | invalid C++ (`k[0]`) |
| t13 | `u[9:4]:=1` on `int<8>` | error (out of bound) | GHDL warning + runtime error | invalid VHDL | runtime error |
| t14 | `10/k` with `k=0` | "Internal error: Division_by_zero" | runtime error | runtime error | crash (SIGFPE) |
| t15 | `k::int<8>` with `k=-1` (unsized) | -1 | runtime error (`conv_unsigned` of a negative value) | -1 | 255 |
| t16 | input `int<3>` stimulated with 9 | 9 | 1 (truncated) | 9 | 1 (truncated) |

Remarks
- VCD traces of the interpreter : an `int<n>` variable is dumped on n bits (truncated), but an output assigned
  the result of an operation is dumped on 32 bits (the size is lost by the operation : `Builtins.encode_int`).
  The traces may then show values which look wrapped (t06 : 44 shown, 300 computed) or not (t01).
- VHDL `integer` : overflows beyond 32 bits are not detected by GHDL here (t09).

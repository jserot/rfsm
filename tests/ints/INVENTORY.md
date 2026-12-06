# Semantics of integers : simulation vs generated code

Obtained with `./run.sh` (rfsm interpreter, GHDL for the VHDL code, SystemC 2.3.0).
`sim` gives the values actually computed by the interpreter (read in the `-sim_trace 1` output).
In the outputs of `run.sh`, the first value given for VHDL and SystemC is the initial value of the output
(before the first event), which is not dumped by the interpreter.

## rfsmc 2.4.0

The semantics of integers is described in Sec. "Integers" of the user manual (`docs/user_manual/language.tex`).
The interpreter, the VHDL code and the SystemC code give the same results, except in the three cases described
in the user manual as unavoidable (marked with `*`).

| Test | Case | sim | VHDL | SystemC |
|------|------|-----|------|---------|
| t01 | `uint<3>` counter, `c:=c+1` | 0, 1, ..., 7, 0, 1 | same | same |
| t02 | `a+b>255`, `a=200`, `b=100` on `uint<8>` | false (44) | same | same |
| t03 | `uint<4>`, `c:=c-1` from 2 | 1, 0, 15, 14, ... | same | same |
| t04 | `o:=c*c` on `uint<8>` | 196, 225, 0, 33, ... | same | same |
| t05 | `c:=c<<1` on `uint<8>` | ..., 128, 0 | same | same |
| t06 | `a::uint<8>` with `a=300` | 44 | same | same |
| t07 | `int<0:9>` incremented beyond 9 | error | error | `*` 10, 11 (no check) |
| t08 | `(i+1)-1` with `i=9`, `int<0:9>` | 9 | same | same |
| t09 | `int`, `k:=k*256` | 2^32, 2^40, ... (63 bits) | `*` 0 after 2^24 (32 bits) | `*` 0 after 2^24 (32 bits) |
| t10 | `(0-7)%3` | -1 | same (`rem`) | same |
| t11 | `(0-7)/2` | -3 | same | same |
| t12 | `k>>1`, `k[0]` on an `int` | refused at typing | - | - |
| t13 | `u[9:4]:=1` on `uint<8>` | refused at typing | - | - |
| t14 | `10/k` with `k=0` | error | error | `*` crash (SIGFPE) |
| t15 | `k::uint<8>` with `k=-1` | 255 | same | same |
| t16 | input `uint<3>` stimulated with 9 | 1 | same | same |
| t17 | `sint<4>`, `x:=x+3` | 3, 6, -7, -4, ... | same | same |
| t18 | `(a*a)>>1` on `sint<8>` | 8, 0, 40, 2, ... | same | same |
| t19 | `x[i:0]`, `x[i]:=1` on `sint<8>` (non-constant bounds) | 0, 1, 3, ..., 255 | same | same |
| t20 | implicit conversions to `int` (assignment, comparison) | -497, 994, ... | same | same |
| t21 | `-m` on `uint<4>` | 15, 14, ... | same | same |
| t22 | conversions between `uint`, `sint` and `int` | 249, 242, ... | same | same |

## rfsmc 2.3.2 (before the changes)

Tests t01 to t16 only, with `int<n>` instead of `uint<n>`. VHDL code generated with and without the
(now removed) `-vhdl_numeric_std` option.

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

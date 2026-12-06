#!/bin/bash
# Inventory of the semantics of integers : runs each test model (tNN_*/main.fsm) with the rfsm interpreter,
# GHDL (VHDL code, with and without -vhdl_numeric_std) and SystemC, and prints the successive values of
# the output O (or the error) for each target.
# Usage: ./run.sh [tNN_xxx ...] (default: all the tests)
# A test directory may contain a file "signed" (values printed as signed) and a file "expected" (comment).

TOP=$(cd "$(dirname "$0")" && pwd)
RFSM=$(cd "$TOP/../.." && pwd)
RFSMC=$RFSM/_build/default/src/guests/std/bin/rfsmc.exe
LIB=$RFSM/etc
SYSTEMC=/usr/local/systemc-2.3.0
SCLIB=$SYSTEMC/lib-macosx64
STOP=200

tests=("$@")
[ ${#tests[@]} -eq 0 ] && tests=($(cd "$TOP" && ls -d t[0-9]*_* ))

err() { # Last meaningful line of a log
  grep -v '^\s*$\|^---\|^Reactive\|^For information\|^Wrote\|^ghdl -\|^make' "$1" | tail -1
}

for t in "${tests[@]}"; do
  t=${t%/}; d=$TOP/$t
  [ -f "$d/main.fsm" ] || continue
  sg=""; [ -f "$d/signed" ] && sg=signed
  echo "== $t"
  [ -f "$d/expected" ] && sed 's/^/   # /' "$d/expected"
  cd "$d"; rm -rf out; mkdir -p out
  # rfsm interpreter
  mkdir -p out/sim
  # The actual values are read in the simulation trace (the VCD file may truncate them)
  simvals() { grep "G'=" out/sim/log | sed -n 's/.*[[,]O=\([^],]*\).*/\1/p' | uniq | tr '\n' ' '; }
  if $RFSMC -sim -sim_trace 1 -main main -target_dir out/sim main.fsm > out/sim/log 2>&1; then
    printf "   %-14s %s\n" sim "$(simvals)"
    printf "   %-14s %s\n" "sim (vcd)" "$(python3 $TOP/vcdvals.py out/sim/main.vcd $sg o)"
  else
    printf "   %-14s %s ERROR: %s\n" sim "$(simvals)" "$(err out/sim/log)"
  fi
  # VHDL (GHDL)
  for v in vhdl_nstd vhdl_int; do
    o=""; [ $v = vhdl_nstd ] && o=-vhdl_numeric_std
    mkdir -p out/$v
    if ! $RFSMC -vhdl $o -stop_time $STOP -vhdl_time_unit ns -main main -target_dir out/$v -lib $LIB main.fsm > out/$v/log 2>&1; then
      printf "   %-14s NO CODE: %s\n" $v "$(err out/$v/log)"; continue
    fi
    if (cd out/$v && make > build.log 2>&1); then
      printf "   %-14s %s\n" $v "$(python3 $TOP/vcdvals.py out/$v/main_tb.vcd $sg o)"
      r=$(grep -i "error\|bound\|overflow\|range" out/$v/build.log | grep -v "^ghdl -" | head -1)
      [ -n "$r" ] && printf "   %-14s   (%s)\n" "" "$r"
    else
      printf "   %-14s GHDL ERROR: %s\n" $v "$(grep -m1 'error' out/$v/build.log)"
    fi
  done
  # SystemC
  mkdir -p out/systemc
  if ! $RFSMC -systemc -stop_time $STOP -main main -target_dir out/systemc -lib $LIB main.fsm > out/systemc/log 2>&1; then
    printf "   %-14s NO CODE: %s\n" systemc "$(err out/systemc/log)"
  elif ! (cd out/systemc && make SYSTEMC=$SYSTEMC CXX="g++ -arch x86_64" LD="g++ -arch x86_64" LDFLAGS="-L$SCLIB" > build.log 2>&1); then
    printf "   %-14s C++ ERROR: %s\n" systemc "$(grep -m1 'error' out/systemc/build.log)"
  elif ! (cd out/systemc && DYLD_LIBRARY_PATH=$SCLIB ./main > run.log 2>&1); then
    printf "   %-14s RUN ERROR: %s\n" systemc "$(tail -1 out/systemc/run.log)"
  else
    printf "   %-14s %s\n" systemc "$(python3 $TOP/vcdvals.py out/systemc/main.vcd $sg o)"
  fi
done

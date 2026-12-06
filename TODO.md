COMPILER

- allow non-constant expressions in state valuations (ex: `states: S with o=var` where `var` is a local variable).
  This would also allow type coercions in valuations (ex: `o=3::int<4>`, currently a syntax error)
- semantics of sized ints : the simulator neither wraps `int<n>` values (modulo 2^n) nor checks the bounds of
  `int<lo:hi>` values (only the VCD traces truncate them to the declared width), whereas the VHDL backend wraps them
  with `-vhdl_numeric_std` (`unsigned`) and does not without (`integer`). Make simulation and VHDL code consistent
  (and translate `int<lo:hi>` as `integer range lo to hi` in VHDL declarations, currently printed as `integer`)
- update (or remove) the other guests (`src/guests/others` : core, mini, simple, szdints, szvars), which do not
  build anymore (missing `mk_basic_type_expr`, and `type_check_assign`, `conv_value` and `pp_assign_rhs` added in 2.4.0)
- support for synchronous actions (allow `examples/full/single/pgcd:sim` for ex.)
- allow shared signals with multiple writers in VHDL
- allow arrays as parameters (ex: `fsm model fir <c: int array[3],...)`)
- display enums as string in SystemC generated VCDs (currently not supported by SystemC 2.3) 
- clarify mechanism for delta-waits insertion in SystemC backend
- VHDL implementation of models with multiple input events
- VHDL implementation of event and variable synchronized models
- FreeRTOS (or other RTOS) specialized C-backend
- SCXML backend (www.w3.org/TR/scxml, Yakindu, ...)
- SMV backend (with predicated states for connection to model-checking tools)
- foreign function interfacing
- defactorisation wrt. variable(s) ?
- communication via FIFOs (message queues) ?

EXAMPLES
- build a `guests/grasp` language restricted to what is possible with the `grasp` GUI ? 
- fix `guests/others` languages to match the updated signature of `host/lib/Guest`

TOOLS

DIST
- opam install `etc/lib/{systemc,vhdl}`  and `src/host/lib/options_spec.txt` (to be used when building `grasp`)

DOC
- clean .tex files

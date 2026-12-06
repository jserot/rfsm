COMPILER

- allow non-constant expressions in state valuations (ex: `states: S with o=var` where `var` is a local variable).
  This would also allow type coercions in valuations (ex: `o=3::int<4>`, currently a syntax error)
- support for synchronous actions (allow `examples/full/single/pgcd:sim` for ex.)
- allow shared signals with multiple writers in VHDL
- opam package on Windows : the rule generating `src/host/lib/options.ml` runs `"C:/Program Files/Git/bin/bash.exe"`
  (absolute path, missing on the cygwin/msys2 machines of opam-repository CI) ; use `bash` from the PATH or write the
  generator in OCaml. rfsm 2.4.0 is marked `available: os != "win32"` in opam-repository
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

TOOLS

DIST
- opam install `etc/lib/{systemc,vhdl}`  and `src/host/lib/options_spec.txt` (to be used when building `grasp`)

DOC
- clean .tex files

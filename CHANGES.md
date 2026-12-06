# 2.4.0 (Dec 6, 2026)

* Specification of the integer types (user manual, section "Types") : `int` (signed, unsized), `uint<n>`
  (unsigned, modulo 2^n, formerly `int<n>`), `sint<n>` (signed, two's complement, modulo 2^n) and
  `int<lo:hi>` (checked range), conversions and translation to SystemC and VHDL
* New integer types `uint<n>` and `sint<n>` (syntax and typing). `int<n>` is accepted as a deprecated synonym of
  `uint<n>` (with a warning). The bounds of `int<lo:hi>` can be negative. `int` (without size) is now a type of
  its own : a value of another integer type is implicitly converted to `int` when assigned to an `int` variable or
  output, or compared to an `int` value (an explicit conversion is required elsewhere)
* Bit level operations (shifts, bitwise logical operations, bit extraction) are refused at typing on `int` and
  `int<lo:hi>` values. `m[hi:lo]` has type `uint<hi-lo+1>` when the bounds are constant (they are then checked at
  compile time) and `uint<n>` otherwise, if `m` has type `uint<n>` or `sint<n>`
* Interpreter : the result of each operation on `uint<n>` (resp. `sint<n>`) values is brought back to `n` bits
  (resp. in two's complement) ; `>>` is logical on `uint<n>` and arithmetic on `sint<n>` ; `::` truncates to the
  `n` lower bits ; the values assigned to `int<lo:hi>` variables and outputs, or converted to this type, are
  checked ; input stimuli are converted to the type of the input ; a division by zero gives a located error
  message ; VCD traces give the true value of integers, on the width of their type ; unary minus could not be
  applied to a variable
* VHDL backend : `uint<n>` and `sint<n>` are always translated as `unsigned` and `signed`, and `int<lo:hi>` as
  `integer range lo to hi` (also for signals, variables and ports) ; the `numeric_std` library is always used and
  the `-vhdl_numeric_std` option has been removed ; `%` is translated as `rem` ; the conversions (`::`) and
  the products of `sint<n>` values truncate as in the interpreter ; implicit conversions to `int` give
  `to_integer` ; bit extraction from a `sint<n>` and with non-constant bounds ; unary minus on `uint<n>`
* Fixed : a conversion (`::`) applied to the result of another conversion was lost in the generated code
* SystemC backend : the result of each operation on `uint<n>` (resp. `sint<n>`) values is brought back to `n` bits
  (as in the interpreter) ; comparisons between `uint<n>`/`sint<n>` and `int` values (or negative constants) are
  performed on signed values ; bit extraction and assignment on `sint<n>` values and with non-constant bounds
* Examples : `int<n>` replaced by `uint<n>` ; tests of the semantics of integers in `tests/ints` (see `INVENTORY.md`)
* opam package : the build dependency on `cppo` was missing

# 2.3.2 (Dec 5, 2026)

* Fixed : all the occurrences of type `int` (without size) shared the same size variable, so that giving a size to
  one of them (with a type coercion, for ex.) gave it to all the others (also affected the server mode, where the
  size persisted from one request to the next)
* Unsized ints are now written on 32 bits (instead of 8) in VCD traces : their values are not bounded, and larger
  values were truncated (option `-vcd_int_size` can still be used to change this width)
* Server mode : the types of the symbols in the context of a checked fragment can be any type expression (`int<8>`,
  `int<0:9>`, ...), and not only a basic type name (`int`, `bool`, `event`)
* Server mode : a failed compilation now returns the same error message as the command-line compiler (with the
  location of the error), instead of the raw exception. The errors detected when checking a fragment are also
  reported with a readable message
* Server mode : fixed a file descriptor leak (the source files of each compilation were left open, leading to a
  "Too many open files" error after a few hundred compilations)
* Server mode : the options given for a compilation no longer remain set for the following ones (for ex., a
  compilation without target could run the simulation requested by the previous one, and stop the server when the
  model had no testbench)
* Server mode : a simulation requested for a program without testbench no longer stops the server (an error is
  returned instead)
* Fixed : option `-vhdl_rst_duration` set the duration of the events instead of the one of the reset signal
* Invalid size annotations of `int` types are now rejected : size 0 (`int<0>`) and ranges whose lower bound exceeds the
  upper bound (`int<9:0>`), including when the size is given by a parameter
* Ranged ints (`int<lo:hi>`) are now written in VCD traces with the width needed to represent their bounds (instead
  of the default width of unsized ints)
* Examples : removed option `-dot_no_captions` (replaced by `-dot_captions` in version 2.2) from examples
  `multi/sync-{ev1,ev2,sv1,sv2}`, whose DOT generation failed
* Updated the description of the server protocol (`src/host/lib/server_protocol.md`)

# 2.3.1 (Mar 5, 2026)

* Fixed the behavior of the `-verbose` option in server mode (to be used with `Grasp` application)

# 2.3 (Dec 30, 2025)

* Switched to TCP sockets in server mode
* Now builds under Windows without special hacks

# 2.2 (Nov 1, 2025)

* Server mode (used by the `Grasp` GUI application)
* Changed option `-dot_no_caption` to `-dot_captions`

# 2.1 (Mar 8, 2024)

* Fixed bugs in SystemC and VHDL backends affecting `examples/std/single/{div8,fir}` resp.
* Renamed some lasting occurrences of `full` as `std` in the `std` guest tree
* Added module `Error` in `host/lib`
* Added option `-check_fragment` (to be used by the `rfsm-light` GUI)

# 2.0 (Nov 28, 2023)

* Entirely recrafted modular implementation (host+guests languages)
* Documentation now splitted in a User Manual and a Reference Manual
* Formal semantics 
* Used by `rfsm-light` 1.3.0
* No longer depends on `Lascar` package

# 1.7 (Mar 30, 2021)

* Outputs can now be specifed using Moore style (i.e. attached to states); many examples have been
  rewritten accordingly (see for ex. `examples/single/gensig/v1`)
* Bug fixes
* Many examples added
  
# 1.6 (Aug 21, 2019)
* _IMPORTANT_ the GUI is now provided as a separate project; this source tree only concerns the `rfsm` library
  and `rfsmc` compiler (provided as an `opam` package)
* build and install processes are now handled by the `dune` and `dune-release` tools
* now uses lascar-v0.6 

# 1.5 (May 30, 2019)
* New syntax for FSM models. Transitions are now written:
     `| src_state -> dst_state ON ev [WHEN guards] [WITH actions]`
     `| -> init_state [WITH actions]`
* New syntax for comments. Now start with `--` (like in VHDL)
* The old syntax is still supported by invoking the compiler with the `-old_syntax` option
* The option `-transl_syntax` can be used to convert source files from old to new syntax
* Updated the user manual with new syntax
* The `-main` option can now also be used to change the name of the top level `.dot` file and the
  generated `.vcd` file
* Removed option `-vcd`
* The name of the testbench (resp. toplevel) modules generated by the VHDL backend is now `main_tb`
  (resp. `main_top`); the `main` prefix can be changed with the `-main` option.
* `rfsmmake` utility for automatic building of top-level `Makefile` from `.pro` file (see Sec. 3.6
  of User Manual)
* Option `-vhdl_dump_ghw` to force GHDL dumping in `.ghw` format instead of `.vcd` (useful for
  displaying values with record type for ex.)
* The `configure` script now writes file a `lib/etc/platform` containing platform-specific
  definitions to be used in generated Makefiles
* Source code for all examples rewritten as FSM model(s) + testbench + `.pro` file
* Revamped GUI with support for projects

# 1.4 (Mar 9, 2019)
* Major code recrafting (lib and compiler)
* Fixed several bugs in scripts/Makefiles when building from sources on Linux platforms
* Added options `--no-libs` and `--no-doc` to `configure` script when building from sources

# 1.3 (Jan 10, 2019)
* Declarations (types, constants, fsm models, etc) can now appear in any order in source file(s)
* The `rfsmc` compiler now accepts a list of `.fsm files` (to improve source level reuse)
* Support for group declarations (ex: `vars i,j: int` or `output o1,o2,o3: bool`)
* Support for enum and record types (see `examples/single/rpcalc` for ex)
* Support for char type (see `examples/single/rle` for ex)
* Updated documentation

# 1.2 (Nov 5, 2018)
* Size and range annotations for int type (ex: `int<8>` and `int<0:255>`)
* Bitwise and shift operators for int values (see `examples/single/{r,t}xd` for ex.)
* Bit range expressions for ints (ex: "v`2`", "v`6:2`") (see `examples/single/bcd` for ex.)
* Support for global constants 
* Testbenches generated by the SystemC and VHDL backend now use a 0.5 duty cycle clock
* VHDL backend now always generate a `Top` module encapsulating the DUT
* Minimal support for multi-FSMs models with shared variable in the VHDL backend
* New examples: `single/{rxd,txd,bcd,rpcalc,rle}` and `multi/rxtx`
* Updated documentation

# 1.1 (Jul 24, 2018)
    * Support for float values (see `examples/single/heron/v1`)
    * Changed syntax for integer range (`int<lo:hi>` instead of `int<lo..hi>`)
    * Support for global functions (see `examples/single/heron/v2`)
    * Support for (1D) array type (see `examples/single/fir/v2`)
    * Bug fix for negative constants in parser
    * Boolean constants are now denoted (and written) 0 (resp. 1) 
    * Boolean type is now translated as `std_logic` in VHDL (unless option `-vhld_bool_as_bool` is asserted)
    * With option `-vhdl_numeric_std`, ranged integers are translated as `unsigned` and `signed` in VHDL 
    * The simulator does not stop when encountering an initialized value but propagates it

# 1.0 (Feb 25, 2018)
    * First public version

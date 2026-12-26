# FortHDL design

## Known mistakes and their exclusion

| Mistake | Rule in FortHDL |
|---|---|
| Order of assignments decides the result: blocking and nonblocking assignment in Verilog | A signal is a value without order. Only `%next` and `%value` connect hardware, each once. |
| Latches from incomplete assignments | There is no conditional assignment. `merge` always has both values. |
| Silent truncation. Amaranth: assignments ["may truncate the most significant bits"](https://amaranth-lang.org/docs/amaranth/latest/guide.html). Chisel calls its truncating `+` [a common "gotcha"](https://www.chisel-lang.org/docs/explanations/width-inference). | Unequal widths are an error. `extend` and `bits` are the only changes of width. `a + b` is as wide as its operands, and `extend` before the sum keeps the carry. |
| Surprises between signed and unsigned numbers | Signals have no sign. `signed(a)` is another Fortran type, and a comparison of both types does not compile. |
| Undriven signals. Chisel once [generated an invalid value for them](https://www.chisel-lang.org/docs/explanations/unconnected-wires), which hid the mistake. | An error that names the wire or register. |
| Several drivers | An error that names the wire and its first driver. |
| Unknown values. Verilator is [mostly a two-state simulator](https://verilator.org/guide/latest/languages.html#unknown-states). | None exist. Registers have a reset value, which is also the value at power-on, and memories start with zeros. |
| Simulation differs from synthesis | One netlist gives the simulation and the Verilog. There are no sensitivity lists, delays or events. |
| Reading a memory during a write | Always the old word. |
| Lost names. Chisel ["has had trouble reliably capturing the names of signals"](https://www.chisel-lang.org/docs/explanations/naming). | Registers, wires, ports and `named` signals keep their names everywhere. Other values are called after the named one they are computed for, `sum__2` for a part of `sum`. |
| Errors far from their cause | Each call checks its operands and stops in place. Loops and missing drivers are found at the end and reported by name. |
| Wiring of ports by long lists | A component is a derived type, its ports are its components. |
| Unmarked change of clock domain. Clash has [the domain in the type of a signal](https://hackage.haskell.org/package/clash-prelude/docs/Clash-Signal.html). | There is one clock. A second one will need a clock in each register and an explicit crossing. |

## Structure

A `signal` is a number into an array of records. Operators append records to the circuit
under construction, which is a module variable, as an operator sees only its operands.
Copies and function results own nothing and need no cleanup.

`end_circuit` sorts the records so that arguments come first, drops what no output needs
and names the rest. The interpreter, `write_fortran` and `write_verilog` each walk once
through this list.

The generated Fortran keeps registers in local variables and evaluates all values in one
pass. What only one side of a `merge` needs is computed inside an `if` when it takes at
least 6 operations. For fortcpu this raised the speed from 34 to 54 MHz.

## Decisions

- **At most 64 bits.** Every value is one integer in the simulation. Wider values are
  joined from parts by the user. The multiplier of fortcpu needs a carry of 64 bits and
  gets it with `sum < high`.
- **Two ways to read a memory.** `read_sync` maps to block memory. `read` in the same
  cycle maps to distributed memory, which a register file needs in a short pipeline.
- **One write port per memory.** Two would need a rule for equal addresses.
- **`.neqv.` for exclusive or.** gfortran treats `.xor.` as a legacy extension and rejects
  it with `-std=f2018`.
- **Classes at the surface only.** `component` is abstract, and `register` and `wire`
  extend `signal`, so `%next` of something else does not compile. The writers are plain
  procedures, since a common abstract type would not shorten them.
- **No templates.** Widths and sizes are arguments at run time, so a register file or a
  queue is one procedure for all widths. A queue for any derived type would need a
  template. It will use [fortplate](https://github.com/lazy-fortran/fortplate), with
  the expanded source committed, when a design needs one.

## Limits

One clock, a synchronous reset, no tristate signals, no black boxes, no wave files.

## Plan

1. Wave files (VCD) from the interpreter and the generated Fortran.
2. Black boxes for clock generators and pins of a board.
3. Several clocks with explicit crossings.
4. Values wider than 64 bits, split into parts before the simulation is written.

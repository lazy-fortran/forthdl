# FortHDL

FortHDL describes digital hardware in standard Fortran. A program calls operators and
procedures that build a circuit. The library checks the circuit, simulates it and writes
it as Verilog for synthesis. It is a library, not a translator, and compiles unchanged
with gfortran, Flang and LFortran.

[fortcpu](https://github.com/lazy-fortran/fortcpu), a 64-bit RISC-V processor, is written
in it.

## Example

```fortran
type, extends(component) :: counter
    integer :: limit = 9
    type(signal) :: enable        ! in
    type(signal) :: count, last   ! out
contains
    procedure :: build
end type counter

subroutine build(self)
    class(counter), intent(inout) :: self
    type(register) :: n

    n = register('n', 4)
    self%last = n == self%limit
    n%next = merge(merge(0, n + 1, self%last), n, self%enable)
    self%count = n
end subroutine build
```

Two of them make a counter with two decimal digits:

```fortran
call begin_circuit('two_digits')
ones%enable = input('enable', 1)
call place(ones, 'ones')
tens%enable = ones%enable .and. ones%last
call place(tens, 'tens')
call output('digits', tens%count//ones%count)
call end_circuit(c)
```

`fpm run --example counter` simulates [this example](example/counter.f90) and writes it
as Verilog, in which the registers are called `ones_n` and `tens_n`.

## Operations

All signals have 1 to 64 bits. Operands of `+ - .and. .or. .neqv.`, of comparisons and of
`merge` have equal widths. An integer takes the width of the other operand and must fit.

| Fortran | Hardware |
|---|---|
| `a + b`, `a - b`, `-a` | arithmetic, result as wide as the operands |
| `.and.` `.or.` `.neqv.` `.not.` | logic on every bit |
| `==` `/=` `<` `<=` `>` `>=` | comparison without sign, 1 bit |
| `signed(a) < signed(b)` | comparison with sign |
| `shiftl(a, n)`, `shiftr(a, n)`, `shifta(a, n)` | shifts by a signal or an integer |
| `a%bits(7, 0)`, `a%bit(3)`, `a//b` | selected bits, joined bits |
| `extend(a, 64)`, `extend(signed(a), 64)` | wider with zeros, with the sign |
| `merge(a, b, condition)`, `choose(index, [a, b, c, d])` | selection |
| `r = register('r', 8, reset=1)`, `r%next = a` | register, changes at the clock edge |
| `w = wire('w', 8)`, `w%value = a` | value used before it is known |
| `m = memory('m', 1024, 64)` | memory, starts with zeros |
| `m%read(address)`, `m%read_sync('q', address)` | word now, word in the next cycle |
| `call m%write(address, data, enable, bytes)` | write at the clock edge |
| `named('sum', a + b)` | the name in all outputs |

A Fortran variable of type `signal` stands for a place in the circuit. Assigning it again
changes what the variable stands for and no hardware, so a selection by priority is
written step by step:

```fortran
r = sum
r = merge(product, r, is_multiply)
r = merge(link, r, is_jump)
```

## Errors

The first mistake stops the program inside the faulty call, so the backtrace ends at the
line to correct:

```text
ERROR STOP FortHDL: different widths in +: pc has 64 bits, ins%bits(31, 20) has 12 bits
```

Unequal widths, constants that do not fit, wires driven twice or never, registers without
a next value, loops without a register, wrong memory addresses and names used twice are
errors.

## Simulation

`write_fortran` writes a module whose `NAME_run(state, cycles)` executes whole cycles in
one loop, without events. It needs a compiler option for integers that wrap around
(`-fwrapv` in gfortran and Flang). On an AMD Ryzen 9 5950X the processor fortcpu runs at
54 MHz, against 16 MHz with Verilator 5.041 on the exported Verilog. The `interpreter`
needs no compilation, computes bit by bit and is the reference for tests.

## Tests

`fpm test` needs `iverilog`. It compares every operation with independent arithmetic,
provokes 39 mistakes, and compares 40 random circuits over 120 cycles between the
interpreter, the generated Fortran and the Verilog.

The [design document](doc/design.md) gives the reasons and the limits. FortHDL is
[MIT licensed](LICENSE).

! Hardware described in standard Fortran. This module is all a user needs.
module forthdl
    use forthdl_netlist, only: signal, register, wire, signed, signed_signal, memory, &
        component, begin_circuit, end_circuit, elaborate, place, input, output, &
        constant, named, extend, choose, merge, shiftl, shiftr, shifta, width, &
        operator(+), operator(-), operator(//), assignment(=), operator(.and.), &
        operator(.or.), operator(.neqv.), operator(.not.), operator(==), &
        operator(/=), operator(<), operator(<=), operator(>), operator(>=), circuit
    use forthdl_interpreter, only: interpreter
    use forthdl_fortran, only: write_fortran
    use forthdl_verilog, only: write_verilog
    implicit none
    public
end module forthdl

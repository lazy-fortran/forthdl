! The circuit as arrays of records, and the operations that append to it.
module forthdl_netlist
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    private

    public :: signal, register, wire, signed, signed_signal, memory, component
    public :: begin_circuit, end_circuit, elaborate, place
    public :: input, output, constant, named, extend, choose
    public :: merge, shiftl, shiftr, shifta, width
    public :: operator(+), operator(-), operator(//), assignment(=)
    public :: operator(.and.), operator(.or.), operator(.neqv.), operator(.not.)
    public :: operator(==), operator(/=)
    public :: operator(<), operator(<=), operator(>), operator(>=)

    public :: circuit, node, memory_record, name_length
    public :: op_constant, op_input, op_wire, op_register, op_add, op_subtract
    public :: op_and, op_or, op_xor, op_not, op_equal, op_less, op_less_signed
    public :: op_select, op_shiftl, op_shiftr, op_shifta, op_join, op_slice
    public :: op_zero_extend, op_sign_extend, op_read_sync, op_read_async
    public :: op_write, op_output, is_stored

    integer, parameter :: name_length = 60

    enum, bind(c)
        enumerator :: op_constant = 1, op_input, op_wire, op_register
        enumerator :: op_add, op_subtract, op_and, op_or, op_xor, op_not
        enumerator :: op_equal, op_less, op_less_signed, op_select
        enumerator :: op_shiftl, op_shiftr, op_shifta, op_join, op_slice
        enumerator :: op_zero_extend, op_sign_extend
        enumerator :: op_read_sync, op_read_async, op_write, op_output
    end enum

    character(len=*), parameter :: op_name(25) = [character(len=10) :: &
        'constant', 'input', 'wire', 'register', '+', '-', '.and.', '.or.', &
        '.neqv.', '.not.', '==', '<', 'signed <', 'merge', 'shiftl', &
        'shiftr', 'shifta', '//', 'bits', 'extend', 'extend', 'read_sync', &
        'read', 'write', 'output']

    ! These would be read as keywords in the exported Verilog.
    character(len=*), parameter :: keywords(*) = [character(len=12) :: &
        'always', 'and', 'assign', 'automatic', 'begin', 'bit', 'break', &
        'buf', 'byte', 'case', 'casex', 'casez', 'cell', 'checker', 'class', &
        'clock', 'config', 'const', 'continue', 'cover', 'deassign', &
        'default', 'defparam', 'design', 'disable', 'do', 'edge', 'else', &
        'end', 'endcase', 'endfunction', 'endmodule', 'endtask', 'enum', &
        'event', 'export', 'extern', 'final', 'for', 'force', 'forever', &
        'fork', 'function', 'generate', 'genvar', 'if', 'iff', 'import', &
        'initial', 'inout', 'input', 'inside', 'instance', 'int', &
        'integer', 'interface', 'join', 'large', 'liblist', 'library', &
        'local', 'localparam', 'logic', 'longint', 'medium', 'modport', &
        'module', 'nand', 'negedge', 'new', 'nor', 'not', 'null', 'or', &
        'output', 'package', 'packed', 'parameter', 'posedge', 'priority', &
        'program', 'property', 'protected', 'pull0', 'pull1', 'pure', &
        'rand', 'real', 'realtime', 'ref', 'reg', 'release', 'repeat', &
        'reset', 'return', 'scalared', 'sequence', 'shortint', 'signed', &
        'small', 'specify', 'static', 'string', 'strong', 'strong0', &
        'strong1', 'struct', 'super', 'supply0', 'supply1', 'table', &
        'tagged', 'task', 'this', 'time', 'tran', 'tri', 'tri0', 'tri1', &
        'triand', 'trior', 'trireg', 'type', 'typedef', 'union', 'unique', &
        'unsigned', 'use', 'var', 'vectored', 'virtual', 'void', 'wait', &
        'wand', 'weak', 'weak0', 'weak1', 'while', 'wildcard', 'wire', &
        'with', 'wor', 'xnor', 'xor']

    type :: node
        integer :: op = 0
        integer :: width = 0
        integer :: arg(4) = 0           ! nodes, 0 = absent
        integer :: memory = 0
        integer(int64) :: value = 0     ! constant, reset value, lowest bit of a slice
        character(len=name_length) :: name = ''
    end type node

    type :: memory_record
        character(len=name_length) :: name = ''
        integer :: words = 0
        integer :: width = 0
        integer :: writer = 0           ! node
    end type memory_record

    type :: circuit
        character(len=name_length) :: name = ''
        integer :: count = 0
        type(node), allocatable :: nodes(:)
        integer :: memory_count = 0
        type(memory_record), allocatable :: memories(:)
        integer, allocatable :: order(:) ! nodes with an effect, arguments first
        integer :: error_count = 0
        character(len=240), allocatable :: errors(:)
    end type circuit

    ! What users hold is a number into the arrays, so copies and function results
    ! own nothing.
    type :: signal
        private
        integer :: id = 0
        integer :: circuit = 0
    contains
        procedure :: bits => slice
        procedure :: bit
    end type signal

    ! The left-hand side of an assignment that connects hardware.
    type :: driver
        private
        integer :: id = 0
        integer :: circuit = 0
    end type driver

    type, extends(signal) :: register
        type(driver) :: next
    end type register

    type, extends(signal) :: wire
        type(driver) :: value
    end type wire

    ! A signal read as two's complement. Only operations that depend on the sign
    ! accept it.
    type :: signed_signal
        private
        type(signal) :: pattern
    end type signed_signal

    type :: memory
        private
        integer :: id = 0
        integer :: circuit = 0
    contains
        procedure :: read => read_async
        procedure :: read_sync
        procedure :: write => write_sync
    end type memory

    ! A part of a circuit: its components are the ports.
    type, abstract :: component
    contains
        procedure(build_part), deferred :: build
    end type component

    abstract interface
        subroutine build_part(self)
            import :: component
            class(component), intent(inout) :: self
        end subroutine build_part
    end interface

    ! An operator sees only its operands, so the circuit under construction is here.
    type(circuit), save :: now
    integer, save :: serial = 0
    logical, save :: is_open = .false.
    logical, save :: keep = .false.
    character(len=name_length), save :: prefix = ''

    interface constant
        module procedure constant_default, constant_int64
    end interface

    interface register
        module procedure register_default, register_int64
    end interface

    interface wire
        module procedure new_wire
    end interface

    interface memory
        module procedure new_memory
    end interface

    interface signed
        module procedure as_signed
    end interface

    interface extend
        module procedure zero_extend, sign_extend
    end interface

    interface merge
        module procedure select_signal, select_or_integer, select_integer_or
    end interface

    interface shiftl
        module procedure shiftl_signal, shiftl_integer
    end interface

    interface shiftr
        module procedure shiftr_signal, shiftr_integer
    end interface

    interface shifta
        module procedure shifta_signal, shifta_integer
    end interface

    interface operator(+)
        module procedure add, add_integer
    end interface

    interface operator(-)
        module procedure subtract, subtract_integer, negate
    end interface

    interface operator(//)
        module procedure join
    end interface

    interface operator(.and.)
        module procedure and_signal
    end interface

    interface operator(.or.)
        module procedure or_signal
    end interface

    interface operator(.neqv.)
        module procedure xor_signal
    end interface

    interface operator(.not.)
        module procedure not_signal
    end interface

    interface operator(==)
        module procedure equal, equal_integer
    end interface

    interface operator(/=)
        module procedure unequal, unequal_integer
    end interface

    interface operator(<)
        module procedure less, less_integer, less_signed
    end interface

    interface operator(<=)
        module procedure less_equal, less_equal_integer, less_equal_signed
    end interface

    interface operator(>)
        module procedure greater, greater_integer, greater_signed
    end interface

    interface operator(>=)
        module procedure greater_equal, greater_equal_integer, greater_equal_signed
    end interface

    interface assignment(=)
        module procedure drive, drive_integer, signal_of_register, signal_of_wire
    end interface

contains

    ! Start and end

    ! With keep_errors, errors are collected in the circuit. Without it the first one
    ! stops the program inside the faulty call, where the backtrace points to.
    subroutine begin_circuit(name, keep_errors)
        character(len=*), intent(in) :: name
        logical, intent(in), optional :: keep_errors
        type(circuit) :: empty

        now = empty
        allocate (now%nodes(256), now%memories(8), now%errors(8))
        serial = serial + 1
        is_open = .true.
        keep = .false.
        if (present(keep_errors)) keep = keep_errors
        prefix = ''
        now%name = full_name(name)
    end subroutine begin_circuit

    subroutine end_circuit(c)
        type(circuit), intent(out) :: c
        integer :: i

        if (.not. is_open) error stop 'FortHDL: end_circuit without begin_circuit'
        do i = 1, now%count
            if (now%nodes(i)%arg(1) /= 0) cycle
            if (now%nodes(i)%op == op_wire) &
                call fail('wire '//trim(now%nodes(i)%name)//' is not driven')
            if (now%nodes(i)%op == op_register) &
                call fail('register '//trim(now%nodes(i)%name)//' has no next value')
        end do
        call move_names(now)
        call sort_nodes(now)
        if (now%error_count == 0) call name_nodes(now)
        c = now
        is_open = .false.
    end subroutine end_circuit

    subroutine elaborate(part, name, c)
        class(component), intent(inout) :: part
        character(len=*), intent(in) :: name
        type(circuit), intent(out) :: c

        call begin_circuit(name)
        call part%build()
        call end_circuit(c)
    end subroutine elaborate

    ! Build a component inside another one. Its names begin with the given name.
    subroutine place(part, name)
        class(component), intent(inout) :: part
        character(len=*), intent(in) :: name
        character(len=name_length) :: outer

        outer = prefix
        prefix = trim(full_name(name))//'_'
        call part%build()
        prefix = outer
    end subroutine place

    ! Sources and sinks

    type(signal) function input(name, width)
        character(len=*), intent(in) :: name
        integer, intent(in) :: width

        input = new_node(op_input, checked_width(width), name=full_name(name))
    end function input

    subroutine output(name, value)
        character(len=*), intent(in) :: name
        class(signal), intent(in) :: value
        type(signal) :: ignored

        ignored = new_node(op_output, width_of(value), [value%id], full_name(name))
    end subroutine output

    type(signal) function constant_int64(value, width) result(r)
        integer(int64), intent(in) :: value
        integer, intent(in) :: width

        r = new_node(op_constant, checked_width(width))
        if (.not. fits(value, now%nodes(r%id)%width)) then
            call fail('constant '//text(value)//' does not fit into '// &
                text(int(width, int64))//' bits')
        else
            now%nodes(r%id)%value = value
        end if
    end function constant_int64

    type(signal) function constant_default(value, width) result(r)
        integer, intent(in) :: value, width

        r = constant_int64(int(value, int64), width)
    end function constant_default

    ! The value under a name that all outputs of the circuit keep.
    type(signal) function named(name, value)
        character(len=*), intent(in) :: name
        class(signal), intent(in) :: value

        named = new_node(op_wire, width_of(value), [value%id], full_name(name))
    end function named

    ! A value that is used before it is known: drive it once with w%value = ...
    type(wire) function new_wire(name, width) result(w)
        character(len=*), intent(in) :: name
        integer, intent(in) :: width

        w%signal = new_node(op_wire, checked_width(width), name=full_name(name))
        w%value = driver(w%id, serial)
    end function new_wire

    ! Changes at the clock edge to what r%next = ... says, which is given once.
    type(register) function register_int64(name, width, reset) result(r)
        character(len=*), intent(in) :: name
        integer, intent(in) :: width
        integer(int64), intent(in) :: reset

        r%signal = new_node(op_register, checked_width(width), name=full_name(name))
        r%next = driver(r%id, serial)
        if (.not. fits(reset, now%nodes(r%id)%width)) then
            call fail('reset value '//text(reset)//' of '//trim(name)// &
                ' does not fit into '//text(int(width, int64))//' bits')
        else
            now%nodes(r%id)%value = reset
        end if
    end function register_int64

    type(register) function register_default(name, width, reset) result(r)
        character(len=*), intent(in) :: name
        integer, intent(in) :: width
        integer, intent(in), optional :: reset
        integer(int64) :: value

        value = 0
        if (present(reset)) value = reset
        r = register_int64(name, width, value)
    end function register_default

    subroutine drive(target, value)
        type(driver), intent(inout) :: target
        class(signal), intent(in) :: value
        character(len=:), allocatable :: name

        if (target%id == 0 .or. target%circuit /= serial) then
            call fail('assignment to a wire or register that was not created')
            return
        end if
        name = trim(now%nodes(target%id)%name)
        if (now%nodes(target%id)%arg(1) /= 0) then
            call fail(name//' is driven twice, first by '// &
                describe(now%nodes(target%id)%arg(1)))
        else if (width_of(value) /= now%nodes(target%id)%width) then
            call fail(name//' has '//bit_count(target%id)//', but its value '// &
                describe(value%id)//' has '//bit_count(value%id))
            now%nodes(target%id)%arg(1) = target%id
        else
            now%nodes(target%id)%arg(1) = value%id
        end if
    end subroutine drive

    subroutine drive_integer(target, value)
        type(driver), intent(inout) :: target
        integer, intent(in) :: value

        if (target%id == 0 .or. target%circuit /= serial) then
            call fail('assignment to a wire or register that was not created')
            return
        end if
        call drive(target, constant(value, now%nodes(target%id)%width))
    end subroutine drive_integer

    subroutine signal_of_register(a, b)
        type(signal), intent(inout) :: a
        type(register), intent(in) :: b

        a = b%signal
    end subroutine signal_of_register

    subroutine signal_of_wire(a, b)
        type(signal), intent(inout) :: a
        type(wire), intent(in) :: b

        a = b%signal
    end subroutine signal_of_wire

    ! Memories

    type(memory) function new_memory(name, words, width) result(m)
        character(len=*), intent(in) :: name
        integer, intent(in) :: words, width
        type(memory_record), allocatable :: more(:)

        if (words < 2 .or. popcnt(words) /= 1) &
            call fail('memory '//trim(name)//': the number of words is no power of 2')
        if (now%memory_count == size(now%memories)) then
            allocate (more(2*now%memory_count))
            more(:now%memory_count) = now%memories
            call move_alloc(more, now%memories)
        end if
        now%memory_count = now%memory_count + 1
        m%id = now%memory_count
        m%circuit = serial
        now%memories(m%id) = memory_record(full_name(name), max(words, 2), &
            checked_width(width), 0)
    end function new_memory

    ! The word at the address in the same cycle, as in small distributed memories.
    type(signal) function read_async(self, address) result(r)
        class(memory), intent(in) :: self
        class(signal), intent(in) :: address

        r = read_port(self, op_read_async, address, '')
    end function read_async

    ! The word at the address one cycle later, as in block memories. A write in the
    ! same cycle is not seen.
    type(signal) function read_sync(self, name, address) result(r)
        class(memory), intent(in) :: self
        character(len=*), intent(in) :: name
        class(signal), intent(in) :: address

        r = read_port(self, op_read_sync, address, full_name(name))
    end function read_sync

    type(signal) function read_port(m, op, address, name) result(r)
        class(memory), intent(in) :: m
        integer, intent(in) :: op
        class(signal), intent(in) :: address
        character(len=*), intent(in) :: name

        if (.not. is_memory(m)) then
            r = new_node(op_constant, 1)
            return
        end if
        call check_address(m, address)
        r = new_node(op, now%memories(m%id)%width, [address%id], name)
        now%nodes(r%id)%memory = m%id
    end function read_port

    ! At the clock edge, if enable is 1. Each bit of bytes selects 8 bits of the data.
    subroutine write_sync(self, address, data, enable, bytes)
        class(memory), intent(in) :: self
        class(signal), intent(in) :: address, data, enable
        class(signal), intent(in), optional :: bytes
        type(signal) :: w
        character(len=:), allocatable :: name

        if (.not. is_memory(self)) return
        name = 'memory '//trim(now%memories(self%id)%name)
        call check_address(self, address)
        if (width_of(data) /= now%memories(self%id)%width) &
            call fail(name//': the data '//describe(data%id)//' has '// &
                bit_count(data%id))
        if (width_of(enable) /= 1) &
            call fail(name//': enable '//describe(enable%id)//' has '// &
                bit_count(enable%id))
        if (now%memories(self%id)%writer /= 0) call fail(name//' is written twice')
        w = new_node(op_write, width_of(data), [address%id, data%id, enable%id])
        now%nodes(w%id)%memory = self%id
        if (present(bytes)) then
            if (8*width_of(bytes) /= width_of(data)) &
                call fail(name//': bytes '//describe(bytes%id)//' has '// &
                    bit_count(bytes%id)//' for data of '//bit_count(data%id))
            now%nodes(w%id)%arg(4) = bytes%id
        end if
        now%memories(self%id)%writer = w%id
    end subroutine write_sync

    logical function is_memory(m)
        class(memory), intent(in) :: m

        is_memory = m%id /= 0 .and. m%circuit == serial
        if (.not. is_memory) call fail('use of a memory that was not created')
    end function is_memory

    subroutine check_address(m, address)
        class(memory), intent(in) :: m
        class(signal), intent(in) :: address

        if (width_of(address) /= trailz(now%memories(m%id)%words)) &
            call fail('memory '//trim(now%memories(m%id)%name)//' has '// &
                text(int(now%memories(m%id)%words, int64))//' words, but address '// &
                describe(address%id)//' has '//bit_count(address%id))
    end subroutine check_address

    ! Operations on bits

    ! Bits high to low, both included, as in processor manuals.
    type(signal) function slice(self, high, low) result(r)
        class(signal), intent(in) :: self
        integer, intent(in) :: high, low

        if (low < 0 .or. high < low .or. high >= width_of(self)) then
            call fail('bits '//text(int(high, int64))//' to '// &
                text(int(low, int64))//' of '//describe(self%id)//', which has '// &
                bit_count(self%id))
            r = new_node(op_constant, 1)
            return
        end if
        if (high - low + 1 == width_of(self)) then
            r%id = self%id
            r%circuit = self%circuit
            return
        end if
        r = new_node(op_slice, high - low + 1, [self%id])
        now%nodes(r%id)%value = low
    end function slice

    type(signal) function bit(self, number) result(r)
        class(signal), intent(in) :: self
        integer, intent(in) :: number

        r = slice(self, number, number)
    end function bit

    type(signal) function join(high, low) result(r)
        class(signal), intent(in) :: high, low

        r = new_node(op_join, checked_width(width_of(high) + width_of(low)), &
            [high%id, low%id])
    end function join

    type(signed_signal) function as_signed(pattern) result(r)
        class(signal), intent(in) :: pattern

        r%pattern%id = pattern%id
        r%pattern%circuit = pattern%circuit
    end function as_signed

    type(signal) function zero_extend(a, width) result(r)
        class(signal), intent(in) :: a
        integer, intent(in) :: width

        call check_extension(a, width)
        r%id = a%id
        r%circuit = a%circuit
        if (width > width_of(a)) &
            r = new_node(op_zero_extend, checked_width(width), [a%id])
    end function zero_extend

    type(signal) function sign_extend(a, width) result(r)
        type(signed_signal), intent(in) :: a
        integer, intent(in) :: width

        call check_extension(a%pattern, width)
        r%id = a%pattern%id
        r%circuit = a%pattern%circuit
        if (width > width_of(a%pattern)) &
            r = new_node(op_sign_extend, checked_width(width), [a%pattern%id])
    end function sign_extend

    subroutine check_extension(a, width)
        class(signal), intent(in) :: a
        integer, intent(in) :: width

        if (width < width_of(a)) call fail('extend to '//text(int(width, int64))// &
            ' bits: '//describe(a%id)//' has already '//bit_count(a%id))
    end subroutine check_extension

    ! Selection

    type(signal) function select_signal(tsource, fsource, mask) result(r)
        class(signal), intent(in) :: tsource, fsource, mask

        if (width_of(mask) /= 1) call fail('merge: the condition '// &
            describe(mask%id)//' has '//bit_count(mask%id))
        call check_equal_widths(op_select, tsource, fsource)
        r = new_node(op_select, width_of(tsource), [mask%id, tsource%id, fsource%id])
    end function select_signal

    type(signal) function select_or_integer(tsource, fsource, mask) result(r)
        class(signal), intent(in) :: tsource, mask
        integer, intent(in) :: fsource

        r = select_signal(tsource, constant(fsource, width_of(tsource)), mask)
    end function select_or_integer

    type(signal) function select_integer_or(tsource, fsource, mask) result(r)
        integer, intent(in) :: tsource
        class(signal), intent(in) :: fsource, mask

        r = select_signal(constant(tsource, width_of(fsource)), fsource, mask)
    end function select_integer_or

    ! values(index + 1). The index can reach every value and no other place.
    type(signal) function choose(index, values) result(r)
        class(signal), intent(in) :: index
        type(signal), intent(in) :: values(:)
        type(signal) :: level(size(values))
        integer :: i, b, n

        r = values(1)
        n = size(values)
        if (width_of(index) > 16) then
            call fail('choose: the index '//describe(index%id)//' has '// &
                bit_count(index%id))
            return
        else if (n /= 2**width_of(index)) then
            call fail('choose: '//text(int(n, int64))//' values for the index '// &
                describe(index%id)//' of '//bit_count(index%id))
            return
        end if
        level = values
        do b = 0, width_of(index) - 1
            n = n/2
            do i = 1, n
                level(i) = select_signal(level(2*i), level(2*i - 1), index%bit(b))
            end do
        end do
        r = level(1)
    end function choose

    ! Arithmetic and logic. Results have the width of the operands.

    type(signal) function add(a, b) result(r)
        class(signal), intent(in) :: a, b

        r = binary(op_add, a, b)
    end function add

    type(signal) function add_integer(a, b) result(r)
        class(signal), intent(in) :: a
        integer, intent(in) :: b

        r = add(a, constant(b, width_of(a)))
    end function add_integer

    type(signal) function subtract(a, b) result(r)
        class(signal), intent(in) :: a, b

        r = binary(op_subtract, a, b)
    end function subtract

    type(signal) function subtract_integer(a, b) result(r)
        class(signal), intent(in) :: a
        integer, intent(in) :: b

        r = subtract(a, constant(b, width_of(a)))
    end function subtract_integer

    type(signal) function negate(a) result(r)
        class(signal), intent(in) :: a

        r = subtract(constant(0, width_of(a)), a)
    end function negate

    type(signal) function and_signal(a, b) result(r)
        class(signal), intent(in) :: a, b

        r = binary(op_and, a, b)
    end function and_signal

    type(signal) function or_signal(a, b) result(r)
        class(signal), intent(in) :: a, b

        r = binary(op_or, a, b)
    end function or_signal

    type(signal) function xor_signal(a, b) result(r)
        class(signal), intent(in) :: a, b

        r = binary(op_xor, a, b)
    end function xor_signal

    type(signal) function not_signal(a) result(r)
        class(signal), intent(in) :: a

        r = new_node(op_not, width_of(a), [a%id])
    end function not_signal

    ! Shifts by any amount. shiftl and shiftr fill with 0, shifta with the highest bit.

    type(signal) function shiftl_signal(i, shift) result(r)
        class(signal), intent(in) :: i, shift

        r = new_node(op_shiftl, width_of(i), [i%id, shift%id])
    end function shiftl_signal

    type(signal) function shiftl_integer(i, shift) result(r)
        class(signal), intent(in) :: i
        integer, intent(in) :: shift

        r = shiftl_signal(i, constant(shift, 7))
    end function shiftl_integer

    type(signal) function shiftr_signal(i, shift) result(r)
        class(signal), intent(in) :: i, shift

        r = new_node(op_shiftr, width_of(i), [i%id, shift%id])
    end function shiftr_signal

    type(signal) function shiftr_integer(i, shift) result(r)
        class(signal), intent(in) :: i
        integer, intent(in) :: shift

        r = shiftr_signal(i, constant(shift, 7))
    end function shiftr_integer

    type(signal) function shifta_signal(i, shift) result(r)
        class(signal), intent(in) :: i, shift

        r = new_node(op_shifta, width_of(i), [i%id, shift%id])
    end function shifta_signal

    type(signal) function shifta_integer(i, shift) result(r)
        class(signal), intent(in) :: i
        integer, intent(in) :: shift

        r = shifta_signal(i, constant(shift, 7))
    end function shifta_integer

    ! Comparisons. Without signed(...) the numbers are at least 0.

    type(signal) function equal(a, b) result(r)
        class(signal), intent(in) :: a, b

        r = binary(op_equal, a, b)
    end function equal

    type(signal) function equal_integer(a, b) result(r)
        class(signal), intent(in) :: a
        integer, intent(in) :: b

        r = equal(a, constant(b, width_of(a)))
    end function equal_integer

    type(signal) function unequal(a, b) result(r)
        class(signal), intent(in) :: a, b

        r = not_signal(equal(a, b))
    end function unequal

    type(signal) function unequal_integer(a, b) result(r)
        class(signal), intent(in) :: a
        integer, intent(in) :: b

        r = unequal(a, constant(b, width_of(a)))
    end function unequal_integer

    type(signal) function less(a, b) result(r)
        class(signal), intent(in) :: a, b

        r = binary(op_less, a, b)
    end function less

    type(signal) function less_integer(a, b) result(r)
        class(signal), intent(in) :: a
        integer, intent(in) :: b

        r = less(a, constant(b, width_of(a)))
    end function less_integer

    type(signal) function less_equal(a, b) result(r)
        class(signal), intent(in) :: a, b

        r = not_signal(less(b, a))
    end function less_equal

    type(signal) function less_equal_integer(a, b) result(r)
        class(signal), intent(in) :: a
        integer, intent(in) :: b

        r = less_equal(a, constant(b, width_of(a)))
    end function less_equal_integer

    type(signal) function greater(a, b) result(r)
        class(signal), intent(in) :: a, b

        r = less(b, a)
    end function greater

    type(signal) function greater_integer(a, b) result(r)
        class(signal), intent(in) :: a
        integer, intent(in) :: b

        r = greater(a, constant(b, width_of(a)))
    end function greater_integer

    type(signal) function greater_equal(a, b) result(r)
        class(signal), intent(in) :: a, b

        r = not_signal(less(a, b))
    end function greater_equal

    type(signal) function greater_equal_integer(a, b) result(r)
        class(signal), intent(in) :: a
        integer, intent(in) :: b

        r = greater_equal(a, constant(b, width_of(a)))
    end function greater_equal_integer

    type(signal) function less_signed(a, b) result(r)
        type(signed_signal), intent(in) :: a, b

        r = binary(op_less_signed, a%pattern, b%pattern)
    end function less_signed

    type(signal) function less_equal_signed(a, b) result(r)
        type(signed_signal), intent(in) :: a, b

        r = not_signal(less_signed(b, a))
    end function less_equal_signed

    type(signal) function greater_signed(a, b) result(r)
        type(signed_signal), intent(in) :: a, b

        r = less_signed(b, a)
    end function greater_signed

    type(signal) function greater_equal_signed(a, b) result(r)
        type(signed_signal), intent(in) :: a, b

        r = not_signal(less_signed(a, b))
    end function greater_equal_signed

    ! Construction and checks

    type(signal) function binary(op, a, b) result(r)
        integer, intent(in) :: op
        class(signal), intent(in) :: a, b

        call check_equal_widths(op, a, b)
        r = new_node(op, width_of(a), [a%id, b%id])
        if (any(op == [op_equal, op_less, op_less_signed])) now%nodes(r%id)%width = 1
    end function binary

    type(signal) function new_node(op, width, args, name) result(r)
        integer, intent(in) :: op, width
        integer, intent(in), optional :: args(:)
        character(len=*), intent(in), optional :: name
        type(node), allocatable :: more(:)

        if (.not. is_open) error stop 'FortHDL: no circuit was begun'
        if (now%count == size(now%nodes)) then
            allocate (more(2*now%count))
            more(:now%count) = now%nodes
            call move_alloc(more, now%nodes)
        end if
        now%count = now%count + 1
        r%id = now%count
        r%circuit = serial
        now%nodes(r%id)%op = op
        now%nodes(r%id)%width = max(width, 1)
        if (present(name)) now%nodes(r%id)%name = name
        if (present(args)) now%nodes(r%id)%arg(:size(args)) = args
    end function new_node

    integer function width(a)
        class(signal), intent(in) :: a

        width = width_of(a)
    end function width

    ! Every operation asks for the width, so this finds signals without a value. Their
    ! width is 0, which is reported only once.
    integer function width_of(a)
        class(signal), intent(in) :: a

        width_of = 0
        if (a%id == 0 .or. a%circuit /= serial) then
            call fail('use of a signal that has no value in this circuit')
        else
            width_of = now%nodes(a%id)%width
        end if
    end function width_of

    integer function checked_width(width)
        integer, intent(in) :: width

        checked_width = min(max(width, 1), 64)
        if (checked_width /= width) call fail('a width of '// &
            text(int(width, int64))//' bits, possible are 1 to 64')
    end function checked_width

    subroutine check_equal_widths(op, a, b)
        integer, intent(in) :: op
        class(signal), intent(in) :: a, b

        if (width_of(a) == 0 .or. width_of(b) == 0) return
        if (width_of(a) /= width_of(b)) call fail('different widths in '// &
            trim(op_name(op))//': '//describe(a%id)//' has '//bit_count(a%id)// &
            ', '//describe(b%id)//' has '//bit_count(b%id))
    end subroutine check_equal_widths

    logical function fits(value, width)
        integer(int64), intent(in) :: value
        integer, intent(in) :: width

        fits = width == 64
        if (.not. fits) fits = shiftr(value, width) == 0
    end function fits

    ! Names are letters, digits and single underscores, different also without regard
    ! to case, so that Fortran, Verilog and wave viewers can keep them unchanged.
    function full_name(name)
        character(len=*), intent(in) :: name
        character(len=name_length) :: full_name
        character(len=*), parameter :: letters = &
            'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ'
        integer :: i

        full_name = trim(prefix)//name
        if (len_trim(name) == 0) then
            call fail('an empty name')
        else if (len_trim(prefix) + len_trim(name) > name_length - 10) then
            call fail('the name '//trim(prefix)//trim(name)//' is too long')
        else if (verify(name(1:1), letters) /= 0 .or. &
            verify(trim(name), letters//'0123456789_') /= 0 .or. &
            index(trim(full_name)//'_', '__') /= 0) then
            call fail('the name '//trim(name)//' is not made of letters, digits '// &
                'and single underscores')
        else if (any(keywords == lower(full_name))) then
            call fail('the name '//trim(name)//' is reserved')
        end if
        do i = 1, now%count
            if (lower(now%nodes(i)%name) == lower(full_name)) &
                call fail('the name '//trim(full_name)//' is used twice')
        end do
        do i = 1, now%memory_count
            if (lower(now%memories(i)%name) == lower(full_name)) &
                call fail('the name '//trim(full_name)//' is used twice')
        end do
    end function full_name

    function lower(a) result(b)
        character(len=*), intent(in) :: a
        character(len=len(a)) :: b
        integer :: i

        b = a
        do i = 1, len_trim(a)
            if (a(i:i) >= 'A' .and. a(i:i) <= 'Z') b(i:i) = achar(iachar(a(i:i)) + 32)
        end do
    end function lower

    subroutine fail(message)
        character(len=*), intent(in) :: message
        character(len=240), allocatable :: more(:)

        if (.not. keep) error stop 'FortHDL: '//message
        if (now%error_count == size(now%errors)) then
            allocate (more(2*now%error_count))
            more(:now%error_count) = now%errors
            call move_alloc(more, now%errors)
        end if
        now%error_count = now%error_count + 1
        now%errors(now%error_count) = message
    end subroutine fail

    ! The expression behind a node, down to names or three levels.
    recursive function describe(id, depth) result(s)
        integer, intent(in) :: id
        integer, intent(in), optional :: depth
        character(len=:), allocatable :: s
        integer :: left

        left = 3
        if (present(depth)) left = depth
        if (id == 0) then
            s = '?'
            return
        end if
        associate (n => now%nodes(id))
            if (n%name /= '') then
                s = trim(n%name)
            else if (n%op == op_constant) then
                s = text(n%value)
            else if (left == 0) then
                s = '...'
            else if (n%op == op_slice) then
                s = describe(n%arg(1), left - 1)//'%bits('// &
                    text(n%value + n%width - 1)//', '//text(n%value)//')'
            else if (n%op == op_read_async) then
                s = trim(now%memories(n%memory)%name)//'%read('// &
                    describe(n%arg(1), left - 1)//')'
            else if (n%op == op_select) then
                s = 'merge('//describe(n%arg(2), left - 1)//', '// &
                    describe(n%arg(3), left - 1)//', '// &
                    describe(n%arg(1), left - 1)//')'
            else if (n%arg(2) == 0) then
                s = trim(op_name(n%op))//'('//describe(n%arg(1), left - 1)//')'
            else
                s = '('//describe(n%arg(1), left - 1)//' '//trim(op_name(n%op))// &
                    ' '//describe(n%arg(2), left - 1)//')'
            end if
        end associate
    end function describe

    function bit_count(id) result(s)
        integer, intent(in) :: id
        character(len=:), allocatable :: s

        s = '? bits'
        if (id /= 0) s = text(int(now%nodes(id)%width, int64))//' bits'
    end function bit_count

    function text(value) result(s)
        integer(int64), intent(in) :: value
        character(len=:), allocatable :: s
        character(len=24) :: buffer

        write (buffer, '(i0)') value
        s = trim(buffer)
    end function text

    ! Order and names

    ! An operation that is only computed to be named gets the name itself.
    subroutine move_names(c)
        type(circuit), intent(inout) :: c
        character(len=name_length) :: name
        integer :: i, from

        do i = 1, c%count
            from = c%nodes(i)%arg(1)
            if (c%nodes(i)%op /= op_wire .or. from == 0) cycle
            if (c%nodes(from)%name /= '') cycle
            name = c%nodes(i)%name
            c%nodes(i) = c%nodes(from)
            c%nodes(i)%name = name
        end do
    end subroutine move_names

    ! Arguments before results. A register and a synchronous read give a stored value,
    ! so what they take is no argument in this sense, and any other cycle is an error.
    subroutine sort_nodes(c)
        type(circuit), intent(inout) :: c
        integer :: state(c%count), path(c%count), order(c%count)
        integer :: i, j, m, found, depth, done

        state = 0
        found = 0
        depth = 0
        do i = 1, c%count
            if (any(c%nodes(i)%op == [op_input, op_output])) call visit(i)
        end do
        ! The inputs of what is stored come later, and they can make more live.
        done = 0
        do while (done < found)
            done = done + 1
            i = order(done)
            if (is_stored(c%nodes(i)%op)) call visit(c%nodes(i)%arg(1))
            m = c%nodes(i)%memory
            if (m == 0) cycle
            j = c%memories(m)%writer
            if (j /= 0) call visit(j)
        end do
        allocate (c%order, source=order(:found))

    contains

        recursive subroutine visit(id)
            integer, intent(in) :: id
            integer :: k

            if (id == 0) return
            if (state(id) == 2) return
            if (state(id) == 1) then
                call report_loop(id)
                return
            end if
            state(id) = 1
            depth = depth + 1
            path(depth) = id
            if (.not. is_stored(c%nodes(id)%op)) then
                do k = 1, 4
                    call visit(c%nodes(id)%arg(k))
                end do
            end if
            depth = depth - 1
            state(id) = 2
            found = found + 1
            order(found) = id
        end subroutine visit

        subroutine report_loop(id)
            integer, intent(in) :: id
            character(len=:), allocatable :: s
            integer :: k, start

            s = ''
            start = findloc(path(:depth), id, 1)
            do k = depth, start, -1
                if (c%nodes(path(k))%name /= '') &
                    s = s//trim(c%nodes(path(k))%name)//' -> '
            end do
            k = index(s, ' -> ')
            call fail('combinational loop: '//s//s(:k - 1))
        end subroutine report_loop

    end subroutine sort_nodes

    pure logical function is_stored(op)
        integer, intent(in) :: op

        is_stored = op == op_register .or. op == op_read_sync
    end function is_stored

    ! A node without a name is called after the named one it is computed for, with a
    ! double underscore that users cannot write.
    subroutine name_nodes(c)
        type(circuit), intent(inout) :: c
        integer :: owner(c%count), parts(c%count)
        integer :: i, k, id, from

        owner = 0
        parts = 0
        do i = 1, size(c%order)
            id = c%order(i)
            if (is_stored(c%nodes(id)%op)) then
                from = c%nodes(id)%arg(1)
                if (from /= 0) owner(from) = id
            end if
        end do
        do i = size(c%order), 1, -1
            id = c%order(i)
            if (c%nodes(id)%name /= '') then
                owner(id) = id
            else if (c%nodes(id)%op == op_write) then
                owner(id) = id
                ! A write: what it needs is called after the memory.
                c%nodes(id)%name = c%memories(c%nodes(id)%memory)%name
            else
                parts(owner(id)) = parts(owner(id)) + 1
                c%nodes(id)%name = trim(c%nodes(owner(id))%name)//'__'// &
                    text(int(parts(owner(id)), int64))
            end if
            if (is_stored(c%nodes(id)%op)) cycle
            do k = 1, 4
                if (c%nodes(id)%arg(k) /= 0) owner(c%nodes(id)%arg(k)) = owner(id)
            end do
        end do
    end subroutine name_nodes
end module forthdl_netlist

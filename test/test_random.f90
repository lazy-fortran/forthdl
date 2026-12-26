! Random circuits with registers and a memory give the same outputs in every cycle in
! the interpreter, in the generated Fortran and in the exported Verilog under iverilog.
program test_random
    use, intrinsic :: iso_fortran_env, only: int64
    use forthdl
    implicit none

    integer, parameter :: circuits = 40, cycles = 120, outputs = 8, inputs = 3
    integer(int64) :: random = 2463534242_int64
    integer(int64) :: stimulus(0:inputs, cycles)
    type(circuit) :: c
    type(interpreter) :: sim
    character(len=:), allocatable :: folder, compiler
    character(len=16) :: digits(cycles, outputs, circuits)
    integer :: i, k, n, u, names = 0

    folder = environment('TMPDIR', '/tmp')//'/forthdl_random'
    compiler = environment('FC', 'gfortran')
    call run('rm -rf '//folder//' && mkdir -p '//folder)
    do i = 1, cycles
        do k = 1, inputs
            stimulus(k, i) = next_random()
            if (below(4_int64) == 0) stimulus(k, i) = below(5_int64) - 2
        end do
        stimulus(0, i) = merge(1, 0, i == 1 .or. i == cycles/2)
    end do
    do n = 1, circuits
        call build(n, c)
        call write_verilog(c, folder//'/'//circuit_name(n)//'.v')
        call write_fortran(c, folder//'/'//circuit_name(n)//'.f90')
        call sim%start(c)
        do i = 1, cycles
            do k = 1, inputs
                call sim%set(port('i', k), iand(stimulus(k, i), &
                    maskr(input_width(k), int64)))
            end do
            call sim%step(reset=stimulus(0, i) == 1)
            do k = 1, outputs
                write (digits(i, k, n), '(z16.16)') sim%get(port('o', k))
            end do
        end do
    end do
    open (newunit=u, file=folder//'/expected', action='write')
    do i = 1, cycles
        do n = 1, circuits
            write (u, '(i0,1x,i0,*(1x,a))') i, n, digits(i, :, n)
        end do
    end do
    close (u)
    call write_fortran_driver()
    call write_verilog_driver()
    call run('cd '//folder//' && '//compiler// &
        ' -O1 -fwrapv c*.f90 run.f90 -o run && ./run > fortran')
    call run('cd '//folder//' && cmp expected fortran')
    call run('cd '//folder//' && iverilog -g2005 -o runv run.v c*.v 2> log && ./runv'// &
        ' | tr a-f A-F > verilog')
    call run('cd '//folder//' && cmp expected verilog')
    print '(i0,a,i0,a)', circuits, ' circuits agree in ', cycles, ' cycles'

contains

    subroutine build(n, c)
        integer, intent(in) :: n
        type(circuit), intent(out) :: c
        integer, parameter :: registers = 4, operations = 60
        type(signal) :: pool(inputs + registers + 2*operations + 2)
        type(register) :: r(registers)
        type(memory) :: m
        integer :: count, k

        call begin_circuit(circuit_name(n))
        do k = 1, inputs
            pool(k) = input(port('i', k), input_width(k))
        end do
        do k = 1, registers
            r(k) = register(port('r', k), random_width(), reset=int(below(2_int64)))
            pool(inputs + k) = r(k)
        end do
        m = memory('m', 16, 32)
        count = inputs + registers + 2
        pool(count - 1) = m%read_sync('q', of_width(pool(:count - 2), 4))
        pool(count) = m%read(of_width(pool(:count - 2), 4))
        do k = 1, operations
            if (mod(k, 6) == 0) then
                call select_large(pool(:count), pool(count + 1), pool(count + 2))
                count = count + 2
            else
                pool(count + 1) = operation(pool(:count), random_width())
                count = count + 1
            end if
        end do
        do k = 1, registers
            r(k)%next = of_width(pool(:count), width(r(k)))
        end do
        call m%write(of_width(pool(:count), 4), of_width(pool(:count), 32), &
            of_width(pool(:count), 1), of_width(pool(:count), 4))
        do k = 1, outputs - 1
            call output(port('o', k), pool(count + 1 - k))
        end do
        call output(port('o', outputs), shifted(pool(1), n))
        call end_circuit(c)
    end subroutine build

    ! A selection between longer computations, and a value from inside one of them, which
    ! others can then use when it is not selected.
    subroutine select_large(pool, selected, inner)
        type(signal), intent(in) :: pool(:)
        type(signal), intent(out) :: selected, inner
        integer, parameter :: steps = 8
        type(signal) :: a(steps), b(steps)
        integer :: k

        a(1) = of_width(pool, 64)
        b(1) = of_width(pool, 64)
        do k = 2, steps
            a(k) = operation([pool, a(:k - 1), a(k - 1), a(k - 1)], 64)
            a(k) = a(k - 1) + of_width(a(k:k), 64)
            b(k) = operation([pool, b(:k - 1), b(k - 1), b(k - 1)], 64)
            b(k) = b(k - 1) .neqv. of_width(b(k:k), 64)
        end do
        selected = merge(a(steps), b(steps), of_width(pool, 1))
        inner = a(2 + int(below(int(steps - 1, int64))))
    end subroutine select_large

    ! Shift amounts around the width, which random circuits hardly reach.
    type(signal) function shifted(a, n) result(r)
        type(signal), intent(in) :: a
        integer, intent(in) :: n
        integer, parameter :: amounts(0:6) = [0, 1, 62, 63, 64, 65, 127]
        integer :: amount

        amount = amounts(mod(n/3, 7))
        select case (mod(n, 3))
        case (0)
            r = shiftl(a, amount)
        case (1)
            r = shiftr(a, amount)
        case default
            r = shifta(a, amount)
        end select
    end function shifted

    type(signal) function operation(pool, w) result(r)
        type(signal), intent(in) :: pool(:)
        integer, intent(in) :: w
        type(signal) :: a, b, n
        integer :: high

        a = of_width(pool, w)
        b = of_width(pool, w)
        n = of_width(pool, 1 + int(below(8_int64)))
        select case (below(20_int64))
        case (0)
            r = a + b
        case (1)
            r = a - b
        case (2)
            r = a .and. b
        case (3)
            r = a .or. b
        case (4)
            r = a .neqv. b
        case (5)
            r = .not. a
        case (6)
            r = a == b
        case (7)
            r = a < b
        case (8)
            r = signed(a) < signed(b)
        case (9)
            r = merge(a, b, n%bit(0))
        case (10)
            r = shiftl(a, n)
        case (11)
            r = shiftr(a, n)
        case (12)
            r = shifta(a, n)
        case (13)
            if (w == 1) then
                r = a//b
            else
                r = a%bits(w - 1, w/2)//b%bits(w/2 - 1, 0)
            end if
        case (14)
            high = int(below(int(w, int64)))
            r = a%bits(high, int(below(int(high + 1, int64))))
        case (15)
            r = extend(a, 64)
        case (16)
            r = extend(signed(a), 64)
        case (17)
            names = names + 1
            r = named('named_'//trim(text(names)), a + 1)
        case (18)
            r = signed(a) >= signed(b)
        case default
            r = merge(shifta(a, 1) + b, shiftr(b, 2) - a, a <= b)
        end select
    end function operation

    type(signal) function of_width(pool, w) result(r)
        type(signal), intent(in) :: pool(:)
        integer, intent(in) :: w
        integer :: low

        r = pool(1 + int(below(size(pool, kind=int64))))
        if (width(r) > w) then
            low = int(below(int(width(r) - w + 1, int64)))
            r = r%bits(low + w - 1, low)
        else if (width(r) < w .and. below(2_int64) == 0) then
            r = extend(r, w)
        else if (width(r) < w) then
            r = extend(signed(r), w)
        end if
    end function of_width

    integer function random_width()
        integer, parameter :: usual(6) = [1, 5, 8, 32, 63, 64]

        random_width = 1 + int(below(64_int64))
        if (below(2_int64) == 0) random_width = usual(1 + int(below(6_int64)))
    end function random_width

    integer function input_width(k)
        integer, intent(in) :: k
        integer, parameter :: widths(inputs) = [64, 9, 33]

        input_width = widths(k)
    end function input_width

    subroutine write_fortran_driver()
        integer :: u, n, k

        open (newunit=u, file=folder//'/run.f90', action='write')
        write (u, '(a)') 'program run'
        do n = 1, circuits
            write (u, '(a)') '  use '//circuit_name(n)//'_sim'
        end do
        write (u, '(a)') '  implicit none'
        write (u, '(a)') '  integer, parameter :: ik = selected_int_kind(18)'
        do n = 1, circuits
            write (u, '(a)') '  type('//circuit_name(n)//'_state) :: s'//trim(text(n))
        end do
        write (u, '(a,i0,a,i0,a)') '  integer(ik) :: d(0:', inputs, ', ', cycles, ')'
        write (u, '(a)') '  integer :: i, u'
        write (u, '(a)') '  open (newunit=u, file="stimulus")'
        write (u, '(a)') '  read (u, "(4(z16,1x))") d'
        do n = 1, circuits
            write (u, '(a)') '  call '//circuit_name(n)//'_start(s'//trim(text(n))//')'
        end do
        write (u, '(a,i0)') '  do i = 1, ', cycles
        do n = 1, circuits
            associate (s => 's'//trim(text(n))//'%')
                write (u, '(a)') '    '//s//'reset = d(0, i)'
                do k = 1, inputs
                    write (u, '(3a,i0,a,i0,a)') '    ', s//port('i', k), &
                        ' = ibits(d(', k, ', i), 0, ', input_width(k), ')'
                end do
                write (u, '(a)') '    call '//circuit_name(n)//'_run('// &
                    's'//trim(text(n))//', 1_ik)'
                write (u, '(a,i0,*(a))') '    print "(i0,1x,i0,*(1x,z16.16))", i, ', &
                    n, (', '//s//port('o', k), k=1, outputs)
            end associate
        end do
        write (u, '(a)') '  end do'
        write (u, '(a)') 'end program run'
        close (u)
        open (newunit=u, file=folder//'/stimulus', action='write')
        write (u, '(4(z16.16,1x))') stimulus
        close (u)
    end subroutine write_fortran_driver

    subroutine write_verilog_driver()
        integer :: u, n, k

        open (newunit=u, file=folder//'/run.v', action='write')
        write (u, '(a)') 'module run;'
        write (u, '(a,i0,a)') '  reg [63:0] d [0:', 4*cycles - 1, '];'
        write (u, '(a)') '  integer i; reg clock;'
        write (u, '(a)') '  wire reset = d[4*i][0];'
        do n = 1, circuits
            do k = 1, outputs
                write (u, '(a,i0,a,i0,a)') '  wire [63:0] o', n, '_', k, ';'
            end do
            write (u, '(a,i0,*(a))') '  '//circuit_name(n)//' u', n, &
                '(.clock(clock), .reset(reset)', (', .'//port('i', k)//'(d[4*i+'// &
                trim(text(k))//']['//trim(text(input_width(k) - 1))//':0])', &
                k=1, inputs), (', .'//port('o', k)//'(o'//trim(text(n))//'_'// &
                trim(text(k))//')', k=1, outputs), ');'
        end do
        write (u, '(a)') '  initial begin'
        write (u, '(a)') '    $readmemh("stimulus", d); clock = 0;'
        write (u, '(a,i0,a)') '    for (i = 0; i < ', cycles, '; i = i) begin'
        write (u, '(a)') '      #1;'
        do n = 1, circuits
            write (u, '(a,i0,*(a))') '      $display("%0d '//trim(text(n))// &
                repeat(' %h', outputs)//'", i + ', 1, &
                (', o'//trim(text(n))//'_'//trim(text(k)), k=1, outputs), ');'
        end do
        write (u, '(a)') '      clock = 1; #1; clock = 0; i = i + 1;'
        write (u, '(a)') '    end'
        write (u, '(a)') '  end'
        write (u, '(a)') 'endmodule'
        close (u)
    end subroutine write_verilog_driver

    function circuit_name(n) result(name)
        integer, intent(in) :: n
        character(len=3) :: name

        write (name, '(a,i2.2)') 'c', n
    end function circuit_name

    function port(kind, k) result(name)
        character(len=1), intent(in) :: kind
        integer, intent(in) :: k
        character(len=2) :: name

        write (name, '(a,i0)') kind, k
    end function port

    function text(k)
        integer, intent(in) :: k
        character(len=8) :: text

        write (text, '(i0)') k
    end function text

    function environment(name, default) result(value)
        character(len=*), intent(in) :: name, default
        character(len=:), allocatable :: value
        integer :: length

        call get_environment_variable(name, length=length)
        allocate (character(len=length) :: value)
        call get_environment_variable(name, value)
        if (length == 0) value = default
    end function environment

    subroutine run(command)
        character(len=*), intent(in) :: command
        integer :: status, failed

        call execute_command_line(command, exitstat=status, cmdstat=failed)
        if (status == 0 .and. failed == 0) return
        print '(2a)', 'failed: ', command
        error stop 1
    end subroutine run

    integer(int64) function below(limit)
        integer(int64), intent(in) :: limit

        below = modulo(next_random(), limit)
    end function below

    integer(int64) function next_random()
        random = ieor(random, shiftl(random, 13))
        random = ieor(random, shiftr(random, 7))
        random = ieor(random, shiftl(random, 17))
        next_random = random
    end function next_random
end program test_random

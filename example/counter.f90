! A counter that starts again after a limit, simulated and written as Verilog.
module counters
    use forthdl
    implicit none

    type, extends(component) :: counter
        integer :: limit = 9
        type(signal) :: enable        ! in
        type(signal) :: count, last   ! out
    contains
        procedure :: build
    end type counter

contains

    subroutine build(self)
        class(counter), intent(inout) :: self
        type(register) :: n

        n = register('n', 4)
        self%last = n == self%limit
        n%next = merge(merge(0, n + 1, self%last), n, self%enable)
        self%count = n
    end subroutine build
end module counters

program example_counter
    use, intrinsic :: iso_fortran_env, only: int64
    use forthdl
    use counters
    implicit none

    type(counter) :: ones, tens
    type(circuit) :: c
    type(interpreter) :: sim
    integer :: i

    call begin_circuit('two_digits')
    ones%enable = input('enable', 1)
    call place(ones, 'ones')
    tens%enable = ones%enable .and. ones%last
    call place(tens, 'tens')
    call output('digits', tens%count//ones%count)
    call end_circuit(c)

    call sim%start(c)
    call sim%set('enable', 1_int64)
    do i = 1, 43
        call sim%step()
    end do
    print '(z2.2)', sim%get('digits')
    call write_verilog(c, 'two_digits.v')
    call write_fortran(c, 'two_digits_sim.f90')
end program example_counter

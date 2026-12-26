! Slow reference simulation: every operation follows its definition bit by bit.
module forthdl_interpreter
    use, intrinsic :: iso_fortran_env, only: int64
    use forthdl_netlist
    implicit none
    private
    public :: interpreter

    type :: contents
        integer(int64), allocatable :: word(:)
    end type contents

    type :: interpreter
        type(circuit), private :: c
        logical, allocatable, private :: bit(:, :)      ! bit 0 to 63, node
        type(contents), allocatable, private :: memories(:)
    contains
        procedure :: start
        procedure :: set
        procedure :: get
        procedure :: evaluate
        procedure :: step
    end type interpreter

contains

    subroutine start(self, c)
        class(interpreter), intent(inout) :: self
        type(circuit), intent(in) :: c
        integer :: i

        self%c = c
        if (allocated(self%bit)) deallocate (self%bit)
        allocate (self%bit(0:63, c%count), source=.false.)
        if (allocated(self%memories)) deallocate (self%memories)
        allocate (self%memories(c%memory_count))
        do i = 1, c%memory_count
            allocate (self%memories(i)%word(0:c%memories(i)%words - 1), source=0_int64)
        end do
        do i = 1, c%count
            if (any(c%nodes(i)%op == [op_register, op_constant])) &
                self%bit(:, i) = to_bits(c%nodes(i)%value)
        end do
    end subroutine start

    subroutine set(self, name, value)
        class(interpreter), intent(inout) :: self
        character(len=*), intent(in) :: name
        integer(int64), intent(in) :: value

        self%bit(:, find(self%c, name)) = to_bits(value)
    end subroutine set

    integer(int64) function get(self, name)
        class(interpreter), intent(in) :: self
        character(len=*), intent(in) :: name

        get = to_integer(self%bit(:, find(self%c, name)))
    end function get

    integer function find(c, name)
        type(circuit), intent(in) :: c
        character(len=*), intent(in) :: name

        do find = 1, c%count
            if (c%nodes(find)%name == name) return
        end do
        error stop 'FortHDL: no signal '//name
    end function find

    ! All values within the present cycle.
    subroutine evaluate(self)
        class(interpreter), intent(inout) :: self
        integer :: i, id, address

        do i = 1, size(self%c%order)
            id = self%c%order(i)
            associate (n => self%c%nodes(id))
                select case (n%op)
                case (op_constant, op_input, op_register, op_read_sync, op_write)
                case (op_read_async)
                    address = int(to_integer(self%bit(:, n%arg(1))))
                    self%bit(:, id) = to_bits(self%memories(n%memory)%word(address))
                case default
                    self%bit(:, id) = result_of(n, self%c%nodes(n%arg(1))%width, &
                        self%bit(:, n%arg(1)), self%bit(:, max(n%arg(2), 1)), &
                        self%bit(:, max(n%arg(3), 1)))
                end select
            end associate
        end do
    end subroutine evaluate

    ! One clock cycle. Afterwards registers have their new values, everything else still
    ! has the values from before the clock edge.
    subroutine step(self, reset)
        class(interpreter), intent(inout) :: self
        logical, intent(in), optional :: reset
        logical, allocatable :: new(:, :)
        logical :: word(0:63), is_reset
        integer :: i, k, id, address

        is_reset = .false.
        if (present(reset)) is_reset = reset
        call self%evaluate()
        allocate (new, source=self%bit)
        do i = 1, size(self%c%order)
            id = self%c%order(i)
            associate (n => self%c%nodes(id))
                if (n%op == op_register) new(:, id) = self%bit(:, n%arg(1))
                if (n%op == op_register .and. is_reset) new(:, id) = to_bits(n%value)
                if (n%op == op_read_sync) then
                    address = int(to_integer(self%bit(:, n%arg(1))))
                    new(:, id) = to_bits(self%memories(n%memory)%word(address))
                end if
            end associate
        end do
        do i = 1, size(self%c%order)
            associate (n => self%c%nodes(self%c%order(i)))
                if (n%op /= op_write) cycle
                if (.not. self%bit(0, n%arg(3))) cycle
                address = int(to_integer(self%bit(:, n%arg(1))))
                word = to_bits(self%memories(n%memory)%word(address))
                do k = 0, n%width - 1
                    if (n%arg(4) /= 0) then
                        if (.not. self%bit(k/8, n%arg(4))) cycle
                    end if
                    word(k) = self%bit(k, n%arg(2))
                end do
                self%memories(n%memory)%word(address) = to_integer(word)
            end associate
        end do
        self%bit = new
    end subroutine step

    ! argument_width: of a. Bits from the width of the result on stay 0.
    function result_of(n, argument_width, a, b, c) result(r)
        type(node), intent(in) :: n
        integer, intent(in) :: argument_width
        logical, intent(in) :: a(0:63), b(0:63), c(0:63)
        logical :: r(0:63), carry, fill
        integer :: k, from, distance, low

        r = .false.
        low = int(n%value)
        select case (n%op)
        case (op_wire, op_output, op_zero_extend)
            r = a
        case (op_add, op_subtract)
            carry = n%op == op_subtract
            do k = 0, n%width - 1
                fill = b(k) .neqv. n%op == op_subtract
                r(k) = (a(k) .neqv. fill) .neqv. carry
                carry = count([a(k), fill, carry]) >= 2
            end do
        case (op_and)
            r = a .and. b
        case (op_or)
            r = a .or. b
        case (op_xor)
            r = a .neqv. b
        case (op_not)
            r(:n%width - 1) = .not. a(:n%width - 1)
        case (op_equal)
            r(0) = all(a .eqv. b)
        case (op_less, op_less_signed)
            do k = 0, argument_width - 1
                if (a(k) .eqv. b(k)) cycle
                r(0) = b(k)
                if (n%op == op_less_signed .and. k == argument_width - 1) r(0) = a(k)
            end do
        case (op_select)
            r = merge(b, c, a(0))
        case (op_shiftl, op_shiftr, op_shifta)
            distance = 64
            if (.not. any(b(6:))) distance = count_of(b(0:5))
            fill = n%op == op_shifta .and. a(n%width - 1)
            do k = 0, n%width - 1
                from = merge(k - distance, k + distance, n%op == op_shiftl)
                r(k) = fill
                if (from >= 0 .and. from < n%width) r(k) = a(from)
            end do
        case (op_join)
            low = n%width - argument_width
            r(:low - 1) = b(:low - 1)
            r(low:n%width - 1) = a(:argument_width - 1)
        case (op_slice)
            r(:n%width - 1) = a(low:low + n%width - 1)
        case (op_sign_extend)
            r(:n%width - 1) = a(argument_width - 1)
            r(:argument_width - 1) = a(:argument_width - 1)
        case default
            error stop 'FortHDL: unknown operation'
        end select
    end function result_of

    pure integer function count_of(b)
        logical, intent(in) :: b(:)
        integer :: k

        count_of = 0
        do k = 1, size(b)
            if (b(k)) count_of = count_of + 2**(k - 1)
        end do
    end function count_of

    pure function to_bits(value) result(b)
        integer(int64), intent(in) :: value
        logical :: b(0:63)
        integer :: k

        do k = 0, 63
            b(k) = btest(value, k)
        end do
    end function to_bits

    pure integer(int64) function to_integer(b)
        logical, intent(in) :: b(0:63)
        integer :: k

        to_integer = 0
        do k = 0, 63
            if (b(k)) to_integer = ibset(to_integer, k)
        end do
    end function to_integer
end module forthdl_interpreter

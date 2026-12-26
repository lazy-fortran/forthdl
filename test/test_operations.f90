! Every operation at several widths against arithmetic on 32-bit halves, which shares
! nothing with the bitwise interpreter or with the exported code.
program test_operations
    use, intrinsic :: iso_fortran_env, only: int64
    use forthdl
    implicit none

    integer, parameter :: widths(*) = [1, 2, 7, 8, 31, 32, 33, 63, 64]
    integer(int64), parameter :: half = 2_int64**32
    integer(int64) :: random = 88172645463325252_int64
    type(interpreter) :: sim
    integer(int64) :: va, vb, vn
    integer :: i, width_now, checks = 0, failures = 0

    do i = 1, size(widths)
        call check_width(widths(i))
    end do
    print '(i0,a,i0,a)', checks, ' values, ', failures, ' wrong'
    if (failures > 0 .or. checks < 10000) error stop 1

contains

    subroutine check_width(w)
        integer, intent(in) :: w
        type(circuit) :: c
        type(signal) :: a, b, n
        integer(int64) :: corner(6)
        integer :: i, high, low

        width_now = w
        high = w - 1
        low = w/3
        call begin_circuit('operations')
        a = input('a', w)
        b = input('b', w)
        n = input('n', 7)
        call output('add', a + b)
        call output('subtract', a - b)
        call output('negate', -a)
        call output('add_one', a + 1)
        call output('both', a .and. b)
        call output('either', a .or. b)
        call output('differs', a .neqv. b)
        call output('inverse', .not. a)
        call output('eq', a == b)
        call output('ne', a /= b)
        call output('lt', a < b)
        call output('le', a <= b)
        call output('gt', a > b)
        call output('ge', a >= b)
        call output('slt', signed(a) < signed(b))
        call output('sle', signed(a) <= signed(b))
        call output('sgt', signed(a) > signed(b))
        call output('sge', signed(a) >= signed(b))
        call output('selected', merge(a, b, n%bit(0)))
        call output('left', shiftl(a, n))
        call output('right', shiftr(a, n))
        call output('right_signed', shifta(a, n))
        call output('left_3', shiftl(a, 3))
        call output('part', a%bits(high, low))
        call output('zeros_above', extend(a, 64))
        call output('sign_above', extend(signed(a), 64))
        call output('chosen', choose(n%bits(1, 0), [a, b, a + b, a - b]))
        if (w <= 32) call output('joined', a//b)
        call end_circuit(c)
        call sim%start(c)

        corner = [0_int64, 1_int64, maskr(w, int64), maskr(w - 1, int64), &
            ibset(0_int64, w - 1), 0_int64]
        do i = 1, 100
            va = iand(next_random(), maskr(w, int64))
            vb = iand(next_random(), maskr(w, int64))
            if (i <= 36) va = corner(1 + (i - 1)/6)
            if (i <= 36) vb = corner(1 + mod(i - 1, 6))
            if (i > 90) vb = va
            vn = iand(next_random(), 127_int64)
            if (mod(i, 2) == 0) vn = mod(vn, int(w + 1, int64))
            call sim%set('a', va)
            call sim%set('b', vb)
            call sim%set('n', vn)
            call sim%evaluate()
            call check('add', plus(va, vb, w))
            call check('subtract', plus(va, plus(flipped(vb, w), 1_int64, w), w))
            call check('negate', plus(flipped(va, w), 1_int64, w))
            call check('add_one', plus(va, 1_int64, w))
            call check('both', iand(va, vb))
            call check('either', ior(va, vb))
            call check('differs', ieor(va, vb))
            call check('inverse', flipped(va, w))
            call check('eq', number(va == vb))
            call check('ne', number(va /= vb))
            call check('lt', number(below(va, vb)))
            call check('le', number(.not. below(vb, va)))
            call check('gt', number(below(vb, va)))
            call check('ge', number(.not. below(va, vb)))
            call check('slt', number(below_signed(va, vb, w)))
            call check('sle', number(.not. below_signed(vb, va, w)))
            call check('sgt', number(below_signed(vb, va, w)))
            call check('sge', number(.not. below_signed(va, vb, w)))
            call check('selected', merge(va, vb, mod(vn, 2_int64) == 1))
            call check('left', doubled(va, vn, w))
            call check('right', halved(va, vn, w, 0))
            call check('right_signed', halved(va, vn, w, 1))
            call check('left_3', doubled(va, 3_int64, w))
            call check('part', halved(va, int(low, int64), w, 0))
            call check('zeros_above', va)
            call check('sign_above', merge(va, plus(va, flipped(maskr(w, int64), 64), &
                64), .not. negative(va, w)))
            select case (mod(vn, 4_int64))
            case (0)
                call check('chosen', va)
            case (1)
                call check('chosen', vb)
            case (2)
                call check('chosen', plus(va, vb, w))
            case (3)
                call check('chosen', plus(va, plus(flipped(vb, w), 1_int64, w), w))
            end select
            if (w <= 32) &
                call check('joined', plus(doubled(va, int(w, int64), 64), vb, 64))
        end do
    end subroutine check_width

    subroutine check(name, expected)
        character(len=*), intent(in) :: name
        integer(int64), intent(in) :: expected

        checks = checks + 1
        if (sim%get(name) == expected) return
        failures = failures + 1
        print '(a,i0,4(1x,a,z16.16))', name//' width ', width_now, 'a ', va, 'b ', vb, &
            'got ', sim%get(name), 'not ', expected
    end subroutine check

    ! Addition of halves, carry by hand.
    integer(int64) function plus(a, b, w)
        integer(int64), intent(in) :: a, b
        integer, intent(in) :: w
        integer(int64) :: low, high

        low = lower(a) + lower(b)
        high = mod(upper(a) + upper(b) + low/half, half)
        low = mod(low, half)
        if (w < 32) then
            plus = mod(low, 2_int64**w)
        else if (w < 64) then
            plus = mod(high, 2_int64**(w - 32))*half + low
        else
            plus = composed(high, low)
        end if
    end function plus

    integer(int64) function composed(high, low)
        integer(int64), intent(in) :: high, low

        composed = mod(high, half/2)*half + low
        if (high >= half/2) composed = composed - huge(composed) - 1
    end function composed

    integer(int64) function lower(a)
        integer(int64), intent(in) :: a

        lower = modulo(a, half)
    end function lower

    integer(int64) function upper(a)
        integer(int64), intent(in) :: a

        upper = modulo((a - modulo(a, half))/half, half)
    end function upper

    integer(int64) function flipped(a, w)
        integer(int64), intent(in) :: a
        integer, intent(in) :: w

        flipped = -1 - a
        if (w < 64) flipped = 2_int64**(w - 1) - 1 - a + 2_int64**(w - 1)
    end function flipped

    logical function below(a, b)
        integer(int64), intent(in) :: a, b

        below = upper(a) < upper(b) .or. upper(a) == upper(b) .and. lower(a) < lower(b)
    end function below

    logical function negative(a, w)
        integer(int64), intent(in) :: a
        integer, intent(in) :: w

        negative = a < 0
        if (w < 64) negative = a >= 2_int64**(w - 1)
    end function negative

    logical function below_signed(a, b, w)
        integer(int64), intent(in) :: a, b
        integer, intent(in) :: w

        below_signed = below(a, b)
        if (negative(a, w) .neqv. negative(b, w)) below_signed = negative(a, w)
    end function below_signed

    integer(int64) function doubled(a, times, w)
        integer(int64), intent(in) :: a, times
        integer, intent(in) :: w
        integer(int64) :: k

        doubled = a
        do k = 1, times
            doubled = plus(doubled, doubled, w)
        end do
    end function doubled

    integer(int64) function halved(a, times, w, is_signed)
        integer(int64), intent(in) :: a, times
        integer, intent(in) :: w, is_signed
        integer(int64) :: k, high, low, top

        high = upper(a)
        low = lower(a)
        top = merge(1, 0, negative(a, w) .and. is_signed == 1)
        do k = 1, times
            low = low/2 + mod(high, 2_int64)*(half/2)
            high = high/2
            if (w > 32) high = high + top*2_int64**(w - 33)
            if (w <= 32) low = low + top*2_int64**(w - 1)
        end do
        halved = composed(high, low)
    end function halved

    integer(int64) function number(condition)
        logical, intent(in) :: condition

        number = merge(1, 0, condition)
    end function number

    integer(int64) function next_random()
        random = ieor(random, shiftl(random, 13))
        random = ieor(random, shiftr(random, 7))
        random = ieor(random, shiftl(random, 17))
        next_random = random
    end function next_random
end program test_operations

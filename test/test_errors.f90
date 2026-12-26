! Each mistake must be reported once, with a message that names the signals.
program test_errors
    use, intrinsic :: iso_fortran_env, only: int64
    use forthdl
    implicit none

    type(circuit) :: c
    type(signal) :: a, b, one, unset, old
    type(register) :: r
    type(wire) :: w, v
    type(memory) :: m, no_memory
    integer :: failures = 0, i

    call start()
    call expect_none('correct circuit')
    do i = 1, 40
        call start()
        select case (i)
        case (1)
            a = a + b
            call expect('different widths in +: a has 8 bits, b has 4 bits')
        case (2)
            a = (a .and. a%bits(3, 0))
            call expect('a%bits(3, 0) has 4 bits')
        case (3)
            one = a == b
            call expect('different widths in ==')
        case (4)
            one = signed(a) < signed(b)
            call expect('different widths in signed <')
        case (5)
            a = merge(a, b, one)
            call expect('different widths in merge')
        case (6)
            a = merge(a, a, b)
            call expect('merge: the condition b has 4 bits')
        case (7)
            a = a + 256
            call expect('constant 256 does not fit into 8 bits')
        case (8)
            a = constant(-1, 8)
            call expect('constant -1 does not fit into 8 bits')
        case (9)
            one = b == 16
            call expect('constant 16 does not fit into 4 bits')
        case (10)
            r = register('extra', 4, reset=16)
            r%next = r
            call expect('reset value 16 of extra does not fit into 4 bits')
        case (11)
            a = a%bits(8, 1)
            call expect('bits 8 to 1 of a, which has 8 bits')
        case (12)
            a = a%bits(1, 2)
            call expect('bits 1 to 2 of a')
        case (13)
            a = extend(a, 7)
            call expect('extend to 7 bits: a has already 8 bits')
        case (14)
            a = input('wide', 65)
            call expect('a width of 65 bits')
        case (15)
            a = extend(a, 33)//extend(a, 32)
            call expect('a width of 65 bits')
        case (16)
            a = choose(b%bits(1, 0), [a, a, a])
            call expect('choose: 3 values for the index b%bits(1, 0) of 2 bits')
        case (17)
            w = wire('loose', 3)
            call expect('wire loose is not driven')
        case (18)
            r = register('idle', 3)
            call expect('register idle has no next value')
        case (19)
            w = wire('twice', 8)
            w%value = a
            w%value = a + 1
            call expect('twice is driven twice, first by a')
        case (20)
            r = register('twice', 8)
            r%next = a
            r%next = 0
            call expect('twice is driven twice, first by a')
        case (21)
            r = register('narrow', 4)
            r%next = r + a%bits(4, 0)
            call expect('different widths in +: narrow has 4 bits')
        case (22)
            r = register('narrow', 4)
            r%next = a
            call expect('narrow has 4 bits, but its value a has 8 bits')
        case (23)
            w = wire('first', 8)
            v = wire('second', 8)
            w%value = v + 1
            v%value = named('third', w .and. a)
            call output('looped', v)
            call expect('combinational loop: ')
            call expect_text('first -> ')
            call expect_text('second -> ')
            call expect_text('third -> ')
        case (24)
            w = wire('self', 1)
            w%value = .not. w
            call output('looped', w)
            call expect('combinational loop: self -> self')
        case (25)
            a = a + unset
            call expect('use of a signal that has no value in this circuit')
        case (26)
            a = a + old
            call expect('use of a signal that has no value in this circuit')
        case (27)
            a = input('A', 8)
            call expect('the name A is used twice')
        case (28)
            a = input('reg', 8)
            call expect('the name reg is reserved')
        case (29)
            a = input('a__b', 8)
            call expect('the name a__b is not made of')
        case (30)
            a = input('4a', 8)
            call expect('the name 4a is not made of')
        case (31)
            m = memory('odd', 12, 8)
            call expect('memory odd: the number of words is no power of 2')
        case (32)
            m = memory('store', 32, 8)
            a = m%read(b)
            call expect('memory store has 32 words, but address b has 4 bits')
        case (33)
            m = memory('store', 16, 8)
            call m%write(b, a, one)
            call m%write(b, a, one)
            call expect('memory store is written twice')
        case (34)
            m = memory('store', 16, 8)
            call m%write(b, b, one)
            call expect('memory store: the data b has 4 bits')
        case (35)
            m = memory('store', 16, 8)
            call m%write(b, a, b)
            call expect('memory store: enable b has 4 bits')
        case (36)
            m = memory('store', 16, 8)
            call m%write(b, a, one, bytes=b)
            call expect('memory store: bytes b has 4 bits for data of 8 bits')
        case (37)
            a = no_memory%read(b)
            call expect('use of a memory that was not created')
        case (38)
            w%value = a
            call expect('assignment to a wire or register that was not created')
        case (39)
            ! The loop through a register is no loop.
            r = register('count', 8)
            r%next = r + 1
            call output('counted', r)
            call expect_none('counter')
        case (40)
            m = memory('store', 16, 8)
            w = wire('address', 4)
            a = m%read(w)
            w%value = a%bits(3, 0)
            call output('looped', a)
            call expect('combinational loop: address -> address')
        end select
    end do
    if (failures > 0) error stop 1
    print '(a)', 'all mistakes reported'

contains

    subroutine start()
        type(wire) :: no_wire

        old = a
        w = no_wire
        call begin_circuit('mistakes', keep_errors=.true.)
        a = input('a', 8)
        b = input('b', 4)
        one = input('one', 1)
        call output('same', a)
    end subroutine start

    subroutine expect(text)
        character(len=*), intent(in) :: text

        call end_circuit(c)
        if (c%error_count /= 1) then
            print '(a,i0,a,i0,2a)', 'case ', i, ': ', c%error_count, &
                ' errors instead of 1: ', text
            failures = failures + 1
        end if
        call expect_text(text)
    end subroutine expect

    subroutine expect_text(text)
        character(len=*), intent(in) :: text

        if (c%error_count > 0) then
            if (index(c%errors(1), text) > 0) return
            print '(4a)', 'expected ', text, ', got ', trim(c%errors(1))
        end if
        failures = failures + 1
    end subroutine expect_text

    subroutine expect_none(name)
        character(len=*), intent(in) :: name

        call end_circuit(c)
        if (c%error_count == 0) return
        print '(4a)', name, ' has an error: ', trim(c%errors(1))
        failures = failures + 1
    end subroutine expect_none
end program test_errors

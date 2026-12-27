program generate_steps
    !! generate_steps PROGRAM DIRECTORY: the steps of steps.f90 for the lanes of a CPU and
    !! for a device, and checks of what the generator does with errors and equal values.
    use fortgen_string, only: str_t, str, chars
    use fortgen_program_parse, only: program_t, parse_program
    use fortgen_program_ir, only: flat_t
    use fortgen_program_flatten, only: instance_t, flatten_program
    use fortgen_program_emit, only: emit_program_lanes, emit_program_device, &
        emit_lanes_support, emit_device_prelude, emit_type_fortran, emit_type_lanes, &
        emit_type_device
    implicit none

    character(*), parameter :: NL = new_line('a')
    type(program_t) :: p
    type(str_t) :: leaves(20)
    character(:), allocatable :: message, text, more
    character(500) :: path, directory
    integer :: types, lanes, device, n_leaves
    logical :: ok

    call get_command_argument(1, path)
    call get_command_argument(2, directory)
    call parse_program(content(trim(path)), p, ok, message)
    call require(ok, message)
    n_leaves = 0
    open (newunit=types, file=trim(directory)//'/steps_types.inc', status='replace')
    open (newunit=lanes, file=trim(directory)//'/steps_lanes.inc', status='replace')
    open (newunit=device, file=trim(directory)//'/steps_device.h', status='replace')
    call emit_lanes_support(text, more)
    write (lanes, '(a)') text, 'contains', '', more
    write (device, '(a)') '#pragma once', emit_device_prelude()
    call put_type('table_t', .false.)
    call put_type('state_t', .true.)
    call put('kick', 'kick', '')
    call put('step', 'step_plain', 'kind=0')
    call put('step', 'step_curved', 'kind=1')
    close (types)
    close (lanes)
    close (device)

    text = device_code('subroutine f(a, b, c)'//NL//'real(sp), intent(in) :: a'//NL// &
        'real(sp), intent(out) :: b, c'//NL//'integer :: k'//NL//'do k = 1, 4, 2'//NL// &
        'b = a*k'//NL//'c = a'//NL//'end do'//NL//'end subroutine f')
    call require(len(text) == 0, 'a loop with a stride was accepted')

    ! The square root has two spellings and is needed on both sides of the branch.
    text = device_code('subroutine f(a, b, c)'//NL//'real(sp), intent(in) :: a'//NL// &
        'real(sp), intent(out) :: b, c'//NL//'real(sp) :: d'//NL//'d = 1.0*a + 0.0'//NL// &
        'if (a > 1.0) then'//NL//'b = sqrt(a)'//NL//'c = 2.0*sqrt(d)'//NL//'else'//NL// &
        'b = 0.5*sqrt(d)'//NL//'c = 0.0'//NL//'end if'//NL//'end subroutine f')
    call require(count_of(text, 'sqrt(') == 1, 'one square root is computed twice:'//NL//text)

    ! A long loop is written once, unless its counter is a subscript.
    call require(count_of(long_loop('merge(0.5, 1.0, k < 3)'), 'for (') == 1, &
        'a long loop has a copy per turn')
    call require(count_of(long_loop('w(k)'), 'for (') == 0, &
        'a loop over a subscript stays')

contains

    subroutine put_type(name, for_lanes)
        character(*), intent(in) :: name
        logical, intent(in) :: for_lanes
        character(:), allocatable :: source

        call emit_type_fortran(p, name, source, ok)
        call require(ok, 'no type '//name)
        write (types, '(a)') source
        if (for_lanes) then
            call emit_type_lanes(p, name, source, ok)
            write (types, '(a)') source
        end if
        call emit_type_device(p, name, source, ok)
        write (device, '(a)') source
    end subroutine put_type

    subroutine put(procedure, name, bind)
        character(*), intent(in) :: procedure, name, bind
        type(flat_t), allocatable :: parts(:)
        type(instance_t) :: instance
        character(:), allocatable :: source
        integer :: k, i
        logical :: known

        instance%procedure = str(procedure)
        instance%name = str(name)
        instance%uniform = [str('t')]
        allocate (instance%bind(0), instance%external(0))
        if (len(bind) > 0) instance%bind = [str(bind)]
        if (procedure /= 'kick') instance%external = [str('kick=kick')]
        call flatten_program(p, instance, parts, ok, message)
        call require(ok, message)
        do k = 1, size(parts)
            known = .false.
            do i = 1, n_leaves
                if (chars(leaves(i)) == parts(k)%name) known = .true.
            end do
            if (known) cycle
            if (parts(k)%leaf) then
                n_leaves = n_leaves + 1
                leaves(n_leaves) = str(parts(k)%name)
            end if
            call emit_program_lanes(parts(k), source)
            write (lanes, '(a)') source
            if (procedure == 'step' .and. k == size(parts)) call require( &
                index(source, 't_rows(turn') > 0, 'a row for all lanes is read per lane')
            call emit_program_device(parts(k), source)
            write (device, '(a)') source
        end do
    end subroutine put

    !> The procedure f of a small program for a device, empty if it is refused.
    function device_code(source) result(text)
        character(*), intent(in) :: source
        character(:), allocatable :: text
        type(program_t) :: small
        type(flat_t), allocatable :: parts(:)
        type(instance_t) :: instance

        text = ''
        call parse_program('module m'//NL//'contains'//NL//source//NL//'end module m'//NL, &
            small, ok, message)
        if (.not. ok) return
        instance%procedure = str('f')
        instance%name = str('f')
        call flatten_program(small, instance, parts, ok, message)
        if (.not. ok) return
        call emit_program_device(parts(size(parts)), text)
    end function device_code

    !> 200 dependent sums in each of three turns, with a factor that depends on the turn.
    function long_loop(factor) result(text)
        character(*), intent(in) :: factor
        character(:), allocatable :: text
        integer :: i

        text = 'subroutine f(a, w, b)'//NL//'real(sp), intent(in) :: a, w(3)'//NL// &
            'real(sp), intent(out) :: b'//NL//'integer :: k'//NL//'b = a'//NL// &
            'do k = 1, 3'//NL
        do i = 1, 200
            text = text//'b = b*a + '//factor//NL
        end do
        text = device_code(text//'end do'//NL//'end subroutine f')
    end function long_loop

    integer function count_of(text, word) result(n)
        character(*), intent(in) :: text, word
        integer :: at, next

        n = 0
        at = 1
        do
            next = index(text(at:), word)
            if (next == 0) return
            n = n + 1
            at = at + next
        end do
    end function count_of

    function content(name) result(text)
        character(*), intent(in) :: name
        character(:), allocatable :: text
        integer :: unit, length

        open (newunit=unit, file=name, access='stream', status='old', action='read')
        inquire (unit, size=length)
        allocate (character(length) :: text)
        read (unit) text
        close (unit)
    end function content

    subroutine require(condition, message)
        logical, intent(in) :: condition
        character(*), intent(in) :: message

        if (condition) return
        write (*, '(a)') message
        error stop 1
    end subroutine require

end program generate_steps

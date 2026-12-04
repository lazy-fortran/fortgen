program test_kernel_ir
    use, intrinsic :: iso_fortran_env, only: real32, real64
    use fortgen_kernel_ir, only: kernel_ir_t, kernel_ir_allocate, &
        IR_LITERAL, IR_SYMBOL, IR_ADD, IR_MUL, IR_POW, IR_FUNCTION
    use fortgen_kernel_emit, only: kernel_emit_spec_t, emit_fortran_kernel_ir, &
        emit_cuda_device_ir, TARGET_FORTRAN_CPU, TARGET_CUDA, PRECISION_REAL32
    use fortgen_ir_text, only: write_kernel_ir_file, read_kernel_ir_file
    use fortgen_string, only: str, str_t, chars
    implicit none

    type(kernel_ir_t) :: ir, replay
    type(kernel_emit_spec_t) :: spec, replay_spec
    type(str_t) :: source, replay_source, cuda_source
    character(:), allocatable :: message
    logical :: ok

    call kernel_ir_allocate(ir, 7, 7, 1)

    ir%nodes(1)%operation = IR_SYMBOL
    ir%nodes(1)%name = str("x")
    ir%nodes(1)%first_operand = 1

    ir%nodes(2)%operation = IR_SYMBOL
    ir%nodes(2)%name = str("y")
    ir%nodes(2)%first_operand = 1

    ir%nodes(3)%operation = IR_ADD
    ir%nodes(3)%first_operand = 1
    ir%nodes(3)%n_operands = 2
    ir%operands(1:2) = [1, 2]

    ir%nodes(4)%operation = IR_LITERAL
    ir%nodes(4)%value = 2.0d0
    ir%nodes(4)%first_operand = 3

    ir%nodes(5)%operation = IR_POW
    ir%nodes(5)%first_operand = 3
    ir%nodes(5)%n_operands = 2
    ir%operands(3:4) = [3, 4]

    ir%nodes(6)%operation = IR_FUNCTION
    ir%nodes(6)%name = str("sin")
    ir%nodes(6)%first_operand = 5
    ir%nodes(6)%n_operands = 1
    ir%operands(5) = 3

    ir%nodes(7)%operation = IR_ADD
    ir%nodes(7)%first_operand = 6
    ir%nodes(7)%n_operands = 2
    ir%operands(6:7) = [5, 6]
    ir%outputs(1) = 7

    allocate(spec%args(2), spec%outputs(1))
    spec%name = str("demo_kernel")
    spec%args = [str("x"), str("y")]
    spec%outputs = [str("result")]
    spec%target = TARGET_FORTRAN_CPU
    spec%producer = str("fortgen")
    spec%generator = str("test_kernel_ir")
    spec%regenerate_command = str("fpm test")

    source = emit_fortran_kernel_ir(ir, spec, ok, message)
    call require(ok, message)
    call require(index(chars(source), "subroutine demo_kernel") > 0, "missing subroutine")
    call require(index(chars(source), "sin(") > 0, "missing sin")
    call require(index(chars(source), "result = ") > 0, "missing output assignment")

    call write_kernel_ir_file("fortgen-test.fgir", ir, spec, ok, message)
    call require(ok, message)
    call read_kernel_ir_file("fortgen-test.fgir", replay, replay_spec, ok, message)
    call require(ok, message)
    replay_spec%generator = spec%generator
    replay_spec%regenerate_command = spec%regenerate_command
    replay_source = emit_fortran_kernel_ir(replay, replay_spec, ok, message)
    call require(ok, message)
    call require(chars(source) == chars(replay_source), "IR round-trip changed emitted source")

    replay_spec%target = TARGET_CUDA
    cuda_source = emit_cuda_device_ir(replay, replay_spec, ok, message)
    call require(ok, message)
    call require(index(chars(cuda_source), "__device__") > 0, "missing CUDA device marker")
    call require(index(chars(cuda_source), "pow(") > 0 .or. &
        index(chars(cuda_source), "*") > 0, "missing CUDA arithmetic")

    call delete_file("fortgen-test.fgir")
    call small_power_policy()
    call literals_round_trip()
    call temporary_names_are_unique()
    call norms_share_one_square_root()

    call check_long_statements_continue()
    call check_elliptic_special_use()
    call check_elliptic_log_piece_use()

contains

    subroutine check_elliptic_log_piece_use()
        !! The n-th derivatives of the log-split pieces of K are fortnum_special
        !! entry points ellip_k_log_a(n, q), ellip_k_log_b(n, q): the order
        !! stays an integer literal, and a non-integer order is refused.
        type(kernel_ir_t) :: lp
        type(kernel_emit_spec_t) :: lp_spec
        type(str_t) :: text

        call kernel_ir_allocate(lp, 4, 4, 2)
        lp%nodes(1)%operation = IR_SYMBOL
        lp%nodes(1)%name = str("q")
        lp%nodes(2)%operation = IR_LITERAL
        lp%nodes(2)%value = 2.0d0
        lp%nodes(3)%operation = IR_FUNCTION
        lp%nodes(3)%name = str("elliptic_k_log_a")
        lp%nodes(3)%first_operand = 1
        lp%nodes(3)%n_operands = 2
        lp%nodes(4)%operation = IR_FUNCTION
        lp%nodes(4)%name = str("elliptic_k_log_b")
        lp%nodes(4)%first_operand = 3
        lp%nodes(4)%n_operands = 2
        lp%operands = [2, 1, 2, 1]
        lp%outputs = [3, 4]
        allocate(lp_spec%args(1), lp_spec%outputs(2))
        lp_spec%name = str("log_piece_leaf")
        lp_spec%args = [str("q")]
        lp_spec%outputs = [str("a2"), str("b2")]
        lp_spec%target = TARGET_FORTRAN_CPU
        lp_spec%producer = str("fortgen")
        lp_spec%generator = str("test_kernel_ir")
        lp_spec%regenerate_command = str("fpm test")

        text = emit_fortran_kernel_ir(lp, lp_spec, ok, message)
        call require(ok, message)
        call require(index(chars(text), &
            "use fortnum_special, only: ellip_k_log_a, ellip_k_log_b") > 0, &
            "log-piece leaf does not import fortnum_special")
        call require(index(chars(text), "ellip_k_log_a(2, q)") > 0, &
            "missing ellip_k_log_a(2, q)")
        call require(index(chars(text), "ellip_k_log_b(2, q)") > 0, &
            "missing ellip_k_log_b(2, q)")

        lp%nodes(2)%value = 1.5d0
        text = emit_fortran_kernel_ir(lp, lp_spec, ok, message)
        call require(.not. ok, "a non-integer order was emitted")

        lp%nodes(2)%value = 2.0d0
        lp_spec%target = TARGET_CUDA
        text = emit_cuda_device_ir(lp, lp_spec, ok, message)
        call require(.not. ok, "CUDA accepted a log piece of K")
    end subroutine check_elliptic_log_piece_use

    subroutine check_elliptic_special_use()
        !! Complete elliptic integrals K(m), E(m) are fortnum_special entry
        !! points: the leaf must import them and spell them ellip_k/ellip_e,
        !! while CUDA, which has no such runtime, must refuse them.
        type(kernel_ir_t) :: ell
        type(kernel_emit_spec_t) :: ell_spec
        type(str_t) :: text

        call kernel_ir_allocate(ell, 3, 2, 2)
        ell%nodes(1)%operation = IR_SYMBOL
        ell%nodes(1)%name = str("m")
        ell%nodes(1)%first_operand = 1
        ell%nodes(2)%operation = IR_FUNCTION
        ell%nodes(2)%name = str("elliptic_e")
        ell%nodes(2)%first_operand = 1
        ell%nodes(2)%n_operands = 1
        ell%nodes(3)%operation = IR_FUNCTION
        ell%nodes(3)%name = str("elliptic_k")
        ell%nodes(3)%first_operand = 2
        ell%nodes(3)%n_operands = 1
        ell%operands = [1, 1]
        ell%outputs = [3, 2]
        allocate(ell_spec%args(1), ell_spec%outputs(2))
        ell_spec%name = str("elliptic_leaf")
        ell_spec%args = [str("m")]
        ell_spec%outputs = [str("k_value"), str("e_value")]
        ell_spec%target = TARGET_FORTRAN_CPU
        ell_spec%producer = str("fortgen")
        ell_spec%generator = str("test_kernel_ir")
        ell_spec%regenerate_command = str("fpm test")

        text = emit_fortran_kernel_ir(ell, ell_spec, ok, message)
        call require(ok, message)
        call require(index(chars(text), &
            "use fortnum_special, only: ellip_k, ellip_e") > 0, &
            "elliptic leaf does not import fortnum_special")
        call require(index(chars(text), "ellip_k(m)") > 0, "missing ellip_k(m)")
        call require(index(chars(text), "ellip_e(m)") > 0, "missing ellip_e(m)")

        ell_spec%target = TARGET_CUDA
        text = emit_cuda_device_ir(ell, ell_spec, ok, message)
        call require(.not. ok, "CUDA accepted an elliptic integral")
    end subroutine check_elliptic_special_use

    subroutine check_long_statements_continue()
        !! A leaf with many arguments and a long sum must stay within the
        !! column limit and still be accepted by a Fortran compiler.
        integer, parameter :: n = 40
        type(kernel_ir_t) :: wide
        type(kernel_emit_spec_t) :: wide_spec
        type(str_t) :: wide_source
        character(:), allocatable :: text, why
        character(16) :: name
        integer :: k, start, stop, body, unit, status

        call kernel_ir_allocate(wide, n + 1, n, 1)
        allocate(wide_spec%args(n), wide_spec%outputs(1))
        do k = 1, n
            write(name, "(a,i0)") "argument_", k
            wide%nodes(k)%operation = IR_SYMBOL
            wide%nodes(k)%name = str(trim(name))
            wide%nodes(k)%first_operand = 1
            wide%operands(k) = k
            wide_spec%args(k) = str(trim(name))
        end do
        wide%nodes(n + 1)%operation = IR_ADD
        wide%nodes(n + 1)%first_operand = 1
        wide%nodes(n + 1)%n_operands = n
        wide%outputs(1) = n + 1
        wide_spec%name = str("wide_sum_kernel")
        wide_spec%outputs = [str("total")]
        wide_spec%target = TARGET_FORTRAN_CPU
        wide_spec%producer = str("fortgen")
        wide_spec%generator = str("test_kernel_ir")
        wide_spec%regenerate_command = str("fpm test")

        wide_source = emit_fortran_kernel_ir(wide, wide_spec, ok, message)
        call require(ok, message)
        text = chars(wide_source)
        call require(index(text, " &"//new_line("a")) > 0, &
            "long statement was not continued")
        start = 1
        do while (start <= len(text))
            stop = index(text(start:), new_line("a"))
            if (stop == 0) stop = len(text) - start + 2
            stop = start + stop - 1
            body = verify(text(start:stop - 1), " ")
            if (body > 0) then
                if (text(start + body - 1:start + body - 1) /= "!") then
                    why = "line exceeds 88 columns: "//text(start:stop - 1)
                    call require(stop - start <= 88, why)
                end if
            end if
            start = stop + 1
        end do

        open(newunit=unit, file="fortgen-wide.f90", status="replace", &
            action="write")
        write(unit, "(a)") text
        close(unit)
        call execute_command_line("gfortran -std=f2018 -fsyntax-only " // &
            "-Werror=line-truncation fortgen-wide.f90", exitstat=status)
        call delete_file("fortgen-wide.f90")
        ! 127: no gfortran on this host; the column check above still ran.
        if (status /= 127) call require(status == 0, &
            "continued leaf does not compile")
    end subroutine check_long_statements_continue

    subroutine small_power_policy()
        type(kernel_ir_t) :: powers
        type(kernel_emit_spec_t) :: power_spec
        type(str_t) :: text
        real(kind(1.0d0)), parameter :: exponents(*) = [-1.0d0, -2.0d0, -3.0d0, &
            -4.0d0, -1.0000000000000002d0, -0.5d0, 1.0d100]
        integer :: i

        call kernel_ir_allocate(powers, 3, 2, 1)
        powers%nodes(1)%operation = IR_SYMBOL
        powers%nodes(1)%name = str("x")
        powers%nodes(2)%operation = IR_LITERAL
        powers%nodes(3)%operation = IR_POW
        powers%nodes(3)%first_operand = 1
        powers%nodes(3)%n_operands = 2
        powers%operands = [1, 2]
        powers%outputs = [3]
        power_spec%name = str("power_leaf")
        power_spec%args = [str("x")]
        power_spec%outputs = [str("value")]
        do i = 1, size(exponents)
            powers%nodes(2)%value = exponents(i)
            text = emit_cuda_device_ir(powers, power_spec, ok, message)
            call require(ok, message)
            ! The emitter's public source policy must recognize exact integers,
            ! not rounded neighbors, and honor the configured magnitude limit.
            ! -0.5 is a square root, not a power.
            call require((index(chars(text), "pow(") == 0) .eqv. (i <= 3 .or. i == 6), &
                "small-power exactness/limit changed")
        end do
        powers%nodes(2)%value = -1.0d0
        power_spec%policy%small_power_limit = 0
        text = emit_cuda_device_ir(powers, power_spec, ok, message)
        call require(ok, message)
        call require(index(chars(text), "pow(") > 0, "disabled policy expanded reciprocal")
    end subroutine small_power_policy

    !> A literal is the shortest decimal that reads back as the same binary64
    !> value; in a real32 kernel it also rounds to the same binary32 value as
    !> the 17-digit form. The short forms are those of IEEE shortest
    !> round-trip printing.
    subroutine literals_round_trip()
        character(len=*), parameter :: shortest(9) = [character(len=24) :: &
            "0.1", "2.0", "0.125", "1.0e23", "0.30000000000000004", &
            "5.0e-324", "1.7976931348623157e308", "0.3333333333333333", "-2.5"]
        real(real64) :: values(9), value, back
        real(real32) :: back32, want32
        character(len=40) :: full
        character(:), allocatable :: text
        integer :: k, precision_kind

        values = [0.1_real64, 2.0_real64, 0.125_real64, 1.0e23_real64, &
            0.1_real64 + 0.2_real64, 0.0_real64, huge(1.0_real64), &
            1.0_real64/3.0_real64, -2.5_real64]
        values(6) = nearest(0.0_real64, 1.0_real64)
        do k = 1, size(values)
            text = emitted_literal(values(k), .false.)
            call require(text == trim(shortest(k)), "literal is not shortest: "//text)
        end do
        call random_seed(put=[(97*k + 11, k=1, 64)])
        do k = 1, 4000
            call random_number(value)
            value = (value - 0.5_real64)*10.0_real64**(mod(k, 41) - 20)
            do precision_kind = 1, 2
                text = emitted_literal(value, precision_kind == 2)
                call require(len(text) <= 24, "literal is longer than 17 digits")
                read (text, *) back
                if (precision_kind == 1) then
                    call require(back == value, "literal does not read back: "//text)
                else
                    read (text, *) back32
                    write (full, "(es25.16e3)") value
                    read (full, *) want32
                    call require(back32 == want32, "real32 literal rounds elsewhere: "//text)
                end if
            end do
        end do
    end subroutine literals_round_trip

    !> Text of the literal in `value = <literal>` without kind or parentheses.
    function emitted_literal(value, single) result(text)
        real(real64), intent(in) :: value
        logical, intent(in) :: single
        character(:), allocatable :: text
        type(kernel_ir_t) :: constant
        type(kernel_emit_spec_t) :: constant_spec
        type(str_t) :: source
        integer :: first, last

        call kernel_ir_allocate(constant, 1, 0, 1)
        constant%nodes(1)%operation = IR_LITERAL
        constant%nodes(1)%value = value
        constant%outputs = [1]
        constant_spec%name = str("constant_leaf")
        constant_spec%args = [str("x")]
        constant_spec%outputs = [str("value")]
        if (single) constant_spec%precision = PRECISION_REAL32
        source = emit_fortran_kernel_ir(constant, constant_spec, ok, message)
        call require(ok, message)
        text = chars(source)
        first = index(text, "    value = ") + len("    value = ")
        last = first + index(text(first:), "_real") - 2
        text = text(first:last)
        if (text(1:1) == "(") text = text(2:)
    end function emitted_literal

    !> Two nodes x*y and a node sin(x) next to an argument sin_x get distinct
    !> names, and the argument keeps its own.
    subroutine temporary_names_are_unique()
        type(kernel_ir_t) :: twice
        type(kernel_emit_spec_t) :: twice_spec
        type(str_t) :: text
        character(:), allocatable :: body

        call kernel_ir_allocate(twice, 7, 8, 3)
        twice%nodes(1)%operation = IR_SYMBOL
        twice%nodes(1)%name = str("x")
        twice%nodes(2)%operation = IR_SYMBOL
        twice%nodes(2)%name = str("y")
        twice%nodes(3)%operation = IR_SYMBOL
        twice%nodes(3)%name = str("sin_x")
        twice%nodes(4)%operation = IR_MUL
        twice%nodes(4)%first_operand = 1
        twice%nodes(4)%n_operands = 2
        twice%nodes(5)%operation = IR_MUL
        twice%nodes(5)%first_operand = 3
        twice%nodes(5)%n_operands = 2
        twice%nodes(6)%operation = IR_FUNCTION
        twice%nodes(6)%name = str("sin")
        twice%nodes(6)%first_operand = 5
        twice%nodes(6)%n_operands = 1
        twice%nodes(7)%operation = IR_ADD
        twice%nodes(7)%first_operand = 6
        twice%nodes(7)%n_operands = 3
        twice%operands = [1, 2, 1, 2, 1, 3, 4, 5]
        twice%outputs = [4, 6, 7]
        twice_spec%name = str("names_leaf")
        twice_spec%args = [str("x"), str("y"), str("sin_x")]
        twice_spec%outputs = [str("a"), str("b"), str("c")]
        twice_spec%policy%shape_fma = .false.
        text = emit_fortran_kernel_ir(twice, twice_spec, ok, message)
        call require(ok, message)
        body = chars(text)
        call require(index(body, "real(real64) :: x_y, x_y_2, sin_x_2, sin_x_p_x_y_p_x_y_2") &
            > 0, "temporary names are not unique mnemonics")
        call require(index(body, "    sin_x_2 = sin(x)") > 0, &
            "temporary took the argument name sin_x")
    end subroutine temporary_names_are_unique

    !> |(x, y)| and |(x, y)|**(-3): one sum of squares, one square root,
    !> named as the norm they are, and 2*x*0.5 folded to x.
    subroutine norms_share_one_square_root()
        type(kernel_ir_t) :: norm
        type(kernel_emit_spec_t) :: norm_spec
        type(str_t) :: text
        character(:), allocatable :: body

        ! x, y, 2, x**2, y**2, x**2 + y**2, 0.5, (..)**0.5, -1.5, (..)**(-1.5),
        ! 0.5, 2*x*0.5
        call kernel_ir_allocate(norm, 12, 13, 3)
        norm%nodes(1)%operation = IR_SYMBOL
        norm%nodes(1)%name = str("x")
        norm%nodes(2)%operation = IR_SYMBOL
        norm%nodes(2)%name = str("y")
        norm%nodes([3, 7, 9, 11])%operation = IR_LITERAL
        norm%nodes([3, 7, 9, 11])%value = [2.0_real64, 0.5_real64, -1.5_real64, 0.5_real64]
        norm%nodes([4, 5, 8, 10])%operation = IR_POW
        norm%nodes([4, 5, 8, 10])%first_operand = [1, 3, 7, 9]
        norm%nodes([4, 5, 8, 10])%n_operands = 2
        norm%nodes(6)%operation = IR_ADD
        norm%nodes(6)%first_operand = 5
        norm%nodes(6)%n_operands = 2
        norm%nodes(12)%operation = IR_MUL
        norm%nodes(12)%first_operand = 11
        norm%nodes(12)%n_operands = 3
        norm%operands = [1, 3, 2, 3, 4, 5, 6, 7, 6, 9, 3, 1, 11]
        norm%outputs = [8, 10, 12]
        norm_spec%name = str("norm_leaf")
        norm_spec%args = [str("x"), str("y")]
        norm_spec%outputs = [str("r"), str("q"), str("s")]
        text = emit_fortran_kernel_ir(norm, norm_spec, ok, message)
        call require(ok, message)
        body = chars(text)
        call require(index(body, "norm_sq_x_y = ") > 0, "sum of squares is not a norm")
        call require(index(body, "norm_x_y = sqrt(norm_sq_x_y)") > 0, &
            "square root of the norm is missing")
        call require(count_text(body, "sqrt(") == 1, "the square root is computed twice")
        call require(index(body, "**") == 0 .and. index(body, "pow(") == 0, &
            "a half power still calls pow")
        call require(index(body, "s = x"//new_line("a")) > 0, "2*x*0.5 is not x")
    end subroutine norms_share_one_square_root

    integer function count_text(text, part)
        character(*), intent(in) :: text, part
        integer :: at, next

        count_text = 0
        at = 1
        do
            next = index(text(at:), part)
            if (next == 0) return
            count_text = count_text + 1
            at = at + next + len(part) - 1
        end do
    end function count_text

    subroutine require(condition, why)
        logical, intent(in) :: condition
        character(*), intent(in) :: why
        if (.not. condition) then
            write(*, "(a)") "FAIL: "//trim(why)
            error stop 1
        end if
    end subroutine require

    subroutine delete_file(path)
        character(*), intent(in) :: path
        integer :: unit, ios
        open(newunit=unit, file=path, status="old", iostat=ios)
        if (ios == 0) close(unit, status="delete")
    end subroutine delete_file
end program test_kernel_ir

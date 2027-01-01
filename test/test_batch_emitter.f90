program test_batch_emitter
    !! Batch layouts: text round trip, emitted Fortran, CUDA and JAX batch
    !! structure, and refusal of invalid layouts. Values are checked by
    !! test_batch_compiled and test_jax_kernel.py.
    use fortgen_ir_text, only: read_kernel_ir_file, write_kernel_ir_file
    use fortgen_kernel_ir, only: kernel_ir_t
    use fortgen_kernel_emit, only: kernel_emit_spec_t, emit_fortran_batch_ir, &
        emit_cuda_batch_ir, emit_jax_batch_ir, emit_fortran_kernel_ir, emit_jax_grad_ir, TARGET_DEFAULT, &
        TARGET_CUDA, TARGET_FORTRAN_OPENMP_SIMD
    use fortgen_string, only: str, str_t, chars
    implicit none

    type(kernel_ir_t) :: ir, again
    type(kernel_emit_spec_t) :: spec, changed, reread
    type(str_t) :: source
    character(:), allocatable :: message, fixture, text, copy
    character(len=4096) :: argument
    logical :: ok

    ! fpm runs tests from the project root and passes no argument.
    fixture = "test/batch_kernel.fgir"
    if (command_argument_count() > 0) then
        call get_command_argument(1, argument)
        fixture = trim(argument)
    end if
    call read_kernel_ir_file(fixture, ir, spec, ok, message)
    call require(ok, message)
    call require(size(spec%layout%names) == 3, "three groups")
    call require(all(spec%layout%widths == [2, 2, 0]), "group widths")
    call require(all(spec%layout%arg_group == [1, 1, 0]), "argument groups")
    call require(all(spec%layout%arg_column == [2, 1, 0]), "argument columns")
    call require(all(spec%layout%output_group == [2, 2, 3]), "output groups")
    call require(all(spec%layout%output_column == [2, 1, 1]), "output columns")

    copy = "build/batch_kernel_roundtrip.fgir"
    if (command_argument_count() > 1) then
        call get_command_argument(2, argument)
        copy = trim(argument)
    end if
    call write_kernel_ir_file(copy, ir, spec, ok, message)
    call require(ok, message)
    call read_kernel_ir_file(copy, again, reread, ok, message)
    call require(ok, message)
    call require(all(reread%layout%widths == spec%layout%widths) .and. &
        all(reread%layout%arg_column == spec%layout%arg_column) .and. &
        all(reread%layout%output_group == spec%layout%output_group), &
        "layout does not survive the text round trip")

    source = emit_fortran_batch_ir(ir, spec, ok, message)
    call require(ok, message)
    text = chars(source)
    call require(index(text, "subroutine batch_kernel_batch(batch_n, pts, fg, hv, a)") > 0, &
        "Fortran signature")
    call require(index(text, "real(real64), intent(in) :: pts(batch_n, 2)") > 0, &
        "rank-two input group")
    call require(index(text, "real(real64), intent(out) :: hv(batch_n)") > 0, &
        "rank-one output group")
    call require(index(text, "real(real64), intent(in) :: a") > 0, "uniform argument")
    call require(index(text, "parallel") == 0, "unthreaded batch opened a team")
    call require(index(text, "call batch_kernel_columns(batch_n, pts(:, 2), pts(:, 1), a, "// &
        "fg(:, 2), fg(:, 1), hv)") > 0, "columns are not passed in argument order")
    call require(index(text, "real(real64), intent(in) :: x(batch_n)") > 0 .and. &
        index(text, "real(real64), intent(in) :: a" // new_line("a")) > 0, &
        "column procedure dummies")
    call require(index(text, "x(batch_i) * y(batch_i)") > 0, "x and y are not read per point")
    call require(index(text, "f(batch_i) = inv_one_p_x_sq_sin_x_y") > 0 .and. &
        index(text, "h(batch_i) = a_x_exp_y") > 0, &
        "outputs are not stored per point")
    call require(index(text, "call ", back=.true.) < index(text, "do batch_i"), &
        "the batch loop calls a procedure")
    changed = spec
    changed%batch_threaded = .true.
    source = emit_fortran_batch_ir(ir, changed, ok, message)
    text = chars(source)
    call require(ok, message)
    call require(index(text, "!$omp parallel do schedule(static) default(none)") > 0 .and. &
        index(text, "do batch_lo = 1, batch_n, 1024") > 0 .and. &
        index(text, "call batch_kernel_columns(batch_hi - batch_lo + 1, "// &
        "pts(batch_lo:batch_hi, 2)") > 0, "threaded batch runs the kernel on blocks of rows")
    call require(index(text, "pure subroutine batch_kernel_batch") == 0 .and. &
        index(text, "pure subroutine batch_kernel_columns") > 0, &
        "only the threaded driver is impure")
    changed%layout%names(1) = str("batch_hi")
    source = emit_fortran_batch_ir(ir, changed, ok, message)
    call require(.not. ok .and. index(message, "batch_hi") > 0, &
        "a group named like a block bound of the driver is refused")

    changed = spec
    changed%target = TARGET_CUDA
    source = emit_cuda_batch_ir(ir, changed, ok, message)
    call require(ok, message)
    text = chars(source)
    call require(index(text, "std::size_t batch_n, const double* pts, double* fg, "// &
        "double* hv, double a)") > 0, "CUDA signature")
    call require(index(text, "pts[1*batch_n + batch_i]") > 0, "CUDA input column")
    call require(index(text, "&fg[1*batch_n + batch_i]") > 0, "CUDA output column")

    changed = spec
    changed%target = TARGET_DEFAULT
    source = emit_jax_batch_ir(ir, changed, ok, message)
    call require(ok, message)
    text = chars(source)
    call require(index(text, "def batch_kernel_batch(pts, a):") > 0, "JAX signature")
    call require(index(text, "out = batch_kernel(pts[1], pts[0], a)") > 0, "JAX columns")
    call require(index(text, "return (jnp.stack([out[1], out[0]]), out[2])") > 0, &
        "JAX output groups")
    call require(index(text, "jax.vmap(point)(pts)") > 0, "JAX vmap")

    changed = spec
    changed%layout%names(1) = str("a")
    source = emit_fortran_batch_ir(ir, changed, ok, message)
    call require(.not. ok .and. index(message, "uniform argument") > 0, "group named a")
    changed%layout%names(1) = str("x")
    source = emit_fortran_batch_ir(ir, changed, ok, message)
    call require(ok .and. index(chars(source), "call batch_kernel_columns(batch_n, x(:, 2)") > 0, &
        "a group may carry the name of a varying argument")
    changed = spec
    changed%layout%output_group(2) = 3
    source = emit_fortran_batch_ir(ir, changed, ok, message)
    call require(.not. ok .and. index(message, "two outputs") > 0, "two outputs in hv")
    changed = spec
    changed%layout%widths(2) = 3
    source = emit_fortran_batch_ir(ir, changed, ok, message)
    call require(.not. ok .and. index(message, "unfilled column") > 0, "unfilled column")
    changed = spec
    changed%layout%arg_group(1) = 2
    source = emit_fortran_batch_ir(ir, changed, ok, message)
    call require(.not. ok .and. index(message, "output group") > 0, "input in output group")
    changed = spec
    deallocate (changed%layout%names)
    source = emit_fortran_batch_ir(ir, changed, ok, message)
    call require(.not. ok .and. index(message, "needs a batch layout") > 0, "no layout")
    ! The leaf for vectorised loops: the directive stands first in the body.
    changed = spec
    changed%target = TARGET_FORTRAN_OPENMP_SIMD
    changed%uniform = [str("A")]
    call write_kernel_ir_file(copy, ir, changed, ok, message)
    call require(ok, message)
    call read_kernel_ir_file(copy, again, reread, ok, message)
    call require(ok, message)
    source = emit_fortran_kernel_ir(again, reread, ok, message)
    call require(ok, message)
    call require(index(chars(source), "subroutine batch_kernel(x, y, a, f, g, h)"// &
        new_line("a")//"    !$omp declare simd uniform(a)"//new_line("a")) > 0, "declare simd")
    changed%uniform = [str("f")]
    source = emit_fortran_kernel_ir(ir, changed, ok, message)
    call require(.not. ok .and. index(message, "not an argument: f") > 0, "uniform output")
    deallocate (changed%args)
    source = emit_jax_grad_ir(ir, changed, ir, spec, ok, message)
    call require(.not. ok .and. index(message, "argument names are not") > 0, "no arguments")
    write(*, "(a)") "test_batch_emitter: all checks passed"

contains

    subroutine require(condition, why)
        logical, intent(in) :: condition
        character(*), intent(in) :: why
        if (.not. condition) then
            write(*, "(a)") "FAIL: "//trim(why)
            error stop 1
        end if
    end subroutine require
end program test_batch_emitter

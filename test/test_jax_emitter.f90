program test_jax_emitter
    !! Structure and refusal checks of the JAX backend. Executed values are
    !! checked separately by test_jax_kernel.py, which needs JAX.
    use fortgen_ir_text, only: read_kernel_ir_file
    use fortgen_kernel_ir, only: kernel_ir_t
    use fortgen_kernel_emit, only: kernel_emit_spec_t, emit_jax_kernel_ir, &
        emit_python_kernel_ir, TARGET_DEFAULT, TARGET_CUDA, PRECISION_REAL32
    use fortgen_string, only: str, str_t, chars
    implicit none

    type(kernel_ir_t) :: ir, renamed
    type(kernel_emit_spec_t) :: spec, changed
    type(str_t) :: source
    character(:), allocatable :: message, fixture, text
    character(len=4096) :: argument
    logical :: ok

    ! fpm runs tests from the project root and passes no argument.
    fixture = "test/python_kernel.fgir"
    if (command_argument_count() > 0) then
        call get_command_argument(1, argument)
        fixture = trim(argument)
    end if
    call read_kernel_ir_file(fixture, ir, spec, ok, message)
    call require(ok, message)
    spec%target = TARGET_DEFAULT

    source = emit_jax_kernel_ir(ir, spec, ok, message)
    call require(ok, message)
    text = chars(source)
    call require(index(text, 'jax.config.update("jax_enable_x64", True)') > 0 .and. &
        index(text, 'jax.config.update') < index(text, "def python_kernel("), &
        "binary64 is not enabled before the kernel")
    call require(index(text, "import jax.numpy as jnp") > 0, "missing jnp import")
    call require(index(text(index(text, "jax.numpy as jnp") + 16:), "numpy.") == 0, &
        "NumPy call left in JAX source")
    call require(index(text, "def python_kernel(k, n, iota, sigma, z):") > 0, &
        "missing def line")
    call require(index(text, "1j * ") > 0, "imaginary unit is not 1j")
    call require(index(text, "jnp.pi") > 0, "missing jnp.pi")
    call require(index(text, "jnp.exp(") > 0, "missing jnp.exp")
    call require(index(text, "jnp.arctan2(z, k)") > 0, "missing arctan2")
    call require(index(text, "jnp.maximum(jnp.maximum(z, k), n)") > 0, &
        "n-ary Max is not nested")
    call require(index(text, "z ** 7") > 0, "integer power is not exact")
    call require(index(text, "    return (i_n_p_k_iota_g_recip, h_total, "// &
        "inv_n_p_k_iota_sq, sqrt_z_p_z_pow7)") > 0, &
        "outputs are not returned in order")

    changed = spec
    changed%precision = PRECISION_REAL32
    source = emit_jax_kernel_ir(ir, changed, ok, message)
    call require(.not. ok .and. index(message, "JAX emitter supports only real64") > 0, &
        "real32 accepted")

    changed = spec
    changed%target = TARGET_CUDA
    source = emit_jax_kernel_ir(ir, changed, ok, message)
    call require(.not. ok, "device target accepted")

    changed = spec
    changed%args(1) = str("jnp")
    renamed = ir
    renamed%nodes(1)%name = str("jnp")
    source = emit_jax_kernel_ir(renamed, changed, ok, message)
    call require(.not. ok .and. index(message, "reserved in JAX: jnp") > 0, &
        "module name jnp accepted")
    source = emit_python_kernel_ir(renamed, changed, ok, message)
    call require(ok, "NumPy backend refused the name jnp")

    renamed = ir
    renamed%nodes(20)%name = str("erf")
    source = emit_jax_kernel_ir(renamed, spec, ok, message)
    call require(.not. ok .and. index(message, "unsupported JAX function erf") > 0, &
        "function without a jax.numpy ufunc accepted")
    write(*, "(a)") "test_jax_emitter: all checks passed"

contains

    subroutine require(condition, why)
        logical, intent(in) :: condition
        character(*), intent(in) :: why
        if (.not. condition) then
            write(*, "(a)") "FAIL: "//trim(why)
            error stop 1
        end if
    end subroutine require
end program test_jax_emitter

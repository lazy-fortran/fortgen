program test_warp_emitter
    !! Structure and refusal checks of the Warp backend. Executed values and
    !! tape gradients are checked separately by test_warp_kernel.py, which
    !! needs Warp.
    use fortgen_ir_text, only: read_kernel_ir_file
    use fortgen_kernel_ir, only: kernel_ir_t
    use fortgen_kernel_emit, only: kernel_emit_spec_t, emit_warp_kernel_ir, &
        emit_warp_batch_ir, emit_warp_grad_ir, emit_jax_kernel_ir, TARGET_DEFAULT, TARGET_CUDA, &
        PRECISION_REAL32, PRECISION_MIXED
    use fortgen_string, only: str, str_t, chars
    implicit none

    type(kernel_ir_t) :: ir, renamed, imaginary, batch, primal, vjp
    type(kernel_emit_spec_t) :: spec, changed, imaginary_spec, batch_spec, primal_spec, &
        vjp_spec
    type(str_t) :: source
    character(:), allocatable :: message, test_dir, text
    character(len=4096) :: argument
    logical :: ok

    ! fpm runs tests from the project root and passes no argument.
    test_dir = "test"
    if (command_argument_count() > 0) then
        call get_command_argument(1, argument)
        test_dir = trim(argument)
    end if
    call read_kernel_ir_file(test_dir//"/warp_kernel.fgir", ir, spec, ok, message)
    call require(ok, message)
    spec%target = TARGET_DEFAULT

    text = emit(ir, spec)
    call require(index(text, "import warp as wp") > 0 .and. &
        index(text, "import warp as wp") < index(text, "@wp.func"), &
        "warp is not imported before the leaf")
    call require(index(text, "@wp.func"//new_line("a")//"def warp_kernel(k: wp.float64, "// &
        "n: wp.float64, iota: wp.float64, sigma: wp.float64, z: wp.float64):") > 0, &
        "missing decorated, typed def line")
    call require(index(text, "numpy") == 0 .and. index(text, "jnp") == 0, &
        "NumPy or JAX call left in Warp source")
    call require(index(text, "wp.float64(0.3) * ") > 0, "literal is not typed")
    call require(index(text, "wp.float64(3.141592653589793)") > 0, "pi is not a typed literal")
    call require(index(text, "wp.atan2(z, k)") > 0, "missing wp.atan2")
    call require(index(text, "wp.max(wp.max(z, k), n)") > 0, "n-ary Max is not nested")
    call require(index(text, "wp.pow(z, wp.float64(0.3))") > 0, "real power is not wp.pow")
    call require(index(text, "wp.pow(z, wp.float64(7.0))") > 0, &
        "integer power is not wp.pow with a typed exponent")
    call require(index(text, " ** ") == 0, "untyped ** left in Warp source")

    changed = spec
    changed%precision = PRECISION_REAL32
    text = emit(ir, changed)
    call require(index(text, "z: wp.float32") > 0 .and. index(text, "wp.float32(0.3)") > 0 &
        .and. index(text, "float64") == 0, "real32 is not typed as wp.float32")

    changed = spec
    changed%precision = PRECISION_MIXED
    source = emit_warp_kernel_ir(ir, changed, ok, message)
    call require(.not. ok .and. index(message, "not mixed precision") > 0, &
        "mixed precision accepted")

    changed = spec
    changed%target = TARGET_CUDA
    source = emit_warp_kernel_ir(ir, changed, ok, message)
    call require(.not. ok, "device target accepted")

    changed = spec
    changed%args(1) = str("wp")
    renamed = ir
    renamed%nodes(1)%name = str("wp")
    source = emit_warp_kernel_ir(renamed, changed, ok, message)
    call require(.not. ok .and. index(message, "reserved in Warp: wp") > 0, &
        "module name wp accepted")
    source = emit_jax_kernel_ir(renamed, changed, ok, message)
    call require(ok, "JAX backend refused the name wp")

    renamed = ir
    renamed%nodes(20)%name = str("asinh")
    source = emit_warp_kernel_ir(renamed, spec, ok, message)
    call require(.not. ok .and. index(message, "unsupported Warp function asinh") > 0, &
        "function without a Warp builtin accepted")
    renamed%nodes(20)%name = str("erf")
    text = emit(renamed, spec)
    call require(index(text, "wp.erf(") > 0, "erf is not wp.erf")

    call read_kernel_ir_file(test_dir//"/python_kernel.fgir", imaginary, &
        imaginary_spec, ok, message)
    call require(ok, message)
    imaginary_spec%target = TARGET_DEFAULT
    source = emit_warp_kernel_ir(imaginary, imaginary_spec, ok, message)
    call require(.not. ok .and. index(message, "unsupported Warp constant i") > 0, &
        "imaginary unit accepted")

    call read_kernel_ir_file(test_dir//"/batch_kernel.fgir", batch, batch_spec, ok, message)
    call require(ok, message)
    batch_spec%target = TARGET_DEFAULT
    source = emit_warp_batch_ir(batch, batch_spec, ok, message)
    call require(ok, message)
    text = chars(source)
    call require(index(text, "@wp.kernel"//new_line("a")//"def batch_kernel_batch("// &
        "pts: wp.array2d(dtype=wp.float64), fg: wp.array2d(dtype=wp.float64), "// &
        "hv: wp.array(dtype=wp.float64), a: wp.float64):") > 0, "batch signature")
    call require(index(text, "    f, g, h = batch_kernel(pts[batch_i, 1], "// &
        "pts[batch_i, 0], a)") > 0, "leaf outputs are not unpacked")
    call require(index(text, "    fg[batch_i, 1] = f") > 0 .and. &
        index(text, "    hv[batch_i] = h") > 0, "outputs are not stored by column")
    changed = batch_spec
    changed%layout%names(3) = str("wp")
    source = emit_warp_batch_ir(batch, changed, ok, message)
    call require(.not. ok, "group name wp accepted")
    changed = batch_spec
    changed%layout%names(3) = str("h")
    source = emit_warp_batch_ir(batch, changed, ok, message)
    call require(.not. ok .and. index(message, "reserved: h") > 0, &
        "group named like an output accepted")
    changed = batch_spec
    changed%outputs(3) = str("batch_i")
    source = emit_warp_batch_ir(batch, changed, ok, message)
    call require(.not. ok .and. index(message, "reserved in the Warp batch: batch_i") > 0, &
        "output named batch_i accepted")

    call read_kernel_ir_file(test_dir//"/warp_grad.fgir", primal, primal_spec, ok, message)
    call require(ok, message)
    call read_kernel_ir_file(test_dir//"/warp_grad_vjp.fgir", vjp, vjp_spec, ok, message)
    call require(ok, message)
    source = emit_warp_grad_ir(primal, primal_spec, vjp, vjp_spec, ok, message)
    call require(ok, message)
    text = chars(source)
    call require(index(text, "import warp as wp") > 0 .and. &
        index(text, "import warp as wp", back=.true.) == index(text, "import warp as wp"), &
        "gradient module does not import warp exactly once")
    call require(index(text, "@wp.func"//new_line("a")//"def warp_grad(") > 0 .and. &
        index(text, "@wp.func"//new_line("a")//"def warp_grad(") < &
        index(text, "@wp.func_grad(warp_grad)"), "primal leaf does not precede its gradient")
    call require(index(text, "@wp.func_grad(warp_grad)"//new_line("a")// &
        "def warp_grad_vjp(x: wp.float64, y: wp.float64, adj_g: wp.float64, "// &
        "adj_h: wp.float64):") > 0, "missing typed func_grad def line")
    call require(index(text, "    wp.adjoint[x] += ") > 0 .and. &
        index(text, "    wp.adjoint[y] += ") > 0, "adjoints are not accumulated")
    call require(index(text, "return", back=.true.) < index(text, "@wp.func_grad"), &
        "gradient returns a value")
    changed = vjp_spec
    changed%args(1) = str("y")
    changed%args(2) = str("x")
    source = emit_warp_grad_ir(primal, primal_spec, vjp, changed, ok, message)
    call require(.not. ok .and. index(message, "differs from the primal: y") > 0, &
        "reordered gradient arguments accepted")
    changed = vjp_spec
    changed%precision = PRECISION_REAL32
    source = emit_warp_grad_ir(primal, primal_spec, vjp, changed, ok, message)
    call require(.not. ok .and. index(message, "precision") > 0, &
        "gradient precision mismatch accepted")
    changed = vjp_spec
    changed%name = primal_spec%name
    source = emit_warp_grad_ir(primal, primal_spec, vjp, changed, ok, message)
    call require(.not. ok .and. index(message, "name other than the primal") > 0, &
        "gradient named like the primal accepted")
    changed = vjp_spec
    changed%args = vjp_spec%args(1:3)
    source = emit_warp_grad_ir(primal, primal_spec, vjp, changed, ok, message)
    call require(.not. ok .and. index(message, "one adjoint per primal output") > 0, &
        "missing output adjoint accepted")
    changed = vjp_spec
    changed%outputs = vjp_spec%outputs(1:1)
    source = emit_warp_grad_ir(primal, primal_spec, vjp, changed, ok, message)
    call require(.not. ok .and. index(message, "one adjoint per primal argument") > 0, &
        "missing argument adjoint accepted")
    write(*, "(a)") "test_warp_emitter: all checks passed"

contains

    function emit(graph, settings) result(source_text)
        type(kernel_ir_t), intent(in) :: graph
        type(kernel_emit_spec_t), intent(in) :: settings
        character(:), allocatable :: source_text
        logical :: emitted
        character(:), allocatable :: why

        source = emit_warp_kernel_ir(graph, settings, emitted, why)
        call require(emitted, why)
        source_text = chars(source)
    end function emit

    subroutine require(condition, why)
        logical, intent(in) :: condition
        character(*), intent(in) :: why
        if (.not. condition) then
            write(*, "(a)") "FAIL: "//trim(why)
            error stop 1
        end if
    end subroutine require
end program test_warp_emitter

program fortgen_codegen
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit
    use fortgen_ir_text, only: read_kernel_ir_file
    use fortgen_kernel_ir, only: kernel_ir_t
    use fortgen_kernel_emit, only: kernel_emit_spec_t, emit_fortran_kernel_ir, &
        emit_cuda_device_ir, emit_cuda_batch_ir, emit_python_kernel_ir, &
        emit_metal_device_ir, emit_jax_kernel_ir, emit_fortran_batch_ir, emit_jax_batch_ir, &
        emit_warp_kernel_ir, emit_warp_batch_ir, emit_warp_grad_ir, emit_torch_kernel_ir, &
        emit_jax_grad_ir, emit_torch_grad_ir, emit_fortad_rule_ir, TARGET_CUDA, TARGET_METAL, TARGET_DEFAULT
    use fortgen_string, only: str_t, chars
    implicit none

    type(kernel_ir_t) :: ir, vjp_ir, jvp_ir
    type(kernel_emit_spec_t) :: spec, vjp_spec, jvp_spec
    type(str_t) :: source
    character(len=32) :: backend
    character(len=2048) :: input_path, output_path, vjp_path, jvp_path
    character(:), allocatable :: message
    integer :: narg, unit, ios, first_output
    logical :: ok

    backend = ""
    narg = command_argument_count()
    if (narg >= 1) call get_command_argument(1, backend)
    ! The -grad backends read the reverse-derivative kernel as a second input.
    first_output = 3
    if (is_grad(trim(backend))) first_output = 4
    if (trim(backend) == "fortad-rule") first_output = 5
    if (narg < first_output - 1 .or. narg > first_output) then
        write(error_unit, "(a)") "usage: fortgen-codegen fortran|fortran-batch|cuda|cuda-batch|metal|python|jax|jax-batch|"// &
            "warp|warp-batch|torch INPUT [OUTPUT]"
        write(error_unit, "(a)") "       fortgen-codegen jax-grad|torch-grad|warp-grad INPUT VJP_INPUT [OUTPUT]"
        write(error_unit, "(a)") "       fortgen-codegen fortad-rule INPUT JVP_INPUT VJP_INPUT [OUTPUT]"
        error stop 2
    end if
    call get_command_argument(2, input_path)
    output_path = ""
    if (narg == first_output) call get_command_argument(first_output, output_path)

    call read_kernel_ir_file(trim(input_path), ir, spec, ok, message)
    if (.not. ok) then
        write(error_unit, "(a)") trim(message)
        error stop 1
    end if

    select case (trim(backend))
    case ("fortran")
        source = emit_fortran_kernel_ir(ir, spec, ok, message)
    case ("fortran-batch")
        source = emit_fortran_batch_ir(ir, spec, ok, message)
    case ("cuda")
        spec%target = TARGET_CUDA
        source = emit_cuda_device_ir(ir, spec, ok, message)
    case ("cuda-batch")
        spec%target = TARGET_CUDA
        source = emit_cuda_batch_ir(ir, spec, ok, message)
    case ("metal")
        spec%target = TARGET_METAL
        source = emit_metal_device_ir(ir, spec, ok, message)
    case ("python")
        spec%target = TARGET_DEFAULT
        source = emit_python_kernel_ir(ir, spec, ok, message)
    case ("jax")
        spec%target = TARGET_DEFAULT
        source = emit_jax_kernel_ir(ir, spec, ok, message)
    case ("jax-batch")
        spec%target = TARGET_DEFAULT
        source = emit_jax_batch_ir(ir, spec, ok, message)
    case ("warp")
        spec%target = TARGET_DEFAULT
        source = emit_warp_kernel_ir(ir, spec, ok, message)
    case ("warp-batch")
        spec%target = TARGET_DEFAULT
        source = emit_warp_batch_ir(ir, spec, ok, message)
    case ("torch")
        spec%target = TARGET_DEFAULT
        source = emit_torch_kernel_ir(ir, spec, ok, message)
    case ("jax-grad", "torch-grad", "warp-grad")
        call get_command_argument(3, vjp_path)
        call read_kernel_ir_file(trim(vjp_path), vjp_ir, vjp_spec, ok, message)
        if (ok) then
            spec%target = TARGET_DEFAULT
            vjp_spec%target = TARGET_DEFAULT
            select case (trim(backend))
            case ("jax-grad")
                source = emit_jax_grad_ir(ir, spec, vjp_ir, vjp_spec, ok, message)
            case ("torch-grad")
                source = emit_torch_grad_ir(ir, spec, vjp_ir, vjp_spec, ok, message)
            case default
                source = emit_warp_grad_ir(ir, spec, vjp_ir, vjp_spec, ok, message)
            end select
        end if
    case ("fortad-rule")
        call get_command_argument(3, jvp_path)
        call get_command_argument(4, vjp_path)
        call read_kernel_ir_file(trim(jvp_path), jvp_ir, jvp_spec, ok, message)
        if (ok) call read_kernel_ir_file(trim(vjp_path), vjp_ir, vjp_spec, ok, message)
        if (ok) source = emit_fortad_rule_ir(ir, spec, jvp_ir, jvp_spec, vjp_ir, &
            vjp_spec, ok, message)
    case default
        write(error_unit, "(a)") "fortgen-codegen: backend must be fortran, fortran-batch, cuda, cuda-batch, "// &
            "metal, python, jax, jax-batch, jax-grad, warp, warp-batch, warp-grad, torch, torch-grad or fortad-rule"
        error stop 2
    end select
    if (.not. ok) then
        write(error_unit, "(a)") trim(message)
        error stop 1
    end if

    if (len_trim(output_path) == 0) then
        write(output_unit, "(a)", advance="no") chars(source)
    else
        open(newunit=unit, file=trim(output_path), status="replace", action="write", iostat=ios)
        if (ios /= 0) then
            write(error_unit, "(a)") "fortgen-codegen: cannot open output file"
            error stop 1
        end if
        write(unit, "(a)", advance="no") chars(source)
        close(unit)
    end if
contains

    logical function is_grad(name)
        character(*), intent(in) :: name
        is_grad = name == "jax-grad" .or. name == "torch-grad" .or. name == "warp-grad"
    end function is_grad
end program fortgen_codegen

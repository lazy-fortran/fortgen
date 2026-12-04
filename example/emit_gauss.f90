!> Reads the kernel IR file gauss.fgir and prints its CUDA leaf.
program emit_gauss
    use fortgen_ir_text, only: read_kernel_ir_file
    use fortgen_kernel_ir, only: kernel_ir_t
    use fortgen_kernel_emit, only: kernel_emit_spec_t, emit_cuda_device_ir, TARGET_CUDA
    use fortgen_string, only: str_t, chars
    implicit none

    type(kernel_ir_t) :: ir
    type(kernel_emit_spec_t) :: spec
    type(str_t) :: source
    character(:), allocatable :: message
    logical :: ok

    call read_kernel_ir_file('gauss.fgir', ir, spec, ok, message)
    if (.not. ok) error stop message
    spec%target = TARGET_CUDA
    source = emit_cuda_device_ir(ir, spec, ok, message)
    if (.not. ok) error stop message
    write(*, '(a)', advance='no') chars(source)
end program emit_gauss

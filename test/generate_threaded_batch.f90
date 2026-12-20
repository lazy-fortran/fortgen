program generate_threaded_batch
    !! Writes the threaded Fortran batch of an IR file, for the lint of
    !! generated kernels.
    use fortgen_ir_text, only: read_kernel_ir_file
    use fortgen_kernel_ir, only: kernel_ir_t
    use fortgen_kernel_emit, only: kernel_emit_spec_t, emit_fortran_batch_ir
    use fortgen_string, only: str_t, chars
    implicit none
    type(kernel_ir_t) :: ir
    type(kernel_emit_spec_t) :: spec
    type(str_t) :: source
    character(2048) :: input, output
    character(:), allocatable :: message
    integer :: unit
    logical :: ok

    call get_command_argument(1, input)
    call get_command_argument(2, output)
    call read_kernel_ir_file(trim(input), ir, spec, ok, message)
    if (.not. ok) error stop message
    spec%batch_threaded = .true.
    source = emit_fortran_batch_ir(ir, spec, ok, message)
    if (.not. ok) error stop message
    open (newunit=unit, file=trim(output), status='replace', action='write')
    write (unit, '(a)') chars(source)
    close (unit)
end program generate_threaded_batch

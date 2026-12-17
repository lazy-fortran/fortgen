!> Writes the kernels shown in the documentation into the current directory.
!>
!> The documentation build runs this program in its media directory and the
!> pages include the files it writes, so every listing on the site is output
!> of the current emitters. The program stops with an error when the example
!> in README.md differs from that output.
program doc_kernels
    use, intrinsic :: iso_fortran_env, only: error_unit
    use fortgen_ir_text, only: read_kernel_ir_file
    use fortgen_kernel_ir, only: kernel_ir_t
    use fortgen_kernel_emit, only: kernel_emit_spec_t, emit_fortran_kernel_ir, &
        emit_cuda_device_ir, emit_jax_kernel_ir, emit_fortran_batch_ir, &
        emit_cuda_batch_ir, emit_jax_batch_ir, emit_warp_kernel_ir, &
        emit_warp_batch_ir, emit_torch_kernel_ir, TARGET_CUDA, TARGET_DEFAULT, &
        PRECISION_REAL32, PRECISION_MIXED
    use fortgen_precision_emit, only: emit_cpu_precision_variants
    use fortgen_string, only: str_t, chars
    implicit none

    character(len=*), parameter :: nl = new_line('a')
    ! g = exp(-x**2/(2 s**2)) and its derivative dg = -x/s**2 g
    character(len=*), parameter :: gauss_nodes = &
        'fortgen.kernel_ir.v1'//nl// &
        'kernel gauss'//nl// &
        'precision real64'//nl// &
        'target default'//nl// &
        'arg x'//nl// &
        'arg s'//nl// &
        'out g 7'//nl// &
        'out dg 9'//nl// &
        'node 1 symbol x'//nl// &
        'node 2 symbol s'//nl// &
        'node 3 literal -5.00000000000000000e-01'//nl// &
        'node 4 literal -2.00000000000000000e+00'//nl// &
        'node 5 pow 2 2 4'//nl// &
        'node 6 mul 4 3 1 1 5'//nl// &
        'node 7 function exp 1 6'//nl// &
        'node 8 literal -1.00000000000000000e+00'//nl// &
        'node 9 mul 4 8 1 5 7'//nl
    character(len=*), parameter :: batch_layout = &
        'group xs in'//nl// &
        'group gd out 2'//nl// &
        'place x xs 1'//nl// &
        'place g gd 1'//nl// &
        'place dg gd 2'//nl

    type(kernel_ir_t) :: ir
    type(kernel_emit_spec_t) :: spec, variant
    type(str_t) :: source
    character(:), allocatable :: message
    character(:), allocatable :: readme_f90
    logical :: ok

    call put('gauss.fgir', gauss_nodes//'end'//nl)
    call load('gauss.fgir')
    source = emit_fortran_kernel_ir(ir, spec, ok, message)
    call put_source('gauss.f90')
    readme_f90 = chars(source)

    variant = spec
    variant%target = TARGET_CUDA
    source = emit_cuda_device_ir(ir, variant, ok, message)
    call put_source('gauss.cu')
    variant%precision = PRECISION_REAL32
    source = emit_cuda_device_ir(ir, variant, ok, message)
    call put_source('gauss_real32.cu')

    variant = spec
    variant%target = TARGET_DEFAULT
    source = emit_jax_kernel_ir(ir, variant, ok, message)
    call put_source('gauss_jax.py')
    source = emit_warp_kernel_ir(ir, variant, ok, message)
    call put_source('gauss_warp.py')
    source = emit_torch_kernel_ir(ir, variant, ok, message)
    call put_source('gauss_torch.py')

    variant = spec
    variant%precision = PRECISION_REAL32
    source = emit_fortran_kernel_ir(ir, variant, ok, message)
    call put_source('gauss_real32.f90')
    variant%precision = PRECISION_MIXED
    source = emit_fortran_kernel_ir(ir, variant, ok, message)
    call put_source('gauss_mixed.f90')
    source = emit_cpu_precision_variants(ir, spec, ok, message)
    call put_source('gauss_family.f90')
    call put('gauss_fp16.f90', between(chars(source), '! storage=fp16', 'end subroutine gauss_fp16'))

    call put('gauss_batch.fgir', gauss_nodes//batch_layout//'end'//nl)
    call load('gauss_batch.fgir')
    source = emit_fortran_batch_ir(ir, spec, ok, message)
    call put_source('gauss_batch.f90')
    variant = spec
    variant%target = TARGET_CUDA
    source = emit_cuda_batch_ir(ir, variant, ok, message)
    call put_source('gauss_batch.cu')
    variant%target = TARGET_DEFAULT
    source = emit_jax_batch_ir(ir, variant, ok, message)
    call put_source('gauss_batch_jax.py')
    source = emit_warp_batch_ir(ir, variant, ok, message)
    call put_source('gauss_batch_warp.py')
    call check_readme(gauss_nodes//'end'//nl, readme_f90)

contains

    subroutine load(path)
        character(len=*), intent(in) :: path
        call read_kernel_ir_file(path, ir, spec, ok, message)
        if (.not. ok) call fail(path//': '//message)
    end subroutine load

    subroutine put_source(path)
        character(len=*), intent(in) :: path
        if (.not. ok) call fail(path//': '//message)
        call put(path, chars(source))
    end subroutine put_source

    subroutine put(path, text)
        character(len=*), intent(in) :: path, text
        integer :: unit
        open(newunit=unit, file=path, status='replace', access='stream', form='unformatted')
        write(unit) text
        close(unit)
    end subroutine put

    !> README.md shows the IR and the emitted Fortran of this kernel verbatim.
    subroutine check_readme(fgir, f90)
        character(len=*), intent(in) :: fgir, f90
        character(len=*), parameter :: path = '../../README.md'
        character(:), allocatable :: readme
        integer :: unit, size_bytes, ios
        open(newunit=unit, file=path, status='old', access='stream', form='unformatted', iostat=ios)
        if (ios /= 0) call fail('cannot open '//path)
        inquire(unit=unit, size=size_bytes)
        allocate(character(len=size_bytes) :: readme)
        read(unit) readme
        close(unit)
        if (index(readme, fgir) == 0) call fail('README.md does not show gauss.fgir')
        if (index(readme, f90) == 0) call fail('README.md does not show gauss.f90')
    end subroutine check_readme

    !> The part of text from the first occurrence of first to the end of the line
    !> holding last.
    function between(text, first, last) result(part)
        character(len=*), intent(in) :: text, first, last
        character(:), allocatable :: part
        integer :: a, b
        a = index(text, first)
        b = index(text, last)
        if (a == 0 .or. b < a) call fail("no '"//first//"' ... '"//last//"'")
        b = b + len(last)
        part = text(a:b - 1)//nl
    end function between

    subroutine fail(text)
        character(len=*), intent(in) :: text
        write(error_unit, '(a)') 'doc_kernels: '//text
        error stop 1
    end subroutine fail

end program doc_kernels

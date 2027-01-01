module fortgen_kernel_emit
    !! Fortran, CUDA, Metal, Python, JAX and Warp source of one kernel IR, as a leaf
    !! function for one point or as a batch over many points.
    use, intrinsic :: iso_fortran_env, only: real32, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use fortgen_kernel_ir, only: kernel_ir_t, kernel_ir_node_t, IR_LITERAL, &
        IR_SYMBOL, IR_CONSTANT, IR_ADD, IR_MUL, IR_POW, IR_FUNCTION, &
        TYPE_DEFAULT, TYPE_REAL32, TYPE_REAL64, TYPE_UINT32, TYPE_UINT64, TYPE_BOOL, &
        IR_SUB, IR_SHL, IR_SHR, IR_BITAND, IR_BITOR, IR_LT, IR_LE, IR_EQ, &
        IR_NE, IR_GE, IR_GT, IR_AND, IR_OR, IR_NOT, IR_SELECT, IR_CAST, &
        IR_MULHI, IR_DIV, kernel_ir_is_typed, kernel_ir_validate_types
    use fortgen_string, only: str_t, strbuf_t, str, chars, shortest_decimal
    use fortgen_functions, only: fortran_function_supported, &
        fortran_function_arity_ok, fortran_function_uses_special, &
        fortran_function_spelling, select_function
    use fortgen_kernel_target, only: TARGET_DEFAULT_VALUE => TARGET_DEFAULT, &
        TARGET_FORTRAN_CPU_VALUE => TARGET_FORTRAN_CPU, &
        TARGET_FORTRAN_OPENMP_TARGET_VALUE => TARGET_FORTRAN_OPENMP_TARGET, &
        TARGET_FORTRAN_OPENACC_VALUE => TARGET_FORTRAN_OPENACC, &
        TARGET_DUAL_VALUE => TARGET_FORTRAN_OPENMP_TARGET_AND_OPENACC, &
        TARGET_CUDA_VALUE => TARGET_CUDA, &
        TARGET_METAL_VALUE => TARGET_METAL, &
        TARGET_SIMD_VALUE => TARGET_FORTRAN_OPENMP_SIMD, &
        target_directives, target_is_valid, target_name
    use fortgen_precision, only: PRECISION_REAL64, PRECISION_REAL32, &
        PRECISION_MIXED, precision_is_valid, precision_name
    use fortgen_names, only: valid_fortran_name, same_fortran_name, map_fortran_names
    use fortgen_mnemonic, only: name_pool_t, mnemonic_reserved_words, mnemonic_token, &
        mnemonic_number, mnemonic_join, mnemonic_product, mnemonic_sum, mnemonic_power, &
        mnemonic_call, mnemonic_binary, mnemonic_choice, mnemonic_owned
    use fortgen_layout, only: wrap_fortran_source
    use fortgen_batch_layout, only: batch_layout_t, GROUP_INPUT, GROUP_OUTPUT, &
        layout_is_batch, validate_batch_layout
    implicit none
    private

    public :: kernel_emission_policy_t, kernel_emit_spec_t
    public :: emit_fortran_kernel_ir, emit_cuda_device_ir, emit_python_kernel_ir
    public :: emit_jax_kernel_ir, emit_fortran_batch_ir, emit_jax_batch_ir
    public :: emit_cuda_batch_ir, emit_metal_device_ir
    public :: emit_warp_kernel_ir, emit_warp_batch_ir, emit_warp_grad_ir
    public :: emit_torch_kernel_ir, emit_jax_grad_ir, emit_torch_grad_ir
    public :: emit_fortad_rule_ir
    public :: TARGET_DEFAULT, TARGET_FORTRAN_CPU
    public :: TARGET_FORTRAN_OPENMP_TARGET, TARGET_FORTRAN_OPENACC
    public :: TARGET_FORTRAN_OPENMP_TARGET_AND_OPENACC, TARGET_CUDA
    public :: TARGET_METAL, TARGET_FORTRAN_OPENMP_SIMD
    public :: target_name
    public :: PRECISION_REAL64, PRECISION_REAL32, PRECISION_MIXED
    public :: precision_name

    !> Rows per block of a threaded batch.
    integer, parameter :: BATCH_BLOCK = 1024
    integer, parameter :: TARGET_DEFAULT = TARGET_DEFAULT_VALUE
    integer, parameter :: TARGET_FORTRAN_CPU = TARGET_FORTRAN_CPU_VALUE
    integer, parameter :: TARGET_FORTRAN_OPENMP_TARGET = TARGET_FORTRAN_OPENMP_TARGET_VALUE
    integer, parameter :: TARGET_FORTRAN_OPENACC = TARGET_FORTRAN_OPENACC_VALUE
    integer, parameter :: TARGET_FORTRAN_OPENMP_TARGET_AND_OPENACC = TARGET_DUAL_VALUE
    integer, parameter :: TARGET_CUDA = TARGET_CUDA_VALUE
    integer, parameter :: TARGET_METAL = TARGET_METAL_VALUE
    integer, parameter :: TARGET_FORTRAN_OPENMP_SIMD = TARGET_SIMD_VALUE
    integer, parameter :: dp = real64
    integer, parameter :: BACKEND_FORTRAN = 1
    integer, parameter :: BACKEND_CUDA = 2
    integer, parameter :: BACKEND_PYTHON = 3
    integer, parameter :: BACKEND_METAL = 4
    integer, parameter :: BACKEND_JAX = 5
    integer, parameter :: BACKEND_WARP = 6
    integer, parameter :: BACKEND_TORCH = 7

    !> Choices that shape the source before a compiler sees it. None relies on
    !> fast-math reassociation by the compiler.
    type :: kernel_emission_policy_t
        !> Integer powers up to this magnitude become products, negative ones
        !> products of a reciprocal. Zero keeps the powers.
        integer :: small_power_limit = 3
        !> Exact zeros and ones disappear, exact constant powers are folded.
        logical :: fold_exact_constants = .true.
        !> The reciprocal of a constant becomes a literal.
        logical :: eliminate_constant_divisions = .true.
        !> Several literal operands of one sum or product become one literal,
        !> 2*x*0.5 becomes x, at the price of the rounding of their product.
        logical :: combine_literals = .true.
        !> b**(n/2) becomes sqrt(b)**n: a square root and multiplications
        !> instead of a general power.
        logical :: half_powers_as_sqrt = .true.
        !> Products used once stand inside their sum, where a compiler can form
        !> a fused multiply-add.
        logical :: shape_fma = .true.
    end type kernel_emission_policy_t

    type :: kernel_emit_spec_t
        type(str_t) :: name
        type(str_t), allocatable :: args(:)
        type(str_t), allocatable :: outputs(:)
        integer, allocatable :: arg_types(:), output_types(:)
        !> Optional text in front of every temporary name.
        type(str_t) :: temp_prefix
        integer :: target = TARGET_DEFAULT
        type(kernel_emission_policy_t) :: policy
        integer :: precision = PRECISION_REAL64
        !> Fortran kernels are pure, and elemental when every dummy is scalar.
        !> A threaded batch keeps its OpenMP loop in an impure driver around
        !> the pure column kernel.
        logical :: pure_procedure = .true.
        type(str_t) :: special_module
        type(str_t) :: producer
        type(str_t) :: generator
        type(str_t) :: generator_revision
        type(str_t) :: regenerate_command
        !! Python, JAX and Warp backends only: optional docstring of the emitted
        !! function.
        type(str_t) :: docstring
        !> Batch emitters only: group arrays and uniform arguments.
        type(batch_layout_t) :: layout
        !> Fortran batch only: run the loop on a thread team. Leave it off when
        !> the caller is inside its own parallel region.
        logical :: batch_threaded = .false.
        !> TARGET_FORTRAN_OPENMP_SIMD only: arguments with one value for all
        !> points of a vectorised loop.
        type(str_t), allocatable :: uniform(:)
    end type kernel_emit_spec_t

contains

    !> Fortran subroutine `NAME(args..., outputs...)` for one point. On failure
    !> `ok` is false, `message` says why and the source is empty.
    function emit_fortran_kernel_ir(ir, spec, ok, message) result(source)
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emit_spec_t), intent(in) :: spec
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        type(str_t) :: source
        type(kernel_ir_t) :: mapped_ir, prepared
        type(kernel_emit_spec_t) :: mapped_spec
        type(str_t), allocatable :: original_names(:), emitted_names(:)
        logical, allocatable :: changed_names(:)

        call prepare_fortran_ir(ir, spec, mapped_ir, mapped_spec, original_names, &
            emitted_names, changed_names, ok, message)
        if (.not. ok) then
            source = str("")
            return
        end if
        call validate(mapped_ir, mapped_spec, BACKEND_FORTRAN, ok, message)
        if (.not. ok) then
            source = str("")
            return
        end if
        call apply_emission_policy(mapped_ir, mapped_spec%policy, prepared, ok, message)
        if (.not. ok) then
            source = str("")
            return
        end if
        call check_temporaries(prepared, mapped_spec, ok, message)
        if (.not. ok) then
            source = str("")
            return
        end if
        source = emit_source(prepared, mapped_spec, BACKEND_FORTRAN, original_names, &
            emitted_names, changed_names)
    end function emit_fortran_kernel_ir

    !> CUDA `extern "C" __device__` function for one point, with the outputs
    !> as pointers. On failure `ok` is false and `message` says why.
    function emit_cuda_device_ir(ir, spec, ok, message) result(source)
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emit_spec_t), intent(in) :: spec
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        type(str_t) :: source
        type(kernel_ir_t) :: prepared

        call validate(ir, spec, BACKEND_CUDA, ok, message)
        if (.not. ok) then
            source = str("")
            return
        end if
        call apply_emission_policy(ir, spec%policy, prepared, ok, message)
        if (.not. ok) then
            source = str("")
            return
        end if
        source = emit_source(prepared, spec, BACKEND_CUDA)
    end function emit_cuda_device_ir

    !> Metal function for one point. Metal has no binary64 type, so a kernel
    !> with real64 arithmetic is refused.
    function emit_metal_device_ir(ir, spec, ok, message) result(source)
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emit_spec_t), intent(in) :: spec
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        type(str_t) :: source
        type(kernel_ir_t) :: prepared

        call validate(ir, spec, BACKEND_METAL, ok, message)
        if (.not. ok) then
            source = str("")
            return
        end if
        call apply_emission_policy(ir, spec%policy, prepared, ok, message)
        if (.not. ok) then
            source = str("")
            return
        end if
        source = emit_source(prepared, spec, BACKEND_METAL)
    end function emit_metal_device_ir

    function emit_cuda_batch_ir(ir, spec, ok, message) result(source)
        !! Without a batch layout, one packed structure-of-arrays boundary:
        !! field j starts at j*n. With one, a pointer per group.
        !! The caller owns allocation, stream, launch geometry and reductions.
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emit_spec_t), intent(in) :: spec
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        type(str_t) :: source, leaf
        type(strbuf_t) :: b
        character(:), allocatable :: input_type, output_type, name
        character(:), allocatable :: count_name, index_name, input_name, output_name
        integer :: j

        source = str('')
        if (kernel_ir_is_typed(ir) .or. allocated(spec%arg_types) .or. &
            allocated(spec%output_types)) then
            ok = .false.
            message = "kernel emitter: typed CUDA batches are not supported"
            return
        end if
        leaf = emit_cuda_device_ir(ir, spec, ok, message)
        if (.not. ok) return
        if (layout_is_batch(spec%layout)) then
            source = emit_cuda_group_batch(spec, leaf, ok, message)
            return
        end if
        name = chars(spec%name)
        ok = .false.
        message = 'CUDA batch name exceeds 63 characters with _batch suffix'
        if (len(name) > 57) return
        ! Only rename a local when it would hide the scalar device procedure.
        count_name = 'n'; index_name = 'i'
        input_name = 'inputs'; output_name = 'outputs'
        if (name == 'n') count_name = 'fg_batch_n'
        if (name == 'i') index_name = 'fg_batch_i'
        if (name == 'inputs') input_name = 'fg_batch_inputs'
        if (name == 'outputs') output_name = 'fg_batch_outputs'
        input_type = 'double'
        output_type = 'double'
        if (spec%precision /= PRECISION_REAL64) input_type = 'float'
        if (spec%precision == PRECISION_REAL32) output_type = 'float'
        call b%append('#include <cstddef>')
        call b%newline()
        call b%append('#include <cmath>')
        call b%newline()
        call b%append(chars(leaf))
        call b%newline()
        call b%append('static __global__ void '//name//'_batch(')
        call b%newline()
        call b%append('    std::size_t '//count_name//', const '//input_type// &
            '* '//input_name//', '//output_type//'* '//output_name//') {')
        call b%newline()
        call b%append('    const std::size_t '//index_name//' = std::size_t(blockIdx.x)'// &
            '*blockDim.x + threadIdx.x;')
        call b%newline()
        call b%append('    if ('//index_name//' >= '//count_name//') return;')
        call b%newline()
        call b%append('    '//name//'(')
        call b%newline()
        do j = 1, size(spec%args)
            call b%append('        '//input_name//'['//chars(str(j - 1))// &
                '*'//count_name//' + '//index_name//']')
            if (j < size(spec%args) .or. size(spec%outputs) > 0) &
                call b%append(',')
            call b%newline()
        end do
        do j = 1, size(spec%outputs)
            call b%append('        &'//output_name//'['//chars(str(j - 1))// &
                '*'//count_name//' + '//index_name//']')
            if (j < size(spec%outputs)) call b%append(',')
            call b%newline()
        end do
        call b%append('    );')
        call b%newline()
        call b%append('}')
        call b%newline()
        source = b%to_str()
        ok = .true.
        message = ''
    end function emit_cuda_batch_ir

    !> Emit `subroutine name_batch(batch_n, groups..., uniforms...)`. It
    !> passes the group columns to an internal procedure whose loop over the
    !> points evaluates the kernel body in place, so the loop contains no call
    !> that the compiler would have to inline. Groups come in layout order,
    !> uniform arguments in argument order.
    function emit_fortran_batch_ir(ir, spec, ok, message) result(source)
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emit_spec_t), intent(in) :: spec
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        type(str_t) :: source
        type(kernel_ir_t) :: mapped_ir, prepared
        type(kernel_emit_spec_t) :: mapped_spec
        type(str_t), allocatable :: original_names(:), emitted_names(:)
        logical, allocatable :: changed_names(:)
        character(:), allocatable :: name
        integer :: k

        source = str("")
        call check_batch_spec(ir, spec, BACKEND_FORTRAN, ok, message)
        if (.not. ok) return
        call prepare_fortran_ir(ir, spec, mapped_ir, mapped_spec, original_names, &
            emitted_names, changed_names, ok, message)
        if (.not. ok) return
        call validate(mapped_ir, mapped_spec, BACKEND_FORTRAN, ok, message)
        if (.not. ok) return
        call validate_batch_layout(spec%layout, mapped_spec%args, mapped_spec%outputs, &
            [character(len=64) :: "batch_n", "batch_i", "batch_lo", "batch_hi", &
            chars(spec%name)//"_batch", &
            chars(spec%name)//"_columns"], ok, message)
        if (.not. ok) return
        do k = 1, size(mapped_spec%args) + size(mapped_spec%outputs)
            if (k <= size(mapped_spec%args)) then
                name = chars(mapped_spec%args(k))
            else
                name = chars(mapped_spec%outputs(k - size(mapped_spec%args)))
            end if
            if (same_fortran_name(name, "batch_n") .or. same_fortran_name(name, "batch_i") &
                .or. same_fortran_name(name, "batch_lo") .or. &
                same_fortran_name(name, "batch_hi")) then
                ok = .false.
                message = "kernel emitter: name is reserved by the batch loop: "//name
                return
            end if
        end do
        call apply_emission_policy(mapped_ir, mapped_spec%policy, prepared, ok, message)
        if (.not. ok) return
        call check_temporaries(prepared, mapped_spec, ok, message)
        if (.not. ok) return
        source = emit_fortran_batch_source(prepared, mapped_spec, original_names, &
            emitted_names, changed_names)
    end function emit_fortran_batch_ir

    subroutine check_batch_spec(ir, spec, backend, ok, message)
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emit_spec_t), intent(in) :: spec
        integer, intent(in) :: backend
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message

        ok = .false.
        message = ""
        if (.not. layout_is_batch(spec%layout)) then
            message = "kernel emitter: batch emission needs a batch layout"
            return
        end if
        if (kernel_ir_is_typed(ir) .or. allocated(spec%arg_types) .or. &
            allocated(spec%output_types)) then
            message = "kernel emitter: typed batch kernels are not supported"
            return
        end if
        if (len(chars(spec%name)) + 6 > 63) then
            message = "kernel emitter: name is too long for the _batch suffix"
            return
        end if
        if (backend == BACKEND_FORTRAN) then
            if (spec%target /= TARGET_DEFAULT .and. spec%target /= TARGET_FORTRAN_CPU) then
                message = "kernel emitter: Fortran batch emission needs a host target"
                return
            end if
        end if
        ok = .true.
    end subroutine check_batch_spec

    function emit_fortran_batch_source(ir, spec, original_names, emitted_names, &
            changed_names) result(source)
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emit_spec_t), intent(in) :: spec
        type(str_t), intent(in) :: original_names(:), emitted_names(:)
        logical, intent(in) :: changed_names(:)
        type(str_t) :: source
        type(kernel_ir_t) :: body
        type(strbuf_t) :: b
        character(:), allocatable :: rhs, producer, message, in_kind, out_kind
        type(str_t), allocatable :: temps(:)
        character(:), allocatable :: tmp_kind, name, inner, pure_prefix
        logical :: ok, first
        logical, allocatable :: skip_nodes(:), varying(:)
        integer, allocatable :: use_counts(:)
        integer :: k, g, j
        type(batch_layout_t) :: layout

        layout = spec%layout
        call count_ir_uses(ir, use_counts)
        call mark_fma_children(ir, spec%policy, use_counts, skip_nodes)
        producer = chars(spec%producer)
        if (len(producer) == 0) producer = "fortgen"
        name = chars(spec%name)//"_batch"
        inner = chars(spec%name)//"_columns"
        temps = temporary_names(ir, spec, skip_nodes, &
            [str("batch_n"), str("batch_i"), str("batch_lo"), str("batch_hi"), str(name), &
            str(inner), layout%names])
        pure_prefix = ""
        if (spec%pure_procedure) pure_prefix = "pure "
        in_kind = "real(real64)"
        out_kind = "real(real64)"
        tmp_kind = "real(real64)"
        if (spec%precision /= PRECISION_REAL64) then
            in_kind = "real(real32)"
            tmp_kind = "real(real32)"
        end if
        if (spec%precision == PRECISION_REAL32) out_kind = "real(real32)"
        allocate (varying(size(spec%args)))
        varying = layout%arg_group /= 0

        ! Inside the column procedure a varying argument is a rank-one array
        ! of its own name.
        body = ir
        do k = 1, body%n_nodes
            if (body%nodes(k)%operation /= IR_SYMBOL) cycle
            do j = 1, size(spec%args)
                if (chars(body%nodes(k)%name) /= chars(spec%args(j))) cycle
                if (varying(j)) body%nodes(k)%name = str(chars(spec%args(j))//"(batch_i)")
                exit
            end do
        end do

        call b%append("! Generated by "//producer//". Do not edit.")
        call b%newline()
        call append_provenance(b, spec, "!")
        call append_name_mapping(b, original_names, emitted_names, changed_names, "!")
        if (spec%batch_threaded) then
            call b%append("subroutine "//name//"(batch_n")
        else
            call b%append(pure_prefix//"subroutine "//name//"(batch_n")
        end if
        do g = 1, size(layout%names)
            call b%append(", "//chars(layout%names(g)))
        end do
        do j = 1, size(spec%args)
            if (.not. varying(j)) call b%append(", "//chars(spec%args(j)))
        end do
        call b%append(")")
        call b%newline()
        call append_kind_use(b, spec%precision)
        call append_special_use(b, ir, spec)
        call b%append("    implicit none")
        call b%newline()
        call b%append("    integer, intent(in) :: batch_n")
        call b%newline()
        do g = 1, size(layout%names)
            if (layout%roles(g) == GROUP_INPUT) then
                call b%append("    "//in_kind//", intent(in) :: ")
            else
                call b%append("    "//out_kind//", intent(out) :: ")
            end if
            call b%append(chars(layout%names(g))//"(batch_n")
            if (layout%widths(g) > 0) call b%append(", "//chars(str(layout%widths(g))))
            call b%append(")")
            call b%newline()
        end do
        do j = 1, size(spec%args)
            if (varying(j)) cycle
            call b%append("    "//in_kind//", intent(in) :: "//chars(spec%args(j)))
            call b%newline()
        end do
        if (spec%batch_threaded) then
            ! Threads take disjoint blocks of rows; each block runs the pure
            ! column kernel.
            call b%append("    integer :: batch_lo, batch_hi")
            call b%newline()
            call b%newline()
            call b%append("    !$omp parallel do schedule(static) default(none) private(batch_hi) "// &
                "shared(batch_n")
            do g = 1, size(layout%names)
                call b%append(", "//chars(layout%names(g)))
            end do
            do j = 1, size(spec%args)
                if (.not. varying(j)) call b%append(", "//chars(spec%args(j)))
            end do
            call b%append(")")
            call b%newline()
            call b%append("    do batch_lo = 1, batch_n, "//chars(str(BATCH_BLOCK)))
            call b%newline()
            call b%append("        batch_hi = min(batch_n, batch_lo + "// &
                chars(str(BATCH_BLOCK - 1))//")")
            call b%newline()
            call append_inner_call("        ", "batch_hi - batch_lo + 1", "batch_lo:batch_hi")
            call b%append("    end do")
            call b%newline()
            call b%append("    !$omp end parallel do")
            call b%newline()
        else
            call b%newline()
            ! Columns of a group are contiguous sections and pass without a copy.
            call append_inner_call("    ", "batch_n", ":")
        end if
        call b%newline()
        call b%append("contains")
        call b%newline()
        call b%newline()
        ! Distinct dummies cannot alias, so the compiler vectorises the loop
        ! without runtime overlap checks between the many columns.
        call b%append("    "//pure_prefix//"subroutine "//inner//"(batch_n")
        do j = 1, size(spec%args)
            call b%append(", "//chars(spec%args(j)))
        end do
        do k = 1, size(spec%outputs)
            call b%append(", "//chars(spec%outputs(k)))
        end do
        call b%append(")")
        call b%newline()
        call b%append("        integer, intent(in) :: batch_n")
        call b%newline()
        do j = 1, size(spec%args)
            call b%append("        "//in_kind//", intent(in) :: "//chars(spec%args(j)))
            if (varying(j)) call b%append("(batch_n)")
            call b%newline()
        end do
        do k = 1, size(spec%outputs)
            call b%append("        "//out_kind//", intent(out) :: "//chars(spec%outputs(k))// &
                "(batch_n)")
            call b%newline()
        end do
        call b%append("        integer :: batch_i")
        call b%newline()
        if (count_compounds(ir, skip_nodes) > 0) then
            call b%append("        "//tmp_kind//" :: ")
            first = .true.
            do k = 1, ir%n_nodes
                if (.not. is_compound(ir%nodes(k)%operation)) cycle
                if (skip_nodes(k)) cycle
                if (.not. first) call b%append(", ")
                call b%append(chars(temps(k)))
                first = .false.
            end do
            call b%newline()
        end if
        call b%newline()
        call b%append("        do batch_i = 1, batch_n")
        call b%newline()
        ! Outputs that are atoms are stored first, the others as soon as
        ! their node is computed, so no output stays live to the end.
        do k = 1, size(body%outputs)
            if (is_compound(body%nodes(body%outputs(k))%operation)) cycle
            call append_output_store(k)
        end do
        do k = 1, body%n_nodes
            if (.not. is_compound(body%nodes(k)%operation)) cycle
            if (skip_nodes(k)) cycle
            rhs = render_node(body, k, temps, BACKEND_FORTRAN, spec%policy, use_counts, &
                spec%precision, ok, message)
            if (.not. ok) error stop "validated kernel IR became unrenderable"
            rhs = unwrap(rhs)
            call b%append("            "//chars(temps(k))//" = "//rhs)
            call b%newline()
            do j = 1, size(body%outputs)
                if (body%outputs(j) == k) call append_output_store(j)
            end do
        end do
        call b%append("        end do")
        call b%newline()
        call b%append("    end subroutine "//inner)
        call b%newline()
        call b%append("end subroutine "//name)
        call b%newline()
        source = wrap_fortran_lines(b%to_str())

    contains

        function group_section(group, column, rows) result(text)
            integer, intent(in) :: group, column
            character(*), intent(in) :: rows
            character(:), allocatable :: text

            if (layout%widths(group) == 0) then
                text = chars(layout%names(group))
                if (rows /= ":") text = text//"("//rows//")"
            else
                text = chars(layout%names(group))//"("//rows//", "//chars(str(column))//")"
            end if
        end function group_section

        subroutine append_inner_call(indent, n, rows)
            character(*), intent(in) :: indent, n, rows
            integer :: jj, kk, gg

            call b%append(indent//"call "//inner//"("//n)
            do jj = 1, size(spec%args)
                gg = layout%arg_group(jj)
                if (gg == 0) then
                    call b%append(", "//chars(spec%args(jj)))
                else
                    call b%append(", "//group_section(gg, layout%arg_column(jj), rows))
                end if
            end do
            do kk = 1, size(spec%outputs)
                call b%append(", "//group_section(layout%output_group(kk), &
                    layout%output_column(kk), rows))
            end do
            call b%append(")")
            call b%newline()
        end subroutine append_inner_call

        subroutine append_output_store(output)
            integer, intent(in) :: output

            call b%append("            "//chars(spec%outputs(output))//"(batch_i) = "// &
                operand_reference(body, body%outputs(output), temps, BACKEND_FORTRAN, &
                spec%precision))
            call b%newline()
        end subroutine append_output_store
    end function emit_fortran_batch_source

    subroutine append_kind_use(b, precision)
        type(strbuf_t), intent(inout) :: b
        integer, intent(in) :: precision

        if (precision == PRECISION_REAL64) then
            call b%append("    use, intrinsic :: iso_fortran_env, only: real64")
        else if (precision == PRECISION_REAL32) then
            call b%append("    use, intrinsic :: iso_fortran_env, only: real32")
        else
            call b%append("    use, intrinsic :: iso_fortran_env, only: real32, real64")
        end if
        call b%newline()
    end subroutine append_kind_use

    !> Emit the JAX leaf and `name_batch(groups..., uniforms...)`, which maps
    !> the leaf over the rows of the input groups with `jax.vmap` and returns
    !> the output groups, one array of shape (n, width) or (n,) each, in
    !> layout order: a tuple when there are several.
    function emit_jax_batch_ir(ir, spec, ok, message) result(source)
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emit_spec_t), intent(in) :: spec
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        type(str_t) :: source, leaf
        type(strbuf_t) :: b
        type(batch_layout_t) :: layout
        character(:), allocatable :: name, inputs
        integer :: g, j, k, n_out_groups
        logical :: first

        source = str("")
        call check_batch_spec(ir, spec, BACKEND_JAX, ok, message)
        if (.not. ok) return
        name = chars(spec%name)
        call validate_batch_layout(spec%layout, spec%args, spec%outputs, &
            [character(len=64) :: "point", "out", "jax", "jnp", name, name//"_batch"], &
            ok, message)
        if (.not. ok) return
        layout = spec%layout
        do g = 1, size(layout%names)
            if (python_reserved(chars(layout%names(g)), BACKEND_JAX)) then
                ok = .false.
                message = "kernel emitter: group name is reserved in JAX: "// &
                    chars(layout%names(g))
                return
            end if
        end do
        leaf = emit_jax_kernel_ir(ir, spec, ok, message)
        if (.not. ok) return

        inputs = ""
        do g = 1, size(layout%names)
            if (layout%roles(g) /= GROUP_INPUT) cycle
            if (len(inputs) > 0) inputs = inputs//", "
            inputs = inputs//chars(layout%names(g))
        end do
        if (len(inputs) == 0) then
            ok = .false.
            message = "kernel emitter: JAX batch needs an input group to map over"
            return
        end if
        call b%append(chars(leaf))
        call b%newline()
        call b%newline()
        call b%append("def "//name//"_batch(")
        first = .true.
        do g = 1, size(layout%names)
            if (layout%roles(g) /= GROUP_INPUT) cycle
            if (.not. first) call b%append(", ")
            call b%append(chars(layout%names(g)))
            first = .false.
        end do
        do j = 1, size(spec%args)
            if (layout%arg_group(j) /= 0) cycle
            if (.not. first) call b%append(", ")
            call b%append(chars(spec%args(j)))
            first = .false.
        end do
        call b%append("):")
        call b%newline()
        call b%append("    def point("//inputs//"):")
        call b%newline()
        call b%append("        out = ")
        if (size(spec%outputs) == 1) call b%append("(")
        call b%append(name//"(")
        do j = 1, size(spec%args)
            if (j > 1) call b%append(", ")
            g = layout%arg_group(j)
            if (g == 0) then
                call b%append(chars(spec%args(j)))
            else if (layout%widths(g) == 0) then
                call b%append(chars(layout%names(g)))
            else
                call b%append(chars(layout%names(g))//"["// &
                    chars(str(layout%arg_column(j) - 1))//"]")
            end if
        end do
        call b%append(")")
        if (size(spec%outputs) == 1) call b%append(",)")
        call b%newline()
        call b%append("        return (")
        n_out_groups = 0
        do g = 1, size(layout%names)
            if (layout%roles(g) /= GROUP_OUTPUT) cycle
            n_out_groups = n_out_groups + 1
            if (n_out_groups > 1) call b%append(", ")
            if (layout%widths(g) == 0) then
                do k = 1, size(spec%outputs)
                    if (layout%output_group(k) == g) call b%append("out["// &
                        chars(str(k - 1))//"]")
                end do
            else
                call b%append("jnp.stack([")
                do j = 1, layout%widths(g)
                    do k = 1, size(spec%outputs)
                        if (layout%output_group(k) /= g) cycle
                        if (layout%output_column(k) /= j) cycle
                        if (j > 1) call b%append(", ")
                        call b%append("out["//chars(str(k - 1))//"]")
                    end do
                end do
                call b%append("])")
            end if
        end do
        if (n_out_groups == 1) call b%append(",")
        call b%append(")")
        call b%newline()
        call b%append("    result = jax.vmap(point)("//inputs//")")
        call b%newline()
        if (n_out_groups == 1) then
            call b%append("    return result[0]")
        else
            call b%append("    return result")
        end if
        call b%newline()
        source = b%to_str()
    end function emit_jax_batch_ir

    !> CUDA batch over a layout: one thread per point calls the device leaf
    !> with column c of a group read at `group[(c - 1)*batch_n + i]`, so
    !> consecutive threads touch consecutive addresses.
    function emit_cuda_group_batch(spec, leaf, ok, message) result(source)
        type(kernel_emit_spec_t), intent(in) :: spec
        type(str_t), intent(in) :: leaf
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        type(str_t) :: source
        type(strbuf_t) :: b
        type(batch_layout_t) :: layout
        character(:), allocatable :: name, input_type, output_type
        integer :: g, j
        logical :: first

        source = str("")
        name = chars(spec%name)
        call validate_batch_layout(spec%layout, spec%args, spec%outputs, &
            [character(len=64) :: "batch_n", "batch_i", name, name//"_batch"], &
            ok, message)
        if (.not. ok) return
        layout = spec%layout
        input_type = "double"
        output_type = "double"
        if (spec%precision /= PRECISION_REAL64) input_type = "float"
        if (spec%precision == PRECISION_REAL32) output_type = "float"
        call b%append("#include <cstddef>")
        call b%newline()
        call b%append("#include <cmath>")
        call b%newline()
        call b%append(chars(leaf))
        call b%newline()
        call b%append("static __global__ void "//name//"_batch(")
        call b%newline()
        call b%append("    std::size_t batch_n")
        do g = 1, size(layout%names)
            if (layout%roles(g) == GROUP_INPUT) then
                call b%append(", const "//input_type//"* "//chars(layout%names(g)))
            else
                call b%append(", "//output_type//"* "//chars(layout%names(g)))
            end if
        end do
        do j = 1, size(spec%args)
            if (layout%arg_group(j) == 0) call b%append(", "//input_type//" "// &
                chars(spec%args(j)))
        end do
        call b%append(") {")
        call b%newline()
        call b%append("    const std::size_t batch_i = std::size_t(blockIdx.x)"// &
            "*blockDim.x + threadIdx.x;")
        call b%newline()
        call b%append("    if (batch_i >= batch_n) return;")
        call b%newline()
        call b%append("    "//name//"(")
        call b%newline()
        first = .true.
        do j = 1, size(spec%args)
            if (.not. first) then
                call b%append(",")
                call b%newline()
            end if
            first = .false.
            g = layout%arg_group(j)
            if (g == 0) then
                call b%append("        "//chars(spec%args(j)))
            else
                call b%append("        "//cuda_column(g, layout%arg_column(j)))
            end if
        end do
        do j = 1, size(spec%outputs)
            if (.not. first) then
                call b%append(",")
                call b%newline()
            end if
            first = .false.
            call b%append("        &"//cuda_column(layout%output_group(j), &
                layout%output_column(j)))
        end do
        call b%newline()
        call b%append("    );")
        call b%newline()
        call b%append("}")
        call b%newline()
        source = b%to_str()
        ok = .true.

    contains

        function cuda_column(group, column) result(text)
            integer, intent(in) :: group, column
            character(:), allocatable :: text

            text = chars(layout%names(group))//"["//chars(str(column - 1))// &
                "*batch_n + batch_i]"
        end function cuda_column
    end function emit_cuda_group_batch

    !> Emit a self-contained Python function `def name(args):` returning one
    !> value, or a tuple in declared output order. Arithmetic broadcasts over
    !> NumPy arrays; functions and pi/e use `numpy`, imported inside the
    !> function only when needed. The imaginary unit `i` becomes `1j`.
    function emit_python_kernel_ir(ir, spec, ok, message) result(source)
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emit_spec_t), intent(in) :: spec
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        type(str_t) :: source
        type(kernel_ir_t) :: prepared

        call validate(ir, spec, BACKEND_PYTHON, ok, message)
        if (.not. ok) then
            source = str("")
            return
        end if
        call apply_emission_policy(ir, spec%policy, prepared, ok, message)
        if (.not. ok) then
            source = str("")
            return
        end if
        source = emit_python_source(prepared, spec, BACKEND_PYTHON)
    end function emit_python_kernel_ir

    !> Emit the Python function with `jax.numpy` in place of NumPy, so it
    !> traces under `jax.jit`, `jax.vmap` and `jax.grad`. The module header
    !> enables binary64, which JAX otherwise rounds to binary32.
    function emit_jax_kernel_ir(ir, spec, ok, message) result(source)
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emit_spec_t), intent(in) :: spec
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        type(str_t) :: source
        type(kernel_ir_t) :: prepared

        call validate(ir, spec, BACKEND_JAX, ok, message)
        if (.not. ok) then
            source = str("")
            return
        end if
        call apply_emission_policy(ir, spec%policy, prepared, ok, message)
        if (.not. ok) then
            source = str("")
            return
        end if
        source = emit_python_source(prepared, spec, BACKEND_JAX)
    end function emit_jax_kernel_ir

    !> Emit a Warp `@wp.func` leaf with typed arguments that returns one value,
    !> or a tuple in declared output order. Warp kernels call it per point,
    !> and `wp.Tape` differentiates through it. Precision real64 or real32.
    function emit_warp_kernel_ir(ir, spec, ok, message) result(source)
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emit_spec_t), intent(in) :: spec
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        type(str_t) :: source
        type(kernel_ir_t) :: prepared

        call validate(ir, spec, BACKEND_WARP, ok, message)
        if (.not. ok) then
            source = str("")
            return
        end if
        call apply_emission_policy(ir, spec%policy, prepared, ok, message)
        if (.not. ok) then
            source = str("")
            return
        end if
        source = emit_python_source(prepared, spec, BACKEND_WARP)
    end function emit_warp_kernel_ir

    !> Emit the Warp leaf and the `@wp.kernel` `name_batch(groups..., uniforms...)`
    !> with one thread per point. Groups are arrays in layout order, of shape
    !> (n, width) or (n,), read and written at row `wp.tid()`, and uniforms
    !> are scalars. Launch it with `wp.launch(name_batch, dim=n, ...)`.
    function emit_warp_batch_ir(ir, spec, ok, message) result(source)
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emit_spec_t), intent(in) :: spec
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        type(str_t) :: source, leaf
        type(strbuf_t) :: b
        type(batch_layout_t) :: layout
        character(:), allocatable :: name, scalar
        character(len=64), allocatable :: reserved(:)
        integer :: g, j, k
        logical :: first

        source = str("")
        call check_batch_spec(ir, spec, BACKEND_WARP, ok, message)
        if (.not. ok) return
        name = chars(spec%name)
        ! The kernel binds the outputs to locals, so no group, index or
        ! callee may share an output name.
        allocate (reserved(size(spec%outputs) + 5))
        reserved(1:5) = [character(len=64) :: "batch_i", "wp", "warp", name, &
            name//"_batch"]
        do k = 1, size(spec%outputs)
            reserved(5 + k) = chars(spec%outputs(k))
            if (any(reserved(1:5) == chars(spec%outputs(k)))) then
                ok = .false.
                message = "kernel emitter: output name is reserved in the Warp batch: "// &
                    chars(spec%outputs(k))
                return
            end if
        end do
        call validate_batch_layout(spec%layout, spec%args, spec%outputs, reserved, &
            ok, message)
        if (.not. ok) return
        layout = spec%layout
        do g = 1, size(layout%names)
            if (python_reserved(chars(layout%names(g)), BACKEND_WARP)) then
                ok = .false.
                message = "kernel emitter: group name is reserved in Warp: "// &
                    chars(layout%names(g))
                return
            end if
        end do
        leaf = emit_warp_kernel_ir(ir, spec, ok, message)
        if (.not. ok) return
        scalar = warp_scalar(spec%precision)

        call b%append(chars(leaf))
        call b%newline()
        call b%newline()
        call b%append("@wp.kernel")
        call b%newline()
        call b%append("def "//name//"_batch(")
        first = .true.
        do g = 1, size(layout%names)
            if (.not. first) call b%append(", ")
            first = .false.
            call b%append(chars(layout%names(g))//": ")
            if (layout%widths(g) == 0) then
                call b%append("wp.array(dtype="//scalar//")")
            else
                call b%append("wp.array2d(dtype="//scalar//")")
            end if
        end do
        do j = 1, size(spec%args)
            if (layout%arg_group(j) /= 0) cycle
            call b%append(", "//chars(spec%args(j))//": "//scalar)
        end do
        call b%append("):")
        call b%newline()
        call b%append("    batch_i = wp.tid()")
        call b%newline()
        call b%append("    ")
        do k = 1, size(spec%outputs)
            if (k > 1) call b%append(", ")
            call b%append(chars(spec%outputs(k)))
        end do
        call b%append(" = "//name//"(")
        do j = 1, size(spec%args)
            if (j > 1) call b%append(", ")
            g = layout%arg_group(j)
            if (g == 0) then
                call b%append(chars(spec%args(j)))
            else
                call b%append(element(g, layout%arg_column(j)))
            end if
        end do
        call b%append(")")
        call b%newline()
        do k = 1, size(spec%outputs)
            call b%append("    "//element(layout%output_group(k), &
                layout%output_column(k))//" = "//chars(spec%outputs(k)))
            call b%newline()
        end do
        source = b%to_str()
        ok = .true.

    contains

        function element(group, column) result(text)
            integer, intent(in) :: group, column
            character(:), allocatable :: text

            if (layout%widths(group) == 0) then
                text = chars(layout%names(group))//"[batch_i]"
            else
                text = chars(layout%names(group))//"[batch_i, "// &
                    chars(str(column - 1))//"]"
            end if
        end function element
    end function emit_warp_batch_ir

    !> Emit the Warp leaf of `primal` followed by `@wp.func_grad(primal)` from
    !> `vjp`, so `wp.Tape` uses the given reverse derivative instead of
    !> differentiating the leaf. `vjp` takes the primal arguments, then one
    !> adjoint per primal output in output order, and returns one adjoint per
    !> primal argument in argument order, which the gradient adds to
    !> `wp.adjoint` of that argument.
    function emit_warp_grad_ir(primal_ir, primal_spec, vjp_ir, vjp_spec, ok, &
        message) result(source)
        type(kernel_ir_t), intent(in) :: primal_ir, vjp_ir
        type(kernel_emit_spec_t), intent(in) :: primal_spec, vjp_spec
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        type(str_t) :: source, leaf
        type(kernel_ir_t) :: prepared

        source = str("")
        call check_grad_pair(primal_spec, vjp_spec, BACKEND_WARP, ok, message)
        if (.not. ok) return
        leaf = emit_warp_kernel_ir(primal_ir, primal_spec, ok, message)
        if (.not. ok) return
        call validate(vjp_ir, vjp_spec, BACKEND_WARP, ok, message)
        if (.not. ok) return
        call apply_emission_policy(vjp_ir, vjp_spec%policy, prepared, ok, message)
        if (.not. ok) return
        source = str(chars(leaf)//new_line("a")//new_line("a")// &
            chars(emit_python_source(prepared, vjp_spec, BACKEND_WARP, &
            grad_of=chars(primal_spec%name))))
    end function emit_warp_grad_ir

    !> A PyTorch function of tensors that returns one tensor, or a tuple in
    !> declared output order, built from torch operations. Precision real64
    !> or real32: literals are Python floats and take the tensors' dtype.
    function emit_torch_kernel_ir(ir, spec, ok, message) result(source)
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emit_spec_t), intent(in) :: spec
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        type(str_t) :: source
        type(kernel_ir_t) :: prepared

        source = str("")
        call validate(ir, spec, BACKEND_TORCH, ok, message)
        if (.not. ok) return
        call apply_emission_policy(ir, spec%policy, prepared, ok, message)
        if (.not. ok) return
        source = emit_python_source(prepared, spec, BACKEND_TORCH)
    end function emit_torch_kernel_ir

    !> `primal` as a `jax.custom_vjp` function whose reverse derivative is
    !> `vjp`, with the argument and output conventions of emit_warp_grad_ir.
    !> Cotangents of broadcast arguments are summed back to their shapes.
    function emit_jax_grad_ir(primal_ir, primal_spec, vjp_ir, vjp_spec, ok, &
        message) result(source)
        type(kernel_ir_t), intent(in) :: primal_ir, vjp_ir
        type(kernel_emit_spec_t), intent(in) :: primal_spec, vjp_spec
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        type(str_t) :: source

        source = emit_python_grad(primal_ir, primal_spec, vjp_ir, vjp_spec, &
            BACKEND_JAX, ok, message)
    end function emit_jax_grad_ir

    !> `primal` as a function over a `torch.autograd.Function` whose backward
    !> is `vjp`, with the conventions of emit_warp_grad_ir. Arguments are
    !> tensors. Cotangents of broadcast arguments are summed to their shapes.
    function emit_torch_grad_ir(primal_ir, primal_spec, vjp_ir, vjp_spec, ok, &
        message) result(source)
        type(kernel_ir_t), intent(in) :: primal_ir, vjp_ir
        type(kernel_emit_spec_t), intent(in) :: primal_spec, vjp_spec
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        type(str_t) :: source

        source = emit_python_grad(primal_ir, primal_spec, vjp_ir, vjp_spec, &
            BACKEND_TORCH, ok, message)
    end function emit_torch_grad_ir

    function emit_python_grad(primal_ir, primal_spec, vjp_ir, vjp_spec, backend, &
        ok, message) result(source)
        type(kernel_ir_t), intent(in) :: primal_ir, vjp_ir
        type(kernel_emit_spec_t), intent(in) :: primal_spec, vjp_spec
        integer, intent(in) :: backend
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        type(str_t) :: source
        type(kernel_ir_t) :: primal_prepared, vjp_prepared
        type(kernel_emit_spec_t) :: inner, inner_vjp
        type(strbuf_t) :: b
        character(:), allocatable :: name, primal, vjp, args, cotangents, adjoints
        character(len=1), parameter :: nl = new_line("a")
        integer :: k, n_args

        source = str("")
        call check_grad_pair(primal_spec, vjp_spec, backend, ok, message)
        if (.not. ok) return
        call validate(primal_ir, primal_spec, backend, ok, message)
        if (.not. ok) return
        call validate(vjp_ir, vjp_spec, backend, ok, message)
        if (.not. ok) return
        call apply_emission_policy(primal_ir, primal_spec%policy, primal_prepared, ok, &
            message)
        if (.not. ok) return
        call apply_emission_policy(vjp_ir, vjp_spec%policy, vjp_prepared, ok, message)
        if (.not. ok) return
        name = chars(primal_spec%name)
        ! The plain functions are private; `name` is the differentiable one.
        primal = "_"//name
        vjp = "_"//chars(vjp_spec%name)
        inner = primal_spec
        inner%name = str(primal)
        inner_vjp = vjp_spec
        inner_vjp%name = str(vjp)
        n_args = size(primal_spec%args)
        args = ""
        do k = 1, n_args
            if (k > 1) args = args//", "
            args = args//chars(primal_spec%args(k))
        end do
        cotangents = "cotangent"
        if (size(primal_spec%outputs) > 1) cotangents = "*cotangent"
        adjoints = ""
        do k = 1, n_args
            if (n_args == 1) then
                adjoints = "_sum_to(adjoint, "//chars(primal_spec%args(k))//"),"
            else
                adjoints = adjoints//"_sum_to(adjoint["//chars(str(k - 1))//"], "// &
                    chars(primal_spec%args(k))//"), "
            end if
        end do

        call b%append(chars(emit_python_source(primal_prepared, inner, backend)))
        call b%newline()
        call b%newline()
        call b%append(chars(emit_python_source(vjp_prepared, inner_vjp, backend, &
            bare=.true.)))
        if (backend == BACKEND_JAX) then
            call b%append(nl//nl// &
                "def _sum_to(value, like):"//nl// &
                "    shape = jnp.shape(like)"//nl// &
                "    value = jnp.broadcast_to(value, jnp.broadcast_shapes(jnp.shape(value), shape))"//nl// &
                "    value = value.sum(axis=tuple(range(value.ndim - len(shape))))"//nl// &
                "    axes = tuple(k for k, n in enumerate(shape) if n == 1 and value.shape[k] != 1)"//nl// &
                "    return value.sum(axis=axes, keepdims=True) if axes else value"//nl// &
                nl//nl// &
                "@jax.custom_vjp"//nl// &
                "def "//name//"("//args//"):"//nl// &
                "    return "//primal//"("//args//")"//nl// &
                nl//nl// &
                "def "//primal//"_fwd("//args//"):"//nl// &
                "    return "//primal//"("//args//"), ("//args//",)"//nl// &
                nl//nl// &
                "def "//primal//"_bwd(residuals, cotangent):"//nl// &
                "    "//args//", = residuals"//nl// &
                "    adjoint = "//vjp//"("//args//", "//cotangents//")"//nl// &
                "    return ("//adjoints//")"//nl// &
                nl//nl// &
                name//".defvjp("//primal//"_fwd, "//primal//"_bwd)"//nl)
        else
            call b%append(nl//nl// &
                "def _sum_to(value, like):"//nl// &
                "    value = torch.as_tensor(value, dtype=like.dtype, device=like.device)"//nl// &
                "    return value.expand(torch.broadcast_shapes(value.shape, like.shape))"// &
                ".sum_to_size(like.shape)"//nl// &
                nl//nl// &
                "class "//primal//"_function(torch.autograd.Function):"//nl// &
                "    @staticmethod"//nl// &
                "    def forward(ctx, "//args//"):"//nl// &
                "        ctx.save_for_backward("//args//")"//nl// &
                "        return "//primal//"("//args//")"//nl// &
                nl// &
                "    @staticmethod"//nl// &
                "    def backward(ctx, *cotangent):"//nl// &
                "        "//args//", = ctx.saved_tensors"//nl// &
                "        adjoint = "//vjp//"("//args//", *cotangent)"//nl// &
                "        return ("//adjoints//")"//nl// &
                nl//nl// &
                "def "//name//"("//args//"):"//nl// &
                "    return "//primal//"_function.apply("//args//")"//nl)
        end if
        source = b%to_str()
        ok = .true.
    end function emit_python_grad

    !> Fortran derivative routines of `primal` for a fortad call rule, so
    !> fortad calls this exact derivative instead of differentiating the
    !> generated kernel again. `jvp` takes the primal arguments, then one
    !> tangent per argument, and returns one tangent per output; `vjp` follows
    !> emit_warp_grad_ir. The source holds the `jvp` and `vjp` subroutines and
    !> `<primal>_adjoint`, which adds the `vjp` result to the input adjoints,
    !> as fortad's rules require. Its header gives the rule for
    !> `fortad --call-rule` and for `fad_add_call_rule`. Precision real64.
    function emit_fortad_rule_ir(primal_ir, primal_spec, jvp_ir, jvp_spec, vjp_ir, &
        vjp_spec, ok, message) result(source)
        type(kernel_ir_t), intent(in) :: primal_ir, jvp_ir, vjp_ir
        type(kernel_emit_spec_t), intent(in) :: primal_spec, jvp_spec, vjp_spec
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        type(str_t) :: source, jvp_source, vjp_source
        type(kernel_emit_spec_t) :: jvp_fortran, vjp_fortran
        character(:), allocatable :: name, tangent, adjoint, args, seeds, adjoints
        character(:), allocatable :: rule, line, intents
        character(len=1), parameter :: nl = new_line("a")
        integer :: k, n_args, n_outputs

        source = str("")
        ok = .false.
        message = ""
        if (.not. names_allocated(primal_spec, message)) return
        if (.not. names_allocated(jvp_spec, message)) return
        n_args = size(primal_spec%args)
        n_outputs = size(primal_spec%outputs)
        name = chars(primal_spec%name)
        if (primal_spec%precision /= PRECISION_REAL64) then
            message = "kernel emitter: fortad rules need precision real64"
            return
        end if
        call check_grad_pair(primal_spec, vjp_spec, BACKEND_FORTRAN, ok, message)
        if (.not. ok) return
        ok = .false.
        if (jvp_spec%precision /= PRECISION_REAL64 .or. &
            chars(jvp_spec%name) == name .or. chars(jvp_spec%name) == chars(vjp_spec%name)) then
            message = "kernel emitter: fortad rule tangent kernel needs real64 and its own name"
            return
        end if
        if (size(jvp_spec%args) /= 2*n_args .or. size(jvp_spec%outputs) /= n_outputs) then
            message = "kernel emitter: fortad rule tangent kernel takes the primal "// &
                "arguments and one tangent per argument, and returns one tangent per output"
            return
        end if
        do k = 1, n_args
            if (chars(jvp_spec%args(k)) /= chars(primal_spec%args(k))) then
                message = "kernel emitter: fortad rule tangent argument differs from "// &
                    "the primal: "//chars(jvp_spec%args(k))
                return
            end if
        end do
        jvp_fortran = jvp_spec
        jvp_fortran%target = TARGET_FORTRAN_CPU
        vjp_fortran = vjp_spec
        vjp_fortran%target = TARGET_FORTRAN_CPU
        jvp_source = emit_fortran_kernel_ir(jvp_ir, jvp_fortran, ok, message)
        if (.not. ok) return
        vjp_source = emit_fortran_kernel_ir(vjp_ir, vjp_fortran, ok, message)
        if (.not. ok) return

        ! Statement templates: $k is the k-th actual argument of a call of the
        ! primal, $kd its tangent and $kb its adjoint.
        tangent = "call "//chars(jvp_spec%name)//"("
        do k = 1, n_args
            tangent = tangent//"$"//chars(str(k))//", "
        end do
        do k = 1, n_args + n_outputs
            tangent = tangent//"$"//chars(str(k))//"d"
            if (k < n_args + n_outputs) tangent = tangent//", "
        end do
        tangent = tangent//")"
        adjoint = "call "//name//"_adjoint("
        do k = 1, n_args
            adjoint = adjoint//"$"//chars(str(k))//", "
        end do
        do k = n_args + 1, n_args + n_outputs
            adjoint = adjoint//"$"//chars(str(k))//"b, "
        end do
        do k = 1, n_args
            adjoint = adjoint//"$"//chars(str(k))//"b"
            if (k < n_args) adjoint = adjoint//", "
        end do
        adjoint = adjoint//")"
        ! One intent per actual argument, so fortad can place the call anywhere,
        ! also inside loops.
        intents = ""
        do k = 1, n_args + n_outputs
            if (k > 1) intents = intents//","
            if (k <= n_args) then
                intents = intents//"in"
            else
                intents = intents//"out"
            end if
        end do
        rule = name//":"//intents//":"//tangent//"|"//adjoint

        args = ""
        do k = 1, n_args
            args = args//chars(primal_spec%args(k))//", "
        end do
        seeds = ""
        do k = 1, n_outputs
            seeds = seeds//chars(vjp_spec%args(n_args + k))//", "
        end do
        adjoints = ""
        do k = 1, n_args
            if (k > 1) adjoints = adjoints//", "
            adjoints = adjoints//chars(vjp_spec%outputs(k))
        end do

        line = "! fortad rule for calls of "//name//":"//nl// &
            "!   fortad --call-rule '"//rule//"'"//nl// &
            "!   call fad_add_call_rule("""//name//""", intents="""//intents//""", &"//nl// &
            "!       tangent=[character(len=256) :: """//tangent//"""], &"//nl// &
            "!       adjoint=[character(len=256) :: """//adjoint//"""])"//nl//nl
        if (len(rule) > 100) then
            ! Source lines hold at most 132 characters (F2018 6.3.2.1): the rule
            ! goes into pieces that a shell or the compiler joins again.
            line = "! fortad rule for calls of "//name//":"//nl// &
                "!   fortad --call-rule \"//nl// &
                shell_pieces(rule)//nl// &
                "!   call fad_add_call_rule("""//name//""", intents="""//intents// &
                """, &"//nl// &
                "!       tangent=[character(len=256) :: "//fortran_pieces(tangent)// &
                "], &"//nl// &
                "!       adjoint=[character(len=256) :: "//fortran_pieces(adjoint)// &
                "])"//nl//nl
        end if
        ! The rule lines stay whole so they can be copied; the wrapper is wrapped.
        source = str(line//chars(jvp_source)//nl//chars(vjp_source)//nl// &
            wrap_fortran_source( &
            "!> Adds the reverse derivative of "//name//" to the input adjoints."//nl// &
            "pure subroutine "//name//"_adjoint("//args//seeds//adjoints//")"//nl// &
            "    use, intrinsic :: iso_fortran_env, only: real64"//nl// &
            "    implicit none"//nl// &
            vjp_interface()// &
            "    real(real64), intent(in) :: "//args//seeds(:len(seeds) - 2)//nl// &
            "    real(real64), intent(inout) :: "//adjoints//nl// &
            "    real(real64) :: fortgen_increment("//chars(str(n_args))//")"//nl// &
            "    call "//chars(vjp_spec%name)//"("//args//seeds//increments(n_args)//")"//nl// &
            accumulate_lines(vjp_spec, n_args)// &
            "end subroutine "//name//"_adjoint"//nl))
        ok = .true.

    contains

        function shell_pieces(text) result(lines)
            !! '...'\ pieces of at most 100 characters, one per comment line,
            !! which a shell joins into one word.
            character(*), intent(in) :: text
            character(:), allocatable :: lines
            integer :: at, finish

            lines = ""
            at = 1
            do while (at <= len(text))
                finish = min(len(text), at + 99)
                if (len(lines) > 0) lines = lines//"\"//nl
                lines = lines//"!'"//text(at:finish)//"'"
                at = finish + 1
            end do
        end function shell_pieces

        function fortran_pieces(text) result(lines)
            !! "..." // & pieces of at most 100 characters on comment lines.
            character(*), intent(in) :: text
            character(:), allocatable :: lines
            integer :: at, finish

            lines = ""
            at = 1
            do while (at <= len(text))
                finish = min(len(text), at + 99)
                if (len(lines) > 0) lines = lines//" // &"//nl//"!           "
                lines = lines//'"'//text(at:finish)//'"'
                at = finish + 1
            end do
        end function fortran_pieces

        function vjp_interface() result(text)
            !! Explicit interface of the external reverse kernel.
            character(:), allocatable :: text, inputs, outputs
            integer :: j

            inputs = ""
            do j = 1, size(vjp_spec%args)
                if (j > 1) inputs = inputs//", "
                inputs = inputs//chars(vjp_spec%args(j))
            end do
            outputs = ""
            do j = 1, size(vjp_spec%outputs)
                if (j > 1) outputs = outputs//", "
                outputs = outputs//chars(vjp_spec%outputs(j))
            end do
            text = "    interface"//nl// &
                "        pure subroutine "//chars(vjp_spec%name)//"("//inputs//", "// &
                outputs//")"//nl// &
                "            import :: real64"//nl// &
                "            real(real64), intent(in) :: "//inputs//nl// &
                "            real(real64), intent(out) :: "//outputs//nl// &
                "        end subroutine "//chars(vjp_spec%name)//nl// &
                "    end interface"//nl
        end function vjp_interface

        function increments(n) result(text)
            integer, intent(in) :: n
            character(:), allocatable :: text
            integer :: j

            text = ""
            do j = 1, n
                if (j > 1) text = text//", "
                text = text//"fortgen_increment("//chars(str(j))//")"
            end do
        end function increments

        function accumulate_lines(spec, n) result(text)
            type(kernel_emit_spec_t), intent(in) :: spec
            integer, intent(in) :: n
            character(:), allocatable :: text
            integer :: j

            text = ""
            do j = 1, n
                text = text//"    "//chars(spec%outputs(j))//" = "// &
                    chars(spec%outputs(j))//" + fortgen_increment("//chars(str(j))//")"//nl
            end do
        end function accumulate_lines
    end function emit_fortad_rule_ir

    !> The reverse-derivative kernel takes the primal arguments, then one
    !> adjoint per primal output, and returns one adjoint per primal argument.
    subroutine check_grad_pair(primal_spec, vjp_spec, backend, ok, message)
        type(kernel_emit_spec_t), intent(in) :: primal_spec, vjp_spec
        integer, intent(in) :: backend
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        character(:), allocatable :: lang
        integer :: n_args, n_outputs, k

        ok = .false.
        message = ""
        if (.not. names_allocated(primal_spec, message)) return
        if (.not. names_allocated(vjp_spec, message)) return
        lang = backend_name(backend)
        n_args = size(primal_spec%args)
        n_outputs = size(primal_spec%outputs)
        if (vjp_spec%precision /= primal_spec%precision) then
            message = "kernel emitter: "//lang//" gradient precision differs from the primal"
            return
        end if
        if (chars(vjp_spec%name) == chars(primal_spec%name)) then
            message = "kernel emitter: "//lang//" gradient needs a name other than the primal"
            return
        end if
        if (size(vjp_spec%args) /= n_args + n_outputs) then
            message = "kernel emitter: "//lang//" gradient takes the primal arguments "// &
                "and one adjoint per primal output"
            return
        end if
        do k = 1, n_args
            if (chars(vjp_spec%args(k)) /= chars(primal_spec%args(k))) then
                message = "kernel emitter: "//lang//" gradient argument differs from "// &
                    "the primal: "//chars(vjp_spec%args(k))
                return
            end if
        end do
        if (size(vjp_spec%outputs) /= n_args) then
            message = "kernel emitter: "//lang//" gradient returns one adjoint per "// &
                "primal argument"
            return
        end if
        ok = .true.
    end subroutine check_grad_pair

    function emit_python_source(ir, spec, backend, grad_of, bare) result(source)
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emit_spec_t), intent(in) :: spec
        integer, intent(in) :: backend
        character(*), intent(in), optional :: grad_of
        !> Only the def, for a second function in a module that has its header.
        logical, intent(in), optional :: bare
        type(str_t) :: source
        type(strbuf_t) :: b
        character(:), allocatable :: rhs, producer, message
        type(str_t), allocatable :: temps(:)
        logical :: ok
        logical, allocatable :: skip_nodes(:)
        integer, allocatable :: use_counts(:)
        integer :: k, precision
        logical :: header

        header = .not. present(grad_of)
        if (present(bare)) header = header .and. .not. bare
        precision = PRECISION_REAL64
        if (backend == BACKEND_WARP) precision = spec%precision
        call count_ir_uses(ir, use_counts)
        call mark_fma_children(ir, spec%policy, use_counts, skip_nodes)
        temps = temporary_names(ir, spec, skip_nodes)
        producer = chars(spec%producer)
        if (len(producer) == 0) producer = "fortgen"

        if (present(grad_of)) then
            ! Appended to the primal module, which carries the header.
            call b%append("@wp.func_grad("//grad_of//")")
            call b%newline()
        else if (header) then
            call b%append("# Generated by "//producer//". Do not edit.")
            call b%newline()
            call append_provenance(b, spec, "#")
        end if
        if (backend == BACKEND_TORCH .and. header) then
            call b%append("import torch")
            call b%newline()
            call b%newline()
            call b%newline()
        end if
        if (backend == BACKEND_JAX .and. header) then
            call b%append("import jax")
            call b%newline()
            call b%append('jax.config.update("jax_enable_x64", True)')
            call b%newline()
            call b%append("import jax.numpy as jnp")
            call b%newline()
            call b%newline()
            call b%newline()
        end if
        if (backend == BACKEND_WARP .and. .not. present(grad_of)) then
            call b%append("import warp as wp")
            call b%newline()
            call b%newline()
            call b%newline()
            call b%append("@wp.func")
            call b%newline()
        end if
        call b%append("def ")
        call b%append(chars(spec%name))
        call b%append("(")
        do k = 1, size(spec%args)
            if (k > 1) call b%append(", ")
            call b%append(chars(spec%args(k)))
            if (backend == BACKEND_WARP) call b%append(": "//warp_scalar(precision))
        end do
        call b%append("):")
        call b%newline()
        if (len(chars(spec%docstring)) > 0) then
            call b%append('    """'//chars(spec%docstring)//'"""')
            call b%newline()
        end if
        if (backend == BACKEND_PYTHON .and. python_needs_numpy(ir)) then
            call b%append("    import numpy")
            call b%newline()
        end if
        do k = 1, ir%n_nodes
            if (.not. is_compound(ir%nodes(k)%operation)) cycle
            if (skip_nodes(k)) cycle
            rhs = render_node(ir, k, temps, backend, spec%policy, &
                use_counts, precision, ok, message)
            if (.not. ok) error stop "validated kernel IR became unrenderable"
            rhs = unwrap(rhs)
            call b%append("    "//chars(temps(k))//" = "//rhs)
            call b%newline()
        end do
        if (present(grad_of)) then
            do k = 1, size(ir%outputs)
                call b%append("    wp.adjoint["//chars(spec%args(k))//"] += "// &
                    operand_reference(ir, ir%outputs(k), temps, backend, precision))
                call b%newline()
            end do
            source = b%to_str()
            return
        end if
        call b%append("    return ")
        if (size(ir%outputs) > 1) call b%append("(")
        do k = 1, size(ir%outputs)
            if (k > 1) call b%append(", ")
            call b%append(operand_reference(ir, ir%outputs(k), temps, &
                backend, precision))
        end do
        if (size(ir%outputs) > 1) call b%append(")")
        call b%newline()
        source = b%to_str()
    end function emit_python_source

    logical function python_needs_numpy(ir) result(needed)
        type(kernel_ir_t), intent(in) :: ir
        integer :: k

        needed = .false.
        do k = 1, ir%n_nodes
            if (ir%nodes(k)%operation == IR_FUNCTION) needed = .true.
            if (ir%nodes(k)%operation == IR_CONSTANT) then
                if (chars(ir%nodes(k)%name) /= "i") needed = .true.
            end if
        end do
    end function python_needs_numpy

    !> Python keywords, soft keywords and the imported module names cannot be
    !> used as function, argument or temporary names.
    pure logical function python_reserved(name, backend) result(reserved)
        character(*), intent(in) :: name
        integer, intent(in) :: backend

        select case (name)
        case ("False", "None", "True", "and", "as", "assert", "async", "await", &
                "break", "class", "continue", "def", "del", "elif", "else", &
                "except", "finally", "for", "from", "global", "if", "import", &
                "in", "is", "lambda", "nonlocal", "not", "or", "pass", "raise", &
                "return", "try", "while", "with", "yield", "match", "case", &
                "type", "numpy")
            reserved = .true.
        case ("jax", "jnp")
            reserved = backend == BACKEND_JAX
        case ("wp", "warp")
            reserved = backend == BACKEND_WARP
        case ("torch")
            reserved = backend == BACKEND_TORCH
        case default
            reserved = .false.
        end select
    end function python_reserved

    pure logical function python_family(backend)
        integer, intent(in) :: backend

        python_family = backend == BACKEND_PYTHON .or. backend == BACKEND_JAX .or. &
            backend == BACKEND_WARP .or. backend == BACKEND_TORCH
    end function python_family

    pure function python_module(backend) result(name)
        integer, intent(in) :: backend
        character(:), allocatable :: name

        if (backend == BACKEND_JAX) then
            name = "jnp"
        else if (backend == BACKEND_WARP) then
            name = "wp"
        else if (backend == BACKEND_TORCH) then
            name = "torch"
        else
            name = "numpy"
        end if
    end function python_module

    !> Warp scalar type of a precision: every literal and argument carries it,
    !> because Warp refuses arithmetic between float32 and float64.
    pure function warp_scalar(precision) result(name)
        integer, intent(in) :: precision
        character(:), allocatable :: name

        if (precision == PRECISION_REAL32) then
            name = "wp.float32"
        else
            name = "wp.float64"
        end if
    end function warp_scalar

    subroutine prepare_fortran_ir(ir, spec, mapped_ir, mapped_spec, original_names, &
            emitted_names, changed_names, ok, message)
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emit_spec_t), intent(in) :: spec
        type(kernel_ir_t), intent(out) :: mapped_ir
        type(kernel_emit_spec_t), intent(out) :: mapped_spec
        type(str_t), allocatable, intent(out) :: original_names(:), emitted_names(:)
        logical, allocatable, intent(out) :: changed_names(:)
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message

        integer :: k, j, n_args, n_outputs
        logical :: map_ok, found
        character(:), allocatable :: symbol_name

        ok = .false.
        message = ""
        mapped_ir = ir
        mapped_spec = spec
        if (.not. names_allocated(spec, message)) return
        n_args = size(spec%args)
        n_outputs = size(spec%outputs)
        allocate (original_names(n_args + n_outputs))
        allocate (emitted_names(n_args + n_outputs))
        original_names(1:n_args) = spec%args
        if (n_outputs > 0) original_names(n_args + 1:) = spec%outputs
        do k = 1, size(original_names)
            original_names(k) = str(trim(chars(original_names(k))))
        end do
        call map_fortran_names(original_names, emitted_names, changed_names, &
            map_ok, message)
        if (.not. map_ok) return
        mapped_spec%args = emitted_names(1:n_args)
        if (n_outputs > 0) mapped_spec%outputs = emitted_names(n_args + 1:)
        if (spec%target == TARGET_FORTRAN_OPENMP_SIMD .and. allocated(spec%uniform)) then
            do k = 1, size(spec%uniform)
                found = .false.
                do j = 1, n_args
                    if (.not. same_fortran_name(chars(spec%uniform(k)), &
                        chars(spec%args(j)))) cycle
                    mapped_spec%uniform(k) = emitted_names(j)
                    found = .true.
                end do
                if (found) cycle
                message = "kernel emitter: uniform name is not an argument: "// &
                    chars(spec%uniform(k))
                return
            end do
        end if

        do k = 1, ir%n_nodes
            if (ir%nodes(k)%operation /= IR_SYMBOL) cycle
            symbol_name = chars(ir%nodes(k)%name)
            found = .false.
            do j = 1, n_args
                if (symbol_name /= trim(chars(spec%args(j)))) cycle
                mapped_ir%nodes(k)%name = emitted_names(j)
                found = .true.
                exit
            end do
            if (.not. found) then
                do j = 1, n_args
                    if (.not. same_fortran_name(symbol_name, &
                        trim(chars(spec%args(j))))) cycle
                    mapped_ir%nodes(k)%name = emitted_names(j)
                    found = .true.
                    exit
                end do
            end if
            if (.not. found .and. .not. valid_fortran_name(symbol_name)) then
                message = "kernel emitter: symbol name is not a valid Fortran identifier: "// &
                    symbol_name
                return
            end if
        end do
        ok = .true.
    end subroutine prepare_fortran_ir

    !> Apply source-level policies to a validated, topological IR. The rewrite
    !> keeps one output node for every input node (or aliases it to a child),
    !> so provenance remains easy to inspect while neutral constants disappear
    !> before declarations and assignments are emitted.
    subroutine apply_emission_policy(input, policy, output, ok, message)
        type(kernel_ir_t), intent(in) :: input
        type(kernel_emission_policy_t), intent(in) :: policy
        type(kernel_ir_t), intent(out) :: output
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message

        integer, allocatable :: mapping(:), children(:), sqrt_of(:), recip_of(:)
        integer :: i, k, node_count, operand_count
        integer :: base, exponent, exponent_value
        integer :: empty_operands(0), pow_operands(2)
        real(dp) :: value
        logical :: folded

        call output%clear()
        ok = .false.
        message = ""
        if (policy%small_power_limit < 0) then
            message = "kernel emitter: small power limit is negative"
            return
        end if
        if (.not. allocated(input%nodes) .or. .not. allocated(input%operands) .or. &
            .not. allocated(input%outputs)) then
            message = "kernel emitter: IR storage is not allocated"
            return
        end if

        if (kernel_ir_is_typed(input)) then
            output = input
            ok = .true.
            return
        end if

        ! A rewrite may emit up to three nodes and three operands for one
        ! node; trim_ir_storage drops the unused room.
        allocate (mapping(input%n_nodes), source=0)
        allocate (output%nodes(3*input%n_nodes))
        allocate (output%operands(input%n_operands + 3*input%n_nodes))
        ! The square root node of each base, so that b**0.5 and b**(-1.5)
        ! share one sqrt(b).
        allocate (sqrt_of(3*input%n_nodes), source=0)
        ! Likewise the reciprocal 1/b, so that b**(-3) is one division and
        ! two multiplications.
        allocate (recip_of(3*input%n_nodes), source=0)
        allocate (output%outputs(size(input%outputs)))
        node_count = 0
        operand_count = 0

        do i = 1, input%n_nodes
            select case (input%nodes(i)%operation)
            case (IR_LITERAL, IR_SYMBOL, IR_CONSTANT)
                call append_node(output, input%nodes(i)%operation, &
                    empty_operands, input%nodes(i)%value, &
                    input%nodes(i)%name, node_count, operand_count)
                mapping(i) = node_count
            case (IR_FUNCTION)
                allocate (children(input%nodes(i)%n_operands))
                do k = 1, size(children)
                    children(k) = mapping(input%operands( &
                        input%nodes(i)%first_operand + k - 1))
                end do
                call append_node(output, IR_FUNCTION, children, &
                    input%nodes(i)%value, input%nodes(i)%name, node_count, &
                    operand_count)
                mapping(i) = node_count
                deallocate (children)
            case (IR_ADD, IR_MUL)
                allocate (children(input%nodes(i)%n_operands))
                do k = 1, size(children)
                    children(k) = mapping(input%operands( &
                        input%nodes(i)%first_operand + k - 1))
                end do
                call fold_reduction(output, input%nodes(i)%operation, children, &
                    policy%fold_exact_constants, node_count, operand_count, &
                    mapping(i), folded, policy%combine_literals)
                deallocate (children)
            case (IR_POW)
                base = mapping(input%operands(input%nodes(i)%first_operand))
                exponent = mapping(input%operands( &
                    input%nodes(i)%first_operand + 1))
                folded = .false.
                if (policy%fold_exact_constants) then
                    if (literal_equals(output, exponent, 1.0_dp)) then
                        mapping(i) = base
                        folded = .true.
                    else if (literal_equals(output, exponent, 0.0_dp) .and. &
                            .not. literal_equals(output, base, 0.0_dp)) then
                        call append_literal(output, 1.0_dp, node_count, &
                            operand_count, mapping(i))
                        folded = .true.
                    else if (literal_equals(output, base, 1.0_dp)) then
                        call append_literal(output, 1.0_dp, node_count, &
                            operand_count, mapping(i))
                        folded = .true.
                    else if (literal_equals(output, base, 0.0_dp) .and. &
                            literal_integer(output, exponent, exponent_value) .and. &
                            exponent_value > 0) then
                        call append_literal(output, 0.0_dp, node_count, &
                            operand_count, mapping(i))
                        folded = .true.
                    end if
                end if
                if (.not. folded .and. policy%half_powers_as_sqrt .and. &
                    output%nodes(exponent)%operation == IR_LITERAL .and. &
                    output%nodes(exponent)%scalar_type == TYPE_DEFAULT .and. &
                    literal_value(output, exponent, value)) then
                    if (2*value == aint(2*value) .and. value /= aint(value)) then
                        if (sqrt_of(base) == 0) then
                            call append_node(output, IR_FUNCTION, [base], 0.0_dp, &
                                str("sqrt"), node_count, operand_count)
                            sqrt_of(base) = node_count
                        end if
                        mapping(i) = sqrt_of(base)
                        k = sqrt_of(base)
                        exponent_value = nint(2*value)
                        if (exponent_value < 0 .and. &
                            exponent_value >= -max(1, policy%small_power_limit)) then
                            ! sqrt(b)**(-n) as (1/sqrt(b))**n, one division.
                            if (recip_of(k) == 0) then
                                call append_literal(output, -1.0_dp, node_count, &
                                    operand_count, base)
                                pow_operands = [k, base]
                                call append_node(output, IR_POW, pow_operands, 0.0_dp, &
                                    str(""), node_count, operand_count)
                                recip_of(k) = node_count
                            end if
                            mapping(i) = recip_of(k)
                            k = recip_of(k)
                            exponent_value = -exponent_value
                        end if
                        if (exponent_value /= 1) then
                            call append_literal(output, real(exponent_value, dp), &
                                node_count, operand_count, base)
                            pow_operands = [k, base]
                            call append_node(output, IR_POW, pow_operands, 0.0_dp, &
                                str(""), node_count, operand_count)
                            mapping(i) = node_count
                        end if
                        folded = .true.
                    end if
                end if
                if (.not. folded .and. policy%small_power_limit > 0 .and. &
                    literal_integer(output, exponent, exponent_value)) then
                    if (exponent_value < -1 .and. &
                        exponent_value >= -policy%small_power_limit .and. &
                        .not. literal_value(output, base, value)) then
                        if (recip_of(base) == 0) then
                            call append_literal(output, -1.0_dp, node_count, &
                                operand_count, k)
                            pow_operands = [base, k]
                            call append_node(output, IR_POW, pow_operands, 0.0_dp, &
                                str(""), node_count, operand_count)
                            recip_of(base) = node_count
                        end if
                        call append_literal(output, real(-exponent_value, dp), &
                            node_count, operand_count, k)
                        pow_operands = [recip_of(base), k]
                        call append_node(output, IR_POW, pow_operands, 0.0_dp, &
                            str(""), node_count, operand_count)
                        mapping(i) = node_count
                        folded = .true.
                    end if
                end if
                if (.not. folded .and. policy%eliminate_constant_divisions .and. &
                    literal_integer(output, exponent, exponent_value) .and. &
                    exponent_value == -1 .and. &
                    literal_value(output, base, value) .and. value /= 0.0_dp) then
                    call append_literal(output, 1.0_dp/value, node_count, &
                        operand_count, mapping(i))
                    folded = .true.
                end if
                if (.not. folded) then
                    if (literal_equals(output, exponent, -1.0_dp) .and. &
                        recip_of(base) /= 0) then
                        mapping(i) = recip_of(base)
                    else
                        pow_operands(1) = base
                        pow_operands(2) = exponent
                        call append_node(output, IR_POW, pow_operands, 0.0_dp, &
                            str(""), node_count, operand_count)
                        mapping(i) = node_count
                        if (literal_equals(output, exponent, -1.0_dp)) &
                            recip_of(base) = node_count
                    end if
                end if
            case default
                message = "kernel emitter: policy saw unknown IR operation"
                return
            end select
        end do

        do i = 1, size(input%outputs)
            output%outputs(i) = mapping(input%outputs(i))
        end do
        output%n_nodes = node_count
        output%n_operands = operand_count
        call trim_ir_storage(output)
        ok = .true.
    end subroutine apply_emission_policy

    subroutine append_node(ir, operation, operands, value, name, node_count, &
            operand_count)
        type(kernel_ir_t), intent(inout) :: ir
        integer, intent(in) :: operation, operands(:)
        real(dp), intent(in) :: value
        type(str_t), intent(in) :: name
        integer, intent(inout) :: node_count, operand_count

        node_count = node_count + 1
        ir%nodes(node_count)%operation = operation
        ir%nodes(node_count)%value = value
        ir%nodes(node_count)%name = name
        ir%nodes(node_count)%first_operand = operand_count + 1
        ir%nodes(node_count)%n_operands = size(operands)
        if (size(operands) > 0) then
            ir%operands(operand_count + 1:operand_count + size(operands)) = operands
            operand_count = operand_count + size(operands)
        end if
    end subroutine append_node

    subroutine append_literal(ir, value, node_count, operand_count, index)
        type(kernel_ir_t), intent(inout) :: ir
        real(dp), intent(in) :: value
        integer, intent(inout) :: node_count, operand_count
        integer, intent(out) :: index
        integer :: empty_operands(0)

        call append_node(ir, IR_LITERAL, empty_operands, value, str(""), &
            node_count, operand_count)
        index = node_count
    end subroutine append_literal

    subroutine fold_reduction(ir, operation, children, enabled, node_count, &
            operand_count, index, folded, combine)
        type(kernel_ir_t), intent(inout) :: ir
        integer, intent(in) :: operation, children(:)
        logical, intent(in) :: enabled, combine
        integer, intent(inout) :: node_count, operand_count
        integer, intent(out) :: index
        logical, intent(out) :: folded

        integer, allocatable :: retained(:)
        integer :: k, nretained, nliteral, combined
        real(dp) :: value, part

        folded = .false.
        nretained = 0
        allocate (retained(size(children)))
        if (enabled) then
            if (operation == IR_MUL) then
                do k = 1, size(children)
                    if (literal_equals(ir, children(k), 0.0_dp)) then
                        call append_literal(ir, 0.0_dp, node_count, &
                            operand_count, index)
                        deallocate (retained)
                        folded = .true.
                        return
                    end if
                end do
            end if
            do k = 1, size(children)
                if (operation == IR_ADD .and. literal_equals(ir, children(k), &
                    0.0_dp)) cycle
                if (operation == IR_MUL .and. literal_equals(ir, children(k), &
                    1.0_dp)) cycle
                nretained = nretained + 1
                retained(nretained) = children(k)
            end do
        else
            retained = children
            nretained = size(children)
        end if
        if (combine) then
            nliteral = 0
            value = merge(1.0_dp, 0.0_dp, operation == IR_MUL)
            do k = 1, nretained
                if (.not. literal_value(ir, retained(k), part)) cycle
                if (ir%nodes(retained(k))%scalar_type /= TYPE_DEFAULT) cycle
                nliteral = nliteral + 1
                if (operation == IR_MUL) then
                    value = value*part
                else
                    value = value + part
                end if
            end do
            if (nliteral > 1) then
                retained = pack(retained(1:nretained), [(.not. ( &
                    literal_value(ir, retained(k), part) .and. &
                    ir%nodes(retained(k))%scalar_type == TYPE_DEFAULT), &
                    k = 1, nretained)])
                ! A unit factor or zero addend that results disappears.
                if (.not. ((operation == IR_MUL .and. value == 1.0_dp) .or. &
                    (operation == IR_ADD .and. value == 0.0_dp)) .or. &
                    size(retained) == 0) then
                    call append_literal(ir, value, node_count, operand_count, combined)
                    retained = [combined, retained]
                end if
                nretained = size(retained)
                if (nretained == 1) then
                    index = retained(1)
                    folded = .true.
                    return
                end if
                call append_node(ir, operation, retained, 0.0_dp, str(""), &
                    node_count, operand_count)
                index = node_count
                folded = .true.
                return
            end if
        end if

        if (nretained == 0) then
            value = 0.0_dp
            if (operation == IR_MUL) value = 1.0_dp
            call append_literal(ir, value, node_count, operand_count, index)
            folded = .true.
        else if (nretained == 1) then
            index = retained(1)
            folded = .true.
        else if (nretained < size(children)) then
            call append_node(ir, operation, retained(1:nretained), 0.0_dp, &
                str(""), node_count, operand_count)
            index = node_count
            folded = .true.
        else
            call append_node(ir, operation, children, 0.0_dp, str(""), &
                node_count, operand_count)
            index = node_count
        end if
        deallocate (retained)
    end subroutine fold_reduction

    logical function literal_value(ir, index, value)
        type(kernel_ir_t), intent(in) :: ir
        integer, intent(in) :: index
        real(dp), intent(out) :: value

        value = 0.0_dp
        literal_value = index >= 1 .and. index <= size(ir%nodes)
        if (.not. literal_value) then
            value = 0.0_dp
            return
        end if
        literal_value = ir%nodes(index)%operation == IR_LITERAL
        if (literal_value) value = ir%nodes(index)%value
    end function literal_value

    logical function literal_equals(ir, index, expected)
        type(kernel_ir_t), intent(in) :: ir
        integer, intent(in) :: index
        real(dp), intent(in) :: expected
        real(dp) :: value

        literal_equals = literal_value(ir, index, value) .and. value == expected
    end function literal_equals

    logical function literal_integer(ir, index, value)
        type(kernel_ir_t), intent(in) :: ir
        integer, intent(in) :: index
        integer, intent(out) :: value
        real(dp) :: real_value

        literal_integer = literal_value(ir, index, real_value)
        if (.not. literal_integer) then
            value = 0
            return
        end if
        if (.not. ieee_is_finite(real_value) .or. &
                abs(real_value) > real(huge(value), dp)) then
            literal_integer = .false.
            value = 0
            return
        end if
        value = nint(real_value)
        literal_integer = real(value, dp) == real_value
    end function literal_integer

    subroutine trim_ir_storage(ir)
        type(kernel_ir_t), intent(inout) :: ir
        type(kernel_ir_node_t), allocatable :: nodes(:)
        integer, allocatable :: operands(:)

        allocate (nodes(ir%n_nodes))
        if (ir%n_nodes > 0) nodes = ir%nodes(1:ir%n_nodes)
        allocate (operands(ir%n_operands))
        if (ir%n_operands > 0) operands = ir%operands(1:ir%n_operands)
        call move_alloc(nodes, ir%nodes)
        call move_alloc(operands, ir%operands)
    end subroutine trim_ir_storage

    function emit_source(ir, spec, backend, original_names, emitted_names, &
            changed_names) result(source)
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emit_spec_t), intent(in) :: spec
        integer, intent(in) :: backend
        type(str_t), intent(in), optional :: original_names(:), emitted_names(:)
        logical, intent(in), optional :: changed_names(:)
        type(str_t) :: source
        type(strbuf_t) :: b
        character(:), allocatable :: rhs, producer
        type(str_t), allocatable :: temps(:)
        logical :: ok, emit_openmp, emit_openacc
        logical, allocatable :: skip_nodes(:)
        integer, allocatable :: use_counts(:)
        character(:), allocatable :: message
        integer :: k

        call target_directives(spec%target, .false., .false., emit_openmp, &
            emit_openacc)
        call count_ir_uses(ir, use_counts)
        call mark_fma_children(ir, spec%policy, use_counts, skip_nodes)

        temps = temporary_names(ir, spec, skip_nodes)
        producer = chars(spec%producer)
        if (len(producer) == 0) producer = "fortgen"

        if (backend == BACKEND_FORTRAN) then
            call b%append("! Generated by "//producer//". Do not edit.")
            call b%newline()
            call append_provenance(b, spec, "!")
            call append_name_mapping(b, original_names, emitted_names, changed_names, "!")
            ! An external procedure: elemental would require an explicit
            ! interface in every caller.
            if (spec%pure_procedure) call b%append("pure ")
            call b%append("subroutine ")
            call b%append(chars(spec%name))
            call b%append("(")
            call append_arguments(b, spec, BACKEND_FORTRAN)
            call b%append(")")
            call b%newline()
            if (spec%target == TARGET_FORTRAN_OPENMP_SIMD) then
                ! Without a name the directive applies to the enclosing procedure.
                ! Older gfortran rejects the named form in a module procedure.
                call b%append("    !$omp declare simd")
                if (allocated(spec%uniform)) then
                    do k = 1, size(spec%uniform)
                        if (k == 1) call b%append(" uniform(")
                        if (k > 1) call b%append(", ")
                        call b%append(chars(spec%uniform(k)))
                        if (k == size(spec%uniform)) call b%append(")")
                    end do
                end if
                call b%newline()
            end if
            if (kernel_ir_is_typed(ir)) then
                call b%append("    use, intrinsic :: iso_fortran_env, only: real32, real64")
            else if (spec%precision == PRECISION_REAL32) then
                call b%append("    use, intrinsic :: iso_fortran_env, only: real32")
            else if (spec%precision == PRECISION_MIXED) then
                call b%append("    use, intrinsic :: iso_fortran_env, only: real32, real64")
            else
                call b%append("    use, intrinsic :: iso_fortran_env, only: real64")
            end if
            call b%newline()
            call append_special_use(b, ir, spec)
            call b%append("    implicit none")
            call b%newline()
            if (size(spec%args) > 0) then
                if (allocated(spec%arg_types)) then
                    do k = 1, size(spec%args)
                        call append_declaration(b, &
                            scalar_spelling(spec%arg_types(k), backend)//", intent(in)", &
                            spec%args(k:k))
                    end do
                else if (spec%precision == PRECISION_REAL32 .or. &
                        spec%precision == PRECISION_MIXED) then
                    call append_declaration(b, "real(real32), intent(in)", spec%args)
                else
                    call append_declaration(b, "real(real64), intent(in)", spec%args)
                end if
            end if
            if (size(spec%outputs) > 0) then
                if (allocated(spec%output_types)) then
                    do k = 1, size(spec%outputs)
                        call append_declaration(b, &
                            scalar_spelling(spec%output_types(k), backend)//", intent(out)", &
                            spec%outputs(k:k))
                    end do
                else if (spec%precision == PRECISION_MIXED) then
                    call append_declaration(b, "real(real64), intent(out)", spec%outputs)
                else if (spec%precision == PRECISION_REAL32) then
                    call append_declaration(b, "real(real32), intent(out)", spec%outputs)
                else
                    call append_declaration(b, "real(real64), intent(out)", spec%outputs)
                end if
            end if
            if (count_compounds(ir, skip_nodes) > 0) then
                call append_temporary_declaration(b, temps, ir, skip_nodes, &
                    spec%precision)
            end if
            if (emit_openmp) then
                call b%append("    !$omp declare target")
                call b%newline()
            end if
            if (emit_openacc) then
                call b%append("    !$acc routine seq")
                call b%newline()
            end if
        else
            call b%append("/* Generated by "//producer//". Do not edit. */")
            call b%newline()
            call append_provenance(b, spec, "//")
            call b%append("#include <"//c_family_header(backend)//">")
            call b%newline()
            call b%append(c_family_decoration(backend))
            call b%newline()
            call b%append("void ")
            call b%append(chars(spec%name))
            call b%append("(")
            call append_arguments(b, spec, backend)
            call b%append(")")
            call b%newline()
            call b%append("{")
            call b%newline()
        end if

        call b%newline()
        do k = 1, ir%n_nodes
            if (.not. is_compound(ir%nodes(k)%operation)) cycle
            if (skip_nodes(k)) cycle
            rhs = render_node(ir, k, temps, backend, spec%policy, use_counts, &
                spec%precision, ok, message)
            if (.not. ok) error stop "validated kernel IR became unrenderable"
            rhs = unwrap(rhs)
            if (backend == BACKEND_FORTRAN) then
                call b%append("    ")
                call b%append(chars(temps(k)))
                call b%append(" = ")
                call b%append(rhs)
            else
                if (ir%nodes(k)%scalar_type /= TYPE_DEFAULT) then
                    call b%append("    const "// &
                        scalar_spelling(ir%nodes(k)%scalar_type, backend)//" ")
                else if (spec%precision == PRECISION_REAL32 .or. &
                        spec%precision == PRECISION_MIXED) then
                    call b%append("    const float ")
                else
                    call b%append("    const double ")
                end if
                call b%append(chars(temps(k)))
                call b%append(" = ")
                call b%append(rhs)
                call b%append(";")
            end if
            call b%newline()
        end do

        do k = 1, size(ir%outputs)
            if (backend == BACKEND_FORTRAN) then
                call b%append("    ")
                call b%append(chars(spec%outputs(k)))
                call b%append(" = ")
                call b%append(operand_reference(ir, ir%outputs(k), temps, &
                    backend, spec%precision))
            else
                call b%append("    *")
                call b%append(chars(spec%outputs(k)))
                call b%append(" = ")
                call b%append(operand_reference(ir, ir%outputs(k), temps, &
                    backend, spec%precision))
                call b%append(";")
            end if
            call b%newline()
        end do

        if (backend == BACKEND_FORTRAN) then
            call b%append("end subroutine ")
            call b%append(chars(spec%name))
        else
            call b%append("}")
        end if
        call b%newline()
        source = b%to_str()
        if (backend == BACKEND_FORTRAN) source = wrap_fortran_lines(source)
    end function emit_source

    function wrap_fortran_lines(source) result(wrapped)
        type(str_t), intent(in) :: source
        type(str_t) :: wrapped

        wrapped = str(wrap_fortran_source(chars(source)))
    end function wrap_fortran_lines

    subroutine append_special_use(b, ir, spec)
        type(strbuf_t), intent(inout) :: b
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emit_spec_t), intent(in) :: spec
        ! Special heads in the fixed order of the emitted only-list.
        character(len=16), parameter :: heads(6) = [character(len=16) :: &
            "besseli", "besselk", "elliptic_k", "elliptic_e", &
            "elliptic_k_log_a", "elliptic_k_log_b"]
        logical :: used(size(heads)), first
        integer :: k, j
        character(:), allocatable :: module_name

        used = .false.
        do k = 1, ir%n_nodes
            if (ir%nodes(k)%operation /= IR_FUNCTION) cycle
            do j = 1, size(heads)
                if (chars(ir%nodes(k)%name) == trim(heads(j))) used(j) = .true.
            end do
        end do
        if (.not. any(used)) return

        module_name = chars(spec%special_module)
        if (len_trim(module_name) == 0) module_name = "fortnum_special"
        call b%append("    use "//trim(module_name)//", only: ")
        first = .true.
        do j = 1, size(heads)
            if (.not. used(j)) cycle
            if (.not. first) call b%append(", ")
            call b%append(fortran_function_spelling(trim(heads(j))))
            first = .false.
        end do
        call b%newline()
    end subroutine append_special_use

    subroutine append_name_mapping(b, original_names, emitted_names, changed_names, comment)
        type(strbuf_t), intent(inout) :: b
        type(str_t), intent(in), optional :: original_names(:), emitted_names(:)
        logical, intent(in), optional :: changed_names(:)
        character(*), intent(in) :: comment
        integer :: k

        if (.not. present(original_names) .or. .not. present(emitted_names) .or. &
            .not. present(changed_names)) return
        do k = 1, size(original_names)
            if (.not. changed_names(k)) cycle
            call b%append(comment//" Fortran symbol name mapping: ")
            call b%append(chars(original_names(k)))
            call b%append(" -> ")
            call b%append(chars(emitted_names(k)))
            call b%newline()
        end do
    end subroutine append_name_mapping

    subroutine validate(ir, spec, backend, ok, message)
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emit_spec_t), intent(in) :: spec
        integer, intent(in) :: backend
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        integer :: k, j, operand, first, last, order_value
        real(real32) :: single_value
        character(:), allocatable :: module_name

        ok = .false.
        message = ""
        call kernel_ir_validate_types(ir, ok, message)
        if (.not. ok) return
        call validate_scalar_spec(ir, spec, backend, ok, message)
        if (.not. ok) return
        ok = .false.
        if (.not. precision_is_valid(spec%precision)) then
            message = "kernel emitter: precision choice is invalid"
            return
        end if
        if (.not. valid_fortran_name(chars(spec%name))) then
            message = "kernel emitter: kernel name is invalid"
            return
        end if
        if (backend == BACKEND_METAL .and. metal_reserved(chars(spec%name))) then
            message = "kernel emitter: kernel name is reserved in Metal"
            return
        end if
        if (.not. target_is_valid(spec%target)) then
            message = "kernel emitter: target identity is invalid"
            return
        end if
        if (backend == BACKEND_FORTRAN .and. spec%target == TARGET_CUDA) then
            message = "kernel emitter: CUDA target requires CUDA emitter"
            return
        end if
        if (backend == BACKEND_CUDA .and. spec%target /= TARGET_DEFAULT .and. &
            spec%target /= TARGET_CUDA) then
            message = "kernel emitter: non-CUDA target requires Fortran emitter"
            return
        end if
        if (backend == BACKEND_FORTRAN .and. spec%target == TARGET_METAL) then
            message = "kernel emitter: Metal target requires Metal emitter"
            return
        end if
        if (backend == BACKEND_METAL .and. spec%target /= TARGET_DEFAULT .and. &
            spec%target /= TARGET_METAL) then
            message = "kernel emitter: Metal emitter takes the Metal or default target"
            return
        end if
        if (backend == BACKEND_METAL .and. spec%precision /= PRECISION_REAL32) then
            message = "kernel emitter: Metal emitter supports only real32; Metal "// &
                "declares no binary64 type and this backend provides no software "// &
                "binary64 leaf"
            return
        end if
        if (.not. names_allocated(spec, message)) return
        if (python_family(backend)) then
            call validate_python_spec(spec, backend, ok, message)
            if (.not. ok) return
            ok = .false.
        end if
        if (size(spec%outputs) /= size(ir%outputs)) then
            message = "kernel emitter: output names do not match roots"
            return
        end if
        if (.not. allocated(ir%nodes) .or. .not. allocated(ir%operands)) then
            message = "kernel emitter: IR storage is not allocated"
            return
        end if
        if (ir%n_nodes /= size(ir%nodes) .or. &
            ir%n_operands /= size(ir%operands)) then
            message = "kernel emitter: IR counts do not match storage"
            return
        end if
        do k = 1, size(spec%args)
            if (.not. valid_fortran_name(chars(spec%args(k)))) then
                message = "kernel emitter: argument name is invalid"
                return
            end if
            if (backend == BACKEND_METAL .and. metal_reserved(chars(spec%args(k)))) then
                message = "kernel emitter: argument name is reserved in Metal"
                return
            end if
            if (duplicate_name(spec%args, k)) then
                message = "kernel emitter: argument names are duplicated"
                return
            end if
        end do
        do k = 1, size(spec%outputs)
            if (.not. valid_fortran_name(chars(spec%outputs(k)))) then
                message = "kernel emitter: output name is invalid"
                return
            end if
            if (backend == BACKEND_METAL .and. metal_reserved(chars(spec%outputs(k)))) then
                message = "kernel emitter: output name is reserved in Metal"
                return
            end if
            if (duplicate_name(spec%outputs, k)) then
                message = "kernel emitter: output names are duplicated"
                return
            end if
            if (is_argument(chars(spec%outputs(k)), spec%args)) then
                message = "kernel emitter: input and output names overlap"
                return
            end if
        end do
        if (len(chars(spec%temp_prefix)) > 0 .and. &
            .not. valid_fortran_name(chars(spec%temp_prefix))) then
            message = "kernel emitter: temporary prefix is invalid"
            return
        end if
        if (backend == BACKEND_FORTRAN .and. has_special_function(ir)) then
            module_name = chars(spec%special_module)
            if (len_trim(module_name) > 0) then
                if (.not. valid_fortran_name(trim(module_name))) then
                    message = "kernel emitter: special module name is invalid"
                    return
                end if
            end if
        end if

        do k = 1, ir%n_nodes
            if (python_family(backend) .and. &
                ir%nodes(k)%operation == IR_SYMBOL) then
                if (python_reserved(chars(ir%nodes(k)%name), backend)) then
                    message = "kernel emitter: symbol name is reserved in "// &
                        backend_name(backend)//": "// &
                        chars(ir%nodes(k)%name)
                    return
                end if
            end if
            first = ir%nodes(k)%first_operand
            last = first + ir%nodes(k)%n_operands - 1
            if (ir%nodes(k)%n_operands > 0) then
                if (first < 1 .or. last > ir%n_operands) then
                    message = "kernel emitter: operand slice is invalid"
                    return
                end if
                do j = first, last
                    operand = ir%operands(j)
                    if (operand < 1 .or. operand >= k) then
                        message = "kernel emitter: IR is not topological"
                        return
                    end if
                end do
            end if
            select case (ir%nodes(k)%operation)
            case (IR_LITERAL, IR_SYMBOL, IR_CONSTANT)
                if (ir%nodes(k)%n_operands /= 0) then
                    message = "kernel emitter: atom has operands"
                    return
                end if
            case (IR_ADD, IR_MUL)
                if (ir%nodes(k)%n_operands < 1) then
                    message = "kernel emitter: reduction has no operands"
                    return
                end if
            case (IR_POW)
                if (ir%nodes(k)%n_operands /= 2) then
                    message = "kernel emitter: power does not have two operands"
                    return
                end if
            case (IR_FUNCTION)
                if (ir%nodes(k)%n_operands < 1) then
                    message = "kernel emitter: function has no operands"
                    return
                end if
                if (.not. function_arity_ok(chars(ir%nodes(k)%name), &
                    ir%nodes(k)%n_operands)) then
                    message = "kernel emitter: wrong arity for function "// &
                        chars(ir%nodes(k)%name)
                    return
                end if
                if (backend == BACKEND_FORTRAN .and. &
                    integer_order_function(chars(ir%nodes(k)%name))) then
                    if (.not. literal_integer(ir, ir%operands(first), order_value)) then
                        message = "kernel emitter: function order must be an integer literal"
                        return
                    end if
                end if
                if (.not. supported_function(chars(ir%nodes(k)%name), backend)) then
                    message = "kernel emitter: unsupported "//backend_name(backend)// &
                        " function "//chars(ir%nodes(k)%name)
                    return
                end if
                if (backend == BACKEND_FORTRAN .and. &
                    select_function(chars(ir%nodes(k)%name))) then
                    if (shadows_merge(spec)) then
                        message = "kernel emitter: a Fortran selection needs the "// &
                            "merge intrinsic, which an identifier shadows"
                        return
                    end if
                end if
            case (IR_SUB:IR_DIV)
                if (.not. kernel_ir_is_typed(ir)) then
                    message = "kernel emitter: operation requires explicit scalar types"
                    return
                end if
            case default
                message = "kernel emitter: unknown IR operation"
                return
            end select
            if (ir%nodes(k)%operation == IR_SYMBOL) then
                if (backend == BACKEND_METAL .and. metal_reserved(chars(ir%nodes(k)%name))) then
                    message = "kernel emitter: symbol name is reserved in Metal"
                    return
                end if
                if (.not. valid_fortran_name(chars(ir%nodes(k)%name))) then
                    message = "kernel emitter: symbol name is not a valid Fortran/CUDA identifier: "// &
                        chars(ir%nodes(k)%name)
                    return
                end if
                if (.not. is_argument(chars(ir%nodes(k)%name), spec%args)) then
                    message = "kernel emitter: symbol is not an input argument: "// &
                        chars(ir%nodes(k)%name)
                    return
                end if
            else if (ir%nodes(k)%operation == IR_CONSTANT) then
                if (.not. supported_constant(chars(ir%nodes(k)%name), backend)) then
                    message = "kernel emitter: unsupported "//backend_name(backend)// &
                        " constant "//chars(ir%nodes(k)%name)
                    return
                end if
            end if
            if (ir%nodes(k)%operation == IR_LITERAL .and. &
                (ir%nodes(k)%scalar_type == TYPE_REAL32 .or. &
                (ir%nodes(k)%scalar_type == TYPE_DEFAULT .and. &
                spec%precision /= PRECISION_REAL64))) then
                single_value = real(ir%nodes(k)%value, real32)
                if (.not. ieee_is_finite(single_value)) then
                    message = "kernel emitter: literal is not finite in real32"
                    return
                end if
            end if
            if (ir%nodes(k)%operation == IR_LITERAL .and. &
                ir%nodes(k)%scalar_type == TYPE_REAL64) then
                if (.not. ieee_is_finite(ir%nodes(k)%value)) then
                    message = "kernel emitter: literal is not finite in real64"
                    return
                end if
            end if
        end do
        do k = 1, size(ir%outputs)
            if (ir%outputs(k) < 1 .or. ir%outputs(k) > ir%n_nodes) then
                message = "kernel emitter: output root is invalid"
                return
            end if
        end do
        ok = .true.
    end subroutine validate

    !> Fortran limits identifiers to 63 characters, which a long temp_prefix
    !> can exceed.
    subroutine check_temporaries(ir, spec, ok, message)
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emit_spec_t), intent(in) :: spec
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        type(str_t), allocatable :: temps(:)
        logical, allocatable :: skip_nodes(:)
        integer, allocatable :: use_counts(:)
        integer :: k

        call count_ir_uses(ir, use_counts)
        call mark_fma_children(ir, spec%policy, use_counts, skip_nodes)
        temps = temporary_names(ir, spec, skip_nodes)
        ok = .true.
        message = ""
        do k = 1, size(temps)
            if (len(chars(temps(k))) == 0) cycle
            if (valid_fortran_name(chars(temps(k)))) cycle
            ok = .false.
            message = "kernel emitter: temporary name exceeds Fortran's "// &
                "63-character limit: "//chars(temps(k))
            return
        end do
    end subroutine check_temporaries

    !> Name of every compound node that gets a temporary, built from the
    !> expression it holds (fortgen_mnemonic), and empty elsewhere. The names
    !> avoid the arguments, outputs, kernel name, `extra` and the reserved
    !> words of every backend, so one kernel has the same names in every
    !> language.
    function temporary_names(ir, spec, skip_nodes, extra) result(temps)
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emit_spec_t), intent(in) :: spec
        logical, intent(in) :: skip_nodes(:)
        type(str_t), intent(in), optional :: extra(:)
        type(str_t), allocatable :: temps(:)
        type(str_t), allocatable :: tokens(:), parts(:)
        type(name_pool_t) :: pool
        character(:), allocatable :: stem, temp_prefix, owner_name
        integer, allocatable :: owner(:)
        integer :: k, j, first, n

        call mnemonic_reserved_words(pool)
        call pool%reserve(chars(spec%name))
        call pool%reserve(chars(spec%special_module))
        if (allocated(spec%args)) then
            do j = 1, size(spec%args)
                call pool%reserve(chars(spec%args(j)))
            end do
        end if
        if (allocated(spec%outputs)) then
            do j = 1, size(spec%outputs)
                call pool%reserve(chars(spec%outputs(j)))
            end do
        end if
        if (present(extra)) then
            do j = 1, size(extra)
                call pool%reserve(chars(extra(j)))
            end do
        end if
        do k = 1, ir%n_nodes
            if (ir%nodes(k)%operation /= IR_FUNCTION) cycle
            call pool%reserve(chars(ir%nodes(k)%name))
            if (fortran_function_supported(chars(ir%nodes(k)%name))) &
                call pool%reserve(fortran_function_spelling(chars(ir%nodes(k)%name)))
        end do

        ! The one output whose computation needs each node, or -1 when
        ! several do.
        allocate (owner(ir%n_nodes), source=0)
        do k = 1, size(ir%outputs)
            call share(owner(ir%outputs(k)), k)
        end do
        do k = ir%n_nodes, 1, -1
            if (owner(k) == 0) cycle
            do j = ir%nodes(k)%first_operand, &
                ir%nodes(k)%first_operand + ir%nodes(k)%n_operands - 1
                call share(owner(ir%operands(j)), owner(k))
            end do
        end do

        temp_prefix = chars(spec%temp_prefix)
        allocate (temps(ir%n_nodes), tokens(ir%n_nodes))
        do k = 1, ir%n_nodes
            temps(k) = str("")
            first = ir%nodes(k)%first_operand
            n = ir%nodes(k)%n_operands
            allocate (parts(n))
            do j = 1, n
                parts(j) = tokens(ir%operands(first + j - 1))
            end do
            stem = node_stem(ir, k, parts)
            deallocate (parts)
            if (.not. is_compound(ir%nodes(k)%operation)) then
                tokens(k) = str(stem)
                cycle
            end if
            if (skip_nodes(k)) then
                tokens(k) = str(stem)
                cycle
            end if
            owner_name = ""
            if (allocated(spec%outputs) .and. owner(k) > 0) then
                if (owner(k) <= size(spec%outputs)) owner_name = chars(spec%outputs(owner(k)))
            end if
            stem = mnemonic_owned(stem, owner_name)
            if (metal_reserved(temp_prefix//stem)) stem = stem//"_v"
            temps(k) = str(pool%claim(temp_prefix//stem))
            tokens(k) = str(stem)
            if (len(temp_prefix) == 0) tokens(k) = temps(k)
        end do
    contains
        pure subroutine share(label, by)
            integer, intent(inout) :: label
            integer, intent(in) :: by
            if (label == 0) then
                label = by
            else if (label /= by) then
                label = -1
            end if
        end subroutine share
    end function temporary_names

    !> Mnemonic of one node from the mnemonics of its operands.
    function node_stem(ir, index, parts) result(stem)
        type(kernel_ir_t), intent(in) :: ir
        integer, intent(in) :: index
        type(str_t), intent(in) :: parts(:)
        character(:), allocatable :: stem
        character(:), allocatable :: a, b, relation
        type(kernel_ir_node_t) :: node
        integer :: exponent

        node = ir%nodes(index)

        a = ""
        b = ""
        if (size(parts) >= 1) a = chars(parts(1))
        if (size(parts) >= 2) b = chars(parts(2))
        select case (node%operation)
        case (IR_LITERAL)
            select case (node%scalar_type)
            case (TYPE_BOOL)
                stem = "false"
                if (node%bool_value) stem = "true"
                stem = "is_"//stem
            case (TYPE_UINT32, TYPE_UINT64)
                stem = "c"
                if (node%uint_hi == 0 .and. node%uint_lo <= 10) &
                    stem = mnemonic_number(real(node%uint_lo, dp))
            case default
                stem = mnemonic_number(node%value)
            end select
        case (IR_SYMBOL, IR_CONSTANT)
            stem = mnemonic_token(chars(node%name))
        case (IR_ADD)
            stem = mnemonic_sum(parts)
        case (IR_MUL)
            stem = mnemonic_product(parts)
        case (IR_POW)
            exponent = ir%operands(node%first_operand + 1)
            if (ir%nodes(exponent)%operation == IR_LITERAL .and. &
                ir%nodes(exponent)%scalar_type == TYPE_DEFAULT) then
                stem = mnemonic_power(a, ir%nodes(exponent)%value, .true.)
            else
                stem = mnemonic_binary(a, "pow", b, "pow")
            end if
        case (IR_FUNCTION)
            if (select_function(chars(node%name))) then
                relation = chars(node%name)
                stem = mnemonic_choice(chars(parts(3)), mnemonic_binary(a, &
                    relation(8:), b, ""))
            else
                stem = mnemonic_call(chars(node%name), parts)
            end if
        case (IR_SUB); stem = mnemonic_sum([str(a), str("neg_"//b)])
            if (stem == "total") stem = "diff"
        case (IR_DIV); stem = mnemonic_binary(a, "over", b, "quot")
        case (IR_SHL); stem = mnemonic_binary(a, "shl", chars(str(node%shift)), "shl")
        case (IR_SHR); stem = mnemonic_binary(a, "shr", chars(str(node%shift)), "shr")
        case (IR_BITAND); stem = mnemonic_binary(a, "band", b, "bits")
        case (IR_BITOR); stem = mnemonic_binary(a, "bor", b, "bits")
        case (IR_LT); stem = mnemonic_binary(a, "lt", b, "cmp")
        case (IR_LE); stem = mnemonic_binary(a, "le", b, "cmp")
        case (IR_EQ); stem = mnemonic_binary(a, "eq", b, "cmp")
        case (IR_NE); stem = mnemonic_binary(a, "ne", b, "cmp")
        case (IR_GE); stem = mnemonic_binary(a, "ge", b, "cmp")
        case (IR_GT); stem = mnemonic_binary(a, "gt", b, "cmp")
        case (IR_AND); stem = mnemonic_binary(a, "and", b, "cond")
        case (IR_OR); stem = mnemonic_binary(a, "or", b, "cond")
        case (IR_NOT); stem = mnemonic_join([str("not"), str(a)], "_", "cond")
        case (IR_SELECT); stem = mnemonic_choice(b, a)
        case (IR_CAST)
            select case (node%scalar_type)
            case (TYPE_REAL32); stem = mnemonic_join([str(a), str("r32")], "_", "cast")
            case (TYPE_REAL64); stem = mnemonic_join([str(a), str("r64")], "_", "cast")
            case default; stem = mnemonic_join([str(a), str("cast")], "_", "cast")
            end select
        case (IR_MULHI); stem = mnemonic_binary(a, "mulhi", b, "mulhi")
        case default
            stem = "tmp"
        end select
    end function node_stem

    !> True when the procedure, an argument or an output is named `merge`.
    logical function shadows_merge(spec) result(shadows)
        type(kernel_emit_spec_t), intent(in) :: spec
        integer :: k

        shadows = same_fortran_name(chars(spec%name), "merge")
        do k = 1, size(spec%args)
            if (same_fortran_name(chars(spec%args(k)), "merge")) shadows = .true.
        end do
        do k = 1, size(spec%outputs)
            if (same_fortran_name(chars(spec%outputs(k)), "merge")) shadows = .true.
        end do
    end function shadows_merge

    logical function metal_reserved(name) result(reserved)
        character(*), intent(in) :: name
        character(*), parameter :: words = &
            "|alignas|alignof|and|and_eq|asm|atomic|auto|bitand|bitor|bool|break|"// &
            "case|catch|char|class|compl|concept|const|constant|constexpr|const_cast|"// &
            "continue|decltype|default|delete|device|do|double|dynamic_cast|else|"// &
            "enum|explicit|export|extern|false|float|for|friend|goto|half|if|inline|"// &
            "int|kernel|long|metal|mutable|namespace|new|noexcept|not|not_eq|nullptr|"// &
            "operator|or|or_eq|packed|private|protected|public|register|"// &
            "reinterpret_cast|restrict|return|sampler|short|signed|sizeof|static|"// &
            "static_assert|static_cast|struct|switch|template|this|thread|"// &
            "threadgroup|threadgroup_imageblock|throw|true|try|typedef|typeid|"// &
            "typename|uchar|uint|ulong|union|unsigned|ushort|using|virtual|void|"// &
            "volatile|wchar_t|while|xor|xor_eq|"
        character(len=6), parameter :: types(12) = [character(len=6) :: &
            "bool", "char", "uchar", "short", "ushort", "int", "uint", &
            "long", "ulong", "half", "float", "double"]
        character(:), allocatable :: suffix
        integer :: k, n

        reserved = index(words, "|"//name//"|") > 0
        if (reserved) return
        do k = 1, size(types)
            n = len_trim(types(k))
            if (len(name) <= n) cycle
            if (name(:n) /= trim(types(k))) cycle
            suffix = name(n + 1:)
            reserved = index("|2|3|4|2x2|2x3|2x4|3x2|3x3|3x4|4x2|4x3|4x4|", &
                "|"//suffix//"|") > 0
            if (reserved) return
        end do
    end function metal_reserved

    !> Python, JAX and Warp specification checks: binary64 arithmetic (Warp
    !> also binary32), no device
    !> target, no reserved names and a docstring that cannot end its literal.
    subroutine validate_python_spec(spec, backend, ok, message)
        type(kernel_emit_spec_t), intent(in) :: spec
        integer, intent(in) :: backend
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        character(:), allocatable :: docstring, lang
        integer :: k

        ok = .false.
        message = ""
        lang = backend_name(backend)
        if (spec%target /= TARGET_DEFAULT) then
            message = "kernel emitter: "//lang//" emitter takes no device target"
            return
        end if
        if (backend == BACKEND_WARP .or. backend == BACKEND_TORCH) then
            if (spec%precision == PRECISION_MIXED) then
                message = "kernel emitter: "//lang//" emitter supports real64 and "// &
                    "real32, not mixed precision"
                return
            end if
        else if (spec%precision /= PRECISION_REAL64) then
            message = "kernel emitter: "//lang//" emitter supports only real64"
            return
        end if
        if (python_reserved(chars(spec%name), backend)) then
            message = "kernel emitter: kernel name is reserved in "//lang
            return
        end if
        do k = 1, size(spec%args)
            if (python_reserved(chars(spec%args(k)), backend)) then
                message = "kernel emitter: argument name is reserved in "//lang//": "// &
                    chars(spec%args(k))
                return
            end if
        end do
        docstring = chars(spec%docstring)
        if (index(docstring, '"') > 0 .or. index(docstring, "\") > 0) then
            message = "kernel emitter: "//lang//" docstring contains a quote or backslash"
            return
        end if
        do k = 1, len(docstring)
            if (iachar(docstring(k:k)) < 32 .and. docstring(k:k) /= achar(10)) then
                message = "kernel emitter: "//lang//" docstring contains a control "// &
                    "character"
                return
            end if
        end do
        ok = .true.
    end subroutine validate_python_spec

    logical function names_allocated(spec, message)
        type(kernel_emit_spec_t), intent(in) :: spec
        character(:), allocatable, intent(inout) :: message

        names_allocated = allocated(spec%args) .and. allocated(spec%outputs)
        if (.not. allocated(spec%outputs)) &
            message = "kernel emitter: output names are not allocated"
        if (.not. allocated(spec%args)) &
            message = "kernel emitter: argument names are not allocated"
    end function names_allocated

    logical function duplicate_name(names, index)
        type(str_t), intent(in) :: names(:)
        integer, intent(in) :: index
        integer :: k

        duplicate_name = .false.
        do k = 1, index - 1
            if (chars(names(k)) == chars(names(index))) then
                duplicate_name = .true.
                return
            end if
        end do
    end function duplicate_name

    recursive function render_node(ir, index, temps, backend, policy, use_counts, &
            precision, ok, message) result(text)
        type(kernel_ir_t), intent(in) :: ir
        integer, intent(in) :: index, backend
        type(str_t), intent(in) :: temps(:)
        type(kernel_emission_policy_t), intent(in) :: policy
        integer, intent(in) :: use_counts(:)
        integer, intent(in) :: precision
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        character(:), allocatable :: text
        type(strbuf_t) :: b
        character(:), allocatable :: name, rendered_child
        integer :: k, operand, exponent
        logical :: integer_power

        ok = .false.
        message = ""
        select case (ir%nodes(index)%operation)
        case (IR_LITERAL)
            if (ir%nodes(index)%scalar_type == TYPE_DEFAULT) then
                text = literal_text(ir%nodes(index)%value, backend, precision)
            else
                text = typed_literal(ir%nodes(index), backend)
            end if
        case (IR_SYMBOL)
            text = chars(ir%nodes(index)%name)
        case (IR_CONSTANT)
            name = chars(ir%nodes(index)%name)
            text = constant_text(name, backend, precision)
        case (IR_ADD, IR_MUL)
            call b%append("(")
            do k = 1, ir%nodes(index)%n_operands
                if (k > 1) then
                    if (ir%nodes(index)%operation == IR_ADD) then
                        call b%append(" + ")
                    else
                        call b%append(" * ")
                    end if
                end if
                operand = ir%operands(ir%nodes(index)%first_operand + k - 1)
                if (should_inline_fma(ir, index, operand, policy, use_counts)) then
                    rendered_child = render_node(ir, operand, temps, backend, &
                        policy, use_counts, precision, ok, message)
                    if (.not. ok) return
                    call b%append(rendered_child)
                else
                    call b%append(operand_reference(ir, operand, temps, backend, &
                        precision))
                end if
            end do
            call b%append(")")
            text = chars(b%to_str())
        case (IR_SUB:IR_DIV)
            text = typed_expression(ir, index, temps, backend, precision)
        case (IR_POW)
            operand = ir%operands(ir%nodes(index)%first_operand)
            integer_power = literal_integer(ir, &
                ir%operands(ir%nodes(index)%first_operand + 1), exponent)
            ! Preserve the integer power's real domain and IEEE signs without
            ! a general libm/libdevice power. Form the reciprocal first: the
            ! denominator square could overflow even when x**(-2) is nonzero.
            if (policy%small_power_limit > 0 .and. integer_power .and. exponent < 0 .and. &
                exponent >= -policy%small_power_limit) then
                call b%append("(")
                do k = 1, -exponent
                    if (k > 1) call b%append(" * ")
                    call b%append("("//literal_text(1.0_dp, backend, precision)//" / ")
                    call b%append(operand_reference(ir, operand, temps, backend, precision))
                    call b%append(")")
                end do
                call b%append(")")
                text = chars(b%to_str())
                ok = .true.
                return
            end if
            if (policy%small_power_limit > 0 .and. integer_power .and. exponent >= 2 .and. &
                exponent <= policy%small_power_limit) then
                call b%append("(")
                do k = 1, exponent
                    if (k > 1) call b%append(" * ")
                    call b%append(operand_reference(ir, operand, temps, backend, &
                        precision))
                end do
                call b%append(")")
                text = chars(b%to_str())
                ok = .true.
                return
            end if
            if (backend == BACKEND_WARP) then
                ! Warp's ** needs operands of one type: the literal exponent
                ! is typed like the base and the power goes through wp.pow.
                text = "wp.pow("//operand_reference(ir, operand, temps, backend, &
                    precision)//", "//operand_reference(ir, &
                    ir%operands(ir%nodes(index)%first_operand + 1), temps, backend, &
                    precision)//")"
                ok = .true.
                return
            end if
            call b%append("(")
            call b%append(operand_reference(ir, operand, temps, backend, precision))
            if (python_family(backend) .and. integer_power) then
                call b%append(" ** "//chars(str(exponent))//")")
                text = chars(b%to_str())
                ok = .true.
                return
            end if
            if (backend == BACKEND_FORTRAN .or. python_family(backend)) then
                call b%append(" ** ")
            else
                call b%append(", ")
                call b%append(operand_reference(ir, &
                    ir%operands(ir%nodes(index)%first_operand + 1), temps, backend, &
                    precision))
                call b%append(")")
                text = power_text(backend)//chars(b%to_str())
                ok = .true.
                return
            end if
            call b%append(operand_reference(ir, &
                ir%operands(ir%nodes(index)%first_operand + 1), temps, backend, &
                precision))
            call b%append(")")
            text = chars(b%to_str())
        case (IR_FUNCTION)
            if (select_function(chars(ir%nodes(index)%name))) then
                text = select_text(ir, index, temps, backend, precision)
                ok = .true.
                return
            end if
            name = function_name(chars(ir%nodes(index)%name), backend, precision)
            if (python_family(backend) .and. ir%nodes(index)%n_operands > 2) then
                ! maximum/minimum are binary: nest them left to right.
                operand = ir%operands(ir%nodes(index)%first_operand)
                text = function_operand(ir, operand, temps, backend, precision)
                do k = 2, ir%nodes(index)%n_operands
                    operand = ir%operands(ir%nodes(index)%first_operand + k - 1)
                    text = name//"("//text//", "// &
                        function_operand(ir, operand, temps, backend, precision)//")"
                end do
                ok = .true.
                return
            end if
            if ((backend == BACKEND_METAL .or. backend == BACKEND_CUDA) .and. &
                ir%nodes(index)%n_operands > 2) then
                ! metal::min/max and C fmin/fmax take exactly two arguments;
                ! nesting selects the same element, so the value is unchanged.
                operand = ir%operands(ir%nodes(index)%first_operand)
                text = operand_reference(ir, operand, temps, backend, precision)
                do k = 2, ir%nodes(index)%n_operands
                    operand = ir%operands(ir%nodes(index)%first_operand + k - 1)
                    text = name//"("//text//", "// &
                        operand_reference(ir, operand, temps, backend, precision)//")"
                end do
                ok = .true.
                return
            end if
            call b%append(name)
            call b%append("(")
            do k = 1, ir%nodes(index)%n_operands
                if (k > 1) call b%append(", ")
                operand = ir%operands(ir%nodes(index)%first_operand + k - 1)
                if (backend == BACKEND_FORTRAN .and. k == 1 .and. &
                    integer_order_function(chars(ir%nodes(index)%name))) then
                    call b%append(integer_order_text(ir, operand))
                else
                    call b%append(function_operand(ir, operand, temps, backend, &
                        precision))
                end if
            end do
            call b%append(")")
            text = chars(b%to_str())
        case default
            text = ""
            message = "kernel emitter: cannot render unknown operation"
            return
        end select
        ok = .true.
    end function render_node

    !> Operand of a function call. torch functions refuse Python numbers, so a
    !> literal or constant operand becomes a 0-d tensor, which promotes to the
    !> dtype and device of the other operands.
    function function_operand(ir, operand, temps, backend, precision) result(text)
        type(kernel_ir_t), intent(in) :: ir
        integer, intent(in) :: operand, backend, precision
        type(str_t), intent(in) :: temps(:)
        character(:), allocatable :: text

        text = operand_reference(ir, operand, temps, backend, precision)
        if (backend /= BACKEND_TORCH) return
        select case (ir%nodes(operand)%operation)
        case (IR_LITERAL, IR_CONSTANT)
            text = "torch.as_tensor("//text//")"
        end select
    end function function_operand

    !> `a` where `l <relation> r` holds, otherwise `b`. Both values are
    !> earlier nodes and already evaluated: this selects a value, not a region.
    function select_text(ir, index, temps, backend, precision) result(text)
        type(kernel_ir_t), intent(in) :: ir
        integer, intent(in) :: index, backend
        type(str_t), intent(in) :: temps(:)
        integer, intent(in) :: precision
        character(:), allocatable :: text
        character(:), allocatable :: relation, condition, chosen, other
        integer :: first

        first = ir%nodes(index)%first_operand
        select case (chars(ir%nodes(index)%name))
        case ("select_lt"); relation = " < "
        case ("select_le"); relation = " <= "
        case ("select_eq"); relation = " == "
        case default
            relation = " != "
            if (backend == BACKEND_FORTRAN) relation = " /= "
        end select
        condition = operand_reference(ir, ir%operands(first), temps, backend, &
            precision)//relation//operand_reference(ir, ir%operands(first + 1), &
            temps, backend, precision)
        chosen = operand_reference(ir, ir%operands(first + 2), temps, backend, &
            precision)
        other = operand_reference(ir, ir%operands(first + 3), temps, backend, &
            precision)
        if (backend == BACKEND_FORTRAN) then
            text = "merge("//chosen//", "//other//", "//condition//")"
        else if (python_family(backend)) then
            text = python_module(backend)//".where("//condition//", "//chosen//", "//other//")"
        else
            text = "(("//condition//") ? "//chosen//" : "//other//")"
        end if
    end function select_text

    !> General power operation of a C-family backend, used when the exponent
    !> is not an exact literal inside the small-power limit.
    pure function power_text(backend) result(text)
        integer, intent(in) :: backend
        character(:), allocatable :: text

        if (backend == BACKEND_METAL) then
            text = "metal::pow"
        else
            text = "pow"
        end if
    end function power_text

    subroutine count_ir_uses(ir, use_counts)
        type(kernel_ir_t), intent(in) :: ir
        integer, allocatable, intent(out) :: use_counts(:)
        integer :: i, k, operand

        allocate (use_counts(ir%n_nodes), source=0)
        do i = 1, ir%n_nodes
            do k = 1, ir%nodes(i)%n_operands
                operand = ir%operands(ir%nodes(i)%first_operand + k - 1)
                use_counts(operand) = use_counts(operand) + 1
            end do
        end do
        do i = 1, size(ir%outputs)
            use_counts(ir%outputs(i)) = use_counts(ir%outputs(i)) + 1
        end do
    end subroutine count_ir_uses

    subroutine mark_fma_children(ir, policy, use_counts, skip_nodes)
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emission_policy_t), intent(in) :: policy
        integer, intent(in) :: use_counts(:)
        logical, allocatable, intent(out) :: skip_nodes(:)
        integer :: i, k, operand

        allocate (skip_nodes(ir%n_nodes), source=.false.)
        if (.not. policy%shape_fma) return
        do i = 1, ir%n_nodes
            if (ir%nodes(i)%operation /= IR_ADD) cycle
            do k = 1, ir%nodes(i)%n_operands
                operand = ir%operands(ir%nodes(i)%first_operand + k - 1)
                if (should_inline_fma(ir, i, operand, policy, use_counts)) then
                    skip_nodes(operand) = .true.
                end if
            end do
        end do
    end subroutine mark_fma_children

    logical function should_inline_fma(ir, add_index, operand, policy, use_counts)
        type(kernel_ir_t), intent(in) :: ir
        integer, intent(in) :: add_index, operand
        type(kernel_emission_policy_t), intent(in) :: policy
        integer, intent(in) :: use_counts(:)

        should_inline_fma = .false.
        if (.not. policy%shape_fma) return
        if (ir%nodes(add_index)%operation /= IR_ADD) return
        if (operand < 1 .or. operand > ir%n_nodes) return
        should_inline_fma = ir%nodes(operand)%operation == IR_MUL .and. &
            ir%nodes(operand)%n_operands >= 2 .and. use_counts(operand) == 1
    end function should_inline_fma

    function operand_reference(ir, index, temps, backend, precision) result(text)
        type(kernel_ir_t), intent(in) :: ir
        integer, intent(in) :: index, backend
        type(str_t), intent(in) :: temps(:)
        integer, intent(in) :: precision
        character(:), allocatable :: text

        if (is_compound(ir%nodes(index)%operation)) then
            text = chars(temps(index))
        else
            text = render_atom(ir%nodes(index), backend, precision)
        end if
    end function operand_reference

    function render_atom(node, backend, precision) result(text)
        type(kernel_ir_node_t), intent(in) :: node
        integer, intent(in) :: backend
        integer, intent(in) :: precision
        character(:), allocatable :: text

        select case (node%operation)
        case (IR_LITERAL)
            if (node%scalar_type == TYPE_DEFAULT) then
                text = literal_text(node%value, backend, precision)
            else
                text = typed_literal(node, backend)
            end if
        case (IR_SYMBOL)
            text = chars(node%name)
        case (IR_CONSTANT)
            text = constant_text(chars(node%name), backend, precision)
        case default
            text = ""
        end select
    end function render_atom

    !> `text` without parentheses that enclose all of it.
    pure function unwrap(text) result(inner)
        character(*), intent(in) :: text
        character(:), allocatable :: inner
        integer :: k, depth

        inner = text
        do while (len(inner) >= 2)
            if (inner(1:1) /= "(" .or. inner(len(inner):) /= ")") return
            depth = 0
            do k = 1, len(inner) - 1
                if (inner(k:k) == "(") depth = depth + 1
                if (inner(k:k) == ")") depth = depth - 1
                if (depth == 0) return
            end do
            inner = inner(2:len(inner) - 1)
        end do
    end function unwrap


    function literal_text(value, backend, precision) result(text)
        real(dp), intent(in) :: value
        integer, intent(in) :: backend
        integer, intent(in) :: precision
        character(:), allocatable :: text

        text = shortest_decimal(value, precision /= PRECISION_REAL64)
        if (backend == BACKEND_WARP) then
            text = warp_scalar(precision)//"("//text//")"
            return
        end if
        if (backend == BACKEND_FORTRAN) then
            if (precision == PRECISION_REAL32 .or. precision == PRECISION_MIXED) then
                text = text//"_real32"
            else
                text = text//"_real64"
            end if
        else if (precision == PRECISION_REAL32 .or. precision == PRECISION_MIXED) then
            text = text//"f"
        end if
        if (value < 0.0_dp) text = "("//text//")"
    end function literal_text

    function constant_text(name, backend, precision) result(text)
        character(*), intent(in) :: name
        integer, intent(in) :: backend
        integer, intent(in) :: precision
        character(:), allocatable :: text

        if (backend == BACKEND_WARP) then
            if (name == "pi") then
                text = literal_text(acos(-1.0_dp), backend, precision)
            else
                text = literal_text(exp(1.0_dp), backend, precision)
            end if
        else if (python_family(backend)) then
            select case (name)
            case ("pi"); text = python_module(backend)//".pi"
            case ("e");  text = python_module(backend)//".e"
            case default; text = "1j"
            end select
        else if (name == "pi") then
            text = constant_pi(backend, precision)
        else
            text = constant_e(backend, precision)
        end if
    end function constant_text

    function constant_pi(backend, precision) result(text)
        integer, intent(in) :: backend
        integer, intent(in) :: precision
        character(:), allocatable :: text

        if (backend == BACKEND_FORTRAN) then
            if (precision == PRECISION_REAL32 .or. precision == PRECISION_MIXED) then
                text = "acos(-1.0_real32)"
            else
                text = "acos(-1.0_real64)"
            end if
        else if (backend == BACKEND_METAL) then
            text = "metal::acos(-1.0f)"
        else if (precision == PRECISION_REAL32 .or. precision == PRECISION_MIXED) then
            text = "acosf(-1.0f)"
        else
            text = "acos(-1.0)"
        end if
    end function constant_pi

    function constant_e(backend, precision) result(text)
        integer, intent(in) :: backend
        integer, intent(in) :: precision
        character(:), allocatable :: text

        if (backend == BACKEND_FORTRAN) then
            if (precision == PRECISION_REAL32 .or. precision == PRECISION_MIXED) then
                text = "exp(1.0_real32)"
            else
                text = "exp(1.0_real64)"
            end if
        else if (backend == BACKEND_METAL) then
            text = "metal::exp(1.0f)"
        else if (precision == PRECISION_REAL32 .or. precision == PRECISION_MIXED) then
            text = "expf(1.0f)"
        else
            text = "exp(1.0)"
        end if
    end function constant_e

    function function_name(name, backend, precision) result(text)
        character(*), intent(in) :: name
        integer, intent(in) :: backend
        integer, intent(in) :: precision
        character(:), allocatable :: text

        if (backend == BACKEND_FORTRAN) then
            text = fortran_function_spelling(name)
        else if (backend == BACKEND_WARP) then
            text = "wp."//warp_function_spelling(name)
            return
        else if (backend == BACKEND_TORCH) then
            text = "torch."//torch_function_spelling(name)
            return
        else if (python_family(backend)) then
            text = python_module(backend)//"."//python_function_spelling(name)
            return
        else if (backend == BACKEND_METAL) then
            ! Metal overloads on float, so no suffix selects the precision; the
            ! canonical extrema spellings are lowercase in namespace metal.
            select case (name)
            case ("min", "Min")
                text = "metal::min"
            case ("max", "Max")
                text = "metal::max"
            case default
                text = "metal::"//name
            end select
            return
        else
            text = name
        end if
        if (backend == BACKEND_CUDA) then
            if (name == "abs") text = "fabs"
            if (name == "gamma") text = "tgamma"
            if (name == "min" .or. name == "Min") text = "fmin"
            if (name == "max" .or. name == "Max") text = "fmax"
            if (precision == PRECISION_REAL32 .or. precision == PRECISION_MIXED) then
                select case (name)
                case ("sin", "cos", "tan", "asin", "acos", "atan", "sinh", &
                        "cosh", "tanh", "asinh", "acosh", "atanh", "exp", &
                        "log", "sqrt", "erf", "erfc")
                    text = text//"f"
                case ("atan2")
                    text = "atan2f"
                case ("abs")
                    text = "fabsf"
                case ("gamma")
                    text = "tgammaf"
                case ("min", "Min", "max", "Max")
                    text = text//"f"
                end select
            end if
        end if
    end function function_name

    !> NumPy spelling of the canonical functions the Python and JAX backends
    !> emit; `jax.numpy` uses the same names. An empty result means the
    !> function has no NumPy ufunc and is refused.
    pure function python_function_spelling(name) result(text)
        character(*), intent(in) :: name
        character(:), allocatable :: text

        select case (name)
        case ("sin", "cos", "tan", "sinh", "cosh", "tanh", "exp", "log", &
                "log10", "sqrt", "abs")
            text = name
        case ("asin", "acos", "atan", "atan2", "asinh", "acosh", "atanh")
            text = "arc"//name(2:)
        case ("max", "Max"); text = "maximum"
        case ("min", "Min"); text = "minimum"
        case default; text = ""
        end select
    end function python_function_spelling

    !> Warp builtin of a canonical function, checked against Warp 1.20. Warp
    !> has no inverse hyperbolic or gamma function: those are refused.
    pure function warp_function_spelling(name) result(text)
        character(*), intent(in) :: name
        character(:), allocatable :: text

        select case (name)
        case ("sin", "cos", "tan", "asin", "acos", "atan", "atan2", "sinh", &
                "cosh", "tanh", "exp", "log", "log10", "sqrt", "abs", "erf", "erfc")
            text = name
        case ("max", "Max"); text = "max"
        case ("min", "Min"); text = "min"
        case default; text = ""
        end select
    end function warp_function_spelling

    !> PyTorch spelling of a canonical function: the NumPy names, which torch
    !> aliases, plus erf and erfc. Gamma stays refused.
    pure function torch_function_spelling(name) result(text)
        character(*), intent(in) :: name
        character(:), allocatable :: text

        select case (name)
        case ("erf", "erfc"); text = name
        case default; text = python_function_spelling(name)
        end select
    end function torch_function_spelling

    logical function supported_function(name, backend)
        character(*), intent(in) :: name
        integer, intent(in) :: backend

        supported_function = .false.
        if (backend == BACKEND_FORTRAN) then
            supported_function = fortran_function_supported(name)
            return
        end if
        if (backend == BACKEND_WARP) then
            supported_function = len(warp_function_spelling(name)) > 0 .or. &
                select_function(name)
            return
        end if
        if (backend == BACKEND_TORCH) then
            supported_function = len(torch_function_spelling(name)) > 0 .or. &
                select_function(name)
            return
        end if
        if (python_family(backend)) then
            supported_function = len(python_function_spelling(name)) > 0 .or. &
                select_function(name)
            return
        end if
        if (backend == BACKEND_METAL) then
            ! Verified against the installed Metal toolchain. Metal declares no
            ! erf, erfc, tgamma, lgamma, Bessel or elliptic function, so those
            ! stay refused instead of being mapped to an unverified spelling.
            select case (name)
            case ("sin", "cos", "tan", "asin", "acos", "atan", "atan2", &
                    "sinh", "cosh", "tanh", "asinh", "acosh", "atanh", &
                    "exp", "log", "log10", "sqrt", "abs")
                supported_function = .true.
            case ("min", "max", "Min", "Max")
                supported_function = .true.
            end select
            return
        end if
        select case (name)
        case ("sin", "cos", "tan", "asin", "acos", "atan", "atan2", &
                "sinh", "cosh", "tanh", "asinh", "acosh", "atanh", "exp", &
                "log", "sqrt", "abs", "erf", "erfc", "min", "max", "Min", "Max")
            supported_function = .true.
        case ("select_lt", "select_le", "select_eq", "select_ne")
            supported_function = .true.
        case ("gamma")
            supported_function = backend == BACKEND_FORTRAN .or. &
                backend == BACKEND_CUDA
        end select
    end function supported_function

    logical function function_arity_ok(name, n)
        character(*), intent(in) :: name
        integer, intent(in) :: n

        function_arity_ok = fortran_function_arity_ok(name, n)
    end function function_arity_ok

    pure logical function integer_order_function(name) result(ok)
        character(*), intent(in) :: name

        ok = name == "besselj" .or. name == "bessely" .or. &
            name == "besseli" .or. name == "besselk" .or. &
            name == "elliptic_k_log_a" .or. name == "elliptic_k_log_b"
    end function integer_order_function

    logical function has_special_function(ir) result(found)
        type(kernel_ir_t), intent(in) :: ir
        integer :: k

        found = .false.
        do k = 1, ir%n_nodes
            if (ir%nodes(k)%operation /= IR_FUNCTION) cycle
            if (fortran_function_uses_special(chars(ir%nodes(k)%name))) then
                found = .true.
                return
            end if
        end do
    end function has_special_function

    function integer_order_text(ir, index) result(text)
        type(kernel_ir_t), intent(in) :: ir
        integer, intent(in) :: index
        character(:), allocatable :: text
        character(64) :: buffer
        integer :: value

        value = nint(ir%nodes(index)%value)
        write (buffer, "(i0)") value
        text = trim(buffer)
    end function integer_order_text

    logical function supported_constant(name, backend)
        character(*), intent(in) :: name
        integer, intent(in) :: backend

        supported_constant = name == "pi" .or. name == "e"
        if (python_family(backend) .and. backend /= BACKEND_WARP .and. &
            backend /= BACKEND_TORCH) &
            supported_constant = supported_constant .or. name == "i"
    end function supported_constant

    logical function is_argument(name, args)
        character(*), intent(in) :: name
        type(str_t), intent(in) :: args(:)
        integer :: k

        is_argument = .false.
        do k = 1, size(args)
            if (chars(args(k)) == name) then
                is_argument = .true.
                return
            end if
        end do
    end function is_argument

    logical function is_compound(operation)
        integer, intent(in) :: operation

        is_compound = operation == IR_ADD .or. operation == IR_MUL .or. &
            operation == IR_POW .or. operation == IR_FUNCTION .or. &
            (operation >= IR_SUB .and. operation <= IR_DIV)
    end function is_compound

    integer function count_compounds(ir, skip_nodes)
        type(kernel_ir_t), intent(in) :: ir
        logical, intent(in), optional :: skip_nodes(:)
        integer :: k

        count_compounds = 0
        do k = 1, ir%n_nodes
            if (is_compound(ir%nodes(k)%operation)) count_compounds = &
                count_compounds + 1
            if (present(skip_nodes)) then
                if (skip_nodes(k) .and. is_compound(ir%nodes(k)%operation)) then
                    count_compounds = count_compounds - 1
                end if
            end if
        end do
    end function count_compounds

    !> Header that declares the math and address-space vocabulary of a
    !> C-family backend.
    pure function c_family_header(backend) result(text)
        integer, intent(in) :: backend
        character(:), allocatable :: text

        if (backend == BACKEND_METAL) then
            text = "metal_stdlib"
        else
            text = "math.h"
        end if
    end function c_family_header

    !> Decoration of the emitted leaf. Metal infers device residency from the
    !> translation unit, so it takes no CUDA storage specifier or linkage.
    pure function c_family_decoration(backend) result(text)
        integer, intent(in) :: backend
        character(:), allocatable :: text

        if (backend == BACKEND_METAL) then
            text = "inline"
        else
            text = 'extern "C" __device__ __forceinline__'
        end if
    end function c_family_decoration

    subroutine append_arguments(b, spec, backend)
        type(strbuf_t), intent(inout) :: b
        type(kernel_emit_spec_t), intent(in) :: spec
        integer, intent(in) :: backend
        character(:), allocatable :: input_type, output_type
        logical :: c_family
        integer :: k

        c_family = backend == BACKEND_CUDA .or. backend == BACKEND_METAL
        if (backend == BACKEND_METAL) then
            input_type = "const float "
            output_type = "thread float* "
        else if (c_family) then
            if (spec%precision == PRECISION_REAL32 .or. &
                spec%precision == PRECISION_MIXED) then
                input_type = "const float "
            else
                input_type = "const double "
            end if
            if (spec%precision == PRECISION_MIXED) then
                output_type = "double* "
            else if (spec%precision == PRECISION_REAL32) then
                output_type = "float* "
            else
                output_type = "double* "
            end if
        else
            if (spec%precision == PRECISION_REAL32 .or. &
                spec%precision == PRECISION_MIXED) then
                input_type = "real(real32) "
            else
                input_type = "real(real64) "
            end if
            if (spec%precision == PRECISION_MIXED) then
                output_type = "real(real64) "
            else if (spec%precision == PRECISION_REAL32) then
                output_type = "real(real32) "
            else
                output_type = "real(real64) "
            end if
        end if

        do k = 1, size(spec%args)
            if (k > 1) call b%append(", ")
            if (c_family) then
                if (allocated(spec%arg_types)) then
                    call b%append("const "//scalar_spelling(spec%arg_types(k), backend)//" ")
                else
                    call b%append(input_type)
                end if
            end if
            call b%append(chars(spec%args(k)))
        end do
        do k = 1, size(spec%outputs)
            if (size(spec%args) > 0 .or. k > 1) call b%append(", ")
            if (c_family) then
                if (allocated(spec%output_types)) then
                    if (backend == BACKEND_METAL) call b%append("thread ")
                    call b%append(scalar_spelling(spec%output_types(k), backend)//"* ")
                else
                    call b%append(output_type)
                end if
            end if
            call b%append(chars(spec%outputs(k)))
        end do
    end subroutine append_arguments

    subroutine append_declaration(b, declaration, names)
        type(strbuf_t), intent(inout) :: b
        character(*), intent(in) :: declaration
        type(str_t), intent(in) :: names(:)
        integer :: k

        call b%append("    ")
        call b%append(declaration)
        call b%append(" :: ")
        do k = 1, size(names)
            if (k > 1) call b%append(", ")
            call b%append(chars(names(k)))
        end do
        call b%newline()
    end subroutine append_declaration

    subroutine append_temporary_declaration(b, temps, ir, skip_nodes, precision)
        type(strbuf_t), intent(inout) :: b
        type(str_t), intent(in) :: temps(:)
        type(kernel_ir_t), intent(in) :: ir
        logical, intent(in), optional :: skip_nodes(:)
        integer, intent(in) :: precision
        integer :: k
        logical :: first

        if (kernel_ir_is_typed(ir)) then
            do k = 1, ir%n_nodes
                if (.not. is_compound(ir%nodes(k)%operation)) cycle
                call b%append("    "// &
                    scalar_spelling(ir%nodes(k)%scalar_type, BACKEND_FORTRAN)// &
                    " :: "//chars(temps(k)))
                call b%newline()
            end do
            return
        end if
        if (precision == PRECISION_REAL32 .or. precision == PRECISION_MIXED) then
            call b%append("    real(real32) :: ")
        else
            call b%append("    real(real64) :: ")
        end if
        first = .true.
        do k = 1, ir%n_nodes
            if (.not. is_compound(ir%nodes(k)%operation)) cycle
            if (present(skip_nodes)) then
                if (skip_nodes(k)) cycle
            end if
            if (.not. first) call b%append(", ")
            call b%append(chars(temps(k)))
            first = .false.
        end do
        call b%newline()
    end subroutine append_temporary_declaration

    subroutine append_provenance(b, spec, comment)
        type(strbuf_t), intent(inout) :: b
        type(kernel_emit_spec_t), intent(in) :: spec
        character(*), intent(in) :: comment

        call b%append(comment//" Generator: ")
        call b%append(chars(spec%generator))
        call b%newline()
        if (len(chars(spec%generator_revision)) > 0) then
            call b%append(comment//" Generator revision: ")
            call b%append(chars(spec%generator_revision))
            call b%newline()
        end if
        call b%append(comment//" Regenerate with: ")
        if (len(chars(spec%regenerate_command)) > 0) then
            call b%append(chars(spec%regenerate_command))
        else
            call b%append("fo run ")
            call b%append(chars(spec%generator))
        end if
        call b%newline()
        call b%newline()
    end subroutine append_provenance

    function backend_name(backend) result(name)
        integer, intent(in) :: backend
        character(:), allocatable :: name

        if (backend == BACKEND_CUDA) then
            name = "CUDA"
        else if (backend == BACKEND_METAL) then
            name = "Metal"
        else if (backend == BACKEND_PYTHON) then
            name = "Python"
        else if (backend == BACKEND_JAX) then
            name = "JAX"
        else if (backend == BACKEND_WARP) then
            name = "Warp"
        else if (backend == BACKEND_TORCH) then
            name = "PyTorch"
        else
            name = "Fortran"
        end if
    end function backend_name


    subroutine validate_scalar_spec(ir, spec, backend, ok, message)
        type(kernel_ir_t), intent(in) :: ir
        type(kernel_emit_spec_t), intent(in) :: spec
        integer, intent(in) :: backend
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        integer :: i, j

        ok = .false.
        message = "kernel emitter: scalar types require an explicitly typed graph"
        if (.not. kernel_ir_is_typed(ir)) then
            if (allocated(spec%arg_types) .or. allocated(spec%output_types)) return
            ok = .true.
            message = ""
            return
        end if
        message = "kernel emitter: typed graphs require a Fortran, CUDA or Metal scalar backend"
        if (backend /= BACKEND_CUDA .and. backend /= BACKEND_METAL .and. &
            backend /= BACKEND_FORTRAN) return
        message = "kernel emitter: Metal has no native real64 scalar type"
        if (backend == BACKEND_METAL) then
            if (any(ir%nodes%scalar_type == TYPE_REAL64)) return
            if (allocated(spec%arg_types)) then
                if (any(spec%arg_types == TYPE_REAL64)) return
            end if
            if (allocated(spec%output_types)) then
                if (any(spec%output_types == TYPE_REAL64)) return
            end if
        end if
        message = "kernel emitter: typed unsigned Fortran scalars are not supported"
        if (backend == BACKEND_FORTRAN) then
            if (any(ir%nodes%scalar_type == TYPE_UINT32) .or. &
                any(ir%nodes%scalar_type == TYPE_UINT64)) return
            if (allocated(spec%arg_types)) then
                if (any(spec%arg_types == TYPE_UINT32) .or. &
                    any(spec%arg_types == TYPE_UINT64)) return
            end if
        end if
        if (backend == BACKEND_FORTRAN) then
            message = "kernel emitter: typed Fortran identifier shadows an intrinsic or kind name"
            if (typed_fortran_reserved(chars(spec%name))) return
            if (allocated(spec%args)) then
                do i = 1, size(spec%args)
                    if (typed_fortran_reserved(chars(spec%args(i)))) return
                end do
            end if
            if (allocated(spec%outputs)) then
                do i = 1, size(spec%outputs)
                    if (typed_fortran_reserved(chars(spec%outputs(i)))) return
                end do
            end if
        end if
        message = "kernel emitter: typed graphs require strict emission policy"
        if (spec%policy%fold_exact_constants .or. spec%policy%shape_fma .or. &
            spec%policy%eliminate_constant_divisions .or. &
            spec%policy%small_power_limit /= 0) return
        message = "kernel emitter: typed graph requires argument and output types"
        if (.not. allocated(spec%arg_types) .or. &
            .not. allocated(spec%output_types)) return
        if (.not. allocated(spec%args) .or. .not. allocated(spec%outputs)) return
        message = "kernel emitter: scalar type array size mismatch"
        if (size(spec%arg_types) /= size(spec%args)) return
        if (size(spec%output_types) /= size(spec%outputs)) return
        if (size(spec%output_types) /= size(ir%outputs)) return
        message = "kernel emitter: invalid argument scalar type"
        if (any(spec%arg_types < TYPE_REAL32) .or. &
            any(spec%arg_types > TYPE_REAL64)) return
        message = "kernel emitter: output scalar type does not match root"
        do i = 1, size(ir%outputs)
            if (spec%output_types(i) /= ir%nodes(ir%outputs(i))%scalar_type) return
        end do
        message = "kernel emitter: symbol scalar type does not match argument"
        do i = 1, ir%n_nodes
            if (ir%nodes(i)%operation /= IR_SYMBOL) cycle
            do j = 1, size(spec%args)
                if (chars(ir%nodes(i)%name) /= chars(spec%args(j))) cycle
                if (ir%nodes(i)%scalar_type /= spec%arg_types(j)) return
            end do
        end do
        ok = .true.
        message = ""
    end subroutine validate_scalar_spec

    logical function typed_fortran_reserved(name) result(reserved)
        character(*), intent(in) :: name
        reserved = same_fortran_name(name, "real") .or. &
            same_fortran_name(name, "merge") .or. &
            same_fortran_name(name, "real32") .or. &
            same_fortran_name(name, "real64")
    end function typed_fortran_reserved

    function scalar_spelling(scalar_type, backend) result(text)
        integer, intent(in) :: scalar_type, backend
        character(:), allocatable :: text
        if (backend == BACKEND_FORTRAN) then
            select case (scalar_type)
            case (TYPE_REAL32); text = "real(real32)"
            case (TYPE_REAL64); text = "real(real64)"
            case (TYPE_BOOL); text = "logical"
            end select
            return
        end if
        select case (scalar_type)
        case (TYPE_REAL64)
            text = "double"
        case (TYPE_REAL32)
            text = "float"
        case (TYPE_UINT32)
            text = "unsigned int"
        case (TYPE_UINT64)
            text = "unsigned long long"
            if (backend == BACKEND_METAL) text = "ulong"
        case (TYPE_BOOL)
            text = "bool"
        end select
    end function scalar_spelling

    function typed_literal(node, backend) result(text)
        type(kernel_ir_node_t), intent(in) :: node
        integer, intent(in) :: backend
        character(:), allocatable :: text
        character(16) :: digits

        select case (node%scalar_type)
        case (TYPE_REAL32)
            text = literal_text(node%value, backend, PRECISION_REAL32)
        case (TYPE_REAL64)
            text = literal_text(node%value, backend, PRECISION_REAL64)
        case (TYPE_UINT32)
            write(digits, '(z8.8)') node%uint_lo
            text = "0x"//digits(:8)//"u"
        case (TYPE_UINT64)
            write(digits, '(z8.8,z8.8)') node%uint_hi, node%uint_lo
            text = "0x"//digits//"ull"
        case (TYPE_BOOL)
            text = "false"
            if (node%bool_value) text = "true"
            if (backend == BACKEND_FORTRAN) text = "."//text//"."
        end select
    end function typed_literal

    function typed_expression(ir, index, temps, backend, precision) result(text)
        type(kernel_ir_t), intent(in) :: ir
        integer, intent(in) :: index, backend, precision
        type(str_t), intent(in) :: temps(:)
        character(:), allocatable :: text, a, b, c, op, target_type
        integer :: first, operation, scalar_type

        first = ir%nodes(index)%first_operand
        operation = ir%nodes(index)%operation
        scalar_type = ir%nodes(index)%scalar_type
        a = operand_reference(ir, ir%operands(first), temps, backend, precision)
        if (ir%nodes(index)%n_operands >= 2) &
            b = operand_reference(ir, ir%operands(first + 1), temps, backend, precision)
        select case (operation)
        case (IR_SELECT)
            c = operand_reference(ir, ir%operands(first + 2), temps, backend, precision)
            text = "("//a//" ? "//b//" : "//c//")"
            if (backend == BACKEND_FORTRAN) text = "merge("//b//", "//c//", "//a//")"
        case (IR_CAST)
            target_type = scalar_spelling(scalar_type, backend)
            text = "static_cast<"//target_type//">("//a//")"
            if (backend == BACKEND_FORTRAN) then
                target_type = "real32"
                if (scalar_type == TYPE_REAL64) target_type = "real64"
                text = "real("//a//", "//target_type//")"
            end if
        case (IR_MULHI)
            if (backend == BACKEND_METAL) then
                text = "metal::mulhi("//a//", "//b//")"
            else if (scalar_type == TYPE_UINT32) then
                text = "__umulhi("//a//", "//b//")"
            else
                text = "__umul64hi("//a//", "//b//")"
            end if
        case (IR_NOT)
            text = "(!"//a//")"
            if (backend == BACKEND_FORTRAN) text = "(.not. "//a//")"
        case (IR_SHL, IR_SHR)
            op = " << "
            if (operation == IR_SHR) op = " >> "
            text = "("//a//op//chars(str(ir%nodes(index)%shift))//")"
        case default
            select case (operation)
            case (IR_SUB); op = " - "
            case (IR_BITAND); op = " & "
            case (IR_BITOR); op = " | "
            case (IR_LT); op = " < "
            case (IR_LE); op = " <= "
            case (IR_EQ); op = " == "
            case (IR_NE); op = " != "
            case (IR_GE); op = " >= "
            case (IR_GT); op = " > "
            case (IR_AND); op = " && "
            case (IR_OR); op = " || "
            case (IR_DIV); op = " / "
            end select
            if (backend == BACKEND_FORTRAN) then
                select case (operation)
                case (IR_NE); op = " /= "
                case (IR_AND); op = " .and. "
                case (IR_OR); op = " .or. "
                end select
                if (ir%nodes(ir%operands(first))%scalar_type == TYPE_BOOL) then
                    if (operation == IR_EQ) op = " .eqv. "
                    if (operation == IR_NE) op = " .neqv. "
                end if
            end if
            text = "("//a//op//b//")"
        end select
    end function typed_expression

end module fortgen_kernel_emit

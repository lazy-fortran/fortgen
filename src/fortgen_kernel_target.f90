module fortgen_kernel_target
    !! Stable target identities shared by the kernel emitters.
    !!
    !! The integer values are stable: a new target gets a new value, and
    !! existing values are never renumbered.
    implicit none
    private

    public :: TARGET_DEFAULT, TARGET_FORTRAN_CPU
    public :: TARGET_FORTRAN_OPENMP_TARGET, TARGET_FORTRAN_OPENACC
    public :: TARGET_FORTRAN_OPENMP_TARGET_AND_OPENACC, TARGET_CUDA
    public :: TARGET_METAL, TARGET_FORTRAN_OPENMP_SIMD
    public :: target_directives, target_is_valid, target_name, target_from_name

    !> Preserve the pre-descriptor API: its legacy logical flags decide the
    !> decorations. For the IR emitter, this means an undecorated CPU leaf.
    integer, parameter :: TARGET_DEFAULT = -1
    !> Host Fortran with no device directive.
    integer, parameter :: TARGET_FORTRAN_CPU = 0
    !> Fortran leaf callable from an OpenMP target region.
    integer, parameter :: TARGET_FORTRAN_OPENMP_TARGET = 1
    !> Fortran leaf callable from an OpenACC device routine.
    integer, parameter :: TARGET_FORTRAN_OPENACC = 2
    !> Compatibility spelling for the historical dual-annotated leaf.
    integer, parameter :: TARGET_FORTRAN_OPENMP_TARGET_AND_OPENACC = 3
    !> CUDA device leaf; decoration is emitted by the CUDA backend itself.
    integer, parameter :: TARGET_CUDA = 4
    !> Metal device leaf in Metal Shading Language; decoration is emitted by
    !> the Metal backend itself. Metal has no binary64 type, so this target
    !> carries real32 leaves only.
    integer, parameter :: TARGET_METAL = 5
    !> Host Fortran leaf with `!$omp declare simd`, which a vectorised loop
    !> calls for several points at once.
    integer, parameter :: TARGET_FORTRAN_OPENMP_SIMD = 6

contains

    pure function target_is_valid(target) result(valid)
        integer, intent(in) :: target
        logical :: valid

        select case (target)
        case (TARGET_DEFAULT, TARGET_FORTRAN_CPU, &
                TARGET_FORTRAN_OPENMP_TARGET, TARGET_FORTRAN_OPENACC, &
                TARGET_FORTRAN_OPENMP_TARGET_AND_OPENACC, TARGET_CUDA, &
                TARGET_METAL, TARGET_FORTRAN_OPENMP_SIMD)
            valid = .true.
        case default
            valid = .false.
        end select
    end function target_is_valid

    pure function target_name(target) result(name)
        integer, intent(in) :: target
        character(:), allocatable :: name

        select case (target)
        case (TARGET_DEFAULT)
            name = "default"
        case (TARGET_FORTRAN_CPU)
            name = "fortran_cpu"
        case (TARGET_FORTRAN_OPENMP_TARGET)
            name = "fortran_openmp_target"
        case (TARGET_FORTRAN_OPENACC)
            name = "fortran_openacc"
        case (TARGET_FORTRAN_OPENMP_TARGET_AND_OPENACC)
            name = "fortran_openmp_target+fortran_openacc"
        case (TARGET_CUDA)
            name = "cuda"
        case (TARGET_METAL)
            name = "metal"
        case (TARGET_FORTRAN_OPENMP_SIMD)
            name = "fortran_openmp_simd"
        case default
            name = "invalid"
        end select
    end function target_name

    !> Resolve target selection into source directives. TARGET_DEFAULT uses the
    !> legacy flags so committed consumers remain byte-identical; explicit
    !> targets override those flags completely.
    pure subroutine target_directives(target, legacy_openmp, legacy_openacc, &
            emit_openmp, emit_openacc)
        integer, intent(in) :: target
        logical, intent(in) :: legacy_openmp, legacy_openacc
        logical, intent(out) :: emit_openmp, emit_openacc

        emit_openmp = .false.
        emit_openacc = .false.
        select case (target)
        case (TARGET_DEFAULT)
            emit_openmp = legacy_openmp
            emit_openacc = legacy_openacc
        case (TARGET_FORTRAN_OPENMP_TARGET)
            emit_openmp = .true.
        case (TARGET_FORTRAN_OPENACC)
            emit_openacc = .true.
        case (TARGET_FORTRAN_OPENMP_TARGET_AND_OPENACC)
            emit_openmp = .true.
            emit_openacc = .true.
        case (TARGET_FORTRAN_CPU, TARGET_CUDA, TARGET_METAL, &
                TARGET_FORTRAN_OPENMP_SIMD)
            continue
        end select
    end subroutine target_directives

    pure integer function target_from_name(name) result(target)
        character(*), intent(in) :: name
        select case (trim(name))
        case ("default"); target = TARGET_DEFAULT
        case ("fortran_cpu"); target = TARGET_FORTRAN_CPU
        case ("fortran_openmp_target"); target = TARGET_FORTRAN_OPENMP_TARGET
        case ("fortran_openacc"); target = TARGET_FORTRAN_OPENACC
        case ("fortran_openmp_target+fortran_openacc")
            target = TARGET_FORTRAN_OPENMP_TARGET_AND_OPENACC
        case ("cuda"); target = TARGET_CUDA
        case ("metal"); target = TARGET_METAL
        case ("fortran_openmp_simd"); target = TARGET_FORTRAN_OPENMP_SIMD
        case default; target = -999
        end select
    end function target_from_name

end module fortgen_kernel_target

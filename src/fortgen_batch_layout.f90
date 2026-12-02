module fortgen_batch_layout
    !! Batch layout of a kernel. Each varying argument and each output is one
    !! column of a group array with one row per point, `group(n, width)`, or
    !! all of a rank-one group `group(n)`. Arguments in no group are uniform:
    !! one scalar for the whole batch.
    use fortgen_string, only: str_t, chars
    use fortgen_names, only: valid_fortran_name, same_fortran_name
    implicit none
    private

    public :: batch_layout_t, GROUP_INPUT, GROUP_OUTPUT
    public :: layout_is_batch, validate_batch_layout, group_column_text

    integer, parameter :: GROUP_INPUT = 1
    integer, parameter :: GROUP_OUTPUT = 2

    type :: batch_layout_t
        type(str_t), allocatable :: names(:)
        integer, allocatable :: roles(:)
        !> Number of columns; 0 declares a rank-one group of one column.
        integer, allocatable :: widths(:)
        !> Group and 1-based column of each argument; group 0 is uniform.
        integer, allocatable :: arg_group(:), arg_column(:)
        integer, allocatable :: output_group(:), output_column(:)
    end type batch_layout_t

contains

    pure logical function layout_is_batch(layout)
        type(batch_layout_t), intent(in) :: layout

        layout_is_batch = .false.
        if (allocated(layout%names)) layout_is_batch = size(layout%names) > 0
    end function layout_is_batch

    !> Column `column` of group `g` at the row named `row`, in Fortran array
    !> syntax: `name(row, column)`, or `name(row)` for a rank-one group.
    function group_column_text(layout, g, column, row) result(text)
        type(batch_layout_t), intent(in) :: layout
        integer, intent(in) :: g, column
        character(*), intent(in) :: row
        character(:), allocatable :: text
        character(len=16) :: buffer

        if (layout%widths(g) == 0) then
            text = chars(layout%names(g))//"("//row//")"
        else
            write(buffer, "(i0)") column
            text = chars(layout%names(g))//"("//row//", "//trim(buffer)//")"
        end if
    end function group_column_text

    !> A layout is valid when its groups have distinct valid names that are
    !> not uniform-argument or reserved names, every argument is uniform or
    !> one column of an input group, and every output fills exactly one
    !> column of an output group, all columns of which are filled.
    subroutine validate_batch_layout(layout, args, outputs, reserved, ok, message)
        type(batch_layout_t), intent(in) :: layout
        type(str_t), intent(in) :: args(:), outputs(:)
        character(*), intent(in) :: reserved(:)
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        integer :: g, k, j, n_groups, width
        integer, allocatable :: filled(:, :)
        character(:), allocatable :: name

        ok = .false.
        message = ""
        if (.not. layout_is_batch(layout)) then
            message = "batch layout: no groups"
            return
        end if
        n_groups = size(layout%names)
        if (.not. allocated(layout%roles) .or. .not. allocated(layout%widths) .or. &
            .not. allocated(layout%arg_group) .or. .not. allocated(layout%arg_column) .or. &
            .not. allocated(layout%output_group) .or. &
            .not. allocated(layout%output_column)) then
            message = "batch layout: storage is not allocated"
            return
        end if
        if (size(layout%roles) /= n_groups .or. size(layout%widths) /= n_groups .or. &
            size(layout%arg_group) /= size(args) .or. &
            size(layout%arg_column) /= size(args) .or. &
            size(layout%output_group) /= size(outputs) .or. &
            size(layout%output_column) /= size(outputs)) then
            message = "batch layout: sizes do not match the kernel"
            return
        end if
        do g = 1, n_groups
            name = chars(layout%names(g))
            if (.not. valid_fortran_name(name)) then
                message = "batch layout: invalid group name "//name
                return
            end if
            if (layout%roles(g) /= GROUP_INPUT .and. layout%roles(g) /= GROUP_OUTPUT) then
                message = "batch layout: invalid role of group "//name
                return
            end if
            if (layout%widths(g) < 0) then
                message = "batch layout: negative width of group "//name
                return
            end if
            do j = 1, g - 1
                if (same_fortran_name(name, chars(layout%names(j)))) then
                    message = "batch layout: duplicate group "//name
                    return
                end if
            end do
            do j = 1, size(reserved)
                if (same_fortran_name(name, trim(reserved(j)))) then
                    message = "batch layout: group name is reserved: "//name
                    return
                end if
            end do
            ! A group shares the batch signature with the uniform arguments
            ! only; varying arguments and outputs live in the column scope.
            do j = 1, size(args)
                if (layout%arg_group(j) /= 0) cycle
                if (same_fortran_name(name, chars(args(j)))) then
                    message = "batch layout: group name is a uniform argument: "//name
                    return
                end if
            end do
        end do

        allocate (filled(n_groups, max(1, maxval(layout%widths))), source=0)
        do k = 1, size(args)
            g = layout%arg_group(k)
            if (g == 0) cycle
            if (g < 0 .or. g > n_groups) then
                message = "batch layout: argument in no group: "//chars(args(k))
                return
            end if
            if (layout%roles(g) /= GROUP_INPUT) then
                message = "batch layout: argument in an output group: "//chars(args(k))
                return
            end if
            if (.not. column_ok(g, layout%arg_column(k))) then
                message = "batch layout: argument column out of range: "//chars(args(k))
                return
            end if
            if (filled(g, layout%arg_column(k)) > 0) then
                message = "batch layout: two arguments in one column: "//chars(args(k))
                return
            end if
            filled(g, layout%arg_column(k)) = 1
        end do
        do k = 1, size(outputs)
            g = layout%output_group(k)
            if (g < 1 .or. g > n_groups) then
                message = "batch layout: output in no group: "//chars(outputs(k))
                return
            end if
            if (layout%roles(g) /= GROUP_OUTPUT) then
                message = "batch layout: output in an input group: "//chars(outputs(k))
                return
            end if
            if (.not. column_ok(g, layout%output_column(k))) then
                message = "batch layout: output column out of range: "//chars(outputs(k))
                return
            end if
            if (filled(g, layout%output_column(k)) > 0) then
                message = "batch layout: two outputs in one column: "//chars(outputs(k))
                return
            end if
            filled(g, layout%output_column(k)) = 1
        end do
        do g = 1, n_groups
            ! Every column of an output is defined on return.
            if (layout%roles(g) /= GROUP_OUTPUT) cycle
            width = max(1, layout%widths(g))
            if (any(filled(g, 1:width) == 0)) then
                message = "batch layout: output group has an unfilled column: "// &
                    chars(layout%names(g))
                return
            end if
        end do
        ok = .true.

    contains

        pure logical function column_ok(group, column)
            integer, intent(in) :: group, column
            column_ok = column >= 1 .and. column <= max(1, layout%widths(group))
        end function column_ok
    end subroutine validate_batch_layout

end module fortgen_batch_layout

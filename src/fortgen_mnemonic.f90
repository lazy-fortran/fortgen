module fortgen_mnemonic
    !! Readable names for generated temporaries.
    !!
    !! A name spells the expression it holds: x*y is `x_y`, sin(x*y) is
    !! `sin_x_y`, cos(x*y) + 1 is `cos_x_y_p_one`, x**2 is `x_sq` and 1/r is
    !! `inv_r`. A name longer than MNEMONIC_LENGTH falls back to the word of
    !! its operation (`prod`, `total`, `power`, `sin_val`). A name_pool_t hands out each
    !! name once, comparing names without regard to case, and appends `_2`,
    !! `_3`, ... to a repeated one; reserved identifiers are never handed out.
    use, intrinsic :: iso_fortran_env, only: real64, int64
    use fortgen_string, only: str_t, str, chars
    implicit none
    private

    public :: name_pool_t, MNEMONIC_LENGTH
    public :: mnemonic_token, mnemonic_number, mnemonic_join
    public :: mnemonic_product, mnemonic_sum, mnemonic_power, mnemonic_call
    public :: mnemonic_binary, mnemonic_choice, mnemonic_reserved_words

    integer, parameter :: dp = real64
    integer, parameter :: MNEMONIC_LENGTH = 24

    type :: name_pool_t
        private
        type(str_t), allocatable :: keys(:)
        integer, allocatable :: next(:)
        integer :: used = 0
    contains
        procedure :: reserve => pool_reserve
        procedure :: claim => pool_claim
        procedure :: taken => pool_taken
    end type name_pool_t

contains

    !> Identifiers of Fortran, C, CUDA, Metal and Python that a temporary
    !> never takes, whichever backend emits it, so that one kernel gets the
    !> same names in every language.
    subroutine mnemonic_reserved_words(pool)
        type(name_pool_t), intent(inout) :: pool
        character(*), parameter :: words = &
            ' abs acos acosh and and_eq as asin asinh asm assert async atan atan2 atanh auto await'// &
            ' bitand bitor blockdim blockidx bool break case catch cbrt ceil char'// &
            ' class compl const constant continue cos cosh def default del delete'// &
            ' device do double dp e elif else enum epsilon erf erfc except exp'// &
            ' expm1 extern false finally float floor fma fmax fmin for from function'// &
            ' gamma global goto half huge i if import in inf inline int is'// &
            ' iso_fortran_env jax jnp kernel lambda lax log log10 log1p log_gamma long max'// &
            ' match merge metal min mod nan new none nonlocal not numpy or pass pi pow'// &
            ' private product public raise real real32 real64 register restrict'// &
            ' return short sign signed sin sinh sizeof sqrt static struct sum'// &
            ' switch tan tanh this thread threadidx tiny true try type uint'// &
            ' ulong union unsigned using void volatile where while with xor yield'// &
            ' '
        integer :: start, stop

        start = 2
        do while (start < len(words))
            stop = index(words(start:), ' ') + start - 2
            call pool%reserve(words(start:stop))
            start = stop + 2
        end do
    end subroutine mnemonic_reserved_words

    subroutine pool_reserve(self, name)
        class(name_pool_t), intent(inout) :: self
        character(*), intent(in) :: name
        integer :: slot

        if (len(name) == 0) return
        slot = find_slot(self, lower(name))
        if (self%next(slot) == 0) call insert(self, slot, lower(name))
    end subroutine pool_reserve

    logical function pool_taken(self, name) result(taken)
        class(name_pool_t), intent(inout) :: self
        character(*), intent(in) :: name

        taken = self%next(find_slot(self, lower(name))) > 0
    end function pool_taken

    !> `stem` itself when free, otherwise the first free `stem_2`, `stem_3`,
    !> ... The pool remembers the last suffix of every stem, so n claims of one
    !> stem cost O(n), not O(n**2).
    function pool_claim(self, stem) result(name)
        class(name_pool_t), intent(inout) :: self
        character(*), intent(in) :: stem
        character(:), allocatable :: name
        character(:), allocatable :: key
        integer :: slot, suffix, candidate

        key = lower(stem)
        slot = find_slot(self, key)
        if (self%next(slot) == 0) then
            call insert(self, slot, key)
            name = stem
            return
        end if
        suffix = self%next(slot)
        do
            suffix = suffix + 1
            name = stem//'_'//itoa(suffix)
            candidate = find_slot(self, lower(name))
            if (self%next(candidate) == 0) exit
        end do
        call insert(self, candidate, lower(name))
        self%next(find_slot(self, key)) = suffix
    end function pool_claim

    !> Fragment of an identifier for an atom: letters, digits and single
    !> underscores, starting with a letter. `f%vpar` becomes `f_vpar` and
    !> `q(2)` becomes `q_2`.
    pure function mnemonic_token(text) result(token)
        character(*), intent(in) :: text
        character(:), allocatable :: token
        integer :: k
        character :: c

        token = ''
        do k = 1, len_trim(text)
            c = text(k:k)
            if (is_alnum(c)) then
                token = token//c
            else if (len(token) > 0) then
                if (token(len(token):) /= '_') token = token//'_'
            end if
        end do
        do while (len(token) > 0)
            if (token(len(token):) /= '_') exit
            token = token(:len(token) - 1)
        end do
        if (len(token) == 0) then
            token = 'v'
        else if (.not. is_letter(token(1:1))) then
            token = 'v'//token
        end if
    end function mnemonic_token

    !> Word for a number: `zero` to `ten`, `half`, `third`, `quarter`,
    !> otherwise `c12` or `c3_4` for a small rational and `c` for anything
    !> else. A negative number has `neg_` in front.
    pure function mnemonic_number(value) result(token)
        real(dp), intent(in) :: value
        character(:), allocatable :: token
        character(len=5), parameter :: words(0:10) = [character(len=5) :: &
            'zero', 'one', 'two', 'three', 'four', 'five', 'six', 'seven', &
            'eight', 'nine', 'ten']
        real(dp) :: magnitude
        integer :: q

        magnitude = abs(value)
        token = 'c'
        if (magnitude /= magnitude .or. magnitude > 1.0e6_dp) then
            continue
        else if (magnitude == aint(magnitude) .and. magnitude <= 10) then
            token = trim(words(nint(magnitude)))
        else if (magnitude == 0.5_dp) then
            token = 'half'
        else if (magnitude == 0.25_dp) then
            token = 'quarter'
        else if (magnitude == aint(magnitude)) then
            token = 'c'//itoa(nint(magnitude))
        else
            do q = 2, 12
                if (magnitude*q /= aint(magnitude*q)) cycle
                if (q == 3 .and. nint(magnitude*q) == 1) then
                    token = 'third'
                else
                    token = 'c'//itoa(nint(magnitude*q))//'_'//itoa(q)
                end if
                exit
            end do
        end if
        if (value < 0) token = 'neg_'//token
    end function mnemonic_number

    !> parts joined by `separator`, or `fallback` when that is longer than
    !> MNEMONIC_LENGTH.
    pure function mnemonic_join(parts, separator, fallback) result(name)
        type(str_t), intent(in) :: parts(:)
        character(*), intent(in) :: separator, fallback
        character(:), allocatable :: name
        integer :: k

        name = ''
        do k = 1, size(parts)
            if (k > 1) name = name//separator
            name = name//chars(parts(k))
            if (len(name) > MNEMONIC_LENGTH) exit
        end do
        if (len(name) > MNEMONIC_LENGTH .or. len(name) == 0) name = fallback
    end function mnemonic_join

    !> Factors joined by `_`; the signs of `neg_` factors combine in front,
    !> and numbers lead. 2*x*y is `two_x_y`, -x is `neg_x`.
    pure function mnemonic_product(factors) result(name)
        type(str_t), intent(in) :: factors(:)
        character(:), allocatable :: name
        type(str_t), allocatable :: numbers(:), others(:)
        character(:), allocatable :: factor
        logical :: negative
        integer :: k, j, run

        negative = .false.
        allocate (numbers(0), others(0))
        do k = 1, size(factors)
            factor = chars(factors(k))
            if (index(factor, 'neg_') == 1) then
                negative = .not. negative
                factor = factor(5:)
            end if
            if (factor == 'one') cycle
            if (is_number_word(factor)) then
                numbers = [numbers, str(factor)]
            else
                others = [others, str(factor)]
            end if
        end do
        ! x*x is x_sq and x*x*x is x_cube.
        k = 1
        do while (k <= size(others))
            run = 1
            do j = k + 1, size(others)
                if (chars(others(j)) /= chars(others(k))) exit
                run = run + 1
            end do
            if (run > 1) then
                others(k) = str(mnemonic_power(chars(others(k)), real(run, dp), .true.))
                others = [others(:k), others(k + run:)]
            end if
            k = k + 1
        end do
        others = [numbers, others]
        if (size(others) == 0) others = [str('one')]
        name = mnemonic_join(others, '_', 'prod')
        if (negative) then
            if (len(name) + 4 <= MNEMONIC_LENGTH) then
                name = 'neg_'//name
            else
                name = 'neg_prod'
            end if
        end if
    end function mnemonic_product

    !> Terms joined by `_p_`, a negated term by `_m_`: x + y is `x_p_y`,
    !> x - y is `x_m_y`; `total` when too long.
    pure function mnemonic_sum(terms) result(name)
        type(str_t), intent(in) :: terms(:)
        character(:), allocatable :: name
        character(:), allocatable :: term
        integer :: k

        name = ''
        do k = 1, size(terms)
            term = chars(terms(k))
            if (k == 1) then
                name = term
            else if (index(term, 'neg_') == 1) then
                name = name//'_m_'//term(5:)
            else
                name = name//'_p_'//term
            end if
            if (len(name) > MNEMONIC_LENGTH) exit
        end do
        if (len(name) > MNEMONIC_LENGTH .or. len(name) == 0) name = 'total'
    end function mnemonic_sum

    !> base**exponent for a literal exponent: `x_sq`, `x_cube`, `x_pow4`,
    !> `inv_x`, `inv_x_sq`, `sqrt_x`, `rsqrt_x`, `cbrt_x`; a symbolic or
    !> other exponent gives `x_pow_n`.
    pure function mnemonic_power(base, exponent, literal) result(name)
        character(*), intent(in) :: base
        real(dp), intent(in) :: exponent
        logical, intent(in) :: literal
        character(:), allocatable :: name
        character(:), allocatable :: power
        real(dp) :: magnitude

        name = ''
        if (literal) then
            magnitude = abs(exponent)
            if (exponent == 0.5_dp) then
                name = 'sqrt_'//base
            else if (exponent == -0.5_dp) then
                name = 'rsqrt_'//base
            else if (magnitude == aint(magnitude) .and. magnitude >= 1 .and. &
                magnitude <= 1.0e6_dp) then
                select case (nint(magnitude))
                case (1); power = ''
                case (2); power = '_sq'
                case (3); power = '_cube'
                case default; power = '_pow'//itoa(nint(magnitude))
                end select
                name = base//power
                if (exponent < 0) name = 'inv_'//name
            else if (3*exponent == 1) then
                name = 'cbrt_'//base
            end if
        end if
        if (len(name) == 0) name = base//'_pow_'//mnemonic_number(exponent)
        if (len(name) > MNEMONIC_LENGTH) then
            name = 'power'
            if (literal .and. exponent == -1) name = 'recip'
        end if
    end function mnemonic_power

    !> head(args) as `head_a_b`, or `head_val` when too long.
    pure function mnemonic_call(head, args) result(name)
        character(*), intent(in) :: head
        type(str_t), intent(in) :: args(:)
        character(:), allocatable :: name

        character(:), allocatable :: word

        word = lower(mnemonic_token(head))
        name = mnemonic_join([str(word), args], '_', word//'_val')
        if (len(name) > MNEMONIC_LENGTH) name = 'fn_val'
    end function mnemonic_call

    !> `left_word_right`, or `fallback` when too long.
    pure function mnemonic_binary(left, word, right, fallback) result(name)
        character(*), intent(in) :: left, word, right, fallback
        character(:), allocatable :: name

        name = left//'_'//word//'_'//right
        if (len(name) > MNEMONIC_LENGTH) name = fallback
    end function mnemonic_binary

    !> `chosen_if_condition` for a value selected by a condition, else
    !> `pick_chosen` or `pick`.
    pure function mnemonic_choice(chosen, condition) result(name)
        character(*), intent(in) :: chosen, condition
        character(:), allocatable :: name

        name = chosen//'_if_'//condition
        if (len(condition) == 0 .or. len(name) > MNEMONIC_LENGTH) name = 'pick_'//chosen
        if (len(name) > MNEMONIC_LENGTH) name = 'pick'
    end function mnemonic_choice

    integer function find_slot(self, key) result(slot)
        type(name_pool_t), intent(inout) :: self
        character(*), intent(in) :: key
        integer :: mask

        if (.not. allocated(self%keys)) call resize(self, 64)
        mask = size(self%keys) - 1
        slot = iand(hash(key), mask) + 1
        do
            if (self%next(slot) == 0) return
            if (chars(self%keys(slot)) == key) return
            slot = iand(slot, mask) + 1
        end do
    end function find_slot

    subroutine insert(self, slot, key)
        type(name_pool_t), intent(inout) :: self
        integer, intent(in) :: slot
        character(*), intent(in) :: key

        self%keys(slot) = str(key)
        self%next(slot) = 1
        self%used = self%used + 1
        if (2*self%used > size(self%keys)) call resize(self, 2*size(self%keys))
    end subroutine insert

    subroutine resize(self, capacity)
        type(name_pool_t), intent(inout) :: self
        integer, intent(in) :: capacity
        type(str_t), allocatable :: keys(:)
        integer, allocatable :: next(:)
        integer :: k, slot, mask

        if (allocated(self%keys)) then
            call move_alloc(self%keys, keys)
            call move_alloc(self%next, next)
        else
            allocate (keys(0), next(0))
        end if
        allocate (self%keys(capacity), self%next(capacity))
        self%next = 0
        mask = capacity - 1
        do k = 1, size(keys)
            if (next(k) == 0) cycle
            slot = iand(hash(chars(keys(k))), mask) + 1
            do while (self%next(slot) /= 0)
                slot = iand(slot, mask) + 1
            end do
            self%keys(slot) = keys(k)
            self%next(slot) = next(k)
        end do
    end subroutine resize

    !> FNV-1a over 32 bits.
    pure integer function hash(key)
        character(*), intent(in) :: key
        integer(int64) :: h
        integer :: k

        h = 2166136261_int64
        do k = 1, len(key)
            h = ieor(h, int(iachar(key(k:k)), int64))
            h = mod(h*16777619_int64, 4294967296_int64)
        end do
        hash = int(iand(h, 2147483647_int64))
    end function hash

    pure function lower(text) result(low)
        character(*), intent(in) :: text
        character(len(text)) :: low
        integer :: k, code

        do k = 1, len(text)
            code = iachar(text(k:k))
            if (code >= iachar('A') .and. code <= iachar('Z')) code = code + 32
            low(k:k) = achar(code)
        end do
    end function lower

    pure function itoa(value) result(text)
        integer, intent(in) :: value
        character(:), allocatable :: text
        character(len=12) :: buffer

        write (buffer, '(i0)') value
        text = trim(buffer)
    end function itoa

    !> Whether a token came from mnemonic_number.
    pure logical function is_number_word(token)
        character(*), intent(in) :: token
        integer :: k

        select case (token)
        case ('zero', 'two', 'three', 'four', 'five', 'six', 'seven', 'eight', &
                'nine', 'ten', 'half', 'third', 'quarter', 'c')
            is_number_word = .true.
            return
        end select
        is_number_word = .false.
        if (len(token) < 2 .or. token(1:1) /= 'c') return
        do k = 2, len(token)
            if (.not. ((token(k:k) >= '0' .and. token(k:k) <= '9') .or. &
                token(k:k) == '_')) return
        end do
        is_number_word = .true.
    end function is_number_word

    pure logical function is_letter(c)
        character, intent(in) :: c
        is_letter = (c >= 'a' .and. c <= 'z') .or. (c >= 'A' .and. c <= 'Z')
    end function is_letter

    pure logical function is_alnum(c)
        character, intent(in) :: c
        is_alnum = is_letter(c) .or. (c >= '0' .and. c <= '9')
    end function is_alnum

end module fortgen_mnemonic

module fortmath_tex
    !! Font-free LaTeX math parser into the shared noad IR (fortmath_list). The TeX
    !! side of the IR-routed translation: LaTeX math text -> noads, which
    !! fortmath_write then emits as Typst. Mirror of fortmath_typst's
    !! parse_list, but for TeX syntax (\frac, \sqrt, ^/_, \left/\right, command
    !! names). No fonts and no layout, so it is usable from the writers.
    use fortmath_list, only: math_arena_t, math_arena_init, new_noad, &
        MATHLIST_NULL, FIELD_TEXT, FIELD_LIST, math_field_t, &
        NOAD_ORD, NOAD_BIN, NOAD_REL, NOAD_INNER, NOAD_FRAC, NOAD_RADICAL, NOAD_ACC, &
        NOAD_FENCE, NOAD_OVER, NOAD_MATRIX, NOAD_PUNCT, NOAD_OPEN, NOAD_CLOSE, MV_ITALIC, MV_UPRIGHT, MV_SYMBOL, &
        MV_BB, MV_BOLD, MV_CAL, MV_FRAK, MV_SANS, MV_MONO
    use fortmath_si, only: si_num_noad, si_numrange_noad, si_qty_noad, &
        si_unit_noad, si_is_unit_macro
    implicit none
    private

    public :: latex_math_parse

contains

    subroutine latex_math_parse(src, a, head)
        !! Parse a LaTeX math body into the noad arena; head = MATHLIST_NULL when
        !! empty.
        character(len=*), intent(in) :: src
        type(math_arena_t), intent(out) :: a
        integer, intent(out) :: head
        integer :: pos

        call math_arena_init(a)
        head = MATHLIST_NULL
        if (len_trim(src) == 0) return
        pos = 1
        call parse_seq(src, len_trim(src), pos, a, .false., head)
    end subroutine latex_math_parse

    recursive subroutine parse_seq(s, n, pos, a, in_group, head)
        !! A run of factors, linked via %next; stop at end or a closing brace.
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        logical, intent(in) :: in_group
        integer, intent(out) :: head
        integer :: id, prev

        head = MATHLIST_NULL
        prev = MATHLIST_NULL
        do
            call skip_spaces(s, n, pos)
            if (pos > n) exit
            if (in_group .and. s(pos:pos) == '}') exit
            call parse_factor(s, n, pos, a, id)
            if (id == MATHLIST_NULL) cycle
            if (head == MATHLIST_NULL) then
                head = id
            else
                a%noads(prev)%next = id
            end if
            prev = id
        end do
    end subroutine parse_seq

    recursive subroutine parse_factor(s, n, pos, a, id)
        !! One base atom plus any ^ / _ scripts.
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        integer, intent(out) :: id
        integer :: arg
        logical :: is_sup

        call parse_base(s, n, pos, a, id)
        if (id == MATHLIST_NULL) return
        do
            call skip_spaces(s, n, pos)
            if (pos > n) exit
            if (s(pos:pos) /= '^' .and. s(pos:pos) /= '_') exit
            is_sup = s(pos:pos) == '^'
            pos = pos + 1
            call parse_braced_list(s, n, pos, a, arg)
            if (is_sup) then
                a%noads(id)%sup = list_field(arg)
            else
                a%noads(id)%sub = list_field(arg)
            end if
        end do
    end subroutine parse_factor

    recursive subroutine parse_base(s, n, pos, a, id)
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        integer, intent(out) :: id
        integer :: sub
        character(len=1) :: c

        id = MATHLIST_NULL
        call skip_spaces(s, n, pos)
        if (pos > n) return
        c = s(pos:pos)
        if (c == '\') then
            call parse_command(s, n, pos, a, id)
        else if (c == '{') then
            pos = pos + 1
            call parse_seq(s, n, pos, a, .true., sub)
            if (pos <= n) then
                if (s(pos:pos) == '}') pos = pos + 1
            end if
            id = list_noad(a, sub)
        else if (is_alpha(c)) then
            id = atom(a, NOAD_ORD, c, MV_ITALIC)
            pos = pos + 1
        else if (is_digit(c)) then
            id = atom(a, NOAD_ORD, read_number(s, n, pos), MV_UPRIGHT)
        else
            id = atom(a, op_class(c), c, MV_UPRIGHT)
            pos = pos + 1
        end if
    end subroutine parse_base

    recursive subroutine parse_command(s, n, pos, a, id)
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        integer, intent(out) :: id
        character(len=:), allocatable :: name
        integer :: g1, g2, idx, body, lcp, rcp, frac, order
        character(len=:), allocatable :: env

        id = MATHLIST_NULL
        name = read_name(s, n, pos)
        select case (name)
        case ('frac', 'dfrac', 'tfrac')
            call parse_braced_list(s, n, pos, a, g1)
            call parse_braced_list(s, n, pos, a, g2)
            id = fraction_noad(a, g1, g2, .true.)
        case ('binom', 'dbinom', 'tbinom')
            call parse_braced_list(s, n, pos, a, g1)
            call parse_braced_list(s, n, pos, a, g2)
            frac = new_noad(a)
            a%noads(frac)%kind = NOAD_FRAC
            a%noads(frac)%atom_class = NOAD_INNER
            a%noads(frac)%num_id = g1
            a%noads(frac)%den_id = g2
            a%noads(frac)%fraction_rule = .false.
            id = new_noad(a)
            a%noads(id)%kind = NOAD_FENCE
            a%noads(id)%atom_class = NOAD_INNER
            a%noads(id)%body_id = frac
            a%noads(id)%left_delim_cp = iachar('(')
            a%noads(id)%right_delim_cp = iachar(')')
        case ('sqrt')
            idx = read_optarg(s, n, pos, a)
            call parse_braced_list(s, n, pos, a, body)
            id = new_noad(a)
            a%noads(id)%kind = NOAD_RADICAL
            a%noads(id)%body_id = body
            a%noads(id)%index_id = idx
        case ('hat', 'bar', 'dot', 'ddot', 'tilde', 'vec')
            call parse_braced_list(s, n, pos, a, body)
            id = new_noad(a)
            a%noads(id)%kind = NOAD_ACC
            a%noads(id)%body_id = body
            a%noads(id)%accent_cp = accent_cp(name)
        case ('overline', 'underline', 'overbrace', 'underbrace')
            call parse_braced_list(s, n, pos, a, body)
            id = new_noad(a)
            a%noads(id)%kind = NOAD_OVER
            a%noads(id)%body_id = body
            a%noads(id)%accent_cp = over_cp(name)
        case ('overset', 'underset')
            call parse_braced_list(s, n, pos, a, g1)
            call parse_braced_list(s, n, pos, a, g2)
            id = list_noad(a, g2)
            a%noads(id)%stack = .true.
            if (name == 'overset') then
                a%noads(id)%sup = list_field(g1)
            else
                a%noads(id)%sub = list_field(g1)
            end if
        case ('begin')
            env = read_braced_text(s, n, pos)
            if (env == 'cases') then
                call parse_matrix_env(s, n, pos, a, env, id)
            else if (env == 'matrix' .or. env == 'smallmatrix') then
                call parse_matrix_env(s, n, pos, a, env, id)
            else if (env == 'pmatrix' .or. env == 'bmatrix' .or. env == 'Bmatrix' .or. &
                env == 'vmatrix' .or. env == 'Vmatrix') then
                call parse_matrix_env(s, n, pos, a, env, body)
                select case (env)
                case ('pmatrix'); id = fence_noad(a, 40, 41, body)
                case ('bmatrix'); id = fence_noad(a, 91, 93, body)
                case ('Bmatrix'); id = fence_noad(a, 123, 125, body)
                case ('vmatrix'); id = fence_noad(a, 124, 124, body)
                case default; id = fence_noad(a, 8214, 8214, body)
                end select
            else
                id = atom(a, NOAD_ORD, env, MV_SYMBOL)
            end if
        case ('middle')
            lcp = read_delim(s, n, pos)
            if (lcp == 0) then
                id = MATHLIST_NULL
            else
                id = atom(a, NOAD_ORD, utf8_delim(lcp), MV_UPRIGHT)
            end if
        case ('mid')
            id = atom(a, NOAD_ORD, '|', MV_UPRIGHT)
        case ('grad')
            id = atom(a, NOAD_ORD, 'nabla', MV_SYMBOL)
        case ('vdot')
            id = atom(a, NOAD_BIN, 'cdot', MV_SYMBOL)
        case ('abs', 'norm')
            call parse_braced_list(s, n, pos, a, body)
            if (name == 'abs') then
                id = fence_noad(a, 124, 124, body)
            else
                id = fence_noad(a, 8214, 8214, body)
            end if
        case ('eval')
            call parse_braced_list(s, n, pos, a, body)
            id = fence_noad(a, 0, 124, body)
        case ('mathbb'); id = variant_call(s, n, pos, a, MV_BB)
        case ('mathbf', 'bm'); id = variant_call(s, n, pos, a, MV_BOLD)
        case ('boldsymbol'); id = variant_call(s, n, pos, a, MV_BOLD)
        case ('mathcal', 'mathscr'); id = variant_call(s, n, pos, a, MV_CAL)
        case ('mathfrak'); id = variant_call(s, n, pos, a, MV_FRAK)
        case ('mathsf'); id = variant_call(s, n, pos, a, MV_SANS)
        case ('mathtt'); id = variant_call(s, n, pos, a, MV_MONO)
        case ('mathrm', 'operatorname')
            id = variant_call(s, n, pos, a, MV_UPRIGHT)
        case ('mathit'); id = variant_call(s, n, pos, a, MV_ITALIC)
        case ('displaystyle', 'textstyle', 'scriptstyle', 'scriptscriptstyle')
            call parse_factor(s, n, pos, a, id)
        case ('text')
            id = atom(a, NOAD_ORD, read_braced_text(s, n, pos), MV_UPRIGHT)
        case ('left')
            lcp = read_delim(s, n, pos)
            call parse_until_right(s, n, pos, a, body, rcp)
            id = new_noad(a)
            a%noads(id)%kind = NOAD_FENCE
            a%noads(id)%body_id = body
            a%noads(id)%left_delim_cp = lcp
            a%noads(id)%right_delim_cp = rcp
        case (',', ';', '!', ' ', 'quad', 'qquad')
            id = MATHLIST_NULL ! spacing or empty name: no atom
        case ('num')
            id = si_num_noad(a, read_braced_text(s, n, pos))
        case ('numrange')
            id = numrange_call(s, n, pos, a)
        case ('SI')
            id = qty_call(s, n, pos, a)
        case ('qty')
            call parse_braced_list(s, n, pos, a, g1)
            call skip_spaces(s, n, pos)
            if (pos <= n .and. s(pos:pos) == '{') then
                call parse_braced_list(s, n, pos, a, g2)
                id = qty_noad_lists(a, g1, g2)
            else
                id = list_noad(a, g1)
            end if
        case ('si', 'unit')
            id = si_unit_noad(a, read_braced_text(s, n, pos))
        case default
            if (si_is_unit_macro(name)) then
                id = si_unit_noad(a, unit_run(s, n, pos, name))
            else if (name == 'dv' .or. name == 'pdv') then
                id = derivative_noad(s, n, pos, a, name == 'pdv')
            else if (name == 'bra' .or. name == 'ket' .or. name == 'braket') then
                id = bracket_macro_noad(s, n, pos, a, name)
            else
                id = atom(a, NOAD_ORD, name, MV_SYMBOL)
            end if
        end select
    end subroutine parse_command

    integer function fraction_noad(a, num, den, with_rule) result(id)
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: num, den
        logical, intent(in) :: with_rule

        id = new_noad(a)
        a%noads(id)%kind = NOAD_FRAC
        a%noads(id)%atom_class = NOAD_INNER
        a%noads(id)%num_id = num
        a%noads(id)%den_id = den
        a%noads(id)%fraction_rule = with_rule
    end function fraction_noad

    integer function qty_noad_lists(a, value, unit) result(id)
        !! Physics' one/two-argument \qty is not necessarily siunitx. Keep
        !! both parsed arguments as math lists instead of treating them as raw
        !! text or silently discarding the second argument.
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: value, unit
        integer :: tail, sep

        id = list_noad(a, value)
        tail = list_tail(a, value)
        if (tail == MATHLIST_NULL) return
        sep = atom(a, NOAD_PUNCT, ',', MV_UPRIGHT)
        a%noads(tail)%next = sep
        a%noads(sep)%next = unit
    end function qty_noad_lists

    recursive function derivative_noad(s, n, pos, a, partial) result(id)
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        logical, intent(in) :: partial
        integer :: id, order, num, den, num_prefix, den_prefix, exponent
        character(len=:), allocatable :: symbol

        order = read_optarg(s, n, pos, a)
        call parse_braced_list(s, n, pos, a, num)
        call parse_braced_list(s, n, pos, a, den)
        if (partial) then
            symbol = 'partial'
        else
            symbol = 'diff'
        end if
        num_prefix = atom(a, NOAD_ORD, symbol, MV_SYMBOL)
        den_prefix = atom(a, NOAD_ORD, symbol, MV_SYMBOL)
        if (order /= MATHLIST_NULL) then
            exponent = order
            a%noads(num_prefix)%sup = list_field(exponent)
            call add_script_to_head(a, den, exponent, .true.)
        end if
        a%noads(num_prefix)%next = num
        a%noads(den_prefix)%next = den
        id = fraction_noad(a, num_prefix, den_prefix, .true.)
    end function derivative_noad

    integer function bracket_macro_noad(s, n, pos, a, name) result(id)
        character(len=*), intent(in) :: s, name
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        integer :: body

        call parse_braced_list(s, n, pos, a, body)
        select case (name)
        case ('bra')
            id = fence_noad(a, 10216, 0, body)
        case ('ket')
            id = fence_noad(a, 0, 10217, body)
        case default
            id = fence_noad(a, 10216, 10217, body)
        end select
    end function bracket_macro_noad

    subroutine add_script_to_head(a, head, script, superscript)
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: head, script
        logical, intent(in) :: superscript

        if (head == MATHLIST_NULL) return
        if (superscript) then
            a%noads(head)%sup = list_field(script)
        else
            a%noads(head)%sub = list_field(script)
        end if
    end subroutine add_script_to_head

    integer function list_tail(a, head) result(tail)
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: head

        tail = head
        do while (tail /= MATHLIST_NULL .and. tail <= a%n)
            if (a%noads(tail)%next == MATHLIST_NULL) exit
            tail = a%noads(tail)%next
        end do
    end function list_tail

    integer function fence_noad(a, left_cp, right_cp, body) result(id)
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: left_cp, right_cp, body

        id = new_noad(a)
        a%noads(id)%kind = NOAD_FENCE
        a%noads(id)%atom_class = NOAD_INNER
        a%noads(id)%body_id = body
        a%noads(id)%left_delim_cp = left_cp
        a%noads(id)%right_delim_cp = right_cp
    end function fence_noad

    function utf8_delim(cp) result(text)
        integer, intent(in) :: cp
        character(len=:), allocatable :: text

        select case (cp)
        case (124); text = '|'
        case (123); text = '{'
        case (125); text = '}'
        case default; text = ''
        end select
    end function utf8_delim

    subroutine parse_matrix_env(s, n, pos, a, env, id)
        !! Parse the small matrix form needed by \begin{cases}. Separators are
        !! recognized only at brace depth zero, so \text{if } and nested
        !! fractions remain in their own cells. The matrix is intentionally
        !! represented in the shared value IR rather than flattened text.
        character(len=*), intent(in) :: s, env
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        integer, intent(out) :: id
        character(len=:), allocatable :: content, end_token
        integer :: close_at, end_pos, end_len, i, depth, rows, cols, row
        integer :: row_start, row_end, col_start, col_end, col, p, cell
        integer, allocatable :: cells(:)

        id = MATHLIST_NULL
        end_token = '\end{'//env//'}'
        close_at = index(s(pos:n), end_token)
        if (close_at == 0) return
        end_pos = pos + close_at - 2
        if (end_pos >= pos) then
            content = s(pos:end_pos)
        else
            content = ''
        end if
        end_len = len(end_token)
        pos = pos + close_at - 1 + end_len

        rows = 1
        cols = 1
        col = 1
        depth = 0
        i = 1
        do while (i <= len(content))
            select case (content(i:i))
            case ('{'); depth = depth + 1
            case ('}'); depth = max(0, depth - 1)
            case ('&')
                if (depth == 0) then
                    col = col + 1
                    cols = max(cols, col)
                end if
            case ('\')
                if (depth == 0 .and. i < len(content) .and. &
                    content(i + 1:i + 1) == '\') then
                    rows = rows + 1
                    col = 1
                    i = i + 1
                end if
            end select
            i = i + 1
        end do

        allocate (cells(rows*cols))
        cells = MATHLIST_NULL
        row_start = 1
        do row = 1, rows
            row_end = matrix_row_end(content, row_start)
            col_start = row_start
            do col = 1, cols
                col_end = matrix_col_end(content, col_start, row_end)
                if (col_end >= col_start) then
                    p = 1
                    call parse_seq(content(col_start:col_end), col_end-col_start+1, &
                        p, a, .false., cell)
                    cells((row - 1)*cols + col) = cell
                end if
                if (col_end >= row_end) exit
                col_start = col_end + 2
            end do
            if (row_end >= len(content)) exit
            row_start = row_end + 2
        end do

        id = new_noad(a)
        a%noads(id)%kind = NOAD_MATRIX
        a%noads(id)%atom_class = NOAD_INNER
        a%noads(id)%matrix_nrows = rows
        a%noads(id)%matrix_ncols = cols
        a%noads(id)%matrix_cases = env == 'cases'
        if (env == 'cases') then
            a%noads(id)%left_delim_cp = iachar('{')
            a%noads(id)%right_delim_cp = 0
        end if
        call move_alloc(cells, a%noads(id)%matrix_cells)
    end subroutine parse_matrix_env

    integer function matrix_row_end(text, start) result(stop)
        character(len=*), intent(in) :: text
        integer, intent(in) :: start
        integer :: i, depth

        stop = len(text)
        depth = 0
        i = start
        do while (i <= len(text))
            select case (text(i:i))
            case ('{'); depth = depth + 1
            case ('}'); depth = max(0, depth - 1)
            case ('\')
                if (depth == 0 .and. i < len(text) .and. &
                    text(i + 1:i + 1) == '\') then
                    stop = i - 1
                    return
                end if
            end select
            i = i + 1
        end do
    end function matrix_row_end

    integer function matrix_col_end(text, start, row_end) result(stop)
        character(len=*), intent(in) :: text
        integer, intent(in) :: start, row_end
        integer :: i, depth

        stop = row_end
        depth = 0
        i = start
        do while (i <= row_end)
            select case (text(i:i))
            case ('{'); depth = depth + 1
            case ('}'); depth = max(0, depth - 1)
            case ('&')
                if (depth == 0) then
                    stop = i - 1
                    return
                end if
            end select
            i = i + 1
        end do
    end function matrix_col_end

    ! --- siunitx lowering (noad building lives in fortmath_si) ----------------

    function numrange_call(s, n, pos, a) result(id)
        !! \numrange{lo}{hi}: read both brace args, lower to a range atom.
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        integer :: id
        character(len=:), allocatable :: lo, hi

        lo = read_braced_text(s, n, pos)
        hi = read_braced_text(s, n, pos)
        id = si_numrange_noad(a, lo, hi)
    end function numrange_call

    function qty_call(s, n, pos, a) result(id)
        !! \SI{value}{unit} / \qty{value}{unit}: read both args, lower.
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        integer :: id
        character(len=:), allocatable :: val, unit

        val = read_braced_text(s, n, pos)
        unit = read_braced_text(s, n, pos)
        id = si_qty_noad(a, val, unit)
    end function qty_call

    function unit_run(s, n, pos, first) result(run)
        !! Collect a bare unit run started by a prefix/unit macro outside \si,
        !! e.g. \kilo\metre\per\second: greedily take following unit macros.
        character(len=*), intent(in) :: s, first
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        character(len=:), allocatable :: run, nm
        integer :: p2

        run = '\'//first
        do
            call skip_spaces(s, n, pos)
            if (pos > n) exit
            if (s(pos:pos) /= '\') exit
            p2 = pos
            nm = read_name(s, n, p2) ! advances p2 past the control word
            if (.not. si_is_unit_macro(nm)) exit
            pos = p2
            run = run//'\'//nm
        end do
    end function unit_run

    recursive function variant_call(s, n, pos, a, variant) result(id)
        !! \mathbb{..} etc: parse the argument and tag its atoms with a variant.
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: variant
        integer :: id, body, cur

        call parse_braced_list(s, n, pos, a, body)
        cur = body
        do while (cur /= MATHLIST_NULL)
            if (a%noads(cur)%nucleus%kind == FIELD_TEXT) &
                a%noads(cur)%nucleus%variant = variant
            cur = a%noads(cur)%next
        end do
        id = list_noad(a, body)
    end function variant_call

    recursive subroutine parse_until_right(s, n, pos, a, head, rcp)
        !! Parse a \left .. \right body, returning the right delimiter codepoint.
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        integer, intent(out) :: head, rcp
        integer :: id, prev

        head = MATHLIST_NULL
        prev = MATHLIST_NULL
        rcp = 0
        do
            call skip_spaces(s, n, pos)
            if (pos > n) exit
            if (s(pos:pos) == '\') then
                if (peek_name(s, n, pos) == 'right') then
                    call read_name_at(s, n, pos) ! consume \right
                    rcp = read_delim(s, n, pos)
                    exit
                end if
            end if
            call parse_factor(s, n, pos, a, id)
            if (id == MATHLIST_NULL) cycle
            if (head == MATHLIST_NULL) then
                head = id
            else
                a%noads(prev)%next = id
            end if
            prev = id
        end do
    end subroutine parse_until_right

    ! --- noad builders -------------------------------------------------------

    integer function atom(a, class, text, variant) result(id)
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: class, variant
        character(len=*), intent(in) :: text

        id = new_noad(a)
        a%noads(id)%kind = class
        a%noads(id)%atom_class = class
        a%noads(id)%nucleus%kind = FIELD_TEXT
        a%noads(id)%nucleus%text = text
        a%noads(id)%nucleus%variant = variant
    end function atom

    integer function list_noad(a, head) result(id)
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: head

        id = new_noad(a)
        a%noads(id)%kind = NOAD_ORD
        a%noads(id)%nucleus%kind = FIELD_LIST
        a%noads(id)%nucleus%list_id = head
    end function list_noad

    type(math_field_t) function list_field(head) result(fld)
        integer, intent(in) :: head

        fld%kind = FIELD_LIST
        fld%list_id = head
    end function list_field

    ! --- argument parsing ----------------------------------------------------

    recursive subroutine parse_braced_list(s, n, pos, a, head)
        !! Parse one {..} argument as a sub-list; tolerate a missing brace by
        !! taking the next single factor.
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        integer, intent(out) :: head
        integer :: id

        call skip_spaces(s, n, pos)
        head = MATHLIST_NULL
        if (pos <= n) then
            if (s(pos:pos) == '{') then
                pos = pos + 1
                call parse_seq(s, n, pos, a, .true., head)
                if (pos <= n) then
                    if (s(pos:pos) == '}') pos = pos + 1
                end if
                return
            end if
        end if
        ! one token, as TeX takes an unbraced argument: x_1^2 is x with both
        call parse_base(s, n, pos, a, id)
        head = id
    end subroutine parse_braced_list

    function read_braced_text(s, n, pos) result(text)
        !! The raw contents of a {..} group as text (for \text{..}).
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        character(len=:), allocatable :: text
        integer :: start

        text = ''
        call skip_spaces(s, n, pos)
        if (pos > n) return
        if (s(pos:pos) /= '{') return
        pos = pos + 1
        start = pos
        do while (pos <= n)
            if (s(pos:pos) == '}') exit
            pos = pos + 1
        end do
        text = s(start:pos - 1)
        if (pos <= n) pos = pos + 1
    end function read_braced_text

    integer function read_optarg(s, n, pos, a) result(head)
        !! An optional [..] argument (the \sqrt degree); MATHLIST_NULL if absent.
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        integer :: start, sub, p2

        head = MATHLIST_NULL
        if (pos > n) return
        if (s(pos:pos) /= '[') return
        pos = pos + 1
        start = pos
        do while (pos <= n)
            if (s(pos:pos) == ']') exit
            pos = pos + 1
        end do
        if (pos > start) then
            p2 = 1
            call parse_seq(s(start:pos - 1), pos - start, p2, a, .false., sub)
            head = sub
        end if
        if (pos <= n) pos = pos + 1
    end function read_optarg

    ! --- lexing --------------------------------------------------------------

    function read_name(s, n, pos) result(name)
        !! A control sequence name after '\': a letter run or one control symbol.
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        character(len=:), allocatable :: name
        integer :: start

        pos = pos + 1 ! backslash
        name = ''
        if (pos > n) return
        if (.not. is_alpha(s(pos:pos))) then
            name = s(pos:pos)
            pos = pos + 1
            return
        end if
        start = pos
        do while (pos <= n)
            if (.not. is_alpha(s(pos:pos))) exit
            pos = pos + 1
        end do
        name = s(start:pos - 1)
    end function read_name

    function peek_name(s, n, pos) result(name)
        !! The control sequence name at pos without advancing.
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(in) :: pos
        character(len=:), allocatable :: name
        integer :: p

        p = pos
        name = read_name(s, n, p)
    end function peek_name

    subroutine read_name_at(s, n, pos)
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        character(len=:), allocatable :: name

        name = read_name(s, n, pos)
    end subroutine read_name_at

    integer function read_delim(s, n, pos) result(cp)
        !! The delimiter after \left / \right: a char or a control-symbol delim.
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        character(len=:), allocatable :: name

        cp = 0
        call skip_spaces(s, n, pos)
        if (pos > n) return
        if (s(pos:pos) == '\') then
            name = read_name(s, n, pos)
            select case (name)
            case ('|'); cp = 124
            case ('{'); cp = 123
            case ('}'); cp = 125
            case ('lfloor'); cp = 8970
            case ('rfloor'); cp = 8971
            case ('lceil'); cp = 8968
            case ('rceil'); cp = 8969
            case ('langle'); cp = 10216
            case ('rangle'); cp = 10217
            case ('lbrace'); cp = 123
            case ('rbrace'); cp = 125
            case ('lvert', 'vert'); cp = 124
            case ('rvert'); cp = 124
            case default; cp = 0
            end select
        else
            cp = iachar(s(pos:pos))
            pos = pos + 1
        end if
    end function read_delim

    function read_number(s, n, pos) result(num)
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        character(len=:), allocatable :: num
        integer :: start

        start = pos
        do while (pos <= n)
            if (.not. is_digit(s(pos:pos)) .and. s(pos:pos) /= '.') exit
            pos = pos + 1
        end do
        num = s(start:pos - 1)
    end function read_number

    integer function op_class(c) result(class)
        character(len=1), intent(in) :: c

        select case (c)
        case ('+', '-', '*'); class = NOAD_BIN
        case ('=', '<', '>', ':'); class = NOAD_REL
        case (',', ';'); class = NOAD_PUNCT
        case ('(', '['); class = NOAD_OPEN
        case (')', ']'); class = NOAD_CLOSE
        case default; class = NOAD_ORD
        end select
    end function op_class

    integer function accent_cp(name) result(cp)
        character(len=*), intent(in) :: name

        select case (name)
        case ('hat'); cp = 710
        case ('bar'); cp = 175
        case ('dot'); cp = 729
        case ('ddot'); cp = 776
        case ('tilde'); cp = 732
        case ('vec'); cp = 8407
        case default; cp = 710
        end select
    end function accent_cp

    integer function over_cp(name) result(cp)
        !! Private tags for the four over/under noad forms. They are kept in
        !! accent_cp because the shared IR predates a separate decoration enum.
        character(len=*), intent(in) :: name

        select case (name)
        case ('overline'); cp = -1
        case ('underline'); cp = -2
        case ('overbrace'); cp = -3
        case ('underbrace'); cp = -4
        case default; cp = -1
        end select
    end function over_cp

    pure logical function is_alpha(c)
        character(len=1), intent(in) :: c
        is_alpha = (c >= 'A' .and. c <= 'Z') .or. (c >= 'a' .and. c <= 'z')
    end function is_alpha

    pure logical function is_digit(c)
        character(len=1), intent(in) :: c
        is_digit = (c >= '0' .and. c <= '9')
    end function is_digit

    subroutine skip_spaces(s, n, pos)
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        do while (pos <= n)
            if (s(pos:pos) /= ' ') exit
            pos = pos + 1
        end do
    end subroutine skip_spaces

end module fortmath_tex

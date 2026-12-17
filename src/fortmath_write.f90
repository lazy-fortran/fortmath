module fortmath_write
    !! Serialize the math noad IR (fortmath_list) to a target grammar. Translation
    !! routes source -> noad IR -> target here, never source-to-source: the Typst
    !! parser (typst_math_parse) builds the arena, this emits LaTeX from it. The
    !! inverse (noad -> Typst, and a font-free LaTeX -> noad parser) is the
    !! remaining half of the IR-routed translation (issue #201).
    use fortmath_list, only: math_arena_t, MATHLIST_NULL, math_field_t, &
        NOAD_FRAC, NOAD_RADICAL, NOAD_FENCE, NOAD_ACC, NOAD_OVER, NOAD_MATRIX, &
        FIELD_EMPTY, FIELD_CHAR, FIELD_LIST, FIELD_TEXT, &
        MV_SYMBOL, MV_BB, MV_BOLD, MV_CAL, MV_FRAK, MV_SANS, MV_MONO, MV_UPRIGHT
    use fortmath_names, only: latex_name_to_typst
    use fortstd, only: utf8_encode
    implicit none
    private

    public :: noad_to_latex
    public :: noad_to_typst

contains

    recursive function noad_to_typst(a, head) result(s)
        !! Emit a noad list as Typst math, left to right (inverse of the LaTeX
        !! serializer; both walk the same IR).
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: head
        character(len=:), allocatable :: s
        integer :: id
        logical :: first

        s = ''
        first = .true.
        id = head
        do while (id /= MATHLIST_NULL)
            if (id < 1 .or. id > a%n) exit
            ! Space-separate adjacent atoms so multi-letter names stay distinct.
            if (.not. first) s = s//' '
            s = s//noad_one_typst(a, id)
            first = .false.
            id = a%noads(id)%next
        end do
    end function noad_to_typst

    recursive function noad_one_typst(a, id) result(s)
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id
        character(len=:), allocatable :: s
        integer :: frac_id

        select case (a%noads(id)%kind)
        case (NOAD_FRAC)
            if (a%noads(id)%fraction_rule) then
                s = group_typst(noad_to_typst(a, a%noads(id)%num_id))//'/'// &
                    group_typst(noad_to_typst(a, a%noads(id)%den_id))
            else
                s = 'binom('//noad_to_typst(a, a%noads(id)%num_id)//', '// &
                    noad_to_typst(a, a%noads(id)%den_id)//')'
            end if
        case (NOAD_RADICAL)
            if (a%noads(id)%index_id /= MATHLIST_NULL) then
                s = 'root('//noad_to_typst(a, a%noads(id)%index_id)//', '// &
                    noad_to_typst(a, a%noads(id)%body_id)//')'
            else
                s = 'sqrt('//noad_to_typst(a, a%noads(id)%body_id)//')'
            end if
        case (NOAD_FENCE)
            if (is_binom_fence(a, id)) then
                frac_id = a%noads(id)%body_id
                s = 'binom('//noad_to_typst(a, a%noads(frac_id)%num_id)//', '// &
                    noad_to_typst(a, a%noads(frac_id)%den_id)//')'
            else
                s = delim_typst(a%noads(id)%left_delim_cp)// &
                    noad_to_typst(a, a%noads(id)%body_id)// &
                    delim_typst(a%noads(id)%right_delim_cp)
            end if
        case (NOAD_ACC)
            s = accent_typst(a%noads(id)%accent_cp)//'('// &
                noad_to_typst(a, a%noads(id)%body_id)//')'
        case (NOAD_OVER)
            s = over_typst(a%noads(id)%accent_cp)//'('// &
                noad_to_typst(a, a%noads(id)%body_id)//')'
        case (NOAD_MATRIX)
            s = matrix_typst(a, id)
        case default
            s = field_typst(a, a%noads(id)%nucleus)
        end select
        s = s//script_typst(a, a%noads(id)%sup, '^')
        s = s//script_typst(a, a%noads(id)%sub, '_')
    end function noad_one_typst

    function script_typst(a, fld, op) result(s)
        type(math_arena_t), intent(in) :: a
        type(math_field_t), intent(in) :: fld
        character(len=1), intent(in) :: op
        character(len=:), allocatable :: s

        if (fld%kind == FIELD_EMPTY) then
            s = ''
        else
            s = op//group_typst(field_typst(a, fld))
        end if
    end function script_typst

    recursive function field_typst(a, fld) result(s)
        type(math_arena_t), intent(in) :: a
        type(math_field_t), intent(in) :: fld
        character(len=:), allocatable :: s

        select case (fld%kind)
        case (FIELD_LIST)
            s = noad_to_typst(a, fld%list_id)
        case (FIELD_CHAR)
            s = utf8_encode(fld%codepoint)
        case (FIELD_TEXT)
            if (allocated(fld%text)) then
                s = styled_typst(fld%text, fld%variant)
            else
                s = ''
            end if
        case default
            s = ''
        end select
    end function field_typst

    function styled_typst(text, variant) result(s)
        !! A text run as Typst: symbol names map back through the name table,
        !! alphabet wrappers to their Typst functions, plain runs verbatim.
        character(len=*), intent(in) :: text
        integer, intent(in) :: variant
        character(len=:), allocatable :: s

        select case (variant)
        case (MV_SYMBOL)
            s = latex_name_to_typst(text)
        case (MV_BB)
            s = 'bb('//text//')'
        case (MV_BOLD)
            s = 'bold('//text//')'
        case (MV_CAL)
            s = 'cal('//text//')'
        case (MV_FRAK)
            s = 'frak('//text//')'
        case (MV_SANS)
            s = 'sans('//text//')'
        case (MV_MONO)
            s = 'mono('//text//')'
        case (MV_UPRIGHT)
            if (len(text) > 1 .and. is_all_alpha(text)) then
                s = 'upright('//text//')'
            else
                s = text
            end if
        case default
            s = text
        end select
    end function styled_typst

    function group_typst(s) result(out)
        !! Parenthesize a Typst operand unless it is already a single atom.
        character(len=*), intent(in) :: s
        character(len=:), allocatable :: out
        integer :: i
        logical :: compound

        compound = .false.
        do i = 1, len(s)
            select case (s(i:i))
            case (' ', '+', '-', '*', '/', '=', '^', '_', ',')
                compound = .true.
            end select
        end do
        if (compound) then
            out = '('//s//')'
        else
            out = s
        end if
    end function group_typst

    function delim_typst(cp) result(s)
        integer, intent(in) :: cp
        character(len=:), allocatable :: s

        select case (cp)
        case (40); s = '('
        case (41); s = ')'
        case (91); s = '['
        case (93); s = ']'
        case (123); s = '{'
        case (125); s = '}'
        case (124); s = '|'
        case (8214); s = '||'
        case default; s = ''
        end select
    end function delim_typst

    function accent_typst(cp) result(s)
        integer, intent(in) :: cp
        character(len=:), allocatable :: s

        select case (cp)
        case (710); s = 'hat'
        case (175); s = 'bar'
        case (729); s = 'dot'
        case (776); s = 'ddot'
        case (732); s = 'tilde'
        case (8407); s = 'vec'
        case default; s = 'hat'
        end select
    end function accent_typst

    function over_typst(cp) result(s)
        integer, intent(in) :: cp
        character(len=:), allocatable :: s

        select case (cp)
        case (-1); s = 'overline'
        case (-2); s = 'underline'
        case (-3); s = 'overbrace'
        case (-4); s = 'underbrace'
        case default; s = 'overline'
        end select
    end function over_typst

    recursive function matrix_typst(a, id) result(s)
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id
        character(len=:), allocatable :: s
        integer :: r, c, cell, nrows, ncols

        nrows = a%noads(id)%matrix_nrows
        ncols = a%noads(id)%matrix_ncols
        if (a%noads(id)%matrix_cases) then
            s = 'cases('
        else if (a%noads(id)%matrix_vector) then
            s = 'vec('
        else
            s = 'mat('
        end if
        do r = 1, nrows
            if (r > 1) then
                if (a%noads(id)%matrix_cases .or. a%noads(id)%matrix_vector) then
                    s = s//', '
                else
                    s = s//'; '
                end if
            end if
            if (a%noads(id)%matrix_cases) then
                do c = 1, ncols
                    if (c > 1) s = s//' '
                    cell = matrix_cell_id(a, id, r, c)
                    if (cell /= MATHLIST_NULL) s = s//noad_to_typst(a, cell)
                end do
            else
                do c = 1, ncols
                    if (c > 1) s = s//', '
                    cell = matrix_cell_id(a, id, r, c)
                    if (cell /= MATHLIST_NULL) s = s//noad_to_typst(a, cell)
                end do
            end if
        end do
        s = s//')'
    end function matrix_typst

    recursive function noad_to_latex(a, head) result(s)
        !! Emit a noad list as LaTeX math, left to right.
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: head
        character(len=:), allocatable :: s
        integer :: id

        s = ''
        id = head
        do while (id /= MATHLIST_NULL)
            if (id < 1 .or. id > a%n) exit
            s = s//noad_one_latex(a, id)
            id = a%noads(id)%next
        end do
    end function noad_to_latex

    recursive function noad_one_latex(a, id) result(s)
        !! One noad: its structural form plus any sub/superscripts.
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id
        character(len=:), allocatable :: s
        integer :: frac_id

        select case (a%noads(id)%kind)
        case (NOAD_FRAC)
            if (a%noads(id)%fraction_rule) then
                s = '\frac{'//noad_to_latex(a, a%noads(id)%num_id)//'}{'// &
                    noad_to_latex(a, a%noads(id)%den_id)//'}'
            else
                s = '\binom{'//noad_to_latex(a, a%noads(id)%num_id)//'}{'// &
                    noad_to_latex(a, a%noads(id)%den_id)//'}'
            end if
        case (NOAD_RADICAL)
            if (a%noads(id)%index_id /= MATHLIST_NULL) then
                s = '\sqrt['//noad_to_latex(a, a%noads(id)%index_id)//']{'// &
                    noad_to_latex(a, a%noads(id)%body_id)//'}'
            else
                s = '\sqrt{'//noad_to_latex(a, a%noads(id)%body_id)//'}'
            end if
        case (NOAD_FENCE)
            if (is_binom_fence(a, id)) then
                frac_id = a%noads(id)%body_id
                s = '\binom{'//noad_to_latex(a, a%noads(frac_id)%num_id)//'}{'// &
                    noad_to_latex(a, a%noads(frac_id)%den_id)//'}'
            else
                s = '\left'//delim_latex(a%noads(id)%left_delim_cp)// &
                    noad_to_latex(a, a%noads(id)%body_id)// &
                    '\right'//delim_latex(a%noads(id)%right_delim_cp)
            end if
        case (NOAD_ACC)
            s = accent_latex(a%noads(id)%accent_cp)//'{'// &
                noad_to_latex(a, a%noads(id)%body_id)//'}'
        case (NOAD_OVER)
            s = over_latex(a%noads(id)%accent_cp)//'{'// &
                noad_to_latex(a, a%noads(id)%body_id)//'}'
        case (NOAD_MATRIX)
            s = matrix_latex(a, id)
        case default
            s = field_latex(a, a%noads(id)%nucleus)
        end select
        s = s//script_latex(a, a%noads(id)%sup, '^')
        s = s//script_latex(a, a%noads(id)%sub, '_')
    end function noad_one_latex

    function script_latex(a, fld, op) result(s)
        type(math_arena_t), intent(in) :: a
        type(math_field_t), intent(in) :: fld
        character(len=1), intent(in) :: op
        character(len=:), allocatable :: s

        if (fld%kind == FIELD_EMPTY) then
            s = ''
        else
            s = op//'{'//field_latex(a, fld)//'}'
        end if
    end function script_latex

    recursive function field_latex(a, fld) result(s)
        !! A noad field: a sub-list, a glyph, or a (possibly styled) text run.
        type(math_arena_t), intent(in) :: a
        type(math_field_t), intent(in) :: fld
        character(len=:), allocatable :: s

        select case (fld%kind)
        case (FIELD_LIST)
            s = noad_to_latex(a, fld%list_id)
        case (FIELD_CHAR)
            s = utf8_encode(fld%codepoint)
        case (FIELD_TEXT)
            if (allocated(fld%text)) then
                s = styled_text(fld%text, fld%variant)
            else
                s = ''
            end if
        case default
            s = ''
        end select
    end function field_latex

    function styled_text(text, variant) result(s)
        !! A text run under its math alphabet: symbol names become \name, the
        !! alphabet wrappers their LaTeX equivalents, an upright multi-letter run
        !! \mathrm (operator names), and plain italic letters/digits verbatim.
        character(len=*), intent(in) :: text
        integer, intent(in) :: variant
        character(len=:), allocatable :: s

        select case (variant)
        case (MV_SYMBOL)
            ! Trailing space so a control word does not merge with a following
            ! letter (\times b, not \timesb). Harmless in LaTeX math mode.
            s = '\'//text//' '
        case (MV_BB)
            s = '\mathbb{'//text//'}'
        case (MV_BOLD)
            s = '\mathbf{'//text//'}'
        case (MV_CAL)
            s = '\mathcal{'//text//'}'
        case (MV_FRAK)
            s = '\mathfrak{'//text//'}'
        case (MV_UPRIGHT)
            if (len(text) > 1 .and. is_all_alpha(text)) then
                s = '\mathrm{'//text//'}'
            else
                s = text
            end if
        case default
            s = text
        end select
    end function styled_text

    pure logical function is_all_alpha(text) result(yes)
        character(len=*), intent(in) :: text
        integer :: i

        yes = len(text) > 0
        do i = 1, len(text)
            if ((text(i:i) < 'A' .or. text(i:i) > 'Z') .and. &
                (text(i:i) < 'a' .or. text(i:i) > 'z')) then
                yes = .false.
                return
            end if
        end do
    end function is_all_alpha

    function delim_latex(cp) result(s)
        !! A fence delimiter codepoint as its LaTeX token (for \left / \right).
        integer, intent(in) :: cp
        character(len=:), allocatable :: s

        select case (cp)
        case (40); s = '('
        case (41); s = ')'
        case (91); s = '['
        case (93); s = ']'
        case (123); s = '\{'
        case (125); s = '\}'
        case (124); s = '|'
        case (8214); s = '\|'
        case (8970); s = '\lfloor '
        case (8971); s = '\rfloor '
        case (8968); s = '\lceil '
        case (8969); s = '\rceil '
        case (10216); s = '\langle '
        case (10217); s = '\rangle '
        case default; s = '.'
        end select
    end function delim_latex

    function accent_latex(cp) result(s)
        !! An accent codepoint as its LaTeX accent command.
        integer, intent(in) :: cp
        character(len=:), allocatable :: s

        select case (cp)
        case (710); s = '\hat'
        case (175); s = '\bar'
        case (729); s = '\dot'
        case (776); s = '\ddot'
        case (732); s = '\tilde'
        case (8407); s = '\vec'
        case default; s = '\hat'
        end select
    end function accent_latex

    function over_latex(cp) result(s)
        integer, intent(in) :: cp
        character(len=:), allocatable :: s

        select case (cp)
        case (-1); s = '\overline'
        case (-2); s = '\underline'
        case (-3); s = '\overbrace'
        case (-4); s = '\underbrace'
        case default; s = '\overline'
        end select
    end function over_latex

    logical function is_binom_fence(a, id) result(yes)
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id
        integer :: body

        yes = .false.
        if (id < 1 .or. id > a%n) return
        if (a%noads(id)%kind /= NOAD_FENCE) return
        if (a%noads(id)%left_delim_cp /= iachar('(') .or. &
            a%noads(id)%right_delim_cp /= iachar(')')) return
        body = a%noads(id)%body_id
        if (body < 1 .or. body > a%n) return
        if (a%noads(body)%kind /= NOAD_FRAC) return
        yes = .not. a%noads(body)%fraction_rule
    end function is_binom_fence

    recursive function matrix_latex(a, id) result(s)
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id
        character(len=:), allocatable :: s
        character(len=:), allocatable :: env
        integer :: r, c, cell, nrows, ncols

        nrows = a%noads(id)%matrix_nrows
        ncols = a%noads(id)%matrix_ncols
        if (a%noads(id)%matrix_cases) then
            env = 'cases'
        else
            env = 'pmatrix'
        end if
        s = '\begin{'//env//'}'
        do r = 1, nrows
            if (r > 1) s = s//' '//char(92)//char(92)//' '
            if (a%noads(id)%matrix_cases) then
                do c = 1, ncols
                    if (c > 1) s = s//' & '
                    cell = matrix_cell_id(a, id, r, c)
                    if (cell /= MATHLIST_NULL) s = s//noad_to_latex(a, cell)
                end do
            else
                do c = 1, ncols
                    if (c > 1) s = s//' & '
                    cell = matrix_cell_id(a, id, r, c)
                    if (cell /= MATHLIST_NULL) s = s//noad_to_latex(a, cell)
                end do
            end if
        end do
        s = s//'\end{'//env//'}'
    end function matrix_latex

    integer function matrix_cell_id(a, id, row, col) result(cell)
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id, row, col
        integer :: index, ncols

        cell = MATHLIST_NULL
        ncols = a%noads(id)%matrix_ncols
        index = (row - 1)*ncols + col
        if (index < 1 .or. .not. allocated(a%noads(id)%matrix_cells)) return
        if (index <= size(a%noads(id)%matrix_cells)) &
            cell = a%noads(id)%matrix_cells(index)
    end function matrix_cell_id

end module fortmath_write

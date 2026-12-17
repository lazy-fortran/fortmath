module fortmath_typst
    !! Typst math frontend: parse Typst math notation directly into the shared
    !! noad IR (fortmath_list arena), by value, then lay it out via the one math
    !! engine (tx_math). No translation to LaTeX; no source-span coupling.
    !!
    !! Supported subset (the thesis corpus, #178): italic variables, upright
    !! multi-letter operators and quoted text, digits, sub/superscripts, the
    !! `a/b` fraction, binomials, vectors, matrices, cases, visible (), [], {}
    !! delimiter groups (with parentheses used for slash-operand grouping),
    !! Greek and operator symbols, large operators (integral/sum/product), and
    !! the common physica functions (vb, grad, div, curl, dot, dv, pdv, dd,
    !! abs, norm, expval, sqrt, root, bold/upright/italic/bb/cal). Unknown
    !! functions degrade to an upright name followed by a parenthesised argument
    !! list.
    use, intrinsic :: iso_fortran_env, only: dp => real64
    use fortmath_list, only: math_arena_t, math_arena_init, new_noad, &
        MATHLIST_NULL, FIELD_EMPTY, FIELD_LIST, FIELD_TEXT, math_field_t, &
        NOAD_ORD, NOAD_OP, NOAD_BIN, NOAD_REL, NOAD_OPEN, NOAD_CLOSE, &
        NOAD_PUNCT, NOAD_INNER, NOAD_FRAC, NOAD_RADICAL, NOAD_FENCE, NOAD_MATRIX, &
        NOAD_ACC, MV_ITALIC, MV_UPRIGHT, MV_BOLD, MV_CAL, MV_BB, MV_SYMBOL, &
        mlist_fix_classes
    use fortmath_names, only: typst_name_to_latex

    implicit none
    private

    public :: typst_math_parse

contains

    subroutine typst_math_parse(src, a, head)
        !! Parse Typst math into the noad IR without fonts or layout. The shared
        !! parse path for translation: callers serialize the arena to a target
        !! grammar (see fortmath_write), so translation routes through the IR
        !! rather than a source-to-source string transpiler.
        character(len=*), intent(in) :: src
        type(math_arena_t), intent(out) :: a
        integer, intent(out) :: head
        integer :: pos

        call math_arena_init(a)
        head = MATHLIST_NULL
        if (len_trim(src) == 0) return
        pos = 1
        call parse_list(src, len_trim(src), pos, a, '', head)
        call fix_classes_recursive(a, head)
    end subroutine typst_math_parse

    ! --------------------------------------------------------------- scanning

    pure logical function is_alpha(c)
        character(len=1), intent(in) :: c
        is_alpha = (c >= 'A' .and. c <= 'Z') .or. (c >= 'a' .and. c <= 'z')
    end function is_alpha

    pure logical function is_digit(c)
        character(len=1), intent(in) :: c
        is_digit = c >= '0' .and. c <= '9'
    end function is_digit

    pure logical function is_space_char(c)
        character(len=1), intent(in) :: c
        is_space_char = c == ' ' .or. c == char(9) .or. c == char(10)
    end function is_space_char

    subroutine skip_ws(s, n, pos, preserve_amp)
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        logical, intent(in), optional :: preserve_amp
        logical :: keep_amp

        keep_amp = .false.
        if (present(preserve_amp)) keep_amp = preserve_amp
        do while (pos <= n)
            if (s(pos:pos) == '&' .and. keep_amp) exit
            if (s(pos:pos) /= ' ' .and. s(pos:pos) /= char(9) .and. &
                s(pos:pos) /= char(10) .and. s(pos:pos) /= '&') exit
            pos = pos + 1
        end do
    end subroutine skip_ws

    function read_ident(s, n, pos) result(id)
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        character(len=:), allocatable :: id
        integer :: start
        start = pos
        do while (pos <= n)
            if (.not. (is_alpha(s(pos:pos)) .or. s(pos:pos) == '.')) exit
            ! stop a trailing dot that is punctuation, keep dotted names like
            ! arrow.r by requiring a letter after the dot.
            if (s(pos:pos) == '.') then
                if (pos >= n) exit
                if (.not. is_alpha(s(pos + 1:pos + 1))) exit
            end if
            pos = pos + 1
        end do
        id = s(start:pos - 1)
    end function read_ident

    function read_number(s, n, pos) result(num)
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        character(len=:), allocatable :: num
        integer :: start
        start = pos
        do while (pos <= n)
            if (.not. (is_digit(s(pos:pos)) .or. s(pos:pos) == '.')) exit
            pos = pos + 1
        end do
        num = s(start:pos - 1)
    end function read_number

    ! ----------------------------------------------------------- arena builders

    integer function atom_noad(a, class, text, variant) result(id)
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: class, variant
        character(len=*), intent(in) :: text
        id = new_noad(a)
        a%noads(id)%kind = class
        a%noads(id)%atom_class = class
        a%noads(id)%nucleus%kind = FIELD_TEXT
        a%noads(id)%nucleus%text = text
        a%noads(id)%nucleus%variant = variant
    end function atom_noad

    integer function list_noad(a, class, head) result(id)
        !! An atom whose nucleus is a sub-list (a parenthesis-free group).
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: class, head
        id = new_noad(a)
        a%noads(id)%kind = class
        a%noads(id)%atom_class = class
        a%noads(id)%nucleus%kind = FIELD_LIST
        a%noads(id)%nucleus%list_id = head
    end function list_noad

    ! ------------------------------------------------------------------ parsing

    recursive subroutine parse_list(s, n, pos, a, stopset, head, stop_utf8)
        !! Parse a sequence of factors (with fraction binding) until end of
        !! input or a character in stopset. Returns the head noad id.
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        character(len=*), intent(in) :: stopset
        integer, intent(out) :: head
        character(len=*), intent(in), optional :: stop_utf8
        integer :: tail, fid, den, probe

        head = MATHLIST_NULL
        tail = MATHLIST_NULL
        do
            ! Let parse_factor see the separator whitespace.  Quoted Typst
            ! text uses it to preserve source spaces, but consuming it here
            ! loses the distinction between `"a" "b"` and `"a""b"`.
            ! Probe ahead only for end/stop characters, then parse from the
            ! original position so parse_factor can record the whitespace.
            probe = pos
            call skip_ws(s, n, probe, present(stop_utf8))
            if (probe > n) then
                pos = probe
                exit
            end if
            if (index(stopset, s(probe:probe)) > 0) then
                pos = probe
                exit
            end if
            if (present(stop_utf8)) then
                if (starts_with(s, n, probe, stop_utf8)) then
                    pos = probe
                    exit
                end if
            end if
            call parse_factor(s, n, pos, a, fid)
            if (fid == MATHLIST_NULL) then
                pos = pos + 1
                cycle
            end if
            ! Fraction binds the nearest factor on each side (Typst a/b).
            do
                probe = pos
                call skip_ws(s, n, probe)
                if (probe > n) exit
                if (s(probe:probe) /= '/') exit
                pos = probe + 1
                call parse_factor(s, n, pos, a, den)
                fid = make_frac(a, fid, den)
            end do
            if (head == MATHLIST_NULL) then
                head = fid
            else
                a%noads(tail)%next = fid
            end if
            tail = fid
        end do
    end subroutine parse_list

    pure logical function starts_with(s, n, pos, needle)
        character(len=*), intent(in) :: s, needle
        integer, intent(in) :: n, pos

        starts_with = .false.
        if (len(needle) == 0 .or. pos < 1 .or. pos + len(needle) - 1 > n) return
        starts_with = s(pos:pos + len(needle) - 1) == needle
    end function starts_with

    recursive subroutine fix_classes_recursive(a, head)
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: head
        integer :: cur, i

        if (head == MATHLIST_NULL) return
        call mlist_fix_classes(a, head)
        cur = head
        do while (cur /= MATHLIST_NULL)
            if (a%noads(cur)%nucleus%kind == FIELD_LIST) &
                call fix_classes_recursive(a, a%noads(cur)%nucleus%list_id)
            if (a%noads(cur)%sup%kind == FIELD_LIST) &
                call fix_classes_recursive(a, a%noads(cur)%sup%list_id)
            if (a%noads(cur)%sub%kind == FIELD_LIST) &
                call fix_classes_recursive(a, a%noads(cur)%sub%list_id)
            if (a%noads(cur)%num_id /= MATHLIST_NULL) &
                call fix_classes_recursive(a, a%noads(cur)%num_id)
            if (a%noads(cur)%den_id /= MATHLIST_NULL) &
                call fix_classes_recursive(a, a%noads(cur)%den_id)
            if (a%noads(cur)%body_id /= MATHLIST_NULL) &
                call fix_classes_recursive(a, a%noads(cur)%body_id)
            if (a%noads(cur)%index_id /= MATHLIST_NULL) &
                call fix_classes_recursive(a, a%noads(cur)%index_id)
            if (a%noads(cur)%kind == NOAD_MATRIX .and. &
                allocated(a%noads(cur)%matrix_cells)) then
                do i = 1, size(a%noads(cur)%matrix_cells)
                    if (a%noads(cur)%matrix_cells(i) /= MATHLIST_NULL) &
                        call fix_classes_recursive(a, a%noads(cur)%matrix_cells(i))
                end do
            end if
            cur = a%noads(cur)%next
        end do
    end subroutine fix_classes_recursive

    integer function make_frac(a, num, den, with_rule) result(id)
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: num, den
        logical, intent(in), optional :: with_rule
        integer :: num_body, den_body

        ! Parentheses around a slash operand are Typst grouping syntax, not
        ! delimiters. Keep ordinary parenthesized expressions visible, but
        ! lower `(a + b) / c` and `a / (b + c)` to fractions of the grouped
        ! lists. This is also what the external Typst renderer does for the
        ! showcase expression `(n (n+1)) / 2`.
        num_body = fraction_operand(a, num)
        den_body = fraction_operand(a, den)
        id = new_noad(a)
        a%noads(id)%kind = NOAD_FRAC
        a%noads(id)%atom_class = NOAD_INNER
        a%noads(id)%num_id = num_body
        a%noads(id)%den_id = den_body
        if (present(with_rule)) a%noads(id)%fraction_rule = with_rule
    end function make_frac

    integer function fraction_operand(a, id) result(body)
        !! Unwrap a plain parenthesis group used as a slash operand.
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id

        body = id
        if (id == MATHLIST_NULL) return
        if (a%noads(id)%kind /= NOAD_FENCE) return
        if (a%noads(id)%left_delim_cp /= iachar('(')) return
        if (a%noads(id)%right_delim_cp /= iachar(')')) return
        if (a%noads(id)%sup%kind /= FIELD_EMPTY) return
        if (a%noads(id)%sub%kind /= FIELD_EMPTY) return
        body = a%noads(id)%body_id
    end function fraction_operand

    recursive subroutine parse_factor(s, n, pos, a, id)
        !! One factor: a base atom/group/call plus any sub/superscripts.
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        integer, intent(out) :: id
        character(len=1) :: c
        character(len=:), allocatable :: txt
        logical :: is_sup
        logical :: leading_space, trailing_space, edge_found
        type(math_field_t) :: fld
        integer :: start_pos, probe

        id = MATHLIST_NULL
        start_pos = pos
        call skip_ws(s, n, pos)
        leading_space = pos > start_pos
        if (pos > n) return
        c = s(pos:pos)
        if (is_alpha(c)) then
            call parse_ident_factor(s, n, pos, a, id)
        else if (is_digit(c)) then
            id = atom_noad(a, NOAD_ORD, read_number(s, n, pos), MV_UPRIGHT)
        else if (c == '(') then
            id = parse_fence(s, n, pos, a, '(', ')')
        else if (c == '[') then
            id = parse_fence(s, n, pos, a, '[', ']')
        else if (c == '{') then
            id = parse_fence(s, n, pos, a, '{', '}')
        else if (starts_with(s, n, pos, char(226)//char(159)//char(168))) then
            id = parse_angle_fence(s, n, pos, a)
        else if (c == '"') then
            txt = read_quoted(s, n, pos)
            ! A quoted string is Typst text, not a named operator even when
            ! its contents happen to be "sin" or "log". Named operators are
            ! recognized only from the identifier/function syntax below.
            id = atom_noad(a, NOAD_ORD, txt, MV_UPRIGHT)
            trailing_space = pos <= n .and. is_space_char(s(pos:pos))
            a%noads(id)%text_run = .true.
            a%noads(id)%text_space_before = leading_space
            a%noads(id)%text_space_after = trailing_space
        else if (c == '_' .or. c == '^') then
            return
        else if (iachar(c) >= 128) then
            id = atom_noad(a, NOAD_ORD, read_utf8_char(s, n, pos), MV_ITALIC)
        else
            call parse_op(s, n, pos, a, id)
        end if
        if (id == MATHLIST_NULL) return

        ! Attach scripts (tight; allow optional spaces in source).
        do
            probe = pos
            call skip_ws(s, n, probe)
            if (probe > n) exit
            if (s(probe:probe) /= '_' .and. s(probe:probe) /= '^') exit
            pos = probe
            is_sup = s(pos:pos) == '^'
            pos = pos + 1
            call read_script_arg(s, n, pos, a, fld)
            if (is_sup) then
                a%noads(id)%sup = fld
            else
                a%noads(id)%sub = fld
            end if
        end do

        ! A style/function wrapper can hide a quoted text run from the
        ! separator scan above (`upright("a") upright("b")`).  Carry the
        ! whitespace at the factor boundary to the first/last quoted run in
        ! that wrapper.  Closing delimiters and argument separators are not
        ! text separators.
        if (leading_space) then
            edge_found = mark_text_edge(a, id, .true.)
            if (edge_found) a%noads(id)%text_space_before = .true.
        end if
        probe = pos
        call skip_ws(s, n, probe)
        if (probe > pos .and. probe <= n) then
            if (s(probe:probe) /= ')' .and. s(probe:probe) /= ',' .and. &
                s(probe:probe) /= ';') then
                edge_found = mark_text_edge(a, id, .false.)
                if (edge_found) a%noads(id)%text_space_after = .true.
            end if
        end if
    end subroutine parse_factor

    recursive logical function mark_text_edge(a, id, first) result(found)
        !! Mark the first or last quoted-text leaf reachable from a factor.
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: id
        logical, intent(in) :: first
        integer :: cur

        found = .false.
        cur = id
        if (cur == MATHLIST_NULL) return
        if (first) then
            if (a%noads(cur)%text_run) then
                a%noads(cur)%text_space_before = .true.
                found = .true.
                return
            end if
            if (a%noads(cur)%nucleus%kind == FIELD_LIST) then
                found = mark_text_edge(a, a%noads(cur)%nucleus%list_id, .true.)
                if (found) return
            end if
            if (a%noads(cur)%next /= MATHLIST_NULL) &
                found = mark_text_edge(a, a%noads(cur)%next, .true.)
        else
            if (a%noads(cur)%next /= MATHLIST_NULL) then
                found = mark_text_edge(a, a%noads(cur)%next, .false.)
                if (found) return
            end if
            if (a%noads(cur)%nucleus%kind == FIELD_LIST) then
                found = mark_text_edge(a, a%noads(cur)%nucleus%list_id, .false.)
                if (found) return
            end if
            if (a%noads(cur)%text_run) then
                a%noads(cur)%text_space_after = .true.
                found = .true.
            end if
        end if
    end function mark_text_edge

    function read_utf8_char(s, n, pos) result(ch)
        !! Consume one whole UTF-8 character (a literal Greek/symbol glyph) so
        !! its bytes never split into separate atoms.
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        character(len=:), allocatable :: ch
        integer :: nb, b
        b = iachar(s(pos:pos))
        if (b < 128) then
            nb = 1
        else if (b < 224) then
            nb = 2
        else if (b < 240) then
            nb = 3
        else
            nb = 4
        end if
        if (pos + nb - 1 > n) nb = 1
        ch = s(pos:pos + nb - 1)
        pos = pos + nb
    end function read_utf8_char

    function read_quoted(s, n, pos) result(txt)
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        character(len=:), allocatable :: txt
        integer :: start
        pos = pos + 1 ! opening quote
        start = pos
        do while (pos <= n)
            if (s(pos:pos) == '"') exit
            pos = pos + 1
        end do
        txt = s(start:pos - 1)
        if (pos <= n) pos = pos + 1 ! closing quote
    end function read_quoted

    recursive subroutine read_script_arg(s, n, pos, a, fld)
        !! Read the argument of `_`/`^`: a parenthesised invisible group or a
        !! single factor. Always returned as a FIELD_LIST.
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        type(math_field_t), intent(out) :: fld
        integer :: head, fid

        call skip_ws(s, n, pos)
        fld%kind = FIELD_EMPTY
        if (pos > n) return
        if (s(pos:pos) == '(') then
            pos = pos + 1
            call parse_list(s, n, pos, a, ')', head)
            if (pos <= n) pos = pos + 1 ! consume ')'
        else
            call parse_factor(s, n, pos, a, fid)
            head = fid
        end if
        if (head == MATHLIST_NULL) return
        fld%kind = FIELD_LIST
        fld%list_id = head
    end subroutine read_script_arg

    recursive function parse_fence(s, n, pos, a, open_c, close_c) result(id)
        !! Visible delimiter group: (...), [...], {...}.
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        character(len=1), intent(in) :: open_c, close_c
        integer :: id, head

        pos = pos + 1 ! opening delimiter
        call parse_list(s, n, pos, a, close_c, head)
        if (pos <= n) pos = pos + 1 ! closing delimiter
        if (open_c == '{') call classify_set_builder_bar(a, head)
        id = new_noad(a)
        a%noads(id)%kind = NOAD_FENCE
        a%noads(id)%atom_class = NOAD_INNER
        a%noads(id)%body_id = head
        a%noads(id)%left_delim_cp = delim_cp(open_c)
        a%noads(id)%right_delim_cp = delim_cp(close_c)
    end function parse_fence

    recursive function parse_angle_fence(s, n, pos, a) result(id)
        !! Literal angle delimiters are structural Typst delimiters, not
        !! italic UTF-8 text. A middle bar is classified as a relation inside
        !! the fence, matching `\langle ... \mid ... \rangle`.
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        integer :: id, head
        character(len=3) :: right_angle

        right_angle = char(226)//char(159)//char(169)
        pos = pos + 3
        call parse_list(s, n, pos, a, '', head, right_angle)
        if (starts_with(s, n, pos, right_angle)) pos = pos + 3
        call classify_set_builder_bar(a, head)
        id = fence_noad(a, 10216, 10217, head)
    end function parse_angle_fence

    subroutine classify_set_builder_bar(a, head)
        !! In a literal brace group Typst treats `|` as the relation in a
        !! set-builder expression (`{x | x > 0}`), not as an unspaced ord.
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: head
        integer :: cur

        cur = head
        do while (cur /= MATHLIST_NULL)
            if (.not. a%noads(cur)%text_run .and. &
                a%noads(cur)%nucleus%kind == FIELD_TEXT .and. &
                allocated(a%noads(cur)%nucleus%text)) then
                if (trim(a%noads(cur)%nucleus%text) == '|') then
                    a%noads(cur)%kind = NOAD_REL
                    a%noads(cur)%atom_class = NOAD_REL
                end if
            end if
            cur = a%noads(cur)%next
        end do
    end subroutine classify_set_builder_bar

    pure integer function delim_cp(c) result(cp)
        character(len=1), intent(in) :: c
        select case (c)
        case ('{'); cp = 123
        case ('}'); cp = 125
        case default; cp = iachar(c)
        end select
    end function delim_cp

    recursive subroutine parse_op(s, n, pos, a, id)
        !! Operators, relations, punctuation (single or multi-character).
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        integer, intent(out) :: id
        character(len=3) :: two
        character(len=1) :: c

        id = MATHLIST_NULL
        c = s(pos:pos)
        two = ''
        if (pos + 1 <= n) two = s(pos:pos + 1)
        ! Multi-character relations/arrows.
        select case (trim(two))
        case ('<='); id = atom_noad(a, NOAD_REL, 'leq', MV_SYMBOL); pos = pos + 2; return
        case ('>='); id = atom_noad(a, NOAD_REL, 'geq', MV_SYMBOL); pos = pos + 2; return
        case ('!='); id = atom_noad(a, NOAD_REL, 'neq', MV_SYMBOL); pos = pos + 2; return
        case ('->'); id = atom_noad(a, NOAD_REL, 'rightarrow', MV_SYMBOL); pos = pos + 2; return
        case ('=>'); id = atom_noad(a, NOAD_REL, 'Rightarrow', MV_SYMBOL); pos = pos + 2; return
        case (':='); id = atom_noad(a, NOAD_REL, 'coloneq', MV_SYMBOL); pos = pos + 2; return
        case ('approx'); continue
        end select
        ! Single characters.
        select case (c)
        case ('+', '-'); id = atom_noad(a, NOAD_BIN, c, MV_UPRIGHT)
        case ('*'); id = atom_noad(a, NOAD_BIN, 'cdot', MV_SYMBOL)
        case ('='); id = atom_noad(a, NOAD_REL, '=', MV_UPRIGHT)
        case ('<', '>'); id = atom_noad(a, NOAD_REL, c, MV_UPRIGHT)
        case (','); id = atom_noad(a, NOAD_PUNCT, ',', MV_UPRIGHT)
        case (';'); id = atom_noad(a, NOAD_PUNCT, ';', MV_UPRIGHT)
        case ('.'); id = atom_noad(a, NOAD_ORD, '.', MV_UPRIGHT)
        case ('|'); id = atom_noad(a, NOAD_ORD, '|', MV_UPRIGHT)
        case ('!'); id = atom_noad(a, NOAD_CLOSE, '!', MV_UPRIGHT)
        case default; id = atom_noad(a, NOAD_ORD, c, MV_UPRIGHT)
        end select
        pos = pos + 1
    end subroutine parse_op

    recursive subroutine parse_ident_factor(s, n, pos, a, id)
        !! An identifier: a function call (name immediately followed by `(`),
        !! a known symbol, or a variable name.
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        integer, intent(out) :: id
        character(len=:), allocatable :: ident, canon
        integer :: class

        ident = read_ident(s, n, pos)
        if (pos <= n) then
            if (s(pos:pos) == '(' .and. is_function(ident)) then
                call parse_call(ident, s, n, pos, a, id)
                return
            end if
        end if
        if (len(ident) == 1) then
            id = atom_noad(a, NOAD_ORD, ident, MV_ITALIC)
            return
        end if
        if (ident == 'dif') then
            id = atom_noad(a, NOAD_ORD, 'd', MV_UPRIGHT)
            return
        end if
        if (ident == 'div') then
            id = vector_calculus_noad(a, 'cdot')
            return
        end if
        if (ident == 'curl') then
            id = vector_calculus_noad(a, 'times')
            return
        end if
        if (is_named_operator(ident)) then
            id = atom_noad(a, NOAD_OP, ident, MV_UPRIGHT)
            return
        end if
        call lookup_symbol(ident, canon, class)
        if (len(canon) > 0) then
            id = atom_noad(a, class, canon, MV_SYMBOL)
        else
            id = atom_noad(a, NOAD_ORD, ident, MV_UPRIGHT)
        end if
    end subroutine parse_ident_factor

    pure logical function is_function(name) result(yes)
        character(len=*), intent(in) :: name
        select case (name)
        case ('sqrt', 'root', 'abs', 'norm', 'floor', 'ceil', 'expval', &
                'iprod', 'braket', 'bold', 'upright', 'italic', 'bb', 'cal', &
                'vb', 'vu', 'dv', 'pdv', 'dd', 'cancel', 'underbrace', &
                'overbrace', 'underline', 'overline', 'op', 'hat', 'vec', 'bar', &
                'dot', 'tilde', 'sin', 'cos', 'tan', 'cot', 'sec', 'csc', &
                'sinh', 'cosh', 'tanh', 'coth', 'arcsin', 'arccos', 'arctan', &
                'ln', 'log', 'lg', 'exp', 'deg', 'dim', 'hom', 'ker', 'arg', &
                'gcd', 'det', 'lim', 'limsup', 'liminf', 'max', 'min', 'sup', &
                'inf', 'binom', 'dbinom', 'tbinom', 'mat', 'cases')
            yes = .true.
        case default
            yes = .false.
        end select
    end function is_function

    recursive subroutine parse_call(name, s, n, pos, a, id)
        !! Parse `name(arg1, arg2, ...)` and build the matching IR node.
        character(len=*), intent(in) :: name
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        integer, intent(out) :: id
        integer, allocatable :: args(:)
        integer :: nargs

        if (name == 'mat') then
            call parse_mat_call(s, n, pos, a, id)
            return
        end if

        allocate (args(8))
        pos = pos + 1 ! consume '('
        nargs = 0
        do
            if (nargs >= size(args)) call grow_ints(args)
            nargs = nargs + 1
            call parse_list(s, n, pos, a, ',)', args(nargs))
            call skip_ws(s, n, pos)
            if (pos <= n) then
                if (s(pos:pos) == ',') then
                    pos = pos + 1
                    cycle
                end if
            end if
            exit
        end do
        if (pos <= n) then
            if (s(pos:pos) == ')') pos = pos + 1
        end if
        call dispatch_func(name, a, args, nargs, id)
    end subroutine parse_call

    recursive subroutine parse_mat_call(s, n, pos, a, id)
        !! Parse Typst's `mat(cell, cell; next, row)` syntax. Semicolons end
        !! rows, commas end cells, and each cell is lowered independently into
        !! the shared value IR.
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        type(math_arena_t), intent(inout) :: a
        integer, intent(out) :: id
        integer, allocatable :: cells(:), row_lengths(:), flat(:)
        integer :: cell_count, row_count, current_row, cell, r, c, cursor
        integer :: ncols

        allocate (cells(8), row_lengths(4))
        cell_count = 0
        row_count = 0
        current_row = 0
        pos = pos + 1 ! consume '('
        do
            call parse_list(s, n, pos, a, ',;&)', cell, stop_utf8='&')
            call append_int(cells, cell_count, cell)
            current_row = current_row + 1
            call skip_ws(s, n, pos, .true.)
            if (pos > n) then
                call append_int(row_lengths, row_count, current_row)
                exit
            end if
            select case (s(pos:pos))
            case (',', '&')
                pos = pos + 1
            case (';')
                pos = pos + 1
                call append_int(row_lengths, row_count, current_row)
                current_row = 0
            case (')')
                pos = pos + 1
                call append_int(row_lengths, row_count, current_row)
                exit
            case default
                ! A malformed separator should not make the reader loop.
                pos = pos + 1
            end select
        end do

        ncols = 0
        do r = 1, row_count
            ncols = max(ncols, row_lengths(r))
        end do
        if (row_count <= 0 .or. ncols <= 0) then
            id = matrix_noad(a, cells(1:0), 0, 0, .false., .false.)
            return
        end if
        allocate (flat(row_count*ncols))
        flat = MATHLIST_NULL
        cursor = 0
        do r = 1, row_count
            do c = 1, row_lengths(r)
                cursor = cursor + 1
                flat((r - 1)*ncols + c) = cells(cursor)
            end do
        end do
        id = matrix_noad(a, flat, row_count, ncols, .false., .false.)
    end subroutine parse_mat_call

    subroutine append_int(values, count, value)
        integer, allocatable, intent(inout) :: values(:)
        integer, intent(inout) :: count
        integer, intent(in) :: value
        integer, allocatable :: grown(:)
        integer :: capacity

        if (count >= size(values)) then
            capacity = max(8, 2*size(values))
            allocate (grown(capacity))
            grown(1:count) = values(1:count)
            call move_alloc(grown, values)
        end if
        count = count + 1
        values(count) = value
    end subroutine append_int

    subroutine grow_ints(values)
        integer, allocatable, intent(inout) :: values(:)
        integer, allocatable :: grown(:)
        integer :: capacity

        capacity = max(8, 2*size(values))
        allocate (grown(capacity))
        grown(1:size(values)) = values
        call move_alloc(grown, values)
    end subroutine grow_ints

    subroutine skip_to_close(s, n, pos)
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        integer :: depth
        depth = 1
        do while (pos <= n .and. depth > 0)
            if (s(pos:pos) == '(') depth = depth + 1
            if (s(pos:pos) == ')') depth = depth - 1
            pos = pos + 1
        end do
        if (pos > 1) pos = pos - 1
    end subroutine skip_to_close

    recursive subroutine dispatch_func(name, a, args, nargs, id)
        !! Build the IR node for a recognised math function.
        character(len=*), intent(in) :: name
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: args(:), nargs
        integer, intent(out) :: id
        integer :: a1, a2, order, numerator, denominator

        a1 = MATHLIST_NULL
        a2 = MATHLIST_NULL
        if (nargs >= 1) a1 = args(1)
        if (nargs >= 2) a2 = args(2)
        select case (name)
        case ('sqrt')
            id = radical_noad(a, a1)
        case ('root')
            id = radical_noad(a, a2, a1)
        case ('abs')
            id = fence_noad(a, 124, 124, a1)
        case ('norm')
            id = fence_noad(a, 8214, 8214, a1)
        case ('floor')
            id = fence_noad(a, 8970, 8971, a1)
        case ('ceil')
            id = fence_noad(a, 8968, 8969, a1)
        case ('expval')
            id = fence_noad(a, 10216, 10217, a1)
        case ('iprod', 'braket')
            id = fence_noad(a, 10216, 10217, join_args(a, args, nargs))
        case ('bold', 'vb', 'vu')
            call set_variant(a, a1, MV_BOLD)
            id = list_noad(a, NOAD_ORD, a1)
        case ('upright', 'op')
            call set_variant(a, a1, MV_UPRIGHT)
            id = list_noad(a, NOAD_ORD, a1)
        case ('italic')
            call set_variant(a, a1, MV_ITALIC)
            id = list_noad(a, NOAD_ORD, a1)
        case ('bb')
            call set_variant(a, a1, MV_BB)
            id = list_noad(a, NOAD_ORD, a1)
        case ('cal')
            call set_variant(a, a1, MV_CAL)
            id = list_noad(a, NOAD_ORD, a1)
        case ('sin', 'cos', 'tan', 'cot', 'sec', 'csc', 'sinh', 'cosh', &
                'tanh', 'coth', 'arcsin', 'arccos', 'arctan', 'ln', 'log', &
                'lg', 'exp', 'deg', 'dim', 'hom', 'ker', 'arg', 'gcd', 'det', &
                'lim', 'limsup', 'liminf', 'max', 'min', 'sup', 'inf')
            id = function_noad(a, name, a1)
        case ('dv')
            id = make_frac(a, diff_num(a, 'd', a1), diff_num(a, 'd', a2))
        case ('pdv')
            order = arg3(args, nargs)
            numerator = pdiff_num(a, a1, order)
            denominator = pdiff_den(a, a2, order)
            id = make_frac(a, numerator, denominator)
        case ('binom', 'dbinom', 'tbinom')
            id = binom_noad(a, args, nargs)
        case ('vec')
            id = vector_noad(a, args, nargs)
        case ('cases')
            id = cases_noad(a, args, nargs)
        case ('dd')
            id = list_noad(a, NOAD_ORD, diff_num(a, 'd', a1))
        case ('cancel', 'underbrace', 'overbrace', 'underline', 'overline')
            id = list_noad(a, NOAD_ORD, a1)
        case ('hat')
            id = accent_noad(a, a1, 710) ! U+02C6 modifier circumflex
        case ('bar')
            id = accent_noad(a, a1, 175) ! U+00AF macron
        case ('dot')
            id = accent_noad(a, a1, 729) ! U+02D9 dot above
        case ('tilde')
            id = accent_noad(a, a1, 732) ! U+02DC small tilde
        case default
            id = list_noad(a, NOAD_ORD, a1)
        end select
    end subroutine dispatch_func

    integer function binom_noad(a, args, nargs) result(id)
        !! Typst's binom is a vertical numerator/denominator stack without a
        !! rule, enclosed by stretchy parentheses. Additional lower arguments
        !! are comma-separated by Typst's variadic binom element.
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: args(:), nargs
        integer :: upper, lower, frac

        upper = MATHLIST_NULL
        lower = MATHLIST_NULL
        if (nargs >= 1) upper = args(1)
        if (nargs >= 2) lower = join_args(a, args(2:nargs), nargs - 1)
        frac = make_frac(a, upper, lower, .false.)
        id = fence_noad(a, iachar('('), iachar(')'), frac)
    end function binom_noad

    integer function vector_noad(a, args, nargs) result(id)
        !! Typst's vec is a one-column matrix with parenthesis delimiters.
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: args(:), nargs
        integer, allocatable :: cells(:)

        if (nargs > 0) then
            allocate (cells(nargs))
            cells = args(1:nargs)
        else
            allocate (cells(0))
        end if
        id = matrix_noad(a, cells, nargs, 1, .false., .true.)
    end function vector_noad

    integer function cases_noad(a, args, nargs) result(id)
        !! Typst's cases is a one-column table with a left brace and no close.
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: args(:), nargs
        integer, allocatable :: cells(:)

        if (nargs > 0) then
            allocate (cells(nargs))
            cells = args(1:nargs)
        else
            allocate (cells(0))
        end if
        id = matrix_noad(a, cells, nargs, 1, .true., .false.)
    end function cases_noad

    integer function matrix_noad(a, cells, nrows, ncols, is_cases, is_vector) result(id)
        !! Store a row-major table in the value IR. Each entry is a noad-list
        !! head; zero denotes an empty cell.
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: cells(:), nrows, ncols
        logical, intent(in) :: is_cases, is_vector

        id = new_noad(a)
        a%noads(id)%kind = NOAD_MATRIX
        a%noads(id)%atom_class = NOAD_INNER
        a%noads(id)%matrix_nrows = nrows
        a%noads(id)%matrix_ncols = ncols
        a%noads(id)%matrix_cases = is_cases
        a%noads(id)%matrix_vector = is_vector
        a%noads(id)%left_delim_cp = merge(iachar('{'), iachar('('), is_cases)
        a%noads(id)%right_delim_cp = merge(0, iachar(')'), is_cases)
        if (size(cells) > 0) then
            allocate (a%noads(id)%matrix_cells(size(cells)))
            a%noads(id)%matrix_cells = cells
        end if
    end function matrix_noad

    integer function function_noad(a, name, arg) result(id)
        !! A standard named function such as sin(x): an upright operator name
        !! followed by visible argument fences. The operator is kept as a
        !! distinct NOAD_OP so the shared spacing table supplies operator glue.
        type(math_arena_t), intent(inout) :: a
        character(len=*), intent(in) :: name
        integer, intent(in) :: arg
        integer :: op, parens

        op = atom_noad(a, NOAD_OP, name, MV_UPRIGHT)
        parens = fence_noad(a, iachar('('), iachar(')'), arg)
        ! A function's argument fence is an opening atom for spacing purposes:
        ! `sin(x)` has no OP-INNER glue before the parenthesis. Keep the
        ! stretchable fence geometry, but expose the opening class to layout.
        a%noads(parens)%atom_class = NOAD_OPEN
        a%noads(op)%next = parens
        id = list_noad(a, NOAD_ORD, op)
    end function function_noad

    pure logical function is_named_operator(name) result(yes)
        character(len=*), intent(in) :: name
        select case (trim(name))
        case ('sin', 'cos', 'tan', 'cot', 'sec', 'csc', 'sinh', 'cosh', &
                'tanh', 'coth', 'arcsin', 'arccos', 'arctan', 'ln', 'log', &
                'lg', 'exp', 'deg', 'dim', 'hom', 'ker', 'arg', 'gcd', 'det', &
                'lim', 'limsup', 'liminf', 'max', 'min', 'sup', 'inf')
            yes = .true.
        case default
            yes = .false.
        end select
    end function is_named_operator

    integer function accent_noad(a, body, cp) result(id)
        !! An accented atom: the accent codepoint cp drawn over the body list.
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: body, cp
        id = new_noad(a)
        a%noads(id)%kind = NOAD_ACC
        a%noads(id)%atom_class = NOAD_ORD
        a%noads(id)%body_id = body
        a%noads(id)%accent_cp = cp
    end function accent_noad

    integer function arg3(args, nargs) result(h)
        integer, intent(in) :: args(:), nargs
        h = MATHLIST_NULL
        if (nargs >= 3) h = args(3)
    end function arg3

    integer function radical_noad(a, body, degree) result(id)
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: body
        integer, intent(in), optional :: degree
        id = new_noad(a)
        a%noads(id)%kind = NOAD_RADICAL
        a%noads(id)%atom_class = NOAD_ORD
        a%noads(id)%body_id = body
        if (present(degree)) a%noads(id)%index_id = degree
    end function radical_noad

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

    integer function join_args(a, args, nargs) result(head)
        !! Concatenate arg lists separated by a comma punct atom.
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: args(:), nargs
        integer :: i, tail, comma
        head = MATHLIST_NULL
        tail = MATHLIST_NULL
        do i = 1, nargs
            if (args(i) == MATHLIST_NULL) cycle
            if (tail /= MATHLIST_NULL) then
                comma = atom_noad(a, NOAD_PUNCT, ',', MV_UPRIGHT)
                a%noads(tail)%next = comma
                tail = comma
            end if
            if (head == MATHLIST_NULL) head = args(i)
            if (tail /= MATHLIST_NULL) a%noads(tail)%next = args(i)
            tail = list_tail(a, args(i))
        end do
    end function join_args

    integer function list_tail(a, head) result(t)
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: head
        t = head
        if (t == MATHLIST_NULL) return
        do while (a%noads(t)%next /= MATHLIST_NULL)
            t = a%noads(t)%next
        end do
    end function list_tail

    integer function diff_num(a, dchar, body) result(head)
        !! Build "d <body>" with an upright differential.
        type(math_arena_t), intent(inout) :: a
        character(len=*), intent(in) :: dchar
        integer, intent(in) :: body
        integer :: d
        d = atom_noad(a, NOAD_ORD, dchar, MV_UPRIGHT)
        a%noads(d)%next = body
        head = d
    end function diff_num

    integer function vector_calculus_noad(a, op) result(id)
        !! Build `div`/`curl` as nabla followed by dot/cross.
        type(math_arena_t), intent(inout) :: a
        character(len=*), intent(in) :: op
        integer :: nabla, product

        nabla = atom_noad(a, NOAD_ORD, 'nabla', MV_SYMBOL)
        product = atom_noad(a, NOAD_BIN, op, MV_SYMBOL)
        a%noads(nabla)%next = product
        id = list_noad(a, NOAD_ORD, nabla)
    end function vector_calculus_noad

    integer function pdiff_num(a, body, order) result(head)
        !! Build "partial <body>" with an optional order superscript on the
        !! partial sign (pdv(f,x,2) -> partial^2).
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: body, order
        integer :: d
        d = atom_noad(a, NOAD_ORD, 'partial', MV_SYMBOL)
        if (order /= MATHLIST_NULL) then
            a%noads(d)%sup%kind = FIELD_LIST
            a%noads(d)%sup%list_id = order
        end if
        a%noads(d)%next = body
        head = d
    end function pdiff_num

    recursive subroutine set_variant(a, head, variant)
        !! Set the math variant on every text field reachable from head.
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: head, variant
        integer :: cur, i
        cur = head
        do while (cur /= MATHLIST_NULL)
            call set_field_variant(a, a%noads(cur)%nucleus, variant)
            call set_field_variant(a, a%noads(cur)%sup, variant)
            call set_field_variant(a, a%noads(cur)%sub, variant)
            if (a%noads(cur)%num_id /= MATHLIST_NULL) &
                call set_variant(a, a%noads(cur)%num_id, variant)
            if (a%noads(cur)%den_id /= MATHLIST_NULL) &
                call set_variant(a, a%noads(cur)%den_id, variant)
            if (a%noads(cur)%body_id /= MATHLIST_NULL) &
                call set_variant(a, a%noads(cur)%body_id, variant)
            if (a%noads(cur)%index_id /= MATHLIST_NULL) &
                call set_variant(a, a%noads(cur)%index_id, variant)
            if (a%noads(cur)%kind == NOAD_MATRIX .and. &
                allocated(a%noads(cur)%matrix_cells)) then
                do i = 1, size(a%noads(cur)%matrix_cells)
                    if (a%noads(cur)%matrix_cells(i) /= MATHLIST_NULL) &
                        call set_variant(a, a%noads(cur)%matrix_cells(i), variant)
                end do
            end if
            cur = a%noads(cur)%next
        end do
    end subroutine set_variant

    recursive subroutine set_field_variant(a, fld, variant)
        type(math_arena_t), intent(inout) :: a
        type(math_field_t), intent(inout) :: fld
        integer, intent(in) :: variant

        if (fld%kind == FIELD_TEXT) then
            if (fld%variant /= MV_SYMBOL) fld%variant = variant
        else if (fld%kind == FIELD_LIST) then
            if (fld%list_id /= MATHLIST_NULL) &
                call set_variant(a, fld%list_id, variant)
        end if
    end subroutine set_field_variant

    integer function pdiff_den(a, body, order) result(head)
        !! Build `partial body^order` for a higher-order denominator.
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: body, order
        integer :: d, grouped

        d = atom_noad(a, NOAD_ORD, 'partial', MV_SYMBOL)
        if (order /= MATHLIST_NULL) then
            grouped = list_noad(a, NOAD_ORD, body)
            a%noads(grouped)%sup%kind = FIELD_LIST
            a%noads(grouped)%sup%list_id = order
            a%noads(d)%next = grouped
        else
            a%noads(d)%next = body
        end if
        head = d
    end function pdiff_den

    subroutine lookup_symbol(name, canon, class)
        !! Map a Typst symbol identifier to a canonical symbol name (resolved by
        !! the shared symbol table at layout time) and an atom class. The table
        !! is shared with the math source transpiler; see fortmath_names.
        character(len=*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: canon
        integer, intent(out) :: class

        ! Typst uses the short names `union` and `inter` for ordinary union
        ! and intersection operators. Their scripts are side scripts, unlike
        ! TeX's explicit bigcup/bigcap operators.
        select case (trim(name))
        case ('union')
            canon = 'cup'
            class = NOAD_BIN
        case ('inter')
            canon = 'cap'
            class = NOAD_BIN
        case default
            call typst_name_to_latex(name, canon, class)
        end select
    end subroutine lookup_symbol

end module fortmath_typst

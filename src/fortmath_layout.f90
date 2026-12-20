module fortmath_layout
    !! A noad list laid out as a box of positioned glyphs and rules, from the
    !! MATH table of an OpenType math font: the rules of TeX's Appendix G with
    !! the font's constants in place of TeX's font parameters, as LuaTeX and
    !! MathML Core set them. Lengths are points; y grows downwards from the
    !! box's baseline. Glyphs are glyph indices of the math font, so size
    !! variants and the parts of stretched delimiters need no code point.
    use iso_fortran_env, only: dp => real64
    use fortstd, only: utf8_next
    use fortfont, only: font_t, font_glyph_index, font_advance_units, font_glyph_extents, &
        font_math_constant, font_math_italics_correction, font_math_top_accent, &
        font_math_extended_shape, font_math_kern, font_math_variants, font_math_assembly, &
        font_math_min_overlap, math_part_t
    use fortfont_math
    use fortmath_list, only: math_arena_t, math_field_t, MATHLIST_NULL, FIELD_EMPTY, FIELD_CHAR, &
        FIELD_LIST, FIELD_TEXT, NOAD_ORD, NOAD_OP, NOAD_BIN, NOAD_REL, NOAD_OPEN, NOAD_CLOSE, &
        NOAD_PUNCT, NOAD_INNER, NOAD_FRAC, NOAD_RADICAL, NOAD_ACC, NOAD_OVER, NOAD_MATRIX, &
        NOAD_FENCE, NOAD_STYLE, NOAD_GLUE, MS_DISPLAY, MS_TEXT, MS_SCRIPT, MS_SCRIPTSCRIPT, &
        MV_ITALIC, MV_UPRIGHT, MV_BOLD, MV_BOLDITALIC, MV_CAL, MV_BB, MV_FRAK, MV_SANS, MV_MONO, &
        MV_SYMBOL
    use fortmath_symbols, only: symbol_lookup
    implicit none
    private
    public :: math_layout, math_box_t, math_item_t, math_options_t, math_styled

    integer, parameter, public :: MATH_ITEM_GLYPH = 1, MATH_ITEM_RULE = 2, MATH_ITEM_TEXT = 3

    abstract interface
        subroutine text_measure(text, size, w, asc, desc)
            !! The advance, height and depth in points of text set in the
            !! document's text font at `size` points.
            import :: dp
            character(*), intent(in) :: text
            real(dp), intent(in) :: size
            real(dp), intent(out) :: w, asc, desc
        end subroutine text_measure
    end interface

    type :: math_item_t
        !! A glyph with its origin at (x, y) and advance w, a rule with its
        !! top left corner at (x, y) and size w by h, or text in the text
        !! font with its baseline starting at (x, y).
        integer :: kind = MATH_ITEM_GLYPH
        integer :: glyph = 0
        ! the character the glyph shows, 0 for parts of stretched glyphs
        integer :: codepoint = 0
        real(dp) :: x = 0, y = 0, size = 0, w = 0, h = 0
        character(len=:), allocatable :: text
    end type math_item_t

    type :: math_box_t
        real(dp) :: w = 0, asc = 0, desc = 0
        ! a single glyph: its italic correction and where accents attach
        real(dp) :: italic = 0, accent = -1
        integer :: glyph = 0
        logical :: extended = .false.
        integer :: n = 0
        type(math_item_t), allocatable :: items(:)
    end type math_box_t

    type :: math_options_t
        !! Choices where typesetters differ. Defaults are TeX's.
        ! a stretched delimiter covers this share of the formula it encloses,
        ! less at most `shortfall` ems (TeX's \delimiterfactor, \delimitershortfall)
        real(dp) :: delimiter_factor = 0.901_dp, delimiter_shortfall = 0.5_dp
        ! the delimiter's height measured against the formula's height and
        ! depth together (Word), not twice its larger extent from the axis
        logical :: delimiter_extent = .false.
        ! space on both sides of a fraction (TeX's \nulldelimiterspace), ems
        real(dp) :: fraction_pad = 0.12_dp
        ! matrices: gap between columns and least height and depth of a row, ems
        real(dp) :: column_gap = 1.0_dp, row_height = 0.84_dp, row_depth = 0.36_dp
        ! matrices: rows at least this far from baseline to baseline (ems),
        ! the matrix as high as its ink, instead of rows of least height and
        ! depth (Word); 0 for the latter
        real(dp) :: row_pitch = 0
        ! display operators at least DelimitedSubFormulaMinHeight tall too, as
        ! Word sets them (Cambria Math: the sum's and the integral's second
        ! size variants), not only DisplayOperatorMinHeight
        logical :: display_variant = .false.
        ! capital Greek letters italic (ISO style) instead of upright (TeX style)
        logical :: italic_capital_greek = .false.
        ! text runs (normal text in Office, quoted text in Typst) measured
        ! in the document's text font; without it they are set upright in
        ! the math font
        procedure(text_measure), pointer, nopass :: measure => null()
        ! a formula between grown delimiters spaces as an inner atom (TeX's
        ! \left...\right), else as an ordinary one (Word)
        logical :: inner_fences = .true.
    end type math_options_t

    type :: ctx_t
        real(dp) :: upem = 1000
        real(dp) :: base = 10 ! text size, points
        type(math_options_t) :: opt
    end type ctx_t

    ! spaces between atoms: 0 none, 1 thin, 2 medium, 3 thick; negative only
    ! in display and text styles (TeXbook chapter 18), 9 impossible pairs
    integer, parameter :: SPACING(0:7, 0:7) = reshape([ &
        0, 1, -2, -3, 0, 0, 0, -1, &
        1, 1, 9, -3, 0, 0, 0, -1, &
        -2, -2, 9, 9, -2, 9, 9, -2, &
        -3, -3, 9, 0, -3, 0, 0, -3, &
        0, 0, 9, 0, 0, 0, 0, 0, &
        0, 1, -2, -3, 0, 0, 0, -1, &
        -1, -1, 9, -1, -1, -1, -1, -1, &
        -1, 1, -2, -3, -1, 0, -1, -1], [8, 8])

    ! thin, medium and thick spaces in mu (1/18 em)
    real(dp), parameter :: MU_SPACES(3) = [3.0_dp, 4.0_dp, 5.0_dp]

contains

    subroutine math_layout(font, a, head, sz, display, box, options)
        !! The formula of list `head` at `sz` points in display or text style.
        type(font_t), intent(in) :: font
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: head
        real(dp), intent(in) :: sz
        logical, intent(in) :: display
        type(math_box_t), intent(out) :: box
        type(math_options_t), intent(in), optional :: options
        type(ctx_t) :: cx
        cx%upem = real(font%sfnt%units_per_em, dp)
        cx%base = sz
        if (present(options)) cx%opt = options
        if (display) then
            call layout_list(font, cx, a, head, MS_DISPLAY, box)
        else
            call layout_list(font, cx, a, head, MS_TEXT, box)
        end if
    end subroutine math_layout

    ! --- styles and sizes ---------------------------------------------------

    real(dp) function style_size(font, cx, style) result(s)
        type(font_t), intent(in) :: font
        type(ctx_t), intent(in) :: cx
        integer, intent(in) :: style
        s = cx%base
        if (style >= MS_SCRIPTSCRIPT) then
            s = s * pct(font, MATH_SCRIPT_SCRIPT_PERCENT_SCALE_DOWN, 50)
        else if (style >= MS_SCRIPT) then
            s = s * pct(font, MATH_SCRIPT_PERCENT_SCALE_DOWN, 70)
        end if
    end function style_size

    real(dp) function pct(font, which, fallback)
        type(font_t), intent(in) :: font
        integer, intent(in) :: which, fallback
        integer :: v
        v = font_math_constant(font, which)
        if (v <= 0) v = fallback
        pct = v / 100.0_dp
    end function pct

    real(dp) function k(font, cx, which, style)
        !! A MATH constant in points at the sz of `style`.
        type(font_t), intent(in) :: font
        type(ctx_t), intent(in) :: cx
        integer, intent(in) :: which, style
        k = font_math_constant(font, which) * style_size(font, cx, style) / cx%upem
    end function k

    pure logical function cramped(style)
        integer, intent(in) :: style
        cramped = mod(style, 2) == 1
    end function cramped

    pure integer function sup_style(style)
        integer, intent(in) :: style
        if (style < MS_SCRIPT) then
            sup_style = MS_SCRIPT + mod(style, 2)
        else
            sup_style = MS_SCRIPTSCRIPT + mod(style, 2)
        end if
    end function sup_style

    pure integer function sub_style(style)
        integer, intent(in) :: style
        sub_style = ior(sup_style(style), 1)
    end function sub_style

    pure integer function num_style(style)
        integer, intent(in) :: style
        if (style < MS_TEXT) then
            num_style = MS_TEXT + mod(style, 2)
        else
            num_style = sup_style(style)
        end if
    end function num_style

    pure integer function den_style(style)
        integer, intent(in) :: style
        den_style = ior(num_style(style), 1)
    end function den_style

    ! --- lists --------------------------------------------------------------

    recursive subroutine layout_list(font, cx, a, head, style0, box)
        !! An hlist: the noads side by side with the spaces between their
        !! classes, binary operators without operands made ordinary (TeXbook
        !! rules 5 and 6).
        type(font_t), intent(in) :: font
        type(ctx_t), intent(in) :: cx
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: head, style0
        type(math_box_t), intent(out) :: box
        type(math_box_t), allocatable :: boxes(:)
        integer, allocatable :: cls(:), styles(:)
        integer :: id, n, j, prev, style, sp, last
        real(dp) :: mu
        n = 0
        id = head
        do while (id /= MATHLIST_NULL)
            n = n + 1
            id = a%noads(id)%next
        end do
        allocate (boxes(n), cls(n), styles(n))
        style = style0
        n = 0
        id = head
        do while (id /= MATHLIST_NULL)
            if (a%noads(id)%kind == NOAD_STYLE) then
                ! the rest of the list no larger than that style, cramped if
                ! either is (Office sets the elements of a delimiter with
                ! separators as inline math, also in display equations)
                style = ior(max(style, a%noads(id)%style), iand(ior(style, a%noads(id)%style), 1))
            else
                n = n + 1
                call layout_noad(font, cx, a, id, style, boxes(n), cls(n))
                styles(n) = style
            end if
            id = a%noads(id)%next
        end do
        prev = 0
        do j = 1, n
            if (cls(j) < 0) cycle
            if (cls(j) == NOAD_BIN) then
                if (prev == 0) then
                    cls(j) = NOAD_ORD
                else if (any(cls(prev) == [NOAD_BIN, NOAD_OP, NOAD_REL, NOAD_OPEN, NOAD_PUNCT])) then
                    cls(j) = NOAD_ORD
                end if
            else if (any(cls(j) == [NOAD_REL, NOAD_CLOSE, NOAD_PUNCT]) .and. prev > 0) then
                if (cls(prev) == NOAD_BIN) cls(prev) = NOAD_ORD
            end if
            prev = j
        end do
        if (prev > 0) then
            if (cls(prev) == NOAD_BIN) cls(prev) = NOAD_ORD
        end if
        prev = 0
        last = 0
        do j = 1, n
            if (prev > 0 .and. cls(j) >= 0) then
                sp = SPACING(cls(j), cls(prev))
                if (sp < 0 .and. styles(j) < MS_SCRIPT) sp = -sp
                if (sp > 0 .and. sp < 9) then
                    mu = style_size(font, cx, styles(j)) / 18.0_dp
                    box%w = box%w + mu * MU_SPACES(sp)
                end if
            end if
            call place(box, boxes(j), box%w, 0.0_dp)
            box%w = box%w + boxes(j)%w
            if (cls(j) >= 0) prev = j
            last = j
        end do
        if (n == 1) then
            box%italic = boxes(1)%italic
            box%glyph = boxes(1)%glyph
            box%accent = boxes(1)%accent
            box%extended = boxes(1)%extended
        end if
    end subroutine layout_list

    recursive subroutine layout_noad(font, cx, a, id, style, box, cls)
        !! One noad with its scripts; cls its class for spacing.
        type(font_t), intent(in) :: font
        type(ctx_t), intent(in) :: cx
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id, style
        type(math_box_t), intent(out) :: box
        integer, intent(out) :: cls
        type(math_box_t) :: nuc, sup, sub
        integer :: fcls
        logical :: named_limits, op_limits
        logical :: op, limits
        cls = a%noads(id)%atom_class
        if (cls < 0 .or. cls > 7) cls = NOAD_ORD
        op = .false.
        op_limits = .false.
        select case (a%noads(id)%kind)
        case (NOAD_FRAC)
            call layout_fraction(font, cx, a, id, style, nuc)
            cls = NOAD_INNER
        case (NOAD_RADICAL)
            call layout_radical(font, cx, a, id, style, nuc)
        case (NOAD_ACC)
            call layout_accent(font, cx, a, id, style, nuc)
        case (NOAD_OVER)
            call layout_over(font, cx, a, id, style, nuc)
        case (NOAD_MATRIX)
            call layout_matrix(font, cx, a, id, style, nuc)
        case (NOAD_FENCE)
            call layout_fence(font, cx, a, id, style, nuc)
            cls = merge(NOAD_INNER, NOAD_ORD, cx%opt%inner_fences)
        case (NOAD_GLUE)
            nuc%w = 0
            cls = -1
        case default
            call layout_field(font, cx, a, a%noads(id)%nucleus, style, nuc, fcls, named_limits, &
                a%noads(id)%text_run)
            if (a%noads(id)%kind <= NOAD_INNER) cls = a%noads(id)%kind
            if (cls == NOAD_ORD) cls = fcls
            op = cls == NOAD_OP
            if (op) call large_operator(font, cx, style, nuc)
            if (named_limits) op_limits = .true.
        end select
        if (a%noads(id)%sup%kind == FIELD_EMPTY .and. a%noads(id)%sub%kind == FIELD_EMPTY) then
            box = nuc
            return
        end if
        if (a%noads(id)%sup%kind /= FIELD_EMPTY) &
            call layout_field(font, cx, a, a%noads(id)%sup, sup_style(style), sup)
        if (a%noads(id)%sub%kind /= FIELD_EMPTY) &
            call layout_field(font, cx, a, a%noads(id)%sub, sub_style(style), sub)
        limits = op .and. a%noads(id)%limits .and. style < MS_TEXT .and. (op_limits .or. big(nuc)) &
            .and. .not. integral(nuc)
        limits = limits .or. a%noads(id)%stack
        if (limits) then
            call attach_limits(font, cx, style, nuc, a%noads(id)%sup%kind /= FIELD_EMPTY, sup, &
                a%noads(id)%sub%kind /= FIELD_EMPTY, sub, box)
        else
            call attach_scripts(font, cx, style, nuc, op, a%noads(id)%sup%kind /= FIELD_EMPTY, sup, &
                a%noads(id)%sub%kind /= FIELD_EMPTY, sub, box)
        end if
    end subroutine layout_noad

    recursive subroutine layout_field(font, cx, a, f, style, box, cls, limits, text_run)
        !! A nucleus or script: a character, a text or a sub-list; cls the
        !! class a symbol or operator name gives, limits for names like lim.
        type(font_t), intent(in) :: font
        type(ctx_t), intent(in) :: cx
        type(math_arena_t), intent(in) :: a
        type(math_field_t), intent(in) :: f
        integer, intent(in) :: style
        type(math_box_t), intent(out) :: box
        integer, intent(out), optional :: cls
        logical, intent(out), optional :: limits
        logical, intent(in), optional :: text_run
        integer :: cp, c, pos, n, sym
        logical :: found, run
        run = .false.
        if (present(text_run)) run = text_run
        if (present(cls)) cls = NOAD_ORD
        if (present(limits)) limits = .false.
        select case (f%kind)
        case (FIELD_CHAR)
            call char_box(font, cx, math_styled(text_char(f%codepoint), f%variant, cx%opt), style, box)
        case (FIELD_LIST)
            call layout_list(font, cx, a, f%list_id, style, box)
        case (FIELD_TEXT)
            if (.not. allocated(f%text)) return
            if (run .and. associated(cx%opt%measure)) then
                call run_box(cx, f%text, style_size(font, cx, style), box)
                return
            end if
            if (f%variant == MV_SYMBOL) then
                if (operator_name(f%text, found)) then
                    call text_box(font, cx, f%text, MV_UPRIGHT, style, box)
                    if (present(cls)) cls = NOAD_OP
                    if (present(limits)) limits = found
                    return
                end if
                call symbol_lookup(f%text, cp, sym, found)
                if (found) then
                    call char_box(font, cx, greek_italic(cp, cx%opt), style, box)
                    if (present(cls)) cls = max(0, min(7, sym - 1))
                    return
                end if
                ! an unknown name: its letters upright, as an operator name
                call text_box(font, cx, f%text, MV_UPRIGHT, style, box)
                return
            end if
            n = 0
            pos = 1
            do while (pos <= len(f%text))
                call utf8_next(f%text, pos, c)
                n = n + 1
            end do
            if (n == 1) then
                pos = 1
                call utf8_next(f%text, pos, c)
                call char_box(font, cx, math_styled(text_char(c), f%variant, cx%opt), style, box)
            else if (f%variant == MV_ITALIC) then
                call text_box(font, cx, f%text, MV_UPRIGHT, style, box)
            else
                call text_box(font, cx, f%text, f%variant, style, box)
            end if
        end select
    end subroutine layout_field

    subroutine run_box(cx, text, sz, box)
        !! Text in the document's text font, as the caller measures it.
        type(ctx_t), intent(in) :: cx
        character(*), intent(in) :: text
        real(dp), intent(in) :: sz
        type(math_box_t), intent(out) :: box
        call cx%opt%measure(text, sz, box%w, box%asc, box%desc)
        call add(box, math_item_t(kind=MATH_ITEM_TEXT, size=sz, w=box%w, text=text))
    end subroutine run_box

    pure integer function text_char(c) result(m)
        !! The math character of a typed one: minus for the hyphen, the
        !! centred asterisk, the prime for an apostrophe.
        integer, intent(in) :: c
        select case (c)
        case (45); m = int(z'2212')
        case (42); m = int(z'2217')
        case (39); m = int(z'2032')
        case default; m = c
        end select
    end function text_char

    integer function greek_italic(cp, opt) result(s)
        !! Lowercase Greek letters and their variant forms in italic, the
        !! capitals as the options say; other symbols as they are.
        integer, intent(in) :: cp
        type(math_options_t), intent(in) :: opt
        select case (cp)
        case (int(z'3D1')); s = int(z'1D717')
        case (int(z'3D5')); s = int(z'1D719')
        case (int(z'3D6')); s = int(z'1D71B')
        case (int(z'3F0')); s = int(z'1D718')
        case (int(z'3F1')); s = int(z'1D71A')
        case (int(z'3F5')); s = int(z'1D716')
        case default
            s = math_styled(cp, MV_ITALIC, opt)
            if (cp < int(z'391') .or. cp > int(z'3C9')) s = cp
        end select
    end function greek_italic

    logical function operator_name(name, limits) result(yes)
        !! The upright operator names of LaTeX; limits for those whose
        !! scripts go over and under in display style.
        character(*), intent(in) :: name
        logical, intent(out) :: limits
        select case (name)
        case ('lim', 'liminf', 'limsup', 'max', 'min', 'sup', 'inf', 'det', 'gcd', 'Pr', 'argmax', &
            'argmin')
            yes = .true.
            limits = .true.
        case ('sin', 'cos', 'tan', 'cot', 'sec', 'csc', 'arcsin', 'arccos', 'arctan', 'sinh', 'cosh', &
            'tanh', 'coth', 'log', 'ln', 'lg', 'exp', 'dim', 'ker', 'hom', 'arg', 'deg', 'Tr', 'tr', &
            'sgn', 'erf', 'mod')
            yes = .true.
            limits = .false.
        case default
            yes = .false.
            limits = .false.
        end select
    end function operator_name

    subroutine text_box(font, cx, text, variant, style, box)
        !! Letters side by side in one alphabet.
        type(font_t), intent(in) :: font
        type(ctx_t), intent(in) :: cx
        character(*), intent(in) :: text
        integer, intent(in) :: variant, style
        type(math_box_t), intent(out) :: box
        type(math_box_t) :: b
        integer :: pos, c
        pos = 1
        do while (pos <= len(text))
            call utf8_next(text, pos, c)
            call char_box(font, cx, math_styled(c, variant, cx%opt), style, b)
            call place(box, b, box%w, 0.0_dp)
            box%w = box%w + b%w
        end do
        box%italic = b%italic
    end subroutine text_box

    ! --- glyphs -------------------------------------------------------------

    subroutine char_box(font, cx, cp, style, box)
        type(font_t), intent(in) :: font
        type(ctx_t), intent(in) :: cx
        integer, intent(in) :: cp, style
        type(math_box_t), intent(out) :: box
        call glyph_box(font, cx, font_glyph_index(font, cp), cp, style_size(font, cx, style), box)
    end subroutine char_box

    subroutine glyph_box(font, cx, g, cp, sz, box)
        !! One glyph: its advance and ink, italic correction and accent position.
        type(font_t), intent(in) :: font
        type(ctx_t), intent(in) :: cx
        integer, intent(in) :: g, cp
        real(dp), intent(in) :: sz
        type(math_box_t), intent(out) :: box
        integer :: x0, y0, x1, y1
        real(dp) :: s
        s = sz / cx%upem
        call font_glyph_extents(font, g, x0, y0, x1, y1)
        box%w = font_advance_units(font, g) * s
        box%asc = y1 * s
        box%desc = -y0 * s
        box%italic = font_math_italics_correction(font, g) * s
        box%accent = font_math_top_accent(font, g) * s
        box%glyph = g
        box%extended = font_math_extended_shape(font, g)
        call add(box, math_item_t(kind=MATH_ITEM_GLYPH, glyph=g, codepoint=cp, size=sz, w=box%w))
    end subroutine glyph_box

    integer function math_styled(cp, variant, opt) result(s)
        !! The code point of a letter or digit in a math alphabet (Unicode's
        !! Mathematical Alphanumeric Symbols, with the letters that live in
        !! Letterlike Symbols); other characters stay as they are.
        integer, intent(in) :: cp, variant
        type(math_options_t), intent(in) :: opt
        integer :: up, lo, dg, gu, gl, i
        s = cp
        up = 0; lo = 0; dg = 0; gu = 0; gl = 0
        select case (variant)
        case (MV_ITALIC)
            up = int(z'1D434'); lo = int(z'1D44E'); gl = int(z'1D6FC')
            if (opt%italic_capital_greek) gu = int(z'1D6E2')
        case (MV_BOLD)
            up = int(z'1D400'); lo = int(z'1D41A'); dg = int(z'1D7CE')
            gu = int(z'1D6A8'); gl = int(z'1D6C2')
        case (MV_BOLDITALIC)
            up = int(z'1D468'); lo = int(z'1D482'); gu = int(z'1D71C'); gl = int(z'1D736')
        case (MV_CAL)
            up = int(z'1D49C'); lo = int(z'1D4B6')
        case (MV_FRAK)
            up = int(z'1D504'); lo = int(z'1D51E')
        case (MV_BB)
            up = int(z'1D538'); lo = int(z'1D552'); dg = int(z'1D7D8')
        case (MV_SANS)
            up = int(z'1D5A0'); lo = int(z'1D5BA'); dg = int(z'1D7E2')
        case (MV_MONO)
            up = int(z'1D670'); lo = int(z'1D68A'); dg = int(z'1D7F6')
        case default
            return
        end select
        if (cp >= 65 .and. cp <= 90 .and. up > 0) then
            s = up + cp - 65
        else if (cp >= 97 .and. cp <= 122 .and. lo > 0) then
            s = lo + cp - 97
        else if (cp >= 48 .and. cp <= 57 .and. dg > 0) then
            s = dg + cp - 48
        else if (cp >= int(z'391') .and. cp <= int(z'3A9') .and. gu > 0) then
            s = gu + cp - int(z'391')
        else if (cp >= int(z'3B1') .and. cp <= int(z'3C9') .and. gl > 0) then
            s = gl + cp - int(z'3B1')
        else if (variant == MV_ITALIC .and. cp == int(z'131')) then
            s = int(z'1D6A4')
        else if (variant == MV_ITALIC .and. cp == int(z'237')) then
            s = int(z'1D6A5')
        end if
        ! the reserved holes of the alphabets
        i = s
        select case (i)
        case (int(z'1D455')); s = int(z'210E')
        case (int(z'1D49D')); s = int(z'212C')
        case (int(z'1D4A0')); s = int(z'2130')
        case (int(z'1D4A1')); s = int(z'2131')
        case (int(z'1D4A3')); s = int(z'210B')
        case (int(z'1D4A4')); s = int(z'2110')
        case (int(z'1D4A7')); s = int(z'2112')
        case (int(z'1D4A8')); s = int(z'2133')
        case (int(z'1D4AD')); s = int(z'211B')
        case (int(z'1D4BA')); s = int(z'212F')
        case (int(z'1D4BC')); s = int(z'210A')
        case (int(z'1D4C4')); s = int(z'2134')
        case (int(z'1D506')); s = int(z'212D')
        case (int(z'1D50B')); s = int(z'210C')
        case (int(z'1D50C')); s = int(z'2111')
        case (int(z'1D515')); s = int(z'211C')
        case (int(z'1D51D')); s = int(z'2128')
        case (int(z'1D53A')); s = int(z'2102')
        case (int(z'1D53F')); s = int(z'210D')
        case (int(z'1D545')); s = int(z'2115')
        case (int(z'1D547')); s = int(z'2119')
        case (int(z'1D548')); s = int(z'211A')
        case (int(z'1D549')); s = int(z'211D')
        case (int(z'1D551')); s = int(z'2124')
        end select
    end function math_styled

    logical function big(b)
        !! The box is a single large operator glyph (sum, product, union, ...).
        type(math_box_t), intent(in) :: b
        integer :: cp
        big = .false.
        if (b%n /= 1) return
        cp = b%items(1)%codepoint
        big = (cp >= int(z'220F') .and. cp <= int(z'2211')) .or. (cp >= int(z'22C0') .and. cp <= int(z'22C3')) &
            .or. (cp >= int(z'2A00') .and. cp <= int(z'2A0A')) .or. integral(b)
    end function big

    logical function integral(b)
        !! The box is a single integral sign, whose limits stay beside it.
        type(math_box_t), intent(in) :: b
        integer :: cp
        integral = .false.
        if (b%n /= 1) return
        cp = b%items(1)%codepoint
        integral = (cp >= int(z'222B') .and. cp <= int(z'2233')) .or. &
            (cp >= int(z'2A0B') .and. cp <= int(z'2A1C'))
    end function integral

    subroutine large_operator(font, cx, style, box)
        !! A large operator: in display style its first size variant at least
        !! DisplayOperatorMinHeight tall; centred on the math axis.
        type(font_t), intent(in) :: font
        type(ctx_t), intent(in) :: cx
        integer, intent(in) :: style
        type(math_box_t), intent(inout) :: box
        integer, allocatable :: glyphs(:), adv(:)
        integer :: j, cp
        real(dp) :: s, need, shift
        if (box%n /= 1 .or. box%items(1)%kind /= MATH_ITEM_GLYPH) return
        if (.not. big(box)) return
        s = box%items(1)%size
        cp = box%items(1)%codepoint
        if (style < MS_TEXT) then
            call font_math_variants(font, box%glyph, .false., glyphs, adv)
            need = k(font, cx, MATH_DISPLAY_OPERATOR_MIN_HEIGHT, style)
            if (cx%opt%display_variant) need = max(need, k(font, cx, MATH_DELIMITED_SUB_FORMULA_MIN_HEIGHT, style))
            do j = 1, size(glyphs)
                if (adv(j) * s / cx%upem >= need .or. j == size(glyphs)) then
                    if (glyphs(j) /= box%glyph) call glyph_box(font, cx, glyphs(j), cp, s, box)
                    exit
                end if
            end do
        end if
        shift = (box%asc - box%desc) / 2 - k(font, cx, MATH_AXIS_HEIGHT, style)
        call shift_box(box, shift)
    end subroutine large_operator

    subroutine stretch(font, cx, cp, sz, need, horizontal, box)
        !! A glyph at least `need` points long: the first sz variant that
        !! reaches it, else built from the font's parts, else the largest.
        type(font_t), intent(in) :: font
        type(ctx_t), intent(in) :: cx
        integer, intent(in) :: cp
        real(dp), intent(in) :: sz, need
        logical, intent(in) :: horizontal
        type(math_box_t), intent(out) :: box
        integer, allocatable :: glyphs(:), adv(:)
        type(math_part_t), allocatable :: parts(:)
        integer :: g, j, it
        real(dp) :: s
        s = sz / cx%upem
        g = font_glyph_index(font, cp)
        call font_math_variants(font, g, horizontal, glyphs, adv)
        do j = 1, size(glyphs)
            if (adv(j) * s >= need) then
                call glyph_box(font, cx, glyphs(j), cp, sz, box)
                return
            end if
        end do
        call font_math_assembly(font, g, horizontal, parts, it)
        if (size(parts) > 0) then
            call assemble(font, cx, parts, sz, need, horizontal, box)
            box%italic = it * s
            return
        end if
        if (size(glyphs) > 0) then
            call glyph_box(font, cx, glyphs(size(glyphs)), cp, sz, box)
        else
            call glyph_box(font, cx, g, cp, sz, box)
        end if
    end subroutine stretch

    subroutine assemble(font, cx, parts, sz, need, horizontal, box)
        !! The parts in a row (or column from the bottom), extenders repeated
        !! until the whole reaches `need`, the overlaps shared evenly between
        !! the font's least overlap and the connectors' lengths.
        type(font_t), intent(in) :: font
        type(ctx_t), intent(in) :: cx
        type(math_part_t), intent(in) :: parts(:)
        real(dp), intent(in) :: sz, need
        logical, intent(in) :: horizontal
        type(math_box_t), intent(out) :: box
        type(math_part_t), allocatable :: seq(:)
        type(math_box_t) :: b
        integer :: rep, j, n
        real(dp) :: s, omin, total, ov, pos, most
        s = sz / cx%upem
        omin = font_math_min_overlap(font) * s
        do rep = 0, 100
            seq = [math_part_t ::]
            do j = 1, size(parts)
                if (parts(j)%extender) then
                    do n = 1, rep
                        seq = [seq, parts(j)]
                    end do
                else
                    seq = [seq, parts(j)]
                end if
            end do
            n = size(seq)
            total = sum(seq%full_advance) * s - max(0, n - 1) * omin
            if (total >= need .or. .not. any(parts%extender)) exit
        end do
        ! the overlap that makes the length `need`, no less than the least
        ov = omin
        if (n > 1) then
            ov = (sum(seq%full_advance) * s - need) / (n - 1)
            most = huge(1.0_dp)
            do j = 1, n - 1
                most = min(most, min(seq(j)%end_connector, seq(j + 1)%start_connector) * s)
            end do
            ov = max(omin, min(ov, most))
        end if
        pos = 0
        do j = 1, n
            call glyph_box(font, cx, seq(j)%glyph, 0, sz, b)
            if (horizontal) then
                call place(box, b, pos, 0.0_dp)
                box%asc = max(box%asc, b%asc)
                box%desc = max(box%desc, b%desc)
            else
                call place(box, b, 0.0_dp, -pos)
                box%w = max(box%w, b%w)
            end if
            pos = pos + seq(j)%full_advance * s
            if (j < n) pos = pos - ov
        end do
        if (horizontal) then
            box%w = pos
        else
            ! the bottom part sits on the baseline: the column reaches up to pos
            box%asc = pos
            box%desc = 0
        end if
    end subroutine assemble

    subroutine delimiter(font, cx, cp, style, asc, desc, box)
        !! A delimiter for a formula of height `asc` and depth `desc`, centred
        !! on the axis (TeXbook rule 19).
        type(font_t), intent(in) :: font
        type(ctx_t), intent(in) :: cx
        integer, intent(in) :: cp, style
        real(dp), intent(in) :: asc, desc
        type(math_box_t), intent(out) :: box
        real(dp) :: axis, half, need, sz
        if (cp <= 0) then
            box%w = cx%opt%fraction_pad * style_size(font, cx, style)
            return
        end if
        sz = style_size(font, cx, style)
        axis = k(font, cx, MATH_AXIS_HEIGHT, style)
        half = max(asc - axis, desc + axis)
        if (cx%opt%delimiter_extent) half = (asc + desc) / 2
        need = max(2 * half * cx%opt%delimiter_factor, 2 * half - cx%opt%delimiter_shortfall * sz)
        call stretch(font, cx, cp, sz, need, .false., box)
        call shift_box(box, (box%asc - box%desc) / 2 - axis)
    end subroutine delimiter

    ! --- constructions ------------------------------------------------------

    recursive subroutine layout_fraction(font, cx, a, id, style, box)
        type(font_t), intent(in) :: font
        type(ctx_t), intent(in) :: cx
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id, style
        type(math_box_t), intent(out) :: box
        type(math_box_t) :: num, den
        real(dp) :: u, v, t, axis, gap, w, pad
        logical :: disp
        if (a%noads(id)%skewed) then
            call layout_skewed(font, cx, a, id, style, box)
            return
        end if
        disp = style < MS_TEXT
        call layout_list(font, cx, a, a%noads(id)%num_id, num_style(style), num)
        call layout_list(font, cx, a, a%noads(id)%den_id, den_style(style), den)
        axis = k(font, cx, MATH_AXIS_HEIGHT, style)
        if (a%noads(id)%fraction_rule) then
            t = k(font, cx, MATH_FRACTION_RULE_THICKNESS, style)
            if (disp) then
                u = k(font, cx, MATH_FRACTION_NUMERATOR_DISPLAY_STYLE_SHIFT_UP, style)
                v = k(font, cx, MATH_FRACTION_DENOMINATOR_DISPLAY_STYLE_SHIFT_DOWN, style)
                u = max(u, k(font, cx, MATH_FRACTION_NUM_DISPLAY_STYLE_GAP_MIN, style) + axis + t / 2 &
                    + num%desc)
                v = max(v, k(font, cx, MATH_FRACTION_DENOM_DISPLAY_STYLE_GAP_MIN, style) + den%asc &
                    - axis + t / 2)
            else
                u = k(font, cx, MATH_FRACTION_NUMERATOR_SHIFT_UP, style)
                v = k(font, cx, MATH_FRACTION_DENOMINATOR_SHIFT_DOWN, style)
                u = max(u, k(font, cx, MATH_FRACTION_NUMERATOR_GAP_MIN, style) + axis + t / 2 + num%desc)
                v = max(v, k(font, cx, MATH_FRACTION_DENOMINATOR_GAP_MIN, style) + den%asc - axis + t / 2)
            end if
        else
            t = 0
            if (disp) then
                u = k(font, cx, MATH_STACK_TOP_DISPLAY_STYLE_SHIFT_UP, style)
                v = k(font, cx, MATH_STACK_BOTTOM_DISPLAY_STYLE_SHIFT_DOWN, style)
                gap = k(font, cx, MATH_STACK_DISPLAY_STYLE_GAP_MIN, style)
            else
                u = k(font, cx, MATH_STACK_TOP_SHIFT_UP, style)
                v = k(font, cx, MATH_STACK_BOTTOM_SHIFT_DOWN, style)
                gap = k(font, cx, MATH_STACK_GAP_MIN, style)
            end if
            if ((u - num%desc) - (den%asc - v) < gap) then
                w = (gap - ((u - num%desc) - (den%asc - v))) / 2
                u = u + w
                v = v + w
            end if
        end if
        pad = cx%opt%fraction_pad * style_size(font, cx, style)
        w = max(num%w, den%w)
        call place(box, num, pad + (w - num%w) / 2, -u)
        call place(box, den, pad + (w - den%w) / 2, v)
        if (t > 0) call add(box, math_item_t(kind=MATH_ITEM_RULE, x=pad, y=-(axis + t / 2), w=w, h=t))
        box%w = w + 2 * pad
        box%asc = max(u + num%asc, axis + t / 2)
        box%desc = max(v + den%desc, t / 2 - axis)
    end subroutine layout_fraction

    recursive subroutine layout_skewed(font, cx, a, id, style, box)
        !! A skewed fraction as Office sets it: numerator and denominator a
        !! script level below a fraction's, the numerator's foot half the
        !! skewed vertical gap above the axis, the denominator lowered as a
        !! subscript, and a slash scaled to reach from the denominator's foot
        !! to the numerator's top (PowerPoint 2024, Cambria Math).
        type(font_t), intent(in) :: font
        type(ctx_t), intent(in) :: cx
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id, style
        type(math_box_t), intent(out) :: box
        type(math_box_t) :: num, den, bar
        real(dp) :: u, v, top, foot, sz, s, x
        integer :: g, x0, y0, x1, y1
        call layout_list(font, cx, a, a%noads(id)%num_id, sup_style(num_style(style)), num)
        call layout_list(font, cx, a, a%noads(id)%den_id, ior(sup_style(num_style(style)), 1), den)
        u = k(font, cx, MATH_AXIS_HEIGHT, style) + k(font, cx, MATH_SKEWED_FRACTION_VERTICAL_GAP, style) / 2 &
            + num%desc
        v = k(font, cx, MATH_SUBSCRIPT_SHIFT_DOWN, style)
        top = u + num%asc
        foot = v + den%desc
        g = font_glyph_index(font, 47)
        call font_glyph_extents(font, g, x0, y0, x1, y1)
        sz = style_size(font, cx, style)
        if (y1 > y0) sz = max(sz, (top + foot) * cx%upem / (y1 - y0))
        call glyph_box(font, cx, g, 47, sz, bar)
        s = sz / cx%upem
        ! the slash's ink from the numerator's end, the denominator a
        ! twentieth of the size into the slash's ink
        x = num%w - x0 * s
        call place(box, num, 0.0_dp, -u)
        call place(box, bar, x, foot + y0 * s)
        call place(box, den, x + x1 * s - 0.06_dp * style_size(font, cx, style), v)
        box%w = x + x1 * s - 0.06_dp * style_size(font, cx, style) + den%w
        box%asc = max(top, y1 * s - foot - y0 * s)
        box%desc = max(foot, 0.0_dp)
    end subroutine layout_skewed

    recursive subroutine layout_radical(font, cx, a, id, style, box)
        type(font_t), intent(in) :: font
        type(ctx_t), intent(in) :: cx
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id, style
        type(math_box_t), intent(out) :: box
        type(math_box_t) :: body, rad, deg
        real(dp) :: gap, t, extra, need, top, raise, x
        call layout_list(font, cx, a, a%noads(id)%body_id, ior(style, 1), body)
        if (style < MS_TEXT) then
            gap = k(font, cx, MATH_RADICAL_DISPLAY_STYLE_VERTICAL_GAP, style)
        else
            gap = k(font, cx, MATH_RADICAL_VERTICAL_GAP, style)
        end if
        t = k(font, cx, MATH_RADICAL_RULE_THICKNESS, style)
        extra = k(font, cx, MATH_RADICAL_EXTRA_ASCENDER, style)
        need = body%asc + body%desc + gap + t
        call stretch(font, cx, int(z'221A'), style_size(font, cx, style), need, .false., rad)
        ! a taller sign than needed leaves half the excess above the body
        if (rad%asc + rad%desc > need) gap = gap + (rad%asc + rad%desc - need) / 2
        top = body%asc + gap + t
        call shift_box(rad, top - rad%asc)
        x = 0
        if (a%noads(id)%index_id /= MATHLIST_NULL) then
            call layout_list(font, cx, a, a%noads(id)%index_id, MS_SCRIPTSCRIPT, deg)
            x = k(font, cx, MATH_RADICAL_KERN_BEFORE_DEGREE, style)
            raise = pct(font, MATH_RADICAL_DEGREE_BOTTOM_RAISE_PERCENT, 60) * (rad%asc + rad%desc) &
                - rad%desc
            call place(box, deg, x, -(raise + deg%desc))
            box%asc = max(box%asc, raise + deg%desc + deg%asc)
            x = max(0.0_dp, x + deg%w + k(font, cx, MATH_RADICAL_KERN_AFTER_DEGREE, style))
        end if
        call place(box, rad, x, 0.0_dp)
        x = x + rad%w
        call place(box, body, x, 0.0_dp)
        call add(box, math_item_t(kind=MATH_ITEM_RULE, x=x, y=-top, w=body%w, h=t))
        box%w = x + body%w
        box%asc = max(box%asc, top + extra)
        box%desc = max(body%desc, rad%desc)
    end subroutine layout_radical

    recursive subroutine layout_accent(font, cx, a, id, style, box)
        !! An accent over its base: horizontally at the base's accent position,
        !! raised by the base's height above AccentBaseHeight; wide accents
        !! stretch to the base's width.
        type(font_t), intent(in) :: font
        type(ctx_t), intent(in) :: cx
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id, style
        type(math_box_t), intent(out) :: box
        type(math_box_t) :: base, acc
        real(dp) :: at, delta
        integer :: x0, y0, x1, y1
        if (a%noads(id)%body_id /= MATHLIST_NULL) then
            call layout_list(font, cx, a, a%noads(id)%body_id, ior(style, 1), base)
        else
            call layout_field(font, cx, a, a%noads(id)%nucleus, ior(style, 1), base)
        end if
        call char_box(font, cx, a%noads(id)%accent_cp, style, acc)
        if (acc%w > 0 .and. acc%w < base%w .and. base%n > 1) &
            call stretch(font, cx, a%noads(id)%accent_cp, style_size(font, cx, style), base%w, .true., acc)
        at = base%w / 2
        if (base%accent >= 0 .and. base%n == 1) at = base%accent
        if (acc%w <= 0 .and. acc%glyph > 0) then
            ! a combining mark draws left of its origin: its ink's middle attaches
            call font_glyph_extents(font, acc%glyph, x0, y0, x1, y1)
            acc%accent = (x0 + x1) / 2.0_dp * acc%items(1)%size / cx%upem
        end if
        if (acc%accent < 0) acc%accent = acc%w / 2
        delta = max(0.0_dp, base%asc - k(font, cx, MATH_ACCENT_BASE_HEIGHT, style))
        box = base
        call place(box, acc, at - acc%accent, -delta)
        box%w = base%w
        box%asc = max(base%asc, delta + acc%asc)
        box%italic = base%italic
        box%glyph = 0
    end subroutine layout_accent

    recursive subroutine layout_over(font, cx, a, id, style, box)
        !! Over- and underlines (tags -1, -2) and braces (-3, -4) on a list.
        type(font_t), intent(in) :: font
        type(ctx_t), intent(in) :: cx
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id, style
        type(math_box_t), intent(out) :: box
        type(math_box_t) :: base, brace
        real(dp) :: gap, t, extra
        integer :: tag
        tag = a%noads(id)%accent_cp
        if (tag == -1 .or. tag == -3) then
            call layout_list(font, cx, a, a%noads(id)%body_id, ior(style, 1), base)
        else
            call layout_list(font, cx, a, a%noads(id)%body_id, style, base)
        end if
        box = base
        box%glyph = 0
        if (tag > 0) then
            ! a character stretched over (or under) the body: Office's groupChr
            call stretch(font, cx, tag, style_size(font, cx, style), base%w, .true., brace)
            if (a%noads(id)%below) then
                gap = k(font, cx, MATH_STRETCH_STACK_GAP_ABOVE_MIN, style)
                call place(box, brace, (base%w - brace%w) / 2, base%desc + gap + brace%asc)
                box%desc = base%desc + gap + brace%asc + brace%desc
            else
                gap = k(font, cx, MATH_STRETCH_STACK_GAP_BELOW_MIN, style)
                call place(box, brace, (base%w - brace%w) / 2, -(base%asc + gap + brace%desc))
                box%asc = base%asc + gap + brace%desc + brace%asc
            end if
            box%w = max(base%w, brace%w)
            return
        end if
        select case (tag)
        case (-2)
            gap = k(font, cx, MATH_UNDERBAR_VERTICAL_GAP, style)
            t = k(font, cx, MATH_UNDERBAR_RULE_THICKNESS, style)
            extra = k(font, cx, MATH_UNDERBAR_EXTRA_DESCENDER, style)
            call add(box, math_item_t(kind=MATH_ITEM_RULE, x=0.0_dp, y=base%desc + gap, w=base%w, h=t))
            box%desc = base%desc + gap + t + extra
        case (-3, -4)
            call stretch(font, cx, merge(int(z'23DE'), int(z'23DF'), tag == -3), &
                style_size(font, cx, style), base%w, .true., brace)
            gap = k(font, cx, MATH_STRETCH_STACK_GAP_BELOW_MIN, style)
            if (tag == -3) then
                call place(box, brace, (base%w - brace%w) / 2, -(base%asc + gap + brace%desc))
                box%asc = base%asc + gap + brace%desc + brace%asc
            else
                gap = k(font, cx, MATH_STRETCH_STACK_GAP_ABOVE_MIN, style)
                call place(box, brace, (base%w - brace%w) / 2, base%desc + gap + brace%asc)
                box%desc = base%desc + gap + brace%asc + brace%desc
            end if
            box%w = max(base%w, brace%w)
        case default
            gap = k(font, cx, MATH_OVERBAR_VERTICAL_GAP, style)
            t = k(font, cx, MATH_OVERBAR_RULE_THICKNESS, style)
            extra = k(font, cx, MATH_OVERBAR_EXTRA_ASCENDER, style)
            call add(box, math_item_t(kind=MATH_ITEM_RULE, x=0.0_dp, y=-(base%asc + gap + t), &
                w=base%w, h=t))
            box%asc = base%asc + gap + t + extra
        end select
    end subroutine layout_over

    recursive subroutine layout_fence(font, cx, a, id, style, box)
        !! A list between delimiters that grow to its height.
        type(font_t), intent(in) :: font
        type(ctx_t), intent(in) :: cx
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id, style
        type(math_box_t), intent(out) :: box
        type(math_box_t) :: body, l, r
        call layout_list(font, cx, a, a%noads(id)%body_id, style, body)
        call delimiter(font, cx, a%noads(id)%left_delim_cp, style, body%asc, body%desc, l)
        call delimiter(font, cx, a%noads(id)%right_delim_cp, style, body%asc, body%desc, r)
        call place(box, l, 0.0_dp, 0.0_dp)
        call place(box, body, l%w, 0.0_dp)
        call place(box, r, l%w + body%w, 0.0_dp)
        box%w = l%w + body%w + r%w
    end subroutine layout_fence

    recursive subroutine layout_matrix(font, cx, a, id, style, box)
        !! Cells in rows and columns, centred in their columns (left in
        !! cases), the whole centred on the axis; cases get a left brace.
        type(font_t), intent(in) :: font
        type(ctx_t), intent(in) :: cx
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id, style
        type(math_box_t), intent(out) :: box
        type(math_box_t), allocatable :: cells(:, :)
        type(math_box_t) :: body, l
        real(dp), allocatable :: wcol(:), hrow(:), drow(:), base(:)
        real(dp) :: sz, gap, y, x, total, axis
        integer :: nr, nc, i, j, cell_style
        nr = a%noads(id)%matrix_nrows
        nc = a%noads(id)%matrix_ncols
        if (nr <= 0 .or. nc <= 0 .or. .not. allocated(a%noads(id)%matrix_cells)) return
        sz = style_size(font, cx, style)
        cell_style = style
        if (style < MS_TEXT) cell_style = MS_TEXT + mod(style, 2)
        allocate (cells(nr, nc), wcol(nc), hrow(nr), drow(nr))
        wcol = 0
        hrow = cx%opt%row_height * sz
        drow = cx%opt%row_depth * sz
        if (cx%opt%row_pitch > 0) then
            hrow = 0
            drow = 0
        end if
        do i = 1, nr
            do j = 1, nc
                if ((i - 1) * nc + j > size(a%noads(id)%matrix_cells)) cycle
                call layout_list(font, cx, a, a%noads(id)%matrix_cells((i - 1) * nc + j), cell_style, &
                    cells(i, j))
                wcol(j) = max(wcol(j), cells(i, j)%w)
                hrow(i) = max(hrow(i), cells(i, j)%asc)
                drow(i) = max(drow(i), cells(i, j)%desc)
            end do
        end do
        gap = cx%opt%column_gap * sz
        if (a%noads(id)%matrix_align) gap = 0
        allocate (base(nr))
        base(1) = hrow(1)
        do i = 2, nr
            if (cx%opt%row_pitch > 0) then
                base(i) = base(i - 1) + max(cx%opt%row_pitch * sz, drow(i - 1) + hrow(i))
            else
                base(i) = base(i - 1) + drow(i - 1) + hrow(i)
            end if
        end do
        total = base(nr) + drow(nr)
        axis = k(font, cx, MATH_AXIS_HEIGHT, style)
        do i = 1, nr
            y = -(total / 2 + axis) + base(i)
            x = 0
            do j = 1, nc
                if (a%noads(id)%matrix_cases .or. (a%noads(id)%matrix_align .and. mod(j, 2) == 0)) then
                    call place(body, cells(i, j), x, y)
                else if (a%noads(id)%matrix_align) then
                    call place(body, cells(i, j), x + wcol(j) - cells(i, j)%w, y)
                else
                    call place(body, cells(i, j), x + (wcol(j) - cells(i, j)%w) / 2, y)
                end if
                x = x + wcol(j) + gap
            end do
        end do
        body%w = sum(wcol) + gap * (nc - 1)
        body%asc = total / 2 + axis
        body%desc = total / 2 - axis
        if (a%noads(id)%matrix_cases) then
            call delimiter(font, cx, int(z'7B'), style, body%asc, body%desc, l)
            call place(box, l, 0.0_dp, 0.0_dp)
            call place(box, body, l%w + 0.17_dp * sz, 0.0_dp)
            box%w = l%w + 0.17_dp * sz + body%w
        else
            box = body
        end if
    end subroutine layout_matrix

    ! --- scripts and limits -------------------------------------------------

    subroutine attach_scripts(font, cx, style, base, op, has_sup, sup, has_sub, sub, box)
        !! Scripts beside a base (TeXbook rule 18 with the font's constants);
        !! cut-in kerns from the base's corners.
        type(font_t), intent(in) :: font
        type(ctx_t), intent(in) :: cx
        integer, intent(in) :: style
        type(math_box_t), intent(in) :: base, sup, sub
        logical, intent(in) :: op, has_sup, has_sub
        type(math_box_t), intent(out) :: box
        real(dp) :: u, v, gap, psi, s, ic, xs, xb, w
        logical :: glyph
        ! a large operator is a box on the axis (TeXbook rule 13): its scripts
        ! attach to its corners like those of any box
        glyph = base%n == 1 .and. base%glyph > 0 .and. .not. base%extended .and. .not. op
        s = style_size(font, cx, style) / cx%upem
        u = 0
        v = 0
        if (.not. glyph) then
            u = base%asc - k(font, cx, MATH_SUPERSCRIPT_BASELINE_DROP_MAX, style)
            v = base%desc + k(font, cx, MATH_SUBSCRIPT_BASELINE_DROP_MIN, style)
        end if
        ic = 0
        if (base%glyph > 0) ic = base%italic
        box = base
        box%glyph = 0
        w = base%w
        if (has_sup) then
            if (cramped(style)) then
                u = max(u, k(font, cx, MATH_SUPERSCRIPT_SHIFT_UP_CRAMPED, style))
            else
                u = max(u, k(font, cx, MATH_SUPERSCRIPT_SHIFT_UP, style))
            end if
            u = max(u, sup%desc + k(font, cx, MATH_SUPERSCRIPT_BOTTOM_MIN, style))
        end if
        if (has_sub) then
            v = max(v, k(font, cx, MATH_SUBSCRIPT_SHIFT_DOWN, style))
            v = max(v, sub%asc - k(font, cx, MATH_SUBSCRIPT_TOP_MAX, style))
        end if
        if (has_sup .and. has_sub) then
            gap = (u - sup%desc) - (sub%asc - v)
            if (gap < k(font, cx, MATH_SUB_SUPERSCRIPT_GAP_MIN, style)) then
                v = v + k(font, cx, MATH_SUB_SUPERSCRIPT_GAP_MIN, style) - gap
                psi = k(font, cx, MATH_SUPERSCRIPT_BOTTOM_MAX_WITH_SUBSCRIPT, style) - (u - sup%desc)
                if (psi > 0) then
                    u = u + psi
                    v = v - psi
                end if
            end if
        end if
        if (has_sup) then
            ! a large operator's advance holds its slant; others' does not
            xs = base%w
            if (.not. op) xs = xs + ic
            if (base%glyph > 0) xs = xs + font_math_kern(font, base%glyph, MATH_KERN_TOP_RIGHT, &
                nint(u / s)) * s
            call place(box, sup, xs, -u)
            w = max(w, xs + sup%w)
            box%asc = max(box%asc, u + sup%asc)
        end if
        if (has_sub) then
            xb = base%w
            if (op) xb = xb - ic
            if (base%glyph > 0) xb = xb + font_math_kern(font, base%glyph, MATH_KERN_BOTTOM_RIGHT, &
                nint(-v / s)) * s
            call place(box, sub, xb, v)
            w = max(w, xb + sub%w)
            box%desc = max(box%desc, v + sub%desc)
        end if
        box%w = w + k(font, cx, MATH_SPACE_AFTER_SCRIPT, style)
        box%italic = 0
    end subroutine attach_scripts

    subroutine attach_limits(font, cx, style, base, has_sup, sup, has_sub, sub, box)
        !! Limits centred over and under a base, the upper shifted right and the
        !! lower left by half the base's italic correction.
        type(font_t), intent(in) :: font
        type(ctx_t), intent(in) :: cx
        integer, intent(in) :: style
        type(math_box_t), intent(in) :: base, sup, sub
        logical, intent(in) :: has_sup, has_sub
        type(math_box_t) :: body
        type(math_box_t), intent(out) :: box
        real(dp) :: w, ic, rise, drop
        ic = 0
        if (base%glyph > 0) ic = base%italic
        w = base%w
        if (has_sup) w = max(w, sup%w)
        if (has_sub) w = max(w, sub%w)
        call place(body, base, (w - base%w) / 2, 0.0_dp)
        body%asc = base%asc
        body%desc = base%desc
        if (has_sup) then
            rise = max(k(font, cx, MATH_UPPER_LIMIT_BASELINE_RISE_MIN, style), &
                k(font, cx, MATH_UPPER_LIMIT_GAP_MIN, style) + sup%desc)
            call place(body, sup, (w - sup%w) / 2 + ic / 2, -(base%asc + rise))
            body%asc = base%asc + rise + sup%asc
        end if
        if (has_sub) then
            drop = max(k(font, cx, MATH_LOWER_LIMIT_BASELINE_DROP_MIN, style), &
                k(font, cx, MATH_LOWER_LIMIT_GAP_MIN, style) + sub%asc)
            call place(body, sub, (w - sub%w) / 2 - ic / 2, base%desc + drop)
            body%desc = base%desc + drop + sub%desc
        end if
        body%w = w
        box = body
    end subroutine attach_limits

    ! --- boxes --------------------------------------------------------------

    subroutine add(box, item)
        type(math_box_t), intent(inout) :: box
        type(math_item_t), intent(in) :: item
        type(math_item_t), allocatable :: grown(:)
        if (.not. allocated(box%items)) allocate (box%items(8))
        if (box%n == size(box%items)) then
            allocate (grown(2 * box%n))
            grown(1:box%n) = box%items(1:box%n)
            call move_alloc(grown, box%items)
        end if
        box%n = box%n + 1
        box%items(box%n) = item
    end subroutine add

    subroutine place(box, b, x, y)
        !! Box b's items into box with b's baseline at (x, y); box grows to
        !! hold b's height and depth.
        type(math_box_t), intent(inout) :: box
        type(math_box_t), intent(in) :: b
        real(dp), intent(in) :: x, y
        type(math_item_t) :: it
        integer :: j
        do j = 1, b%n
            it = b%items(j)
            it%x = it%x + x
            it%y = it%y + y
            call add(box, it)
        end do
        box%asc = max(box%asc, b%asc - y)
        box%desc = max(box%desc, b%desc + y)
    end subroutine place

    subroutine shift_box(box, up)
        !! The contents raised by `up` points.
        type(math_box_t), intent(inout) :: box
        real(dp), intent(in) :: up
        if (box%n > 0) box%items(1:box%n)%y = box%items(1:box%n)%y - up
        box%asc = box%asc + up
        box%desc = box%desc - up
    end subroutine shift_box

end module fortmath_layout

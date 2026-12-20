module fortmath_markup
    !! Math lists as the XML markups of office documents, and back: Office
    !! Math (OMML, Word's m:oMath) and MathML (OpenDocument formulas). Both
    !! writers walk the same IR as the LaTeX and Typst writers; the MathML
    !! reader builds that IR, so MathML -> list -> MathML is a fixpoint.
    use fortstd, only: builder_t, utf8_next, status_t, status_fail, STD_ERR_FORMAT
    use fortstd_xml, only: xml_doc_t, xml_parse, xml_local, xml_attr, xml_content, xml_escape, XML_ELEMENT
    use fortmath_list, only: math_arena_t, math_field_t, new_noad, MATHLIST_NULL, FIELD_EMPTY, FIELD_CHAR, &
        FIELD_LIST, FIELD_TEXT, NOAD_ORD, NOAD_OP, NOAD_BIN, NOAD_REL, NOAD_OPEN, NOAD_CLOSE, NOAD_PUNCT, &
        NOAD_FRAC, NOAD_RADICAL, NOAD_ACC, NOAD_OVER, NOAD_MATRIX, NOAD_FENCE, NOAD_STYLE, NOAD_GLUE, &
        MV_ITALIC, MV_UPRIGHT, MV_BOLD, MV_BOLDITALIC, MV_CAL, MV_BB, MV_FRAK, MV_SANS, MV_MONO, MV_SYMBOL
    use fortmath_symbols, only: symbol_lookup, symbol_class, codepoint_utf8, SYM_OP, SYM_BIN, SYM_REL, &
        SYM_OPEN, SYM_CLOSE, SYM_PUNCT
    implicit none
    private
    public :: noad_to_omml, noad_to_mathml, mathml_parse

    ! the overline and underline of NOAD_OVER (accent_cp -1 and -2)
    integer, parameter :: OVERLINE = int(z'00AF'), UNDERLINE = int(z'005F')

contains

    ! --- Office Math ---------------------------------------------------------

    recursive function noad_to_omml(a, head, rpr) result(s)
        !! A math list as the content of an m:oMath element; `rpr`, Word's
        !! run properties (w:rPr), goes into every math run.
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: head
        character(*), intent(in), optional :: rpr
        character(len=:), allocatable :: s, wp
        type(builder_t) :: b
        integer :: id, body
        wp = ""
        if (present(rpr)) wp = rpr
        id = head
        do while (id /= MATHLIST_NULL)
            if (id < 1 .or. id > a%n) exit
            body = MATHLIST_NULL
            ! an n-ary operator and a function take the group after them
            if (takes_argument(a, id)) then
                body = a%noads(id)%next
                if (body /= MATHLIST_NULL) then
                    if (.not. is_group(a, body)) body = MATHLIST_NULL
                end if
            end if
            call b%add(omml_one(a, id, body, wp))
            id = a%noads(id)%next
            if (body /= MATHLIST_NULL) id = a%noads(body)%next
        end do
        s = b%str()
    end function noad_to_omml

    recursive function omml_one(a, id, body, wp) result(s)
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id, body
        character(*), intent(in) :: wp
        character(len=:), allocatable :: s, e, pr, op, sub_s, sup_s, body_s, p_num, p_den, p_body, p_index, &
            p_sub, p_sup
        integer :: r, c
        ! every part first: gfortran loses recursive results concatenated
        ! in one expression
        op = text_of(a, a%noads(id)%nucleus)
        p_num = noad_to_omml(a, a%noads(id)%num_id, wp)
        p_den = noad_to_omml(a, a%noads(id)%den_id, wp)
        p_body = noad_to_omml(a, a%noads(id)%body_id, wp)
        p_index = noad_to_omml(a, a%noads(id)%index_id, wp)
        p_sub = field_omml(a, a%noads(id)%sub, wp)
        p_sup = field_omml(a, a%noads(id)%sup, wp)
        associate (n => a%noads(id))
            select case (n%kind)
            case (NOAD_FRAC)
                pr = ""
                if (.not. n%fraction_rule) pr = '<m:fPr><m:type m:val="noBar"/></m:fPr>'
                if (n%skewed) pr = '<m:fPr><m:type m:val="skw"/></m:fPr>'
                s = '<m:f>' // pr // '<m:num>' // p_num // '</m:num><m:den>' // &
                    p_den // '</m:den></m:f>'
            case (NOAD_RADICAL)
                if (n%index_id == MATHLIST_NULL) then
                    s = '<m:rad><m:radPr><m:degHide m:val="1"/></m:radPr><m:deg/><m:e>' // &
                        p_body // '</m:e></m:rad>'
                else
                    s = '<m:rad><m:deg>' // p_index // '</m:deg><m:e>' // &
                        p_body // '</m:e></m:rad>'
                end if
            case (NOAD_ACC)
                s = '<m:acc><m:accPr><m:chr m:val="' // xml_escape(codepoint_utf8(n%accent_cp), attribute=.true.) // &
                    '"/></m:accPr><m:e>' // p_body // '</m:e></m:acc>'
            case (NOAD_OVER)
                if (n%accent_cp < 0) then
                    s = '<m:bar><m:barPr><m:pos m:val="' // trim(merge("bot", "top", n%accent_cp == -2)) // &
                        '"/></m:barPr><m:e>' // p_body // '</m:e></m:bar>'
                else
                    s = '<m:groupChr><m:groupChrPr><m:chr m:val="' // &
                        xml_escape(codepoint_utf8(n%accent_cp), attribute=.true.) // '"/><m:pos m:val="' // &
                        trim(merge("bot", "top", n%below)) // '"/></m:groupChrPr><m:e>' // &
                        p_body // '</m:e></m:groupChr>'
                end if
            case (NOAD_FENCE)
                s = omml_fence(a, id, wp)
            case (NOAD_MATRIX)
                if (n%matrix_align) then
                    s = '<m:eqArr>'
                    do r = 1, n%matrix_nrows
                        s = s // '<m:e>'
                        do c = 1, n%matrix_ncols
                            if (c > 1) s = s // '<m:r>' // wp // '<m:t>&amp;</m:t></m:r>'
                            body_s = noad_to_omml(a, cell(a, id, r, c), wp)
                            s = s // body_s
                        end do
                        s = s // '</m:e>'
                    end do
                    s = s // '</m:eqArr>'
                else
                    s = '<m:m><m:mPr><m:mcs><m:mc><m:mcPr><m:count m:val="' // itoa(n%matrix_ncols) // &
                        '"/><m:mcJc m:val="center"/></m:mcPr></m:mc></m:mcs></m:mPr>'
                    do r = 1, n%matrix_nrows
                        s = s // '<m:mr>'
                        do c = 1, n%matrix_ncols
                            body_s = noad_to_omml(a, cell(a, id, r, c), wp)
                            s = s // '<m:e>' // body_s // '</m:e>'
                        end do
                        s = s // '</m:mr>'
                    end do
                    s = s // '</m:m>'
                end if
            case (NOAD_STYLE, NOAD_GLUE)
                s = ""
                return
            case default
                if (is_operator(a, id) .and. n%nucleus%kind /= FIELD_LIST .and. n_chars(op) == 1 &
                    .and. (body /= MATHLIST_NULL .or. n%sub%kind /= FIELD_EMPTY .or. n%sup%kind /= FIELD_EMPTY)) then
                    ! the parts first: gfortran loses recursive results
                    ! concatenated with the result variable
                    sub_s = p_sub
                    sup_s = p_sup
                    body_s = body_omml(a, body, wp)
                    pr = '<m:naryPr><m:chr m:val="' // xml_escape(op, attribute=.true.) // &
                        '"/><m:limLoc m:val="' // trim(merge("undOvr", "subSup", n%limits)) // '"/>'
                    if (n%sub%kind == FIELD_EMPTY) pr = pr // '<m:subHide m:val="1"/>'
                    if (n%sup%kind == FIELD_EMPTY) pr = pr // '<m:supHide m:val="1"/>'
                    s = '<m:nary>' // pr // '</m:naryPr><m:sub>' // sub_s // '</m:sub><m:sup>' // sup_s // &
                        '</m:sup><m:e>' // body_s // '</m:e></m:nary>'
                    return
                end if
                if (is_operator(a, id) .and. body /= MATHLIST_NULL .and. n%sub%kind == FIELD_EMPTY .and. &
                    n%sup%kind == FIELD_EMPTY) then
                    sub_s = field_omml(a, n%nucleus, wp)
                    body_s = body_omml(a, body, wp)
                    s = '<m:func><m:fName>' // sub_s // '</m:fName><m:e>' // body_s // '</m:e></m:func>'
                    return
                end if
                ! a prescript: scripts on an empty nucleus before a group
                e = field_omml(a, n%nucleus, wp)
                if (n%stack .and. n%sub%kind /= FIELD_EMPTY) then
                    s = '<m:limLow><m:e>' // e // '</m:e><m:lim>' // p_sub // '</m:lim></m:limLow>'
                else if (n%stack .and. n%sup%kind /= FIELD_EMPTY) then
                    s = '<m:limUpp><m:e>' // e // '</m:e><m:lim>' // p_sup // '</m:lim></m:limUpp>'
                else if (n%sub%kind /= FIELD_EMPTY .and. n%sup%kind /= FIELD_EMPTY) then
                    s = '<m:sSubSup><m:e>' // e // '</m:e><m:sub>' // p_sub // '</m:sub><m:sup>' // &
                        p_sup // '</m:sup></m:sSubSup>'
                else if (n%sub%kind /= FIELD_EMPTY) then
                    s = '<m:sSub><m:e>' // e // '</m:e><m:sub>' // p_sub // '</m:sub></m:sSub>'
                else if (n%sup%kind /= FIELD_EMPTY) then
                    s = '<m:sSup><m:e>' // e // '</m:e><m:sup>' // p_sup // '</m:sup></m:sSup>'
                else
                    s = e
                end if
            end select
        end associate
    end function omml_one

    recursive function omml_fence(a, id, wp) result(s)
        !! m:d: elements between separators where the list has them (a
        !! NOAD_STYLE first, then groups and separator characters), else one.
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id
        character(*), intent(in) :: wp
        character(len=:), allocatable :: s, sep, elements, part
        integer :: k
        sep = ""
        elements = ""
        k = a%noads(id)%body_id
        if (k /= MATHLIST_NULL) then
            if (a%noads(k)%kind == NOAD_STYLE) then
                k = a%noads(k)%next
                do while (k /= MATHLIST_NULL)
                    if (is_group(a, k)) then
                        part = noad_to_omml(a, a%noads(k)%nucleus%list_id, wp)
                        elements = elements // '<m:e>' // part // '</m:e>'
                    else
                        sep = text_of(a, a%noads(k)%nucleus)
                    end if
                    k = a%noads(k)%next
                end do
            end if
        end if
        if (len(elements) == 0) then
            part = noad_to_omml(a, a%noads(id)%body_id, wp)
            elements = '<m:e>' // part // '</m:e>'
        end if
        s = '<m:d><m:dPr><m:begChr m:val="' // xml_escape(delim(a%noads(id)%left_delim_cp), attribute=.true.) // &
            '"/>'
        if (len(sep) > 0) s = s // '<m:sepChr m:val="' // xml_escape(sep, attribute=.true.) // '"/>'
        s = s // '<m:endChr m:val="' // xml_escape(delim(a%noads(id)%right_delim_cp), attribute=.true.) // &
            '"/></m:dPr>' // elements // '</m:d>'
    end function omml_fence

    recursive function body_omml(a, body, wp) result(s)
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: body
        character(*), intent(in) :: wp
        character(len=:), allocatable :: s
        s = ""
        if (body /= MATHLIST_NULL) s = noad_to_omml(a, a%noads(body)%nucleus%list_id, wp)
    end function body_omml

    recursive function field_omml(a, f, wp) result(s)
        !! A field as runs: a list as its OMML, characters and text as m:r.
        type(math_arena_t), intent(in) :: a
        type(math_field_t), intent(in) :: f
        character(*), intent(in) :: wp
        character(len=:), allocatable :: s, rpr
        s = ""
        select case (f%kind)
        case (FIELD_LIST)
            s = noad_to_omml(a, f%list_id, wp)
        case (FIELD_CHAR, FIELD_TEXT)
            rpr = omml_style(f)
            s = '<m:r>' // rpr // wp // '<m:t xml:space="preserve">' // xml_escape(text_of(a, f)) // '</m:t></m:r>'
        end select
    end function field_omml

    function omml_style(f) result(s)
        !! m:rPr for a run's alphabet: upright (plain), bold, script, ...;
        !! italic letters need none. A text run is normal text.
        type(math_field_t), intent(in) :: f
        character(len=:), allocatable :: s
        s = ""
        ! upright text of several characters (a name, words): normal text,
        ! which Office keeps as one run
        if (f%kind == FIELD_TEXT .and. f%variant == MV_UPRIGHT .and. allocated(f%text)) then
            if (n_chars(f%text) > 1) then
                s = '<m:rPr><m:nor/></m:rPr>'
                return
            end if
        end if
        select case (f%variant)
        case (MV_UPRIGHT, MV_SYMBOL); s = '<m:rPr><m:sty m:val="p"/></m:rPr>'
        case (MV_BOLD); s = '<m:rPr><m:sty m:val="b"/></m:rPr>'
        case (MV_BOLDITALIC); s = '<m:rPr><m:sty m:val="bi"/></m:rPr>'
        case (MV_CAL); s = '<m:rPr><m:scr m:val="script"/></m:rPr>'
        case (MV_FRAK); s = '<m:rPr><m:scr m:val="fraktur"/></m:rPr>'
        case (MV_BB); s = '<m:rPr><m:scr m:val="double-struck"/></m:rPr>'
        case (MV_SANS); s = '<m:rPr><m:scr m:val="sans-serif"/></m:rPr>'
        case (MV_MONO); s = '<m:rPr><m:scr m:val="monospace"/></m:rPr>'
        end select
        ! non-letters are upright anyway
        if (f%variant == MV_UPRIGHT .and. f%kind == FIELD_CHAR) then
            if (.not. letter(f%codepoint)) s = ""
        end if
    end function omml_style

    ! --- MathML --------------------------------------------------------------

    recursive function noad_to_mathml(a, head) result(s)
        !! A math list as MathML elements (the content of m:math).
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: head
        character(len=:), allocatable :: s
        type(builder_t) :: b
        integer :: id
        id = head
        do while (id /= MATHLIST_NULL)
            if (id < 1 .or. id > a%n) exit
            call b%add(mathml_one(a, id))
            id = a%noads(id)%next
        end do
        s = b%str()
    end function noad_to_mathml

    recursive function mathml_one(a, id) result(s)
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id
        character(len=:), allocatable :: s, e, cell_s, p_num, p_den, p_body, p_index, p_sub, p_sup
        integer :: r, c
        ! every part first, as in omml_one
        p_num = noad_to_mathml(a, a%noads(id)%num_id)
        p_den = noad_to_mathml(a, a%noads(id)%den_id)
        p_body = noad_to_mathml(a, a%noads(id)%body_id)
        p_index = noad_to_mathml(a, a%noads(id)%index_id)
        p_sub = field_mathml(a, a%noads(id)%sub, NOAD_ORD)
        p_sup = field_mathml(a, a%noads(id)%sup, NOAD_ORD)
        associate (n => a%noads(id))
            select case (n%kind)
            case (NOAD_FRAC)
                s = '<mfrac'
                if (.not. n%fraction_rule) s = s // ' linethickness="0"'
                if (n%skewed) s = s // ' bevelled="true"'
                e = mrow(p_num)
                cell_s = mrow(p_den)
                s = s // '>' // e // cell_s // '</mfrac>'
                e = ""
            case (NOAD_RADICAL)
                if (n%index_id == MATHLIST_NULL) then
                    s = '<msqrt>' // p_body // '</msqrt>'
                else
                    s = '<mroot>' // mrow(p_body) // mrow(p_index) // &
                        '</mroot>'
                end if
            case (NOAD_ACC)
                s = '<mover accent="true">' // mrow(p_body) // '<mo>' // &
                    xml_escape(codepoint_utf8(n%accent_cp)) // '</mo></mover>'
            case (NOAD_OVER)
                if (n%accent_cp == -1) then
                    s = '<mover>' // mrow(p_body) // '<mo>' // codepoint_utf8(OVERLINE) // &
                        '</mo></mover>'
                else if (n%accent_cp == -2) then
                    s = '<munder>' // mrow(p_body) // '<mo>' // codepoint_utf8(UNDERLINE) // &
                        '</mo></munder>'
                else
                    s = '<' // trim(merge("munder", "mover ", n%below)) // '>' // mrow(p_body) // &
                        '<mo stretchy="true">' // xml_escape(codepoint_utf8(n%accent_cp)) // '</mo></' // &
                        trim(merge("munder", "mover ", n%below)) // '>'
                end if
            case (NOAD_FENCE)
                s = '<mrow><mo fence="true" form="prefix">' // xml_escape(delim(n%left_delim_cp)) // '</mo>' // &
                    p_body // '<mo fence="true" form="postfix">' // &
                    xml_escape(delim(n%right_delim_cp)) // '</mo></mrow>'
            case (NOAD_MATRIX)
                s = '<mtable'
                if (n%matrix_align) s = s // ' columnalign="' // align_columns(n%matrix_ncols) // '"'
                s = s // '>'
                do r = 1, n%matrix_nrows
                    s = s // '<mtr>'
                    do c = 1, n%matrix_ncols
                        cell_s = noad_to_mathml(a, cell(a, id, r, c))
                        s = s // '<mtd>' // cell_s // '</mtd>'
                    end do
                    s = s // '</mtr>'
                end do
                s = s // '</mtable>'
            case (NOAD_STYLE, NOAD_GLUE)
                s = ""
            case default
                e = field_mathml(a, n%nucleus, merge(NOAD_OP, n%kind, is_operator(a, id)))
                if (n%sub%kind == FIELD_EMPTY .and. n%sup%kind == FIELD_EMPTY) then
                    s = e
                else if (n%stack .or. (is_operator(a, id) .and. n%limits)) then
                    if (n%sub%kind /= FIELD_EMPTY .and. n%sup%kind /= FIELD_EMPTY) then
                        s = '<munderover>' // wrap(e) // wrap(p_sub) // &
                            wrap(p_sup) // '</munderover>'
                    else if (n%sub%kind /= FIELD_EMPTY) then
                        s = '<munder>' // wrap(e) // wrap(p_sub) // '</munder>'
                    else
                        s = '<mover>' // wrap(e) // wrap(p_sup) // '</mover>'
                    end if
                else if (n%sub%kind /= FIELD_EMPTY .and. n%sup%kind /= FIELD_EMPTY) then
                    s = '<msubsup>' // wrap(e) // wrap(p_sub) // &
                        wrap(p_sup) // '</msubsup>'
                else if (n%sub%kind /= FIELD_EMPTY) then
                    s = '<msub>' // wrap(e) // wrap(p_sub) // '</msub>'
                else
                    s = '<msup>' // wrap(e) // wrap(p_sup) // '</msup>'
                end if
            end select
        end associate
    end function mathml_one

    recursive function field_mathml(a, f, kind) result(s)
        !! A field as MathML tokens: digits mn, letters mi, a text run mtext,
        !! anything else mo.
        type(math_arena_t), intent(in) :: a
        type(math_field_t), intent(in) :: f
        integer, intent(in) :: kind
        character(len=:), allocatable :: s, t, v, tag
        integer :: pos, cp
        s = ""
        select case (f%kind)
        case (FIELD_LIST)
            s = mrow(noad_to_mathml(a, f%list_id))
            return
        case (FIELD_EMPTY)
            s = "<mrow/>"
            return
        end select
        t = text_of(a, f)
        if (len(t) == 0) return
        pos = 1
        call utf8_next(t, pos, cp)
        v = variant_name(f)
        if (f%kind == FIELD_TEXT .and. f%variant == MV_UPRIGHT .and. allocated(f%text) .and. n_chars(t) > 1 .and. &
            verify(t, "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789.") > 0) then
            tag = "mtext"
            v = ""
        else if (verify(t, "0123456789.") == 0) then
            tag = "mn"
            v = ""
        else if (letter(cp) .and. kind /= NOAD_OP) then
            tag = "mi"
            ! one letter is italic, several upright: say only the other cases
            if (n_chars(t) > 1 .and. v == "normal") v = ""
            if (n_chars(t) > 1 .and. len(v) == 0 .and. f%variant == MV_ITALIC) v = "italic"
        else
            tag = "mo"
            if (v == "normal") v = ""
        end if
        s = "<" // tag
        if (len(v) > 0) s = s // ' mathvariant="' // v // '"'
        if (tag == "mo" .and. kind == NOAD_OP) s = s // ' largeop="true"'
        s = s // ">" // xml_escape(t) // "</" // tag // ">"
    end function field_mathml

    function variant_name(f) result(v)
        type(math_field_t), intent(in) :: f
        character(len=:), allocatable :: v
        select case (f%variant)
        case (MV_UPRIGHT, MV_SYMBOL); v = "normal"
        case (MV_BOLD); v = "bold"
        case (MV_BOLDITALIC); v = "bold-italic"
        case (MV_CAL); v = "script"
        case (MV_FRAK); v = "fraktur"
        case (MV_BB); v = "double-struck"
        case (MV_SANS); v = "sans-serif"
        case (MV_MONO); v = "monospace"
        case default; v = ""
        end select
    end function variant_name

    function wrap(s) result(t)
        !! An argument as one element: a row as it is, tokens in a row.
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        t = s
        if (len(s) >= 6) then
            if (s(1:6) == "<mrow>" .and. s(len(s) - 6:) == "</mrow>") return
        end if
        t = mrow(s)
    end function wrap

    function mrow(s) result(t)
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        t = "<mrow>" // s // "</mrow>"
    end function mrow

    function align_columns(n) result(s)
        !! Columns right and left aligned in turn, as aligned equations.
        integer, intent(in) :: n
        character(len=:), allocatable :: s
        integer :: k
        s = ""
        do k = 1, n
            if (k > 1) s = s // " "
            s = s // trim(merge("right", "left ", mod(k, 2) == 1))
        end do
    end function align_columns

    ! --- reading MathML ------------------------------------------------------

    subroutine mathml_parse(text, a, head, display, st)
        !! The math list of a MathML document (an OpenDocument formula's
        !! content.xml or a bare m:math), built in arena a; `display` when
        !! the formula is a block.
        character(*), intent(in) :: text
        type(math_arena_t), intent(inout) :: a
        integer, intent(out) :: head
        logical, intent(out) :: display
        type(status_t), intent(out) :: st
        type(xml_doc_t) :: x
        integer :: root
        head = MATHLIST_NULL
        display = .false.
        call xml_parse(text, x, st)
        if (.not. st%ok()) return
        root = x%root
        if (xml_local(x, root) /= "math") then
            st = status_fail(STD_ERR_FORMAT, "not MathML: the root is no math element")
            return
        end if
        display = xml_attr(x, root, "display") == "block"
        head = children(x, a, root)
    end subroutine mathml_parse

    recursive integer function children(x, a, e) result(head)
        !! The noads of e's child elements in turn.
        type(xml_doc_t), intent(in) :: x
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: e
        integer :: c, tail
        head = MATHLIST_NULL
        tail = MATHLIST_NULL
        c = x%nodes(e)%first
        do while (c > 0)
            if (x%nodes(c)%kind == XML_ELEMENT) call element(x, a, c, head, tail)
            c = x%nodes(c)%next
        end do
    end function children

    recursive subroutine element(x, a, e, head, tail)
        !! The noads of one MathML element appended to head..tail. Lists are
        !! built before a noad refers to them: building grows the arena.
        type(xml_doc_t), intent(in) :: x
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: e
        integer, intent(inout) :: head, tail
        integer :: id, k(3), r, c, nr, nc, row, col, first, last
        integer, allocatable :: cells(:)
        character(len=:), allocatable :: local
        local = xml_local(x, e)
        select case (local)
        case ("mi", "mn", "mo", "mtext", "ms")
            call token(x, a, e, head, tail)
        case ("mrow", "mstyle", "mpadded", "mphantom", "menclose", "semantics", "math", "merror")
            if (local == "semantics") then
                ! the presentation, not the annotations
                c = nth(x, e, 1)
                if (c > 0) call element(x, a, c, head, tail)
                return
            end if
            first = nth(x, e, 1)
            last = last_child(x, e)
            if (local == "mrow" .and. first > 0 .and. last > 0 .and. first /= last) then
                if (xml_local(x, first) == "mo" .and. xml_attr(x, first, "fence") == "true" .and. &
                    xml_local(x, last) == "mo" .and. xml_attr(x, last, "fence") == "true") then
                    k(1) = between(x, a, e, first, last)
                    id = new_noad(a)
                    a%noads(id)%kind = NOAD_FENCE
                    a%noads(id)%body_id = k(1)
                    a%noads(id)%left_delim_cp = first_cp(xml_content(x, first))
                    a%noads(id)%right_delim_cp = first_cp(xml_content(x, last))
                    call append(a, head, tail, id)
                    return
                end if
            end if
            k(1) = children(x, a, e)
            if (local == "mrow" .and. k(1) /= MATHLIST_NULL) then
                id = group(a, k(1))
            else
                ! other wrappers are transparent
                do while (k(1) /= MATHLIST_NULL)
                    id = k(1)
                    k(1) = a%noads(id)%next
                    a%noads(id)%next = MATHLIST_NULL
                    call append(a, head, tail, id)
                end do
                return
            end if
            call append(a, head, tail, id)
        case ("mfrac")
            k(1) = arg(x, a, e, 1)
            k(2) = arg(x, a, e, 2)
            id = new_noad(a)
            a%noads(id)%kind = NOAD_FRAC
            a%noads(id)%num_id = k(1)
            a%noads(id)%den_id = k(2)
            a%noads(id)%fraction_rule = xml_attr(x, e, "linethickness") /= "0"
            a%noads(id)%skewed = xml_attr(x, e, "bevelled") == "true"
            call append(a, head, tail, id)
        case ("msqrt", "mroot")
            if (local == "msqrt") then
                k(1) = children(x, a, e)
                k(2) = MATHLIST_NULL
            else
                k(1) = arg(x, a, e, 1)
                k(2) = arg(x, a, e, 2)
            end if
            id = new_noad(a)
            a%noads(id)%kind = NOAD_RADICAL
            a%noads(id)%body_id = k(1)
            a%noads(id)%index_id = k(2)
            call append(a, head, tail, id)
        case ("msub", "msup", "msubsup", "munder", "mover", "munderover")
            call scripts(x, a, e, local, head, tail)
        case ("mtable")
            nr = 0
            nc = 0
            r = x%nodes(e)%first
            do while (r > 0)
                if (x%nodes(r)%kind == XML_ELEMENT) then
                    nr = nr + 1
                    nc = max(nc, count_children(x, r))
                end if
                r = x%nodes(r)%next
            end do
            allocate (cells(max(1, nr) * max(1, nc)))
            cells = MATHLIST_NULL
            row = 0
            r = x%nodes(e)%first
            do while (r > 0)
                if (x%nodes(r)%kind == XML_ELEMENT) then
                    row = row + 1
                    col = 0
                    c = x%nodes(r)%first
                    do while (c > 0)
                        if (x%nodes(c)%kind == XML_ELEMENT) then
                            col = col + 1
                            cells((row - 1) * nc + col) = children(x, a, c)
                        end if
                        c = x%nodes(c)%next
                    end do
                end if
                r = x%nodes(r)%next
            end do
            id = new_noad(a)
            a%noads(id)%kind = NOAD_MATRIX
            a%noads(id)%matrix_nrows = max(1, nr)
            a%noads(id)%matrix_ncols = max(1, nc)
            a%noads(id)%matrix_align = index(xml_attr(x, e, "columnalign"), "right left") == 1
            call move_alloc(cells, a%noads(id)%matrix_cells)
            call append(a, head, tail, id)
        case ("mspace")
            continue
        case default
            ! unknown elements: their content
            k(1) = children(x, a, e)
            if (k(1) /= MATHLIST_NULL) then
                id = group(a, k(1))
                call append(a, head, tail, id)
            end if
        end select
    end subroutine element

    recursive subroutine scripts(x, a, e, local, head, tail)
        !! Scripts and limits: an operator's limits, an accent, a bar or a
        !! character over or under, scripts stacked over and under, or
        !! ordinary scripts.
        type(xml_doc_t), intent(in) :: x
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: e
        character(*), intent(in) :: local
        integer, intent(inout) :: head, tail
        integer :: base, s1, s2, id, mark, cp
        base = arg(x, a, e, 1)
        s1 = arg(x, a, e, 2)
        s2 = MATHLIST_NULL
        if (local == "msubsup" .or. local == "munderover") s2 = arg(x, a, e, 3)
        ! an accent, bar or brace: a single character over or under the base
        if (local == "mover" .or. local == "munder") then
            mark = nth(x, e, 2)
            if (mark > 0) then
                if (xml_local(x, mark) == "mo" .and. .not. is_op(a, base)) then
                    cp = first_cp(xml_content(x, mark))
                    id = new_noad(a)
                    a%noads(id)%body_id = base
                    if (local == "mover" .and. xml_attr(x, e, "accent") == "true") then
                        a%noads(id)%kind = NOAD_ACC
                        a%noads(id)%accent_cp = cp
                    else
                        a%noads(id)%kind = NOAD_OVER
                        a%noads(id)%accent_cp = cp
                        a%noads(id)%below = local == "munder"
                        if (cp == OVERLINE .and. local == "mover") a%noads(id)%accent_cp = -1
                        if (cp == UNDERLINE .and. local == "munder") a%noads(id)%accent_cp = -2
                    end if
                    call append(a, head, tail, id)
                    return
                end if
            end if
        end if
        id = as_nucleus(a, base)
        select case (local)
        case ("msub", "munder")
            a%noads(id)%sub = list_field(s1)
        case ("msup", "mover")
            a%noads(id)%sup = list_field(s1)
        case default
            a%noads(id)%sub = list_field(s1)
            a%noads(id)%sup = list_field(s2)
        end select
        if (local(1:2) == "mu" .or. local == "mover") then
            if (a%noads(id)%kind == NOAD_OP) then
                a%noads(id)%limits = .true.
            else
                a%noads(id)%stack = .true.
            end if
        else if (a%noads(id)%kind == NOAD_OP) then
            a%noads(id)%limits = .false.
        end if
        call append(a, head, tail, id)
    end subroutine scripts

    subroutine token(x, a, e, head, tail)
        !! A token: mtext and multi-letter identifiers as one run, other
        !! tokens one noad per character with its class.
        type(xml_doc_t), intent(in) :: x
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: e
        integer, intent(inout) :: head, tail
        character(len=:), allocatable :: t, local, v
        integer :: pos, cp, id, variant, cls
        local = xml_local(x, e)
        t = xml_content(x, e)
        v = xml_attr(x, e, "mathvariant")
        variant = MV_ITALIC
        select case (v)
        case ("normal"); variant = MV_UPRIGHT
        case ("bold"); variant = MV_BOLD
        case ("bold-italic"); variant = MV_BOLDITALIC
        case ("script"); variant = MV_CAL
        case ("fraktur"); variant = MV_FRAK
        case ("double-struck"); variant = MV_BB
        case ("sans-serif"); variant = MV_SANS
        case ("monospace"); variant = MV_MONO
        case ("italic"); variant = MV_ITALIC
        case default
            if (local /= "mi") variant = MV_UPRIGHT
        end select
        if (len(t) == 0) return
        if (local == "mtext" .or. local == "ms" .or. (local == "mi" .and. n_chars(t) > 1)) then
            id = new_noad(a)
            a%noads(id)%nucleus%kind = FIELD_TEXT
            a%noads(id)%nucleus%text = t
            a%noads(id)%nucleus%variant = MV_UPRIGHT
            if (local == "mi" .and. v /= "") a%noads(id)%nucleus%variant = variant
            a%noads(id)%text_run = local /= "mi"
            call append(a, head, tail, id)
            return
        end if
        pos = 1
        do while (pos <= len(t))
            call utf8_next(t, pos, cp)
            id = new_noad(a)
            a%noads(id)%nucleus = math_field_t(kind=FIELD_CHAR, codepoint=cp, variant=variant)
            cls = symbol_class(cp)
            if (local == "mo" .and. xml_attr(x, e, "largeop") == "true") cls = SYM_OP
            select case (cls)
            case (SYM_OP); a%noads(id)%kind = NOAD_OP
            case (SYM_BIN); a%noads(id)%kind = NOAD_BIN
            case (SYM_REL); a%noads(id)%kind = NOAD_REL
            case (SYM_OPEN); a%noads(id)%kind = NOAD_OPEN
            case (SYM_CLOSE); a%noads(id)%kind = NOAD_CLOSE
            case (SYM_PUNCT); a%noads(id)%kind = NOAD_PUNCT
            end select
            a%noads(id)%atom_class = a%noads(id)%kind
            call append(a, head, tail, id)
        end do
    end subroutine token

    ! --- helpers -------------------------------------------------------------

    recursive integer function arg(x, a, e, k) result(head)
        !! The list of e's k-th child element.
        type(xml_doc_t), intent(in) :: x
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: e, k
        integer :: c, tail
        head = MATHLIST_NULL
        tail = MATHLIST_NULL
        c = nth(x, e, k)
        if (c > 0) call element(x, a, c, head, tail)
        ! an mrow argument is its content, not a group of it
        if (head /= MATHLIST_NULL) then
            if (a%noads(head)%next == MATHLIST_NULL .and. is_group(a, head)) head = a%noads(head)%nucleus%list_id
        end if
    end function arg

    recursive integer function between(x, a, e, first, last) result(head)
        type(xml_doc_t), intent(in) :: x
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: e, first, last
        integer :: c, tail
        head = MATHLIST_NULL
        tail = MATHLIST_NULL
        c = x%nodes(first)%next
        do while (c > 0 .and. c /= last)
            if (x%nodes(c)%kind == XML_ELEMENT) call element(x, a, c, head, tail)
            c = x%nodes(c)%next
        end do
    end function between

    integer function as_nucleus(a, list) result(id)
        !! A single noad without scripts as itself, else the list as a group.
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: list
        if (list /= MATHLIST_NULL) then
            if (a%noads(list)%next == MATHLIST_NULL .and. a%noads(list)%sub%kind == FIELD_EMPTY .and. &
                a%noads(list)%sup%kind == FIELD_EMPTY .and. a%noads(list)%kind <= NOAD_PUNCT) then
                id = list
                return
            end if
        end if
        id = group(a, list)
    end function as_nucleus

    logical function is_op(a, list)
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: list
        is_op = .false.
        if (list == MATHLIST_NULL) return
        is_op = a%noads(list)%kind == NOAD_OP .and. a%noads(list)%next == MATHLIST_NULL
    end function is_op

    integer function group(a, list) result(id)
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: list
        id = new_noad(a)
        a%noads(id)%nucleus = list_field(list)
    end function group

    type(math_field_t) function list_field(list) result(f)
        integer, intent(in) :: list
        f%kind = FIELD_LIST
        f%list_id = list
    end function list_field

    subroutine append(a, head, tail, id)
        type(math_arena_t), intent(inout) :: a
        integer, intent(inout) :: head, tail
        integer, intent(in) :: id
        if (head == MATHLIST_NULL) then
            head = id
        else
            a%noads(tail)%next = id
        end if
        tail = id
        do while (a%noads(tail)%next /= MATHLIST_NULL)
            tail = a%noads(tail)%next
        end do
    end subroutine append

    logical function is_operator(a, id)
        !! A large operator or function name, by kind or by atom class.
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id
        integer :: cp, cls
        logical :: found
        is_operator = a%noads(id)%kind == NOAD_OP .or. (a%noads(id)%kind == NOAD_ORD .and. &
            a%noads(id)%atom_class == NOAD_OP .and. a%noads(id)%nucleus%kind /= FIELD_LIST)
        if (is_operator .or. a%noads(id)%kind /= NOAD_ORD) return
        ! a symbol command the layout classes later (LaTeX's \sum)
        if (a%noads(id)%nucleus%kind == FIELD_TEXT .and. a%noads(id)%nucleus%variant == MV_SYMBOL) then
            call symbol_lookup(a%noads(id)%nucleus%text, cp, cls, found)
            is_operator = found .and. cls == SYM_OP
        end if
    end function is_operator

    logical function is_group(a, id)
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id
        is_group = a%noads(id)%kind == NOAD_ORD .and. a%noads(id)%nucleus%kind == FIELD_LIST .and. &
            a%noads(id)%sub%kind == FIELD_EMPTY .and. a%noads(id)%sup%kind == FIELD_EMPTY .and. &
            .not. a%noads(id)%stack
    end function is_group

    logical function takes_argument(a, id)
        !! An operator written as m:nary (one character) or m:func (a name
        !! without scripts), which take the group after them as argument.
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id
        character(len=:), allocatable :: op
        op = text_of(a, a%noads(id)%nucleus)
        takes_argument = is_operator(a, id) .and. ((a%noads(id)%nucleus%kind /= FIELD_LIST .and. &
            n_chars(op) == 1) .or. (a%noads(id)%sub%kind == FIELD_EMPTY .and. a%noads(id)%sup%kind == FIELD_EMPTY))
    end function takes_argument

    integer function cell(a, id, r, c) result(head)
        type(math_arena_t), intent(in) :: a
        integer, intent(in) :: id, r, c
        integer :: k
        head = MATHLIST_NULL
        if (.not. allocated(a%noads(id)%matrix_cells)) return
        k = (r - 1) * a%noads(id)%matrix_ncols + c
        if (k <= size(a%noads(id)%matrix_cells)) head = a%noads(id)%matrix_cells(k)
    end function cell

    function text_of(a, f) result(s)
        !! A character or text field as UTF-8; a symbol name as its character.
        type(math_arena_t), intent(in) :: a
        type(math_field_t), intent(in) :: f
        character(len=:), allocatable :: s
        integer :: cp, cls
        logical :: found
        s = ""
        select case (f%kind)
        case (FIELD_CHAR)
            s = codepoint_utf8(f%codepoint)
        case (FIELD_TEXT)
            if (.not. allocated(f%text)) return
            s = f%text
            if (f%variant == MV_SYMBOL) then
                call symbol_lookup(f%text, cp, cls, found)
                if (found .and. cp > 0) s = codepoint_utf8(cp)
            end if
        end select
        if (a%n < 0) s = ""
    end function text_of

    function delim(cp) result(s)
        integer, intent(in) :: cp
        character(len=:), allocatable :: s
        s = ""
        if (cp > 0) s = codepoint_utf8(cp)
    end function delim

    integer function first_cp(s) result(cp)
        character(*), intent(in) :: s
        integer :: pos
        cp = 0
        if (len(s) == 0) return
        pos = 1
        call utf8_next(s, pos, cp)
    end function first_cp

    integer function n_chars(s) result(n)
        character(*), intent(in) :: s
        integer :: pos, cp
        n = 0
        pos = 1
        do while (pos <= len(s))
            call utf8_next(s, pos, cp)
            n = n + 1
        end do
    end function n_chars

    logical function letter(cp)
        integer, intent(in) :: cp
        letter = (cp >= 65 .and. cp <= 90) .or. (cp >= 97 .and. cp <= 122) .or. (cp >= int(z'0391') .and. &
            cp <= int(z'03C9')) .or. (cp >= int(z'1D400') .and. cp <= int(z'1D7FF'))
    end function letter

    integer function nth(x, e, k) result(c)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e, k
        integer :: j
        j = 0
        c = x%nodes(e)%first
        do while (c > 0)
            if (x%nodes(c)%kind == XML_ELEMENT) then
                j = j + 1
                if (j == k) return
            end if
            c = x%nodes(c)%next
        end do
    end function nth

    integer function last_child(x, e) result(c)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        integer :: j
        c = 0
        j = x%nodes(e)%first
        do while (j > 0)
            if (x%nodes(j)%kind == XML_ELEMENT) c = j
            j = x%nodes(j)%next
        end do
    end function last_child

    integer function count_children(x, e) result(n)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        integer :: c
        n = 0
        c = x%nodes(e)%first
        do while (c > 0)
            if (x%nodes(c)%kind == XML_ELEMENT) n = n + 1
            c = x%nodes(c)%next
        end do
    end function count_children

    function itoa(i) result(s)
        integer, intent(in) :: i
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write (buf, '(i0)') i
        s = trim(buf)
    end function itoa

end module fortmath_markup

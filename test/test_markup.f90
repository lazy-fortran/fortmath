program test_markup
    !! Math lists as MathML and Office Math. MathML read back is a fixpoint
    !! of the writer (MathML -> list -> MathML), so formulas survive an
    !! OpenDocument round trip; both markups name each construct.
    use fortstd, only: status_t
    use fortmath_tex, only: latex_math_parse
    use fortmath_markup, only: noad_to_mathml, noad_to_omml, mathml_parse
    use fortmath_list, only: math_arena_t
    implicit none
    integer :: failures = 0

    call rtrip('x^{2}+y_{i}', '<msup>')
    call rtrip('\frac{a}{b}', '<mfrac>')
    call rtrip('\binom{n}{k}', 'linethickness="0"')
    call rtrip('\sqrt{x}', '<msqrt>')
    call rtrip('\sqrt[3]{x}', '<mroot>')
    call rtrip('\sum_{i=1}^{n} i', '<munderover>')
    call rtrip('\left(a+b\right)', 'fence="true"')
    call rtrip('\hat{x}', 'accent="true"')
    call rtrip('\overline{ab}', '<mover>')
    call rtrip('\begin{pmatrix}a & b \\ c & d\end{pmatrix}', '<mtable>')
    call rtrip('\mathbb{R}', 'double-struck')
    call rtrip('\alpha+\beta', '&#945;')
    call rtrip('\sin x', '<mi>sin</mi>')
    call omml('\frac{a}{b}', '<m:f><m:num>')
    call omml('\sum_{i=1}^{n} i', '<m:nary>')
    call omml('\sqrt{x}', '<m:degHide m:val="1"/>')
    call omml('x^{2}', '<m:sSup>')
    call omml('\left(a\right)', '<m:d>')
    call omml('\begin{pmatrix}a & b\end{pmatrix}', '<m:m>')
    call omml('\hat{x}', '<m:acc>')
    call omml('\text{max}', '<m:rPr><m:nor/></m:rPr>')
    call word_runs()
    call nested_operators()
    call not_math()
    if (failures > 0) error stop 1
    print '(a)', "markup: all checks passed"

contains

    subroutine rtrip(latex, tag)
        !! LaTeX -> list -> MathML -> list -> MathML gives the same MathML,
        !! which names the construct by `tag`.
        character(*), intent(in) :: latex, tag
        type(math_arena_t) :: a, b
        type(status_t) :: st
        integer :: head, back
        logical :: display
        character(len=:), allocatable :: m1, m2
        call latex_math_parse(latex, a, head)
        m1 = noad_to_mathml(a, head)
        call mathml_parse('<math xmlns="http://www.w3.org/1998/Math/MathML">' // m1 // '</math>', b, back, &
            display, st)
        m2 = noad_to_mathml(b, back)
        if (.not. st%ok() .or. m1 /= m2) then
            failures = failures + 1
            print '(a)', "FAIL: MathML of " // latex // " read back differs"
            print '(a)', "  first:  " // m1
            print '(a)', "  second: " // m2
        end if
        if (index(m1, tag) == 0 .and. index(entities(m1), tag) == 0) then
            failures = failures + 1
            print '(a)', "FAIL: MathML of " // latex // " lacks " // tag // ": " // m1
        end if
    end subroutine rtrip

    subroutine omml(latex, tag)
        character(*), intent(in) :: latex, tag
        type(math_arena_t) :: a
        integer :: head
        character(len=:), allocatable :: s
        call latex_math_parse(latex, a, head)
        s = noad_to_omml(a, head)
        if (index(s, tag) == 0) then
            failures = failures + 1
            print '(a)', "FAIL: Office Math of " // latex // " lacks " // tag // ": " // s
        end if
    end subroutine omml

    subroutine not_math()
        !! A document that only declares the MathML namespace (a chart's) is
        !! no formula.
        type(math_arena_t) :: a
        type(status_t) :: st
        integer :: head
        logical :: display
        call mathml_parse('<office:document-content xmlns:office="urn:x" xmlns:math="http://www.w3.org/1998/' // &
            'Math/MathML"><office:body/></office:document-content>', a, head, display, st)
        if (st%ok()) then
            failures = failures + 1
            print '(a)', "FAIL: a chart's content is not read as a formula"
        end if
    end subroutine not_math

    subroutine nested_operators()
        !! Three integrals with limits of several atoms, each the argument
        !! of the one before, as Word stores them.
        type(math_arena_t) :: a
        type(status_t) :: st
        integer :: head
        logical :: display
        character(len=:), allocatable :: s, lim
        lim = '<mrow><mo>-</mo><mi>&#960;</mi><mo>/</mo><mn>2</mn></mrow><mrow><mi>&#960;</mi><mo>/</mo><mn>2</mn></mrow>'
        call mathml_parse('<math><munderover><mo largeop="true">&#8747;</mo>' // lim // '</munderover><mrow>' // &
            '<munderover><mo largeop="true">&#8747;</mo>' // lim // '</munderover><mrow><munderover>' // &
            '<mo largeop="true">&#8747;</mo>' // lim // '</munderover><mrow><mi>f</mi><mi>x</mi></mrow></mrow>' // &
            '</mrow></math>', a, head, display, st)
        s = noad_to_omml(a, head, '<w:rPr/>')
        if (scan(s, achar(0)) > 0 .or. count_of(s, '<m:nary>') /= 3 .or. index(s, '>f</m:t>') == 0) then
            failures = failures + 1
            print '(a)', "FAIL: nested operators written whole: " // s
        end if
    end subroutine nested_operators

    subroutine word_runs()
        !! Word's run properties go into every math run.
        type(math_arena_t) :: a
        integer :: head
        character(len=:), allocatable :: s
        call latex_math_parse('x+\frac{1}{y}', a, head)
        s = noad_to_omml(a, head, '<w:rPr><w:sz w:val="20"/></w:rPr>')
        if (count_of(s, '<w:sz w:val="20"/>') /= count_of(s, '<m:r>')) then
            failures = failures + 1
            print '(a)', "FAIL: Word run properties in every math run: " // s
        end if
    end subroutine word_runs

    integer function count_of(s, what) result(n)
        character(*), intent(in) :: s, what
        integer :: k, j
        n = 0
        k = 1
        do
            j = index(s(k:), what)
            if (j == 0) return
            n = n + 1
            k = k + j + len(what) - 1
        end do
    end function count_of

    function entities(s) result(t)
        !! Non-ASCII characters as decimal character references.
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        character(len=16) :: buf
        integer :: k, cp, n, j
        t = ""
        k = 1
        do while (k <= len(s))
            cp = iachar(s(k:k))
            n = 1
            if (cp >= 240) then
                cp = iand(cp, 7); n = 4
            else if (cp >= 224) then
                cp = iand(cp, 15); n = 3
            else if (cp >= 192) then
                cp = iand(cp, 31); n = 2
            end if
            if (n > 1) then
                do j = 1, n - 1
                    cp = cp * 64 + iand(iachar(s(k + j:k + j)), 63)
                end do
                write (buf, '(i0)') cp
                t = t // "&#" // trim(buf) // ";"
            else
                t = t // s(k:k)
            end if
            k = k + n
        end do
    end function entities

end program test_markup

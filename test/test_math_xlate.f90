program test_math_xlate
    !! Math translation. Both directions route through the noad IR, never
    !! source-to-source: forward (Typst -> LaTeX) is typst_math_parse ->
    !! noad_to_latex, inverse (LaTeX -> Typst) is latex_math_parse ->
    !! noad_to_typst. Expected strings are the IR's serialization -- spaces are
    !! normalized, groups use \left..\right, and constructs tx's parsers do not
    !! model are not invented. Because the inverse is IR-based too, LaTeX -> Typst
    !! -> LaTeX is a fixpoint (asserted by rtrip).
    use fortmath_translate, only: typst_math_to_latex, latex_math_to_typst
    use fortmath_tex, only: latex_math_parse
    use fortmath_list, only: math_arena_t, MATHLIST_NULL, NOAD_FENCE, NOAD_FRAC, &
        NOAD_OVER, NOAD_MATRIX, FIELD_EMPTY, FIELD_LIST
    implicit none

    type(math_arena_t) :: arena
    integer :: head, body

    ! Forward: Typst -> LaTeX through the noad IR.
    call check('a + b', 'a+b', 'plain operators')
    call check('pi/2', '\frac{\pi }{2}', 'fraction of symbol and number')
    call check('a/b', '\frac{a}{b}', 'fraction of letters')
    call check('(a + b)/c', '\frac{a+b}{c}', 'fraction of a grouped numerator')
    call check('a/(b + c)', '\frac{a}{b+c}', 'fraction of a grouped denominator')
    call check('(n (n+1)) / 2', '\frac{n\left(n+1\right)}{2}', &
        'showcase fraction grouping')
    call check('x^2', 'x^{2}', 'superscript braces')
    call check('a_i', 'a_{i}', 'subscript braces')
    call check('e^(i k)', 'e^{ik}', 'grouped superscript')
    call check('sqrt(x)', '\sqrt{x}', 'sqrt function')
    call check('abs(x)', '\left|x\right|', 'abs fence')
    call check('binom(n, k)', '\binom{n}{k}', 'binomial stack')
    call check('alpha + beta', '\alpha +\beta ', 'greek symbols')
    call check('a times b', 'a\times b', 'named binary operator')
    call check('hat(x)', '\hat{x}', 'accent function')
    call check('norm(v)', '\left\|v\right\|', 'norm fence')
    call check('vec(x)', '\begin{pmatrix}x\end{pmatrix}', 'vector table')
    call check('mat(a, b; c, d)', '\begin{pmatrix}a & b \\ c & d\end{pmatrix}', &
        'matrix table')
    call check('cases(x, y)', '\begin{cases}x \\ y\end{cases}', 'cases table')
    call check('bb(R)', '\mathbb{R}', 'blackboard alphabet')
    call check('div E', '\nabla \cdot E', 'divergence lowering')
    call check('curl E', '\nabla \times E', 'curl lowering')
    call check('pdv(f, x, 2)', '\frac{\partial ^{2}f}{\partial x^{2}}', &
        'second-order partial derivative')

    ! Inverse: LaTeX -> Typst, through the noad IR.
    call rcheck('\frac{\pi}{2}', 'pi/2', 'inverse fraction')
    call rcheck('x^{2}', 'x^2', 'inverse single superscript')
    call rcheck('x^{a+b}', 'x^(a + b)', 'inverse grouped superscript')
    call rcheck('\sqrt{x}', 'sqrt(x)', 'inverse sqrt')
    call rcheck('\sqrt[3]{x}', 'root(3, x)', 'inverse nth root')
    call rcheck('\binom{n}{k}', 'binom(n, k)', 'inverse binomial')
    call rcheck('\dfrac{1}{x}', '1/x', 'inverse display fraction')
    call rcheck('\tfrac{a+b}{c}', '(a + b)/c', 'inverse text fraction')
    call rcheck('\overline{x+y}', 'overline(x + y)', 'inverse overline')
    call rcheck('\underline{x}', 'underline(x)', 'inverse underline')
    call rcheck('\left\{x\middle|x\right\}', '{x | x}', 'literal middle fence')
    call rcheck('\dv{f}{x}', '(diff f)/(diff x)', 'inverse total derivative')
    call rcheck('\pdv[2]{g}{t}', '(partial^2 g)/(partial t^2)', &
        'inverse partial derivative order')
    call rcheck('\abs{x}+\norm{v}', '|x| + ||v||', 'physics absolute and norm')
    call rcheck('\grad f+\vdot\mathbf{a}', 'nabla f + dot bold(a)', &
        'physics vector calculus aliases')
    call rcheck('\num{1e4}', '1 × 10^4', 'siunitx scientific number')
    call rcheck('\qty{a+b}', 'a + b', 'physics one-argument qty')
    call latex_math_parse('\binom{n}{k}', arena, head)
    if (head == MATHLIST_NULL) error stop 'math xlate: empty TeX binomial parse'
    if (arena%noads(head)%kind /= NOAD_FENCE) &
        error stop 'math xlate: TeX binomial lost its delimiters'
    body = arena%noads(head)%body_id
    if (body == MATHLIST_NULL) error stop 'math xlate: TeX binomial lost its stack'
    if (arena%noads(body)%kind /= NOAD_FRAC .or. arena%noads(body)%fraction_rule) &
        error stop 'math xlate: TeX binomial stack has a rule'
    call latex_math_parse('\dfrac{a}{b}', arena, head)
    if (arena%noads(head)%kind /= NOAD_FRAC .or. &
        .not. arena%noads(head)%fraction_rule) &
        error stop 'math xlate: dfrac did not lower to a ruled fraction'
    call latex_math_parse('\overline{x}', arena, head)
    if (arena%noads(head)%kind /= NOAD_OVER .or. &
        arena%noads(head)%accent_cp /= -1) &
        error stop 'math xlate: overline lost its decoration tag'
    call latex_math_parse('\overset{!}{=}', arena, head)
    if (arena%noads(head)%sup%kind /= FIELD_LIST .or. &
        arena%noads(head)%sub%kind /= FIELD_EMPTY) &
        error stop 'math xlate: overset did not become a superscripted base'
    call latex_math_parse('\abs{x}', arena, head)
    if (arena%noads(head)%kind /= NOAD_FENCE .or. &
        arena%noads(head)%left_delim_cp /= 124 .or. &
        arena%noads(head)%right_delim_cp /= 124) &
        error stop 'math xlate: abs did not lower to a paired fence'
    call latex_math_parse( &
        '\begin{cases}x & \text{if } x>0 \\ y & \text{otherwise}\end{cases}', &
        arena, head)
    if (arena%noads(head)%kind /= NOAD_MATRIX .or. &
        arena%noads(head)%matrix_nrows /= 2 .or. &
        arena%noads(head)%matrix_ncols /= 2 .or. &
        .not. allocated(arena%noads(head)%matrix_cells)) then
        error stop 'math xlate: cases did not preserve its two-column matrix'
    end if
    call rcheck('\alpha + \beta', 'alpha + beta', 'inverse greek strips slash')
    call rcheck('a \cdot b', 'a dot b', 'inverse named operator')
    call rcheck('\mathbf{x}', 'bold(x)', 'inverse alphabet wrapper')

    ! Round-trip through the IR both ways: LaTeX form is a fixpoint.
    call rtrip('\frac{\pi }{2}')
    call rtrip('\sqrt{x}')
    call rtrip('x^{2}')
    call rtrip('\binom{n}{k}')

    print '(a)', 'All math xlate tests passed.'

contains

    subroutine check(src, want, what)
        character(len=*), intent(in) :: src, want, what
        character(len=:), allocatable :: got

        got = typst_math_to_latex(src)
        if (got /= want) then
            print '(a)', 'FAIL: '//what
            print '(a)', '  src:  '//src
            print '(a)', '  want: '//want
            print '(a)', '  got:  '//got
            error stop 'math xlate mismatch'
        end if
    end subroutine check

    subroutine rtrip(latex)
        !! LaTeX -> Typst -> LaTeX, both legs through the IR, must be a fixpoint.
        character(len=*), intent(in) :: latex
        character(len=:), allocatable :: back

        back = typst_math_to_latex(latex_math_to_typst(latex))
        if (back /= latex) then
            print '(a)', 'FAIL (roundtrip): '//latex//' -> '//back
            error stop 'math xlate roundtrip mismatch'
        end if
    end subroutine rtrip

    subroutine rcheck(src, want, what)
        character(len=*), intent(in) :: src, want, what
        character(len=:), allocatable :: got

        got = latex_math_to_typst(src)
        if (got /= want) then
            print '(a)', 'FAIL (inverse): '//what
            print '(a)', '  src:  '//src
            print '(a)', '  want: '//want
            print '(a)', '  got:  '//got
            error stop 'math xlate inverse mismatch'
        end if
    end subroutine rcheck

end program test_math_xlate

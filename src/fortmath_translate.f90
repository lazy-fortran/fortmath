module fortmath_translate
    !! Math notation translation between grammars, routed through the shared noad
    !! IR -- never source-to-source. Each direction parses its source grammar
    !! into the noad arena (fortmath_typst / fortmath_tex) and serializes to the
    !! target (fortmath_write). The doc_t writers call these when an
    !! INL_MATH / equation body's flavor differs from the target.
    use fortmath_typst, only: typst_math_parse
    use fortmath_tex, only: latex_math_parse
    use fortmath_write, only: noad_to_latex, noad_to_typst
    use fortmath_list, only: math_arena_t
    implicit none
    private

    public :: typst_math_to_latex
    public :: latex_math_to_typst

contains

    function typst_math_to_latex(src) result(out)
        !! Typst math -> LaTeX, through the noad IR.
        character(len=*), intent(in) :: src
        character(len=:), allocatable :: out
        type(math_arena_t) :: a
        integer :: head

        call typst_math_parse(src, a, head)
        out = noad_to_latex(a, head)
    end function typst_math_to_latex

    function latex_math_to_typst(src) result(out)
        !! LaTeX math -> Typst, through the noad IR.
        character(len=*), intent(in) :: src
        character(len=:), allocatable :: out
        type(math_arena_t) :: a
        integer :: head

        call latex_math_parse(src, a, head)
        out = noad_to_typst(a, head)
    end function latex_math_to_typst

end module fortmath_translate

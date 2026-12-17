module fortmath_names
    !! Typst math symbol identifier -> canonical LaTeX name + atom class.
    !! Shared by the Typst math layout parser (fortmath_typst, which resolves the
    !! canonical name through the symbol table) and the layout-free math source
    !! transpiler (fortmath_translate, which emits "\<canon>"). One table, two users.
    use fortmath_list, only: NOAD_ORD, NOAD_OP, NOAD_BIN, NOAD_REL
    implicit none
    private

    public :: typst_name_to_latex
    public :: latex_name_to_typst

contains

    function latex_name_to_typst(canon) result(name)
        !! Inverse of typst_name_to_latex for the names that differ between the
        !! grammars. Greek and identity operators (sum, sin, ...) are returned
        !! unchanged, which is correct in Typst.
        character(len=*), intent(in) :: canon
        character(len=:), allocatable :: name

        select case (canon)
        case ('int'); name = 'integral'
        case ('prod'); name = 'product'
        case ('oint'); name = 'integral.cont'
        case ('infty'); name = 'infinity'
        case ('cdot'); name = 'dot'
        case ('propto'); name = 'prop'
        case ('neq'); name = 'eq.not'
        case ('sim'); name = 'tilde'
        case ('lesssim'); name = 'lt.tilde'
        case ('gtrsim'); name = 'gt.tilde'
        case ('subseteq'); name = 'subset.eq'
        case ('rightarrow'); name = 'arrow.r'
        case ('leftarrow'); name = 'arrow.l'
        case ('Rightarrow'); name = 'arrow.r.double'
        case ('leftrightarrow'); name = 'arrow.l.r'
        case ('pm'); name = 'plus.minus'
        case ('mp'); name = 'minus.plus'
        case ('cdots'); name = 'dots'
        case default; name = canon
        end select
    end function latex_name_to_typst

    subroutine typst_name_to_latex(name, canon, class)
        !! Map a Typst symbol identifier to its canonical LaTeX name and atom
        !! class. Greek names are identical in both grammars. Returns canon=''
        !! when name is not a known symbol.
        character(len=*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: canon
        integer, intent(out) :: class

        class = NOAD_ORD
        canon = ''
        select case (name)
            ! Greek lowercase / uppercase (canonical == LaTeX name).
        case ('alpha', 'beta', 'gamma', 'delta', 'epsilon', 'zeta', 'eta', &
                'theta', 'iota', 'kappa', 'lambda', 'mu', 'nu', 'xi', 'pi', &
                'rho', 'sigma', 'tau', 'upsilon', 'phi', 'chi', 'psi', 'omega', &
                'varepsilon', 'vartheta', 'varphi', 'varrho', 'varsigma', &
                'varpi', 'Gamma', 'Delta', 'Theta', 'Lambda', 'Xi', 'Pi', &
                'Sigma', 'Upsilon', 'Phi', 'Psi', 'Omega')
            canon = name
            ! Operators (large).
        case ('integral'); canon = 'int'; class = NOAD_OP
        case ('sum'); canon = 'sum'; class = NOAD_OP
        case ('product'); canon = 'prod'; class = NOAD_OP
        case ('integral.cont'); canon = 'oint'; class = NOAD_OP
            ! Differential / vector calculus.
        case ('partial', 'diff'); canon = 'partial'
        case ('nabla'); canon = 'nabla'
        case ('grad'); canon = 'nabla'
        case ('infinity', 'oo'); canon = 'infty'
            ! Binary operators / relations.
        case ('times'); canon = 'times'; class = NOAD_BIN
        case ('dot', 'dot.c', 'dot.op', 'cdot'); canon = 'cdot'; class = NOAD_BIN
        case ('in'); canon = 'in'; class = NOAD_REL
        case ('approx'); canon = 'approx'; class = NOAD_REL
        case ('equiv'); canon = 'equiv'; class = NOAD_REL
        case ('prop', 'prop.to'); canon = 'propto'; class = NOAD_REL
        case ('leq', 'lt.eq'); canon = 'leq'; class = NOAD_REL
        case ('geq', 'gt.eq'); canon = 'geq'; class = NOAD_REL
        case ('lt.tilde', 'tilde.lt'); canon = 'lesssim'; class = NOAD_REL
        case ('gt.tilde', 'tilde.gt'); canon = 'gtrsim'; class = NOAD_REL
        case ('eq.not', 'neq'); canon = 'neq'; class = NOAD_REL
        case ('tilde.op', 'tilde'); canon = 'sim'; class = NOAD_REL
        case ('subset'); canon = 'subset'; class = NOAD_REL
        case ('subset.eq'); canon = 'subseteq'; class = NOAD_REL
        case ('prec'); canon = 'prec'; class = NOAD_REL
        case ('succ'); canon = 'succ'; class = NOAD_REL
        case ('arrow.r', 'arrow'); canon = 'rightarrow'; class = NOAD_REL
        case ('arrow.l'); canon = 'leftarrow'; class = NOAD_REL
        case ('arrow.r.double', 'arrow.double', 'arrow.double.r')
            canon = 'Rightarrow'; class = NOAD_REL
        case ('arrow.l.r', 'arrow.lr'); canon = 'leftrightarrow'; class = NOAD_REL
        case ('plus.minus'); canon = 'pm'; class = NOAD_BIN
        case ('minus.plus'); canon = 'mp'; class = NOAD_BIN
        case ('dots.h', 'dots'); canon = 'cdots'
        case ('forall'); canon = 'forall'
        case ('exists'); canon = 'exists'
        case default; canon = ''
        end select
    end subroutine typst_name_to_latex

end module fortmath_names

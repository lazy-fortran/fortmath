module fortmath_si
    !! siunitx lowering into the shared math noad IR (fortmath_list). The TeX math
    !! parser (fortmath_tex) extracts the brace arguments and hands the value and
    !! unit strings here; this builds upright-roman ordinary atoms with a thin
    !! space between value and unit, a solidus for \per, and superscripts for
    !! \squared/\cubed -- the siunitx visual result, font-free.
    use fortmath_list, only: math_arena_t, new_noad, MATHLIST_NULL, &
        FIELD_TEXT, FIELD_LIST, math_field_t, NOAD_ORD, MV_UPRIGHT
    use fortmath_si_format, only: si_prefix_symbol, si_unit_symbol, si_unit_power, &
        si_clean_number, si_is_unit_macro
    implicit none
    private

    public :: si_num_noad, si_numrange_noad, si_qty_noad, si_unit_noad
    public :: si_is_unit_macro

contains

    integer function si_num_noad(a, val) result(id)
        !! \num{value}: the value as upright-roman atoms; an "e" exponent becomes
        !! scientific notation (mantissa, \times, 10 with a superscript power).
        type(math_arena_t), intent(inout) :: a
        character(len=*), intent(in) :: val
        integer :: head, prev

        head = MATHLIST_NULL
        prev = MATHLIST_NULL
        call append_number(a, head, prev, si_clean_number(val))
        id = list_noad(a, head)
    end function si_num_noad

    integer function si_numrange_noad(a, lo, hi) result(id)
        !! \numrange{lo}{hi}: lo, en-dash, hi as one upright list atom.
        type(math_arena_t), intent(inout) :: a
        character(len=*), intent(in) :: lo, hi
        integer :: head, prev

        head = MATHLIST_NULL
        prev = MATHLIST_NULL
        call append_number(a, head, prev, si_clean_number(lo))
        call link(a, head, prev, atom(a, en_dash()))
        call append_number(a, head, prev, si_clean_number(hi))
        id = list_noad(a, head)
    end function si_numrange_noad

    integer function si_qty_noad(a, val, unit) result(id)
        !! \SI{value}{unit} / \qty{value}{unit}: value, thin space, unit run.
        type(math_arena_t), intent(inout) :: a
        character(len=*), intent(in) :: val, unit
        integer :: head, prev

        head = MATHLIST_NULL
        prev = MATHLIST_NULL
        call append_number(a, head, prev, si_clean_number(val))
        call link(a, head, prev, atom(a, thin_space()))
        call append_unit(a, head, prev, unit)
        id = list_noad(a, head)
    end function si_qty_noad

    subroutine append_number(a, head, prev, val)
        !! Lower a siunitx number into atoms. A plain value is one upright atom;
        !! a value with an "e"/"E" exponent (1e14, 6.022e23, 5e-3) becomes
        !! siunitx scientific notation "mantissa x 10^{exp}" with a real
        !! superscript power. The unity mantissa is retained ("1 x 10^{14}"),
        !! the documented siunitx default (retain-unity-mantissa = true).
        type(math_arena_t), intent(inout) :: a
        integer, intent(inout) :: head, prev
        character(len=*), intent(in) :: val
        integer :: epos, ten
        character(len=:), allocatable :: mant, expo

        if (len_trim(val) == 0) return
        epos = scan(val, 'eE')
        if (epos == 0) then
            call link(a, head, prev, atom(a, val))
            return
        end if
        mant = val(1:epos - 1)
        expo = drop_plus(val(epos + 1:len_trim(val)))
        call link(a, head, prev, atom(a, mant))
        call link(a, head, prev, atom(a, times_sign()))
        ten = atom(a, '10')
        a%noads(ten)%sup = list_field(atom(a, expo))
        call link(a, head, prev, ten)
    end subroutine append_number

    function drop_plus(expo) result(out)
        !! Strip a leading '+' from an exponent so "+14" prints as "14".
        character(len=*), intent(in) :: expo
        character(len=:), allocatable :: out

        out = trim(adjustl(expo))
        if (len(out) > 0) then
            if (out(1:1) == '+') out = out(2:)
        end if
    end function drop_plus

    integer function si_unit_noad(a, unit) result(id)
        !! \si{unit} / \unit{unit} / bare prefix-unit run as one upright atom.
        type(math_arena_t), intent(inout) :: a
        character(len=*), intent(in) :: unit
        integer :: head, prev

        head = MATHLIST_NULL
        prev = MATHLIST_NULL
        call append_unit(a, head, prev, unit)
        id = list_noad(a, head)
    end function si_unit_noad

    subroutine append_unit(a, head, prev, unit)
        !! Lower a unit body (\kilo\metre\per\second, \radian\squared, ...) into
        !! upright-roman noads: prefix+unit concatenate into one run, \per emits
        !! a solidus, \squared/\cubed superscript the last run.
        type(math_arena_t), intent(inout) :: a
        integer, intent(inout) :: head, prev
        character(len=*), intent(in) :: unit
        integer :: p, m, last
        character(len=:), allocatable :: nm, sym, pw, run

        p = 1
        m = len_trim(unit)
        run = ''
        last = MATHLIST_NULL
        do while (p <= m)
            do while (p <= m)
                if (unit(p:p) /= ' ') exit
                p = p + 1
            end do
            if (p > m) exit
            if (unit(p:p) == '\') then
                nm = read_name(unit, m, p)
                sym = si_prefix_symbol(nm)
                if (len(sym) == 0) sym = si_unit_symbol(nm)
                pw = si_unit_power(nm)
                if (nm == 'per') then
                    call flush_run(a, head, prev, run, last)
                    call link(a, head, prev, atom(a, '/'))
                else if (len(pw) > 0 .and. last /= MATHLIST_NULL) then
                    call flush_run(a, head, prev, run, last)
                    a%noads(last)%sup = list_field(atom(a, pw))
                else if (len(sym) > 0) then
                    run = run//sym
                else
                    run = run//nm
                end if
            else if (unit(p:p) == '.') then
                call flush_run(a, head, prev, run, last)
                p = p + 1
            else if (unit(p:p) == '/') then
                call flush_run(a, head, prev, run, last)
                call link(a, head, prev, atom(a, '/'))
                p = p + 1
            else
                run = run//unit(p:p)
                p = p + 1
            end if
        end do
        call flush_run(a, head, prev, run, last)
    end subroutine append_unit

    subroutine flush_run(a, head, prev, run, last)
        !! Emit any pending upright unit-symbol run as one ordinary atom.
        type(math_arena_t), intent(inout) :: a
        integer, intent(inout) :: head, prev, last
        character(len=:), allocatable, intent(inout) :: run

        if (len(run) == 0) return
        last = atom(a, run)
        call link(a, head, prev, last)
        run = ''
    end subroutine flush_run

    function read_name(s, n, pos) result(name)
        !! Control-sequence name after '\': a letter run or one control symbol.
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

    integer function atom(a, text) result(id)
        !! One upright-roman ordinary atom carrying text.
        type(math_arena_t), intent(inout) :: a
        character(len=*), intent(in) :: text

        id = new_noad(a)
        a%noads(id)%kind = NOAD_ORD
        a%noads(id)%atom_class = NOAD_ORD
        a%noads(id)%nucleus%kind = FIELD_TEXT
        a%noads(id)%nucleus%text = text
        a%noads(id)%nucleus%variant = MV_UPRIGHT
    end function atom

    integer function list_noad(a, head) result(id)
        !! Wrap a sub-list head in one ordinary atom (an inner group).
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

    subroutine link(a, head, prev, id)
        !! Append noad id to the list (head, prev); skip null ids.
        type(math_arena_t), intent(inout) :: a
        integer, intent(inout) :: head, prev
        integer, intent(in) :: id

        if (id == MATHLIST_NULL) return
        if (head == MATHLIST_NULL) then
            head = id
        else
            a%noads(prev)%next = id
        end if
        prev = id
    end subroutine link

    pure logical function is_alpha(c)
        character(len=1), intent(in) :: c
        is_alpha = (c >= 'A' .and. c <= 'Z') .or. (c >= 'a' .and. c <= 'z')
    end function is_alpha

    pure function thin_space() result(s)
        character(len=:), allocatable :: s
        s = char(226)//char(128)//char(137) ! U+2009 THIN SPACE
    end function thin_space

    pure function en_dash() result(s)
        character(len=:), allocatable :: s
        s = char(226)//char(128)//char(147) ! U+2013 EN DASH
    end function en_dash

    pure function times_sign() result(s)
        character(len=:), allocatable :: s
        s = char(195)//char(151) ! U+00D7 MULTIPLICATION SIGN
    end function times_sign

end module fortmath_si

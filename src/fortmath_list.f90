module fortmath_list
    !! Math noad IR: the intermediate list that sits between a math body
    !! string and the box_t tree built for rendering. This slice provides
    !! the noad types, an integer-id arena that grows by doubling, a
    !! singly-linked walk via noad%next, and the Appendix-G class-fixup pass
    !! (Bin/Rel demotion). No reader and no metrics-driven passes live here
    !! yet; the module is dormant until later slices wire it into the math
    !! layout pipeline.
    use, intrinsic :: iso_fortran_env, only: dp => real64

    implicit none
    private

    !! Source bytes of a noad: first byte and count, 0 when not from a source.
    type, public :: span_t
        integer :: file_id = 0, first = 0, n = 0
    end type span_t

    ! Noad kinds. The first eight (ORD..INNER) double as atom classes for the
    ! 8x8 inter-atom spacing table; the remainder are structural noads.
    integer, parameter, public :: NOAD_ORD = 0 ! ordinary (letter, number)
    integer, parameter, public :: NOAD_OP = 1 ! large operator (sum, int)
    integer, parameter, public :: NOAD_BIN = 2 ! binary operator (+, *)
    integer, parameter, public :: NOAD_REL = 3 ! relation (=, <)
    integer, parameter, public :: NOAD_OPEN = 4 ! open delimiter
    integer, parameter, public :: NOAD_CLOSE = 5 ! close delimiter
    integer, parameter, public :: NOAD_PUNCT = 6 ! punctuation (,)
    integer, parameter, public :: NOAD_INNER = 7 ! inner (frac result)
    integer, parameter, public :: NOAD_FRAC = 8 ! fraction
    integer, parameter, public :: NOAD_RADICAL = 9 ! sqrt, radical
    integer, parameter, public :: NOAD_ACC = 10 ! accent (\hat, \vec)
    integer, parameter, public :: NOAD_OVER = 11 ! overline / underline
    integer, parameter, public :: NOAD_MATRIX = 12 ! matrix / align env
    integer, parameter, public :: NOAD_FENCE = 13 ! \left ... \right group
    integer, parameter, public :: NOAD_STYLE = 14 ! explicit style change
    integer, parameter, public :: NOAD_GLUE = 15 ! explicit math glue

    ! Math styles (TeXbook Appendix G). Cramped variants are style + 1.
    integer, parameter, public :: MS_DISPLAY = 0
    integer, parameter, public :: MS_TEXT = 2
    integer, parameter, public :: MS_SCRIPT = 4
    integer, parameter, public :: MS_SCRIPTSCRIPT = 6

    ! Field kinds: a nucleus/sup/sub slot is empty, a single codepoint, a
    ! UTF-8 glyph/text string (multi-byte symbol or multi-letter operator
    ! name), or a pointer to a sub-list of noads.
    integer, parameter, public :: FIELD_EMPTY = 0
    integer, parameter, public :: FIELD_CHAR = 1
    integer, parameter, public :: FIELD_LIST = 2
    integer, parameter, public :: FIELD_TEXT = 3

    ! Math variants (alphabet styles) for value-built atoms. MV_ITALIC is the
    ! default for single-letter variables; multi-letter identifiers and named
    ! operators render upright.
    integer, parameter, public :: MV_ITALIC = 0
    integer, parameter, public :: MV_UPRIGHT = 1
    integer, parameter, public :: MV_BOLD = 2
    integer, parameter, public :: MV_BOLDITALIC = 3
    integer, parameter, public :: MV_CAL = 4
    integer, parameter, public :: MV_BB = 5
    integer, parameter, public :: MV_FRAK = 6
    integer, parameter, public :: MV_SANS = 7
    integer, parameter, public :: MV_MONO = 8
    ! MV_SYMBOL: the field text is a canonical symbol name (alpha, nabla,
    ! int, cdot, ...) resolved through the shared symbol table at layout time.
    integer, parameter, public :: MV_SYMBOL = 9

    ! Null arena id.
    integer, parameter, public :: MATHLIST_NULL = 0

    integer, parameter :: MATH_ARENA_MIN_CAP = 16

    !! One field of a noad: nucleus, superscript, or subscript.
    type, public :: math_field_t
        integer :: kind = FIELD_EMPTY
        integer :: codepoint = 0 ! used when kind == FIELD_CHAR
        integer :: list_id = MATHLIST_NULL ! head noad id when kind == FIELD_LIST
        integer :: font_class = NOAD_ORD ! math alphabet / class hint
        integer :: variant = MV_ITALIC ! alphabet style when kind == FIELD_TEXT
        character(len=:), allocatable :: text ! UTF-8 glyph when kind==FIELD_TEXT
    end type math_field_t

    !! A single noad. Sub-lists and the next sibling are integer ids into the
    !! owning arena; no recursive allocatables.
    type, public :: math_noad_t
        integer :: kind = NOAD_ORD
        integer :: atom_class = NOAD_ORD ! class for spacing-table lookup
        type(math_field_t) :: nucleus
        type(math_field_t) :: sup
        type(math_field_t) :: sub
        integer :: num_id = MATHLIST_NULL ! fraction numerator list
        integer :: den_id = MATHLIST_NULL ! fraction denominator list
        integer :: body_id = MATHLIST_NULL ! radical / accent / over body
        integer :: index_id = MATHLIST_NULL ! radical degree list
        integer :: accent_cp = 0 ! accent code point
        integer :: left_delim_cp = 0 ! fence left delimiter
        integer :: right_delim_cp = 0 ! fence right delimiter
        logical :: fraction_rule = .true. ! false for a binomial atop stack
        logical :: skewed = .false. ! numerator and denominator beside a slash
        logical :: text_run = .false. ! quoted Typst text, with text shaping
        logical :: text_space_before = .false. ! source whitespace before text
        logical :: text_space_after = .false. ! source whitespace after text
        integer :: matrix_nrows = 0 ! number of rows for NOAD_MATRIX
        integer :: matrix_ncols = 0 ! number of columns for NOAD_MATRIX
        logical :: matrix_cases = .false. ! cases-style left brace/no close
        ! columns right and left aligned in turn, without gaps, as TeX's
        ! align and Office's eqArr align at their marks
        logical :: matrix_align = .false.
        logical :: matrix_vector = .false. ! vec-style one-column matrix
        integer, allocatable :: matrix_cells(:) ! row-major cell list heads
        logical :: bold = .false. ! bold math flag (\bm)
        logical :: limits = .true. ! display-style limits on operators
        ! scripts over and under the nucleus in every style (Office's
        ! limLow and limUpp, TeX's \overset and \underset)
        logical :: stack = .false.
        ! NOAD_OVER with a character in accent_cp: below the body, not above
        logical :: below = .false.
        integer :: style = MS_TEXT ! assigned math style
        integer :: next = MATHLIST_NULL ! next noad id in this list
        type(span_t) :: span ! the source bytes of the noad
        real(dp) :: italic_corr = 0.0_dp ! nucleus italic correction
    end type math_noad_t

    !! Arena owning all noads. Callers hold integer ids only.
    type, public :: math_arena_t
        type(math_noad_t), allocatable :: noads(:)
        integer :: n = 0
        integer :: cap = 0
    end type math_arena_t

    public :: math_arena_init
    public :: math_arena_reset
    public :: new_noad
    public :: math_arena_count
    public :: mlist_fix_classes
    public :: mlist_set_styles
    public :: math_style_cramped
    public :: math_sup_style
    public :: math_sub_style

contains

    !! Initialize an arena with capacity max(MATH_ARENA_MIN_CAP, cap0).
    subroutine math_arena_init(a, cap0)
        type(math_arena_t), intent(inout) :: a
        integer, optional, intent(in) :: cap0
        integer :: initial_cap

        if (allocated(a%noads)) return
        initial_cap = MATH_ARENA_MIN_CAP
        if (present(cap0)) initial_cap = max(MATH_ARENA_MIN_CAP, cap0)
        allocate (a%noads(initial_cap))
        a%cap = initial_cap
        a%n = 0
    end subroutine math_arena_init

    !! Reset counts; keep backing memory.
    subroutine math_arena_reset(a)
        type(math_arena_t), intent(inout) :: a

        a%n = 0
    end subroutine math_arena_reset

    !! Append a fresh noad; return its 1-based id. Grows by doubling.
    integer function new_noad(a) result(id)
        type(math_arena_t), intent(inout) :: a
        type(math_noad_t) :: blank

        if (.not. allocated(a%noads)) call math_arena_init(a)
        if (a%n >= a%cap) call grow_arena(a)
        a%n = a%n + 1
        a%noads(a%n) = blank
        id = a%n
    end function new_noad

    !! Number of live noads.
    integer function math_arena_count(a) result(n)
        type(math_arena_t), intent(in) :: a

        n = a%n
    end function math_arena_count

    !! Internal: grow the noad array by doubling.
    subroutine grow_arena(a)
        type(math_arena_t), intent(inout) :: a
        type(math_noad_t), allocatable :: tmp(:)
        integer :: new_cap

        new_cap = max(MATH_ARENA_MIN_CAP, a%cap*2)
        allocate (tmp(new_cap))
        if (a%n > 0) tmp(1:a%n) = a%noads(1:a%n)
        call move_alloc(tmp, a%noads)
        a%cap = new_cap
    end subroutine grow_arena

    !! Appendix-G Bin/Rel demotion pass over the list headed by head_id.
    !!
    !! A NOAD_BIN becomes NOAD_ORD when it is the first noad, or when it
    !! follows a Bin/Op/Rel/Open/Punct. When a Rel/Close/Punct follows a Bin,
    !! that preceding Bin is demoted to Ord. Pure list logic; no metrics.
    subroutine mlist_fix_classes(a, head_id)
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: head_id
        integer :: cur, prev
        integer :: cur_class, prev_class

        prev = MATHLIST_NULL
        cur = head_id
        do while (cur /= MATHLIST_NULL)
            cur_class = a%noads(cur)%atom_class

            if (cur_class == NOAD_BIN) then
                if (prev == MATHLIST_NULL) then
                    call demote_bin(a, cur)
                else
                    prev_class = a%noads(prev)%atom_class
                    if (prev_class == NOAD_BIN .or. prev_class == NOAD_OP &
                        .or. prev_class == NOAD_REL .or. prev_class == NOAD_OPEN &
                        .or. prev_class == NOAD_PUNCT) then
                        call demote_bin(a, cur)
                    end if
                end if
            else if (cur_class == NOAD_REL .or. cur_class == NOAD_CLOSE &
                    .or. cur_class == NOAD_PUNCT) then
                if (prev /= MATHLIST_NULL) then
                    if (a%noads(prev)%atom_class == NOAD_BIN) call demote_bin(a, prev)
                end if
            end if

            prev = cur
            cur = a%noads(cur)%next
        end do
    end subroutine mlist_fix_classes

    !! Cramped variant of a style (TeXbook Appendix G): odd styles are cramped.
    pure integer function math_style_cramped(style) result(c)
        integer, intent(in) :: style
        c = ior(style, 1)
    end function math_style_cramped

    !! Style of a superscript field given the noad style: D/T -> S, S/SS -> SS;
    !! a script is never cramped on its own (the nucleus style decides).
    pure integer function math_sup_style(style) result(s)
        integer, intent(in) :: style
        if (style < MS_SCRIPT) then
            s = MS_SCRIPT
        else
            s = MS_SCRIPTSCRIPT
        end if
    end function math_sup_style

    !! Style of a subscript field: same size as a superscript but cramped.
    pure integer function math_sub_style(style) result(s)
        integer, intent(in) :: style
        s = math_style_cramped(math_sup_style(style))
    end function math_sub_style

    !! Stamp D/T/S/SS styles down the list and into sub-lists (Appendix G).
    !! Numerators take the noad style, denominators its cramped variant;
    !! radical/over bodies are cramped; script fields use the sup/sub styles.
    recursive subroutine mlist_set_styles(a, head_id, style)
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: head_id
        integer, intent(in) :: style
        integer :: cur, i

        cur = head_id
        do while (cur /= MATHLIST_NULL)
            a%noads(cur)%style = style
            call set_field_style(a, a%noads(cur)%nucleus, style)
            call set_field_style(a, a%noads(cur)%sup, math_sup_style(style))
            call set_field_style(a, a%noads(cur)%sub, math_sub_style(style))
            if (a%noads(cur)%num_id /= MATHLIST_NULL) &
                call mlist_set_styles(a, a%noads(cur)%num_id, style)
            if (a%noads(cur)%den_id /= MATHLIST_NULL) &
                call mlist_set_styles(a, a%noads(cur)%den_id, &
                math_style_cramped(style))
            if (a%noads(cur)%body_id /= MATHLIST_NULL) &
                call mlist_set_styles(a, a%noads(cur)%body_id, &
                math_style_cramped(style))
            if (a%noads(cur)%kind == NOAD_MATRIX .and. &
                allocated(a%noads(cur)%matrix_cells)) then
                do i = 1, size(a%noads(cur)%matrix_cells)
                    if (a%noads(cur)%matrix_cells(i) /= MATHLIST_NULL) &
                        call mlist_set_styles(a, a%noads(cur)%matrix_cells(i), &
                        math_style_cramped(style))
                end do
            end if
            cur = a%noads(cur)%next
        end do
    end subroutine mlist_set_styles

    !! Recurse into a LIST field, stamping the given style on its sub-list.
    recursive subroutine set_field_style(a, fld, style)
        type(math_arena_t), intent(inout) :: a
        type(math_field_t), intent(in) :: fld
        integer, intent(in) :: style

        if (fld%kind == FIELD_LIST .and. fld%list_id /= MATHLIST_NULL) &
            call mlist_set_styles(a, fld%list_id, style)
    end subroutine set_field_style

    !! Demote a noad from Bin to Ord in both kind and class.
    subroutine demote_bin(a, id)
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: id

        a%noads(id)%atom_class = NOAD_ORD
        if (a%noads(id)%kind == NOAD_BIN) a%noads(id)%kind = NOAD_ORD
    end subroutine demote_bin

end module fortmath_list

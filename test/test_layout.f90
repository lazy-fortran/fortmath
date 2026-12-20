program test_layout
    !! Formulas laid out in Latin Modern Math checked against the rules of
    !! TeX's Appendix G evaluated here from the font's MATH constants and
    !! glyph metrics, independently of the layout's own code paths.
    use iso_fortran_env, only: dp => real64
    use fortfont, only: font_t, font_open_file, font_glyph_index, font_advance_units, &
        font_glyph_extents, font_math_constant
    use fortfont_math
    use fortmath_list, only: math_arena_t, math_arena_init, new_noad, FIELD_TEXT, NOAD_FENCE
    use fortmath_tex, only: latex_math_parse
    use fortmath_layout
    implicit none
    character(*), parameter :: FONTS(2) = [character(80) :: &
        "/usr/share/texmf-dist/fonts/opentype/public/lm-math/latinmodern-math.otf", &
        "/usr/share/texmf/fonts/opentype/public/lm-math/latinmodern-math.otf"]
    real(dp), parameter :: PT = 10, TOL = 1e-9_dp
    type(font_t) :: font
    integer :: failures, checked, j
    logical :: opened

    failures = 0
    checked = 0
    opened = .false.
    do j = 1, size(FONTS)
        if (font_open_file(font, trim(FONTS(j)), 20)) then
            opened = .true.
            exit
        end if
    end do
    if (.not. opened) error stop "Latin Modern Math is not installed"
    call check_spacing()
    call check_superscript()
    call check_fraction()
    call check_skewed()
    call check_display_sum()
    call check_radical()
    call check_fence()
    call check_text_run()
    write (*, '(a, i0, a, i0, a)') "layout: ", checked, " checks, ", failures, " failures"
    if (failures > 0) error stop 1

contains

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        checked = checked + 1
        if (ok) return
        failures = failures + 1
        write (*, '(a)') "FAIL: " // what
    end subroutine check

    subroutine lay(tex, display, box)
        character(*), intent(in) :: tex
        logical, intent(in) :: display
        type(math_box_t), intent(out) :: box
        type(math_arena_t) :: a
        integer :: head
        call latex_math_parse(tex, a, head)
        call math_layout(font, a, head, PT, display, box)
    end subroutine lay

    real(dp) function em(units)
        !! Font units in points at PT.
        integer, intent(in) :: units
        em = units * PT / font%sfnt%units_per_em
    end function em

    real(dp) function c(which)
        integer, intent(in) :: which
        c = em(font_math_constant(font, which))
    end function c

    real(dp) function adv(cp)
        integer, intent(in) :: cp
        adv = em(font_advance_units(font, font_glyph_index(font, cp)))
    end function adv

    subroutine ink(cp, scale, top, bottom)
        integer, intent(in) :: cp
        real(dp), intent(in) :: scale
        real(dp), intent(out) :: top, bottom
        integer :: x0, y0, x1, y1
        call font_glyph_extents(font, font_glyph_index(font, cp), x0, y0, x1, y1)
        top = em(y1) * scale
        bottom = -em(y0) * scale
    end subroutine ink

    subroutine check_spacing()
        !! a+b: medium spaces (4/18 em) around the binary plus; -b: the minus
        !! has no left operand and takes no space; a=b: thick spaces (5/18 em).
        type(math_box_t) :: box
        real(dp) :: a, b, plus, minus, eq
        a = adv(int(z'1D44E'))
        b = adv(int(z'1D44F'))
        plus = adv(43)
        minus = adv(int(z'2212'))
        eq = adv(61)
        call lay("a+b", .false., box)
        call check(abs(box%w - (a + plus + b + 2 * 4 * PT / 18)) < TOL, "a+b: medium spaces")
        call lay("-b", .false., box)
        call check(abs(box%w - (minus + b)) < TOL, "-b: a unary minus without spaces")
        call lay("a=b", .false., box)
        call check(abs(box%w - (a + eq + b + 2 * 5 * PT / 18)) < TOL, "a=b: thick spaces")
    end subroutine check_spacing

    subroutine check_superscript()
        !! x^2: the 2 at script size, raised by SuperscriptShiftUp or by its
        !! depth plus SuperscriptBottomMin, whichever is more.
        type(math_box_t) :: box
        real(dp) :: scale, top, bottom, u
        scale = font_math_constant(font, MATH_SCRIPT_PERCENT_SCALE_DOWN) / 100.0_dp
        call ink(50, scale, top, bottom)
        u = max(c(MATH_SUPERSCRIPT_SHIFT_UP), bottom + c(MATH_SUPERSCRIPT_BOTTOM_MIN))
        call lay("x^2", .false., box)
        call check(box%n == 2, "x^2: two glyphs")
        call check(abs(box%items(2)%y + u) < TOL, "x^2: superscript shift")
        call check(abs(box%items(2)%size - PT * scale) < TOL, "x^2: script size")
    end subroutine check_superscript

    subroutine check_fraction()
        !! \frac{a}{b} in display style: the rule FractionRuleThickness thick
        !! centred on the axis, the numerator raised by the display shift or
        !! the display gap above the rule, whichever is more.
        type(math_box_t) :: box
        real(dp) :: t, axis, top, bottom, u
        integer :: j, rules
        t = c(MATH_FRACTION_RULE_THICKNESS)
        axis = c(MATH_AXIS_HEIGHT)
        call ink(int(z'1D44E'), 1.0_dp, top, bottom)
        u = max(c(MATH_FRACTION_NUMERATOR_DISPLAY_STYLE_SHIFT_UP), &
            c(MATH_FRACTION_NUM_DISPLAY_STYLE_GAP_MIN) + axis + t / 2 + bottom)
        call lay("\frac{a}{b}", .true., box)
        rules = 0
        do j = 1, box%n
            if (box%items(j)%kind /= MATH_ITEM_RULE) cycle
            rules = rules + 1
            call check(abs(box%items(j)%h - t) < TOL, "fraction: rule thickness")
            call check(abs(box%items(j)%y + axis + t / 2) < TOL, "fraction: rule on the axis")
        end do
        call check(rules == 1, "fraction: one rule")
        call check(abs(box%items(1)%y + u) < TOL, "fraction: numerator shift")
    end subroutine check_fraction

    subroutine check_skewed()
        !! A skewed 1/2 in text style: both digits at script size, the
        !! 1's foot half SkewedFractionVerticalGap above the axis, the 2
        !! lowered by SubscriptShiftDown, the slash's ink from the 2's foot
        !! to at least the 1's top.
        type(math_arena_t) :: a
        type(math_box_t) :: box
        integer :: head
        real(dp) :: scale, top, bottom, u, v, stop, sbottom, size
        scale = font_math_constant(font, MATH_SCRIPT_PERCENT_SCALE_DOWN) / 100.0_dp
        call latex_math_parse("\frac{1}{2}", a, head)
        a%noads(head)%skewed = .true.
        call math_layout(font, a, head, PT, .false., box)
        call check(box%n == 3, "skewed: two digits and a slash")
        if (box%n /= 3) return
        call check(abs(box%items(1)%size - PT * scale) < TOL .and. abs(box%items(3)%size - PT * scale) < TOL, &
            "skewed: script size")
        u = c(MATH_AXIS_HEIGHT) + c(MATH_SKEWED_FRACTION_VERTICAL_GAP) / 2
        v = c(MATH_SUBSCRIPT_SHIFT_DOWN)
        call check(abs(box%items(1)%y + u) < TOL, "skewed: numerator above the axis")
        call check(abs(box%items(3)%y - v) < TOL, "skewed: denominator lowered")
        call ink(49, scale, top, bottom)
        size = box%items(2)%size
        call ink(47, size / PT, stop, sbottom)
        call check(box%items(2)%y - stop <= -(u + top) + 1e-6_dp, "skewed: slash up to the numerator's top")
        call ink(50, scale, top, bottom)
        call check(abs((box%items(2)%y + sbottom) - (v + bottom)) < 1e-6_dp, &
            "skewed: slash down to the denominator's foot")
        call check(box%items(2)%x > box%items(1)%x .and. box%items(3)%x > box%items(2)%x, "skewed: side by side")
    end subroutine check_skewed

    subroutine check_display_sum()
        !! \sum in display style: a size variant at least DisplayOperatorMinHeight
        !! tall, centred on the math axis.
        type(math_box_t) :: box
        call lay("\sum", .true., box)
        call check(box%items(1)%glyph /= font_glyph_index(font, int(z'2211')), "display sum: a variant")
        call check(box%asc + box%desc >= c(MATH_DISPLAY_OPERATOR_MIN_HEIGHT) - TOL, &
            "display sum: tall enough")
        call check(abs((box%asc - box%desc) / 2 - c(MATH_AXIS_HEIGHT)) < TOL, "display sum: on the axis")
    end subroutine check_display_sum

    subroutine check_radical()
        !! \sqrt{x} in text style: the rule RadicalRuleThickness thick, at
        !! least RadicalVerticalGap above the x, and the box reaching
        !! RadicalExtraAscender above the rule.
        type(math_box_t) :: box
        real(dp) :: top, bottom, t
        integer :: j
        t = c(MATH_RADICAL_RULE_THICKNESS)
        call ink(int(z'1D465'), 1.0_dp, top, bottom)
        call lay("\sqrt{x}", .false., box)
        do j = 1, box%n
            if (box%items(j)%kind /= MATH_ITEM_RULE) cycle
            call check(abs(box%items(j)%h - t) < TOL, "radical: rule thickness")
            call check(-box%items(j)%y - t - top >= c(MATH_RADICAL_VERTICAL_GAP) - TOL, "radical: gap")
            call check(abs(box%asc - (-box%items(j)%y + c(MATH_RADICAL_EXTRA_ASCENDER))) < TOL, &
                "radical: extra ascender")
        end do
    end subroutine check_radical

    subroutine check_fence()
        !! \left( ... \right) around a tall fraction: each delimiter at least
        !! 0.901 of twice the formula's larger extent from the axis; a
        !! delimiter's ink centred on the axis.
        type(math_box_t) :: box, body
        type(math_arena_t) :: a
        real(dp) :: axis, need, top, bottom, f
        integer :: j, x0, y0, x1, y1, body_id, fence
        axis = c(MATH_AXIS_HEIGHT)
        call lay("\frac{\frac{a}{b}}{\frac{c}{d}}", .true., body)
        need = 2 * max(body%asc - axis, body%desc + axis) * 0.901_dp
        call lay("\left(\frac{\frac{a}{b}}{\frac{c}{d}}\right)", .true., box)
        top = -huge(1.0_dp)
        bottom = huge(1.0_dp)
        do j = 1, box%n
            ! the left parenthesis: glyphs left of the formula
            if (box%items(j)%kind /= MATH_ITEM_GLYPH .or. box%items(j)%x > 0.5_dp) cycle
            call font_glyph_extents(font, box%items(j)%glyph, x0, y0, x1, y1)
            f = box%items(j)%size / font%sfnt%units_per_em
            top = max(top, -box%items(j)%y + y1 * f)
            bottom = min(bottom, -box%items(j)%y + y0 * f)
        end do
        call check(top - bottom >= need, "fence: the left delimiter covers the formula")
        call check(box%w > body%w, "fence: delimiters beside the formula")
        ! an arrow, whose ink is not centred on the axis by design: moved there
        call latex_math_parse("x", a, body_id)
        fence = new_noad(a)
        a%noads(fence)%kind = NOAD_FENCE
        a%noads(fence)%body_id = body_id
        a%noads(fence)%left_delim_cp = int(z'2191')
        call math_layout(font, a, fence, PT, .false., box)
        call check(box%items(1)%codepoint == int(z'2191'), "fence: an arrow first")
        call font_glyph_extents(font, box%items(1)%glyph, x0, y0, x1, y1)
        f = box%items(1)%size / font%sfnt%units_per_em
        call check(abs((-box%items(1)%y + (y0 + y1) * f / 2) - axis) < 1e-6_dp, "fence: an arrow centred on the axis")
    end subroutine check_fence

    subroutine check_text_run()
        !! A text run measured by the caller: one text item as wide as the
        !! caller says, for a run of four characters at 0.5 em each.
        type(math_arena_t) :: a
        type(math_box_t) :: box
        type(math_options_t) :: opt
        integer :: id
        call math_arena_init(a)
        id = new_noad(a)
        a%noads(id)%nucleus%kind = FIELD_TEXT
        a%noads(id)%nucleus%text = "ab c"
        a%noads(id)%text_run = .true.
        opt%measure => half_em
        call math_layout(font, a, id, PT, .false., box, opt)
        call check(box%n == 1, "text run: one item")
        if (box%n == 1) call check(box%items(1)%kind == MATH_ITEM_TEXT .and. box%items(1)%text == "ab c" &
            .and. abs(box%w - 20) < TOL, "text run: measured by the caller")
    end subroutine check_text_run

    subroutine half_em(text, size, w, asc, desc)
        character(*), intent(in) :: text
        real(dp), intent(in) :: size
        real(dp), intent(out) :: w, asc, desc
        w = 0.5_dp * size * len(text)
        asc = 0.7_dp * size
        desc = 0.2_dp * size
    end subroutine half_em

end program test_layout

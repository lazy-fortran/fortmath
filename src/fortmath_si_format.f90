module fortmath_si_format
    !! Pure siunitx symbol tables: SI prefixes and unit names to their upright
    !! roman symbol, shared by the math noad lowering (fortmath_tex) and the
    !! legacy package handler. No parser or font dependencies: a name maps to a
    !! short symbol string, or to an empty string when unknown.
    implicit none
    private

    public :: si_prefix_symbol
    public :: si_unit_symbol
    public :: si_unit_power
    public :: si_clean_number
    public :: si_sci_number
    public :: si_is_unit_macro
    public :: si_is_command
    public :: si_arity
    public :: si_unit_body
    public :: si_qty_body
    public :: si_numrange_body

    ! \sisetup retain-unity-mantissa: 1e14 prints as 1 x 10^14 (true, the
    ! siunitx default) or 10^14.
    logical, public, save :: si_retain_unity_mantissa = .true.

contains

    pure logical function si_is_unit_macro(name) result(ok)
        !! True for a control word that begins or continues a unit run.
        character(len=*), intent(in) :: name

        ok = len(si_prefix_symbol(name)) > 0 .or. len(si_unit_symbol(name)) > 0 &
            .or. len(si_unit_power(name)) > 0 .or. trim(name) == 'per'
    end function si_is_unit_macro

    pure logical function si_is_command(name) result(ok)
        !! True for any siunitx command the math path lowers.
        character(len=*), intent(in) :: name

        select case (trim(name))
        case ('num', 'numrange', 'SI', 'qty', 'qtyrange', 'si', 'unit')
            ok = .true.
        case default
            ok = si_is_unit_macro(name)
        end select
    end function si_is_command

    pure integer function si_arity(name) result(k)
        !! Number of mandatory brace arguments a siunitx command takes; bare
        !! unit/prefix macros take none.
        character(len=*), intent(in) :: name

        select case (trim(name))
        case ('SI', 'qty', 'numrange', 'qtyrange'); k = 2
        case ('num', 'si', 'unit'); k = 1
        case default; k = 0
        end select
    end function si_arity

    function si_unit_body(unit) result(body)
        !! A unit string (\kilo\metre\per\second, \radian\squared) to a math
        !! body as siunitx's default per-mode = power sets it: each unit with
        !! its prefix one \text run (the text font, kerned, as \mathrm under
        !! unicode-math), units separated by \, (inter-unit-product), \per
        !! raising the next unit to a negative power and \squared/\cubed to
        !! ^{n}.
        character(len=*), intent(in) :: unit
        character(len=:), allocatable :: body, word, nm, sym, pw
        integer :: p, m
        logical :: per, inv, prefixed

        body = ''
        word = ''
        per = .false.
        inv = .false.
        prefixed = .false.
        p = 1
        m = len_trim(unit)
        do while (p <= m)
            do while (p <= m)
                if (unit(p:p) /= ' ') exit
                p = p + 1
            end do
            if (p > m) exit
            select case (unit(p:p))
            case ('\')
                nm = read_macro_name(unit, m, p)
                pw = si_unit_power(nm)
                if (trim(nm) == 'per') then
                    call flush_word()
                    call close_inverse(body, inv)
                    per = .true.
                else if (len(pw) > 0) then
                    call flush_word()
                    if (inv) pw = '-'//pw
                    body = body//'^{'//pw//'}'
                    inv = .false.
                else
                    sym = si_prefix_symbol(nm)
                    if (len(sym) == 0) sym = si_unit_symbol(nm)
                    if (len(sym) == 0) sym = nm
                    if (.not. prefixed) then
                        call flush_word()
                        call close_inverse(body, inv)
                        if (len(body) > 0) body = body//'\,'
                        inv = per
                        per = .false.
                    end if
                    word = word//sym
                    prefixed = len(si_prefix_symbol(nm)) > 0
                end if
            case ('.')
                p = p + 1
            case default
                word = word//unit(p:p)
                p = p + 1
            end select
        end do
        call flush_word()
        call close_inverse(body, inv)
    contains
        subroutine flush_word()
            if (len(word) > 0) body = body//'\text{'//word//'}'
            word = ''
        end subroutine flush_word
    end function si_unit_body

    subroutine close_inverse(body, inv)
        !! A unit after \per without its own power gets ^{-1}.
        character(len=:), allocatable, intent(inout) :: body
        logical, intent(inout) :: inv

        if (inv) body = body//'^{-1}'
        inv = .false.
    end subroutine close_inverse

    function si_qty_body(val, unit) result(body)
        !! \SI/\qty value+unit: value, thin space (\,), upright unit body.
        character(len=*), intent(in) :: val, unit
        character(len=:), allocatable :: body, u

        u = si_unit_body(unit)
        body = si_sci_number(val)
        if (len(u) > 0) body = body//'\,'//u
    end function si_qty_body

    function si_numrange_body(lo, hi) result(body)
        !! \numrange lo and hi separated by an en-dash.
        character(len=*), intent(in) :: lo, hi
        character(len=:), allocatable :: body

        body = si_sci_number(lo)//char(226)//char(128)//char(147)// &
            si_sci_number(hi)
    end function si_numrange_body

    function read_macro_name(s, n, pos) result(name)
        !! Control-sequence name after '\': a letter run or one control symbol.
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        integer, intent(inout) :: pos
        character(len=:), allocatable :: name
        integer :: start

        pos = pos + 1
        name = ''
        if (pos > n) return
        if (.not. is_letter(s(pos:pos))) then
            name = s(pos:pos)
            pos = pos + 1
            return
        end if
        start = pos
        do while (pos <= n)
            if (.not. is_letter(s(pos:pos))) exit
            pos = pos + 1
        end do
        name = s(start:pos - 1)
    end function read_macro_name

    pure logical function is_letter(c)
        character(len=1), intent(in) :: c
        is_letter = (c >= 'A' .and. c <= 'Z') .or. (c >= 'a' .and. c <= 'z')
    end function is_letter

    pure function si_prefix_symbol(name) result(sym)
        !! SI prefix command (\kilo, \milli, ...) to its symbol; '' if not a
        !! prefix.
        character(len=*), intent(in) :: name
        character(len=:), allocatable :: sym

        select case (trim(name))
        case ('yocto'); sym = 'y'
        case ('zepto'); sym = 'z'
        case ('atto'); sym = 'a'
        case ('femto'); sym = 'f'
        case ('pico'); sym = 'p'
        case ('nano'); sym = 'n'
        case ('micro'); sym = char(194)//char(181) ! U+00B5 MICRO SIGN
        case ('milli'); sym = 'm'
        case ('centi'); sym = 'c'
        case ('deci'); sym = 'd'
        case ('deca', 'deka'); sym = 'da'
        case ('hecto'); sym = 'h'
        case ('kilo'); sym = 'k'
        case ('mega'); sym = 'M'
        case ('giga'); sym = 'G'
        case ('tera'); sym = 'T'
        case ('peta'); sym = 'P'
        case ('exa'); sym = 'E'
        case ('zetta'); sym = 'Z'
        case ('yotta'); sym = 'Y'
        case default; sym = ''
        end select
    end function si_prefix_symbol

    pure function si_unit_symbol(name) result(sym)
        !! SI unit command (\metre, \second, \weber, ...) to its symbol; '' if
        !! not a known unit.
        character(len=*), intent(in) :: name
        character(len=:), allocatable :: sym

        select case (trim(name))
        case ('metre', 'meter'); sym = 'm'
        case ('gram'); sym = 'g'
        case ('kilogram'); sym = 'kg'
        case ('second'); sym = 's'
        case ('ampere'); sym = 'A'
        case ('kelvin'); sym = 'K'
        case ('mole'); sym = 'mol'
        case ('candela'); sym = 'cd'
        case ('radian'); sym = 'rad'
        case ('steradian'); sym = 'sr'
        case ('hertz'); sym = 'Hz'
        case ('newton'); sym = 'N'
        case ('pascal'); sym = 'Pa'
        case ('joule'); sym = 'J'
        case ('watt'); sym = 'W'
        case ('coulomb'); sym = 'C'
        case ('volt'); sym = 'V'
        case ('farad'); sym = 'F'
        case ('ohm'); sym = char(206)//char(169) ! U+03A9 GREEK CAPITAL OMEGA
        case ('siemens'); sym = 'S'
        case ('weber'); sym = 'Wb'
        case ('tesla'); sym = 'T'
        case ('henry'); sym = 'H'
        case ('lumen'); sym = 'lm'
        case ('lux'); sym = 'lx'
        case ('becquerel'); sym = 'Bq'
        case ('gray'); sym = 'Gy'
        case ('sievert'); sym = 'Sv'
        case ('katal'); sym = 'kat'
        case ('litre', 'liter'); sym = 'L'
        case ('tonne'); sym = 't'
        case ('electronvolt'); sym = 'eV'
        case ('degreeCelsius', 'celsius'); sym = char(194)//char(176)//'C'
        case ('degree'); sym = char(194)//char(176) ! U+00B0 DEGREE SIGN
        case ('arcminute'); sym = char(226)//char(128)//char(178) ! U+2032
        case ('arcsecond'); sym = char(226)//char(128)//char(179) ! U+2033
        case ('percent'); sym = '%'
        case default; sym = ''
        end select
    end function si_unit_symbol

    pure function si_unit_power(name) result(p)
        !! Exponent command (\squared, \cubed) to its power digit; '' if not a
        !! power command.
        character(len=*), intent(in) :: name
        character(len=:), allocatable :: p

        select case (trim(name))
        case ('squared', 'square'); p = '2'
        case ('cubed', 'cubic'); p = '3'
        case default; p = ''
        end select
    end function si_unit_power

    pure function si_clean_number(text) result(out)
        !! Normalize a \num argument for display: trim surrounding whitespace.
        !! The noad lowering renders the value as upright roman text.
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: out

        out = trim(adjustl(text))
    end function si_clean_number

    function si_sci_number(text) result(out)
        !! Format a \num value as math TeX. A plain value is returned as-is; a
        !! value with an "e"/"E" exponent (1e14, 6.022e23, 5e-3) becomes siunitx
        !! scientific notation "mantissa \times 10^{exp}" with the unity mantissa
        !! retained (siunitx default retain-unity-mantissa = true). The math
        !! engine renders the \times and the ^{...} as a real superscript power.
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: out, val, expo
        integer :: epos

        val = si_clean_number(text)
        epos = scan(val, 'eE')
        if (epos == 0 .or. len(val) == 0) then
            out = val
            return
        end if
        expo = trim(adjustl(val(epos + 1:)))
        if (len(expo) > 0) then
            if (expo(1:1) == '+') expo = expo(2:)
        end if
        out = val(1:epos - 1)//'\times 10^{'//expo//'}'
        if (.not. si_retain_unity_mantissa .and. val(1:epos - 1) == '1') &
            out = '10^{'//expo//'}'
    end function si_sci_number

end module fortmath_si_format

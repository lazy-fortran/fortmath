# fortmath

Math typesetting in Fortran. Formulas written in TeX or Typst notation, or
built by a program (as fortoffice builds Word's equations), become one
intermediate math list, and that list is laid out from the `MATH` table of an
OpenType math font into a box of positioned glyphs and rules that any backend
can draw.

```fortran
use fortfont, only: font_t, font_open_file
use fortmath_list, only: math_arena_t
use fortmath_tex, only: latex_math_parse
use fortmath_layout, only: math_layout, math_box_t
type(font_t) :: font
type(math_arena_t) :: list
type(math_box_t) :: box
integer :: head
if (font_open_file(font, "latinmodern-math.otf", 20)) then
    call latex_math_parse("\sum_{i=1}^n i^2 = \frac{n(n+1)(2n+1)}{6}", list, head)
    call math_layout(font, list, head, 10d0, .true., box)   ! 10 pt, display style
end if
```

The box has a width, height and depth in points and items: glyphs (glyph
index, size and origin) and rules (top left corner and size), with y growing
downwards from the baseline. Glyph indices reach the size variants and parts
of stretched delimiters, which have no code point.

- Notation: TeX math (`fortmath_tex`), Typst math (`fortmath_typst`), both
  written back to either notation (`fortmath_write`, `fortmath_translate`),
  LaTeX's symbol commands and siunitx quantities.
- Layout (`fortmath_layout`): TeX's Appendix G with the font's `MATH`
  constants in place of TeX's font parameters, as LuaTeX and MathML Core set
  them: atom spacing, scripts with italic correction and cut-in kerns,
  limits, fractions and binomials, radicals with degrees, accents, over- and
  underlines and braces, delimiters grown from size variants or assembled from
  parts, matrices and cases, math alphabets. `math_options_t` holds the
  choices where typesetters differ.
- Fonts come from [fortfont](https://github.com/lazy-fortran/fortfont), which
  reads the `MATH` table.

The notation modules started as [tx](https://github.com/lazy-fortran/tx)'s.

## Tests

```sh
fpm test
```

The layout test sets formulas in Latin Modern Math and checks them against
Appendix G's rules evaluated from the font's constants and glyph metrics:
spaces between atoms, script shifts and sizes, the fraction rule and
numerator shift, display operator size and axis, radical gap, rule and
ascender, and delimiters that cover their formula.

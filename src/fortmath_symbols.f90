module fortmath_symbols
    !! amssymb / amsfonts symbol tables and math alphabet maps.
    !! Maps LaTeX symbol command names (without the leading backslash) to a
    !! Unicode math codepoint and an atom class, and maps the letter argument
    !! of \mathbb / \mathfrak / \mathcal / \mathscr to its Unicode block.
    implicit none
    private

    ! Atom classes of the symbols
    integer, parameter, public :: SYM_ORD = 1
    integer, parameter, public :: SYM_OP = 2
    integer, parameter, public :: SYM_BIN = 3
    integer, parameter, public :: SYM_REL = 4
    integer, parameter, public :: SYM_OPEN = 5
    integer, parameter, public :: SYM_CLOSE = 6
    integer, parameter, public :: SYM_PUNCT = 7
    integer, parameter, public :: SYM_INNER = 8


    ! LaTeX's symbol commands, sorted by name: code point and class
    integer, parameter :: NCORE = 358
    character(len=18), parameter :: CORE_NAMES(NCORE) = [character(len=18) :: &
        "#", "$", "%", "&", ",", ":", &
        ";", "Box", "Bumpeq", "Delta", "Downarrow", "Finv", &
        "Game", "Gamma", "Im", "Lambda", "Leftarrow", "Leftrightarrow", &
        "Longleftarrow", "Longleftrightarrow", "Longrightarrow", "Lsh", "Omega", "P", &
        "Phi", "Pi", "Psi", "Re", "Rightarrow", "Rsh", &
        "S", "Sigma", "Subset", "Supset", "Theta", "Uparrow", &
        "Updownarrow", "Upsilon", "Vdash", "Vert", "Vvdash", "Xi", &
        "_", "aleph", "alpha", "amalg", "angle", "approx", &
        "approxeq", "ast", "asymp", "backsim", "backsimeq", "backslash", &
        "barwedge", "because", "beta", "beth", "between", "bigcap", &
        "bigcirc", "bigcup", "bigodot", "bigoplus", "bigotimes", "bigsqcup", &
        "bigstar", "bigtriangledown", "bigtriangleup", "biguplus", "bigvee", "bigwedge", &
        "blacksquare", "blacktriangle", "bot", "bowtie", "boxdot", "boxminus", &
        "boxplus", "boxtimes", "bullet", "bumpeq", "cap", "cdot", &
        "cdots", "centerdot", "checkmark", "chi", "circ", "circeq", &
        "circlearrowleft", "circlearrowright", "circledS", "circledast", "circledcirc", "clubsuit", &
        "colon", "coloneqq", "complement", "cong", "coprod", "cup", &
        "curvearrowleft", "curvearrowright", "dagger", "dashleftarrow", "dashrightarrow", "dashv", &
        "ddagger", "ddots", "degree", "delta", "diagdown", "diagup", &
        "diamond", "diamondsuit", "digamma", "div", "divideontimes", "doteq", &
        "dotplus", "dots", "downarrow", "downharpoonright", "ell", "emptyset", &
        "epsilon", "eqqcolon", "equiv", "eta", "eth", "exists", &
        "flat", "forall", "frown", "gamma", "ge", "geq", &
        "geqq", "geqslant", "gets", "gg", "ggg", "gneq", &
        "gneqq", "gtrless", "gtrsim", "hbar", "heartsuit", "hookleftarrow", &
        "hookrightarrow", "hslash", "iff", "iiiint", "iiint", "iint", &
        "imath", "impliedby", "implies", "in", "infty", "int", &
        "intercal", "intop", "iota", "jmath", "kappa", "lVert", &
        "lambda", "land", "langle", "lbrace", "lbrack", "lceil", &
        "ldots", "le", "leadsto", "leftarrow", "leftharpoondown", "leftharpoonup", &
        "leftrightarrow", "leftrightarrows", "leftrightharpoons", "leq", "leqq", "leqslant", &
        "lessgtr", "lesssim", "lfloor", "lgroup", "ll", "llcorner", &
        "lll", "lmoustache", "lneq", "lneqq", "lnot", "longleftarrow", &
        "longleftrightarrow", "longmapsto", "longrightarrow", "lor", "lozenge", "lrcorner", &
        "ltimes", "lvert", "mapsto", "measuredangle", "mho", "mid", &
        "models", "mp", "mu", "multimap", "nabla", "natural", &
        "ncong", "ne", "nearrow", "neg", "neq", "nexists", &
        "ngeq", "ngtr", "ni", "nleq", "nless", "nmid", &
        "notin", "nparallel", "nsim", "nu", "nvDash", "nvdash", &
        "nwarrow", "odot", "oiiint", "oiint", "oint", "omega", &
        "omicron", "ominus", "oplus", "oslash", "otimes", "owns", &
        "parallel", "partial", "perp", "phi", "pi", "pitchfork", &
        "pm", "prec", "preceq", "prime", "prod", "propto", &
        "psi", "rVert", "rangle", "rbrace", "rbrack", "rceil", &
        "rfloor", "rgroup", "rho", "rightarrow", "rightharpoondown", "rightharpoonup", &
        "rightleftarrows", "rightleftharpoons", "rightrightarrows", "rightsquigarrow", "rmoustache", "rtimes", &
        "rvert", "searrow", "setminus", "sharp", "sigma", "sim", &
        "simeq", "smallint", "smallsetminus", "smile", "spadesuit", "sphericalangle", &
        "sqcap", "sqcup", "sqsubset", "sqsubseteq", "sqsupset", "sqsupseteq", &
        "square", "stackrel", "star", "subset", "subseteq", "subsetneq", &
        "succ", "succeq", "sum", "supset", "supseteq", "supsetneq", &
        "surd", "swarrow", "tau", "therefore", "theta", "thickapprox", &
        "thicksim", "times", "to", "top", "triangle", "triangleleft", &
        "trianglelefteq", "triangleq", "triangleright", "trianglerighteq", "twoheadleftarrow", "twoheadrightarrow", &
        "ulcorner", "uparrow", "updownarrow", "upharpoonright", "uplus", "upsilon", &
        "urcorner", "vDash", "varepsilon", "varkappa", "varnothing", "varphi", &
        "varpi", "varpropto", "varrho", "varsigma", "vartheta", "vartriangleleft", &
        "vartriangleright", "vdash", "vdots", "vee", "veebar", "vert", &
        "wedge", "wp", "wr", "xi", "xleftarrow", "xrightarrow", &
        "zeta", "{", "|", "}"]
    integer, parameter :: CORE_CPS(NCORE) = [ &
        int(z'23'), int(z'24'), int(z'25'), int(z'26'), int(z'2C'), int(z'3A'), int(z'3B'), int(z'25A1'), &
        int(z'224E'), int(z'394'), int(z'21D3'), int(z'2132'), int(z'2141'), int(z'393'), int(z'2111'), int(z'39B'), &
        int(z'21D0'), int(z'21D4'), int(z'27F8'), int(z'27FA'), int(z'27F9'), int(z'21B0'), int(z'3A9'), int(z'B6'), &
        int(z'3A6'), int(z'3A0'), int(z'3A8'), int(z'211C'), int(z'21D2'), int(z'21B1'), int(z'A7'), int(z'3A3'), &
        int(z'22D0'), int(z'22D1'), int(z'398'), int(z'21D1'), int(z'21D5'), int(z'3A5'), int(z'22A9'), int(z'2016'), &
        int(z'22AA'), int(z'39E'), int(z'5F'), int(z'2135'), int(z'3B1'), int(z'2A3F'), int(z'2220'), int(z'2248'), &
        int(z'224A'), int(z'2217'), int(z'224D'), int(z'223D'), int(z'22CD'), int(z'5C'), int(z'22BC'), int(z'2235'), &
        int(z'3B2'), int(z'2136'), int(z'226C'), int(z'22C2'), int(z'25EF'), int(z'22C3'), int(z'2A00'), int(z'2A01'), &
        int(z'2A02'), int(z'2A06'), int(z'2605'), int(z'25BD'), int(z'25B3'), int(z'2A04'), int(z'22C1'), int(z'22C0'), &
        int(z'25A0'), int(z'25B4'), int(z'22A5'), int(z'22C8'), int(z'22A1'), int(z'229F'), int(z'229E'), int(z'22A0'), &
        int(z'2219'), int(z'224F'), int(z'2229'), int(z'22C5'), int(z'22EF'), int(z'22C5'), int(z'2713'), int(z'3C7'), &
        int(z'2218'), int(z'2257'), int(z'21BA'), int(z'21BB'), int(z'24C8'), int(z'229B'), int(z'229A'), int(z'2663'), &
        int(z'3A'), int(z'2254'), int(z'2201'), int(z'2245'), int(z'2210'), int(z'222A'), int(z'21B6'), int(z'21B7'), &
        int(z'2020'), int(z'21E0'), int(z'21E2'), int(z'22A3'), int(z'2021'), int(z'22F1'), int(z'B0'), int(z'3B4'), &
        int(z'2572'), int(z'2571'), int(z'22C4'), int(z'2662'), int(z'3DD'), int(z'F7'), int(z'22C7'), int(z'2250'), &
        int(z'2214'), int(z'2026'), int(z'2193'), int(z'21C2'), int(z'2113'), int(z'2205'), int(z'3F5'), int(z'2255'), &
        int(z'2261'), int(z'3B7'), int(z'F0'), int(z'2203'), int(z'266D'), int(z'2200'), int(z'2322'), int(z'3B3'), &
        int(z'2265'), int(z'2265'), int(z'2267'), int(z'2A7E'), int(z'2190'), int(z'226B'), int(z'22D9'), int(z'2A88'), &
        int(z'2269'), int(z'2277'), int(z'2273'), int(z'210F'), int(z'2661'), int(z'21A9'), int(z'21AA'), int(z'210F'), &
        int(z'27FA'), int(z'2A0C'), int(z'222D'), int(z'222C'), int(z'131'), int(z'27F8'), int(z'27F9'), int(z'2208'), &
        int(z'221E'), int(z'222B'), int(z'22BA'), int(z'222B'), int(z'3B9'), int(z'237'), int(z'3BA'), int(z'2016'), &
        int(z'3BB'), int(z'2227'), int(z'27E8'), int(z'7B'), int(z'5B'), int(z'2308'), int(z'2026'), int(z'2264'), &
        int(z'21DD'), int(z'2190'), int(z'21BD'), int(z'21BC'), int(z'2194'), int(z'21C6'), int(z'21CB'), int(z'2264'), &
        int(z'2266'), int(z'2A7D'), int(z'2276'), int(z'2272'), int(z'230A'), int(z'27EE'), int(z'226A'), int(z'231E'), &
        int(z'22D8'), int(z'23B0'), int(z'2A87'), int(z'2268'), int(z'AC'), int(z'27F5'), int(z'27F7'), int(z'27FC'), &
        int(z'27F6'), int(z'2228'), int(z'25CA'), int(z'231F'), int(z'22C9'), int(z'7C'), int(z'21A6'), int(z'2221'), &
        int(z'2127'), int(z'2223'), int(z'22A7'), int(z'2213'), int(z'3BC'), int(z'22B8'), int(z'2207'), int(z'266E'), &
        int(z'2247'), int(z'2260'), int(z'2197'), int(z'AC'), int(z'2260'), int(z'2204'), int(z'2271'), int(z'226F'), &
        int(z'220B'), int(z'2270'), int(z'226E'), int(z'2224'), int(z'2209'), int(z'2226'), int(z'2241'), int(z'3BD'), &
        int(z'22AD'), int(z'22AC'), int(z'2196'), int(z'2299'), int(z'2230'), int(z'222F'), int(z'222E'), int(z'3C9'), &
        int(z'3BF'), int(z'2296'), int(z'2295'), int(z'2298'), int(z'2297'), int(z'220B'), int(z'2225'), int(z'2202'), &
        int(z'27C2'), int(z'3D5'), int(z'3C0'), int(z'22D4'), int(z'B1'), int(z'227A'), int(z'2AAF'), int(z'2032'), &
        int(z'220F'), int(z'221D'), int(z'3C8'), int(z'2016'), int(z'27E9'), int(z'7D'), int(z'5D'), int(z'2309'), &
        int(z'230B'), int(z'27EF'), int(z'3C1'), int(z'2192'), int(z'21C1'), int(z'21C0'), int(z'21C4'), int(z'21CC'), &
        int(z'21C9'), int(z'21DD'), int(z'23B1'), int(z'22CA'), int(z'7C'), int(z'2198'), int(z'2216'), int(z'266F'), &
        int(z'3C3'), int(z'223C'), int(z'2243'), int(z'222B'), int(z'2216'), int(z'2323'), int(z'2660'), int(z'2222'), &
        int(z'2293'), int(z'2294'), int(z'228F'), int(z'2291'), int(z'2290'), int(z'2292'), int(z'25A1'), int(z'2261'), &
        int(z'22C6'), int(z'2282'), int(z'2286'), int(z'228A'), int(z'227B'), int(z'2AB0'), int(z'2211'), int(z'2283'), &
        int(z'2287'), int(z'228B'), int(z'221A'), int(z'2199'), int(z'3C4'), int(z'2234'), int(z'3B8'), int(z'2248'), &
        int(z'223C'), int(z'D7'), int(z'2192'), int(z'22A4'), int(z'25B3'), int(z'25C1'), int(z'22B4'), int(z'225C'), &
        int(z'25B7'), int(z'22B5'), int(z'219E'), int(z'21A0'), int(z'231C'), int(z'2191'), int(z'2195'), int(z'21BE'), &
        int(z'228E'), int(z'3C5'), int(z'231D'), int(z'22A8'), int(z'3B5'), int(z'3F0'), int(z'2205'), int(z'3C6'), &
        int(z'3D6'), int(z'221D'), int(z'3F1'), int(z'3C2'), int(z'3D1'), int(z'22B2'), int(z'22B3'), int(z'22A2'), &
        int(z'22EE'), int(z'2228'), int(z'22BB'), int(z'7C'), int(z'2227'), int(z'2118'), int(z'2240'), int(z'3BE'), &
        int(z'2190'), int(z'2192'), int(z'3B6'), int(z'7B'), int(z'2016'), int(z'7D')]
    integer, parameter :: CORE_CLASSES(NCORE) = [ &
        1, 1, 1, 1, 7, 4, 7, 1, &
        4, 1, 4, 1, 1, 1, 1, 1, &
        4, 4, 4, 4, 4, 4, 1, 1, &
        1, 1, 1, 1, 4, 4, 1, 1, &
        4, 4, 1, 4, 4, 1, 4, 1, &
        4, 1, 1, 1, 1, 3, 1, 4, &
        4, 3, 4, 4, 4, 1, 3, 1, &
        1, 1, 4, 2, 3, 2, 2, 2, &
        2, 2, 1, 3, 3, 2, 2, 2, &
        1, 1, 1, 4, 3, 3, 3, 3, &
        3, 4, 3, 3, 1, 3, 1, 1, &
        3, 4, 4, 4, 1, 3, 3, 1, &
        7, 4, 1, 4, 2, 3, 4, 4, &
        1, 4, 4, 4, 1, 1, 1, 1, &
        1, 1, 3, 1, 1, 3, 3, 4, &
        3, 1, 4, 4, 1, 1, 1, 4, &
        4, 1, 1, 1, 1, 1, 4, 1, &
        4, 4, 4, 4, 4, 4, 4, 4, &
        4, 4, 4, 1, 1, 4, 4, 1, &
        4, 2, 2, 2, 1, 4, 4, 4, &
        1, 2, 3, 2, 1, 1, 1, 5, &
        1, 3, 5, 5, 5, 5, 1, 4, &
        4, 4, 4, 4, 4, 4, 4, 4, &
        4, 4, 4, 4, 5, 5, 4, 5, &
        4, 5, 4, 4, 1, 4, 4, 4, &
        4, 3, 1, 6, 3, 5, 4, 1, &
        1, 4, 4, 3, 1, 4, 1, 1, &
        4, 4, 4, 1, 4, 1, 4, 4, &
        4, 4, 4, 4, 4, 4, 4, 1, &
        4, 4, 4, 3, 2, 2, 2, 1, &
        1, 3, 3, 3, 3, 4, 4, 1, &
        4, 1, 1, 4, 3, 4, 4, 1, &
        2, 4, 1, 6, 6, 6, 6, 6, &
        6, 6, 1, 4, 4, 4, 4, 4, &
        4, 4, 6, 3, 6, 4, 3, 1, &
        1, 4, 4, 2, 3, 4, 1, 1, &
        3, 3, 4, 4, 4, 4, 1, 4, &
        3, 4, 4, 4, 4, 4, 2, 4, &
        4, 4, 1, 4, 1, 1, 1, 4, &
        4, 3, 4, 1, 1, 3, 4, 4, &
        3, 4, 4, 4, 5, 4, 4, 4, &
        3, 1, 6, 4, 1, 1, 1, 1, &
        1, 4, 1, 1, 1, 4, 4, 4, &
        1, 3, 3, 1, 3, 1, 3, 1, &
        4, 4, 1, 1, 1, 1]

    public :: symbol_lookup, symbol_class
    public :: symbol_alphabet
    public :: codepoint_utf8

contains

    pure subroutine symbol_lookup(name, cp, class, found)
        !! Look up an amssymb/amsfonts symbol command name. Returns the Unicode
        !! codepoint and the atom class. found is false for unknown names.
        character(len=*), intent(in) :: name
        integer, intent(out) :: cp
        integer, intent(out) :: class
        logical, intent(out) :: found

        integer :: lo, hi, mid
        cp = 0
        class = SYM_ORD
        found = .true.
        lo = 1
        hi = NCORE
        do while (lo <= hi)
            mid = (lo + hi) / 2
            if (trim(CORE_NAMES(mid)) == trim(name)) then
                cp = CORE_CPS(mid)
                class = CORE_CLASSES(mid)
                return
            else if (llt(trim(CORE_NAMES(mid)), trim(name))) then
                lo = mid + 1
            else
                hi = mid - 1
            end if
        end do
        select case (trim(name))
            ! Letter-like blackboard singletons (also reachable via alphabet).
        case ('Re'); cp = int(z'211C')
        case ('Im'); cp = int(z'2111')
        case ('ell'); cp = int(z'2113')
        case ('hbar'); cp = int(z'210F')
        case ('aleph'); cp = int(z'2135')
            ! Greek lowercase letters absent from the math core's hand table.
        case ('zeta'); cp = int(z'03B6')
        case ('eta'); cp = int(z'03B7')
        case ('iota'); cp = int(z'03B9')
        case ('kappa'); cp = int(z'03BA')
        case ('xi'); cp = int(z'03BE')
        case ('omicron'); cp = int(z'03BF')
        case ('tau'); cp = int(z'03C4')
        case ('upsilon'); cp = int(z'03C5')
        case ('chi'); cp = int(z'03C7')
        case ('psi'); cp = int(z'03C8')
        case ('digamma'); cp = int(z'03DD')
            ! Greek uppercase letters absent from the math core's hand table.
        case ('Theta'); cp = int(z'0398')
        case ('Lambda'); cp = int(z'039B')
        case ('Xi'); cp = int(z'039E')
        case ('Pi'); cp = int(z'03A0')
        case ('Upsilon'); cp = int(z'03A5')
        case ('Phi'); cp = int(z'03A6')
        case ('Psi'); cp = int(z'03A8')
            ! Prime and angle marks.
        case ('prime'); cp = int(z'2032')
            ! Relation symbols.
        case ('leq', 'le'); cp = int(z'2264'); class = SYM_REL
        case ('geq', 'ge'); cp = int(z'2265'); class = SYM_REL
        case ('ne'); cp = int(z'2260'); class = SYM_REL
        case ('leqslant'); cp = int(z'2A7D'); class = SYM_REL
        case ('geqslant'); cp = int(z'2A7E'); class = SYM_REL
        case ('lesssim'); cp = int(z'2272'); class = SYM_REL
        case ('gtrsim'); cp = int(z'2273'); class = SYM_REL
        case ('ll'); cp = int(z'226A'); class = SYM_REL
        case ('gg'); cp = int(z'226B'); class = SYM_REL
        case ('approx'); cp = int(z'2248'); class = SYM_REL
        case ('simeq'); cp = int(z'2243'); class = SYM_REL
        case ('cong'); cp = int(z'2245'); class = SYM_REL
        case ('equiv'); cp = int(z'2261'); class = SYM_REL
        case ('propto'); cp = int(z'221D'); class = SYM_REL
        case ('perp'); cp = int(z'22A5'); class = SYM_REL
        case ('parallel'); cp = int(z'2225'); class = SYM_REL
        case ('sim'); cp = int(z'223C'); class = SYM_REL
        case ('asymp'); cp = int(z'224D'); class = SYM_REL
        case ('doteq'); cp = int(z'2250'); class = SYM_REL
        case ('subseteq'); cp = int(z'2286'); class = SYM_REL
        case ('supseteq'); cp = int(z'2287'); class = SYM_REL
        case ('subset'); cp = int(z'2282'); class = SYM_REL
        case ('supset'); cp = int(z'2283'); class = SYM_REL
        case ('in'); cp = int(z'2208'); class = SYM_REL
        case ('ni', 'owns'); cp = int(z'220B'); class = SYM_REL
        case ('mid'); cp = int(z'2223'); class = SYM_REL
        case ('nmid'); cp = int(z'2224'); class = SYM_REL
        case ('prec'); cp = int(z'227A'); class = SYM_REL
        case ('succ'); cp = int(z'227B'); class = SYM_REL
        case ('preceq'); cp = int(z'2AAF'); class = SYM_REL
        case ('succeq'); cp = int(z'2AB0'); class = SYM_REL
        case ('models'); cp = int(z'22A8'); class = SYM_REL
        case ('vdash'); cp = int(z'22A2'); class = SYM_REL
        case ('dashv'); cp = int(z'22A3'); class = SYM_REL
        case ('gets'); cp = int(z'2190'); class = SYM_REL
        case ('implies', 'Longrightarrow'); cp = int(z'27F9'); class = SYM_REL
        case ('iff', 'Longleftrightarrow'); cp = int(z'27FA'); class = SYM_REL
        case ('longrightarrow'); cp = int(z'27F6'); class = SYM_REL
        case ('longleftarrow'); cp = int(z'27F5'); class = SYM_REL
            ! Logic and set symbols.
        case ('forall'); cp = int(z'2200')
        case ('exists'); cp = int(z'2203')
        case ('nexists'); cp = int(z'2204')
        case ('neg', 'lnot'); cp = int(z'00AC')
        case ('land'); cp = int(z'2227'); class = SYM_BIN
        case ('lor'); cp = int(z'2228'); class = SYM_BIN
        case ('emptyset'); cp = int(z'2205')
        case ('varnothing'); cp = int(z'2205')
        case ('angle'); cp = int(z'2220')
        case ('measuredangle'); cp = int(z'2221')
        case ('triangle', 'bigtriangleup'); cp = int(z'25B3')
        case ('square', 'Box'); cp = int(z'25A1')
        case ('wp'); cp = int(z'2118')
            ! Binary operator symbols.
        case ('otimes'); cp = int(z'2297'); class = SYM_BIN
        case ('oplus'); cp = int(z'2295'); class = SYM_BIN
        case ('ominus'); cp = int(z'2296'); class = SYM_BIN
        case ('odot'); cp = int(z'2299'); class = SYM_BIN
        case ('times'); cp = int(z'00D7'); class = SYM_BIN
        case ('cdot'); cp = int(z'22C5'); class = SYM_BIN
        case ('wedge'); cp = int(z'2227'); class = SYM_BIN
        case ('vee'); cp = int(z'2228'); class = SYM_BIN
        case ('cap'); cp = int(z'2229'); class = SYM_BIN
        case ('cup'); cp = int(z'222A'); class = SYM_BIN
        case ('setminus'); cp = int(z'2216'); class = SYM_BIN
        case ('boxtimes'); cp = int(z'22A0'); class = SYM_BIN
        case ('star'); cp = int(z'22C6'); class = SYM_BIN
        case ('ast'); cp = int(z'2217'); class = SYM_BIN
        case ('dagger'); cp = int(z'2020'); class = SYM_BIN
        case ('ddagger'); cp = int(z'2021'); class = SYM_BIN
        case ('uplus'); cp = int(z'228E'); class = SYM_BIN
        case ('sqcup'); cp = int(z'2294'); class = SYM_BIN
        case ('sqcap'); cp = int(z'2293'); class = SYM_BIN
        case ('triangleleft'); cp = int(z'25C3'); class = SYM_BIN
        case ('triangleright'); cp = int(z'25B9'); class = SYM_BIN
        case ('bullet'); cp = int(z'2219'); class = SYM_BIN
        case ('circ'); cp = int(z'2218'); class = SYM_BIN
        case ('diamond'); cp = int(z'22C4'); class = SYM_BIN
            ! Ellipsis dots (ordinary class).
        case ('dots', 'ldots'); cp = int(z'2026')
        case ('cdots'); cp = int(z'22EF')
        case ('vdots'); cp = int(z'22EE')
        case ('ddots'); cp = int(z'22F1')
            ! Arrow symbols (relation class).
        case ('Rightarrow'); cp = int(z'21D2'); class = SYM_REL
        case ('Leftarrow'); cp = int(z'21D0'); class = SYM_REL
        case ('Leftrightarrow'); cp = int(z'21D4'); class = SYM_REL
        case ('rightarrow'); cp = int(z'2192'); class = SYM_REL
        case ('leftarrow'); cp = int(z'2190'); class = SYM_REL
        case ('to'); cp = int(z'2192'); class = SYM_REL
        case ('mapsto'); cp = int(z'21A6'); class = SYM_REL
        case ('hookrightarrow'); cp = int(z'21AA'); class = SYM_REL
        case ('leftrightarrow'); cp = int(z'2194'); class = SYM_REL
            ! Negated relations.
        case ('neq'); cp = int(z'2260'); class = SYM_REL
        case ('notin'); cp = int(z'2209'); class = SYM_REL
        case ('nleq'); cp = int(z'2270'); class = SYM_REL
        case ('ngeq'); cp = int(z'2271'); class = SYM_REL
        case ('nsubseteq'); cp = int(z'2288'); class = SYM_REL
        case default
            found = .false.
        end select
    end subroutine symbol_lookup

    pure integer function symbol_class(cp) result(class)
        !! The class of a typed character (SYM_ORD, SYM_BIN, ...): the
        !! class LaTeX gives the symbol command of that character, ASCII
        !! punctuation and brackets as TeX classes them.
        integer, intent(in) :: cp
        integer :: j
        select case (cp)
        case (43, 45, 42, int(z'2212')); class = SYM_BIN
        case (60, 61, 62, 58); class = SYM_REL
        case (44, 59); class = SYM_PUNCT
        case (40, 91, 123); class = SYM_OPEN
        case (41, 93, 125); class = SYM_CLOSE
        case (33, 63, 46, 47, 124, 39); class = SYM_ORD
        case default
            class = SYM_ORD
            if (cp < 128) return
            do j = 1, NCORE
                if (CORE_CPS(j) == cp) then
                    class = CORE_CLASSES(j)
                    return
                end if
            end do
        end select
    end function symbol_class

    pure subroutine symbol_alphabet(alphabet, letter, cp, found)
        !! Map a single letter argument of a math alphabet command to its
        !! Unicode codepoint. alphabet is one of mathbb, mathfrak, mathcal,
        !! mathscr. found is false when the alphabet or letter is unsupported.
        character(len=*), intent(in) :: alphabet
        character(len=1), intent(in) :: letter
        integer, intent(out) :: cp
        logical, intent(out) :: found

        cp = 0
        found = .false.
        select case (trim(alphabet))
        case ('mathbb')
            call mathbb_letter(letter, cp, found)
        case ('mathfrak')
            call block_letter(letter, int(z'1D504'), int(z'1D51E'), cp, found)
        case ('mathcal')
            call block_letter(letter, int(z'1D49C'), int(z'1D4B6'), cp, found)
        case ('mathscr')
            call block_letter(letter, int(z'1D49C'), int(z'1D4B6'), cp, found)
        end select
    end subroutine symbol_alphabet

    pure subroutine mathbb_letter(letter, cp, found)
        !! Blackboard-bold letters. Most live in the contiguous block starting
        !! at U+1D538 (A) / U+1D552 (a); the reserved capitals C,H,N,P,Q,R,Z
        !! map to their letter-like-symbol codepoints.
        character(len=1), intent(in) :: letter
        integer, intent(out) :: cp
        logical, intent(out) :: found

        found = .true.
        select case (letter)
        case ('A':'Z')
            cp = int(z'1D538') + (iachar(letter) - iachar('A'))
        case ('a':'z')
            cp = int(z'1D552') + (iachar(letter) - iachar('a'))
        case default
            found = .false.
        end select
        if (.not. found) return
        select case (letter)
        case ('C'); cp = int(z'2102')
        case ('H'); cp = int(z'210D')
        case ('N'); cp = int(z'2115')
        case ('P'); cp = int(z'2119')
        case ('Q'); cp = int(z'211A')
        case ('R'); cp = int(z'211D')
        case ('Z'); cp = int(z'2124')
        end select
    end subroutine mathbb_letter

    pure subroutine block_letter(letter, upper_base, lower_base, cp, found)
        !! Generic contiguous-block alphabet: A..Z at upper_base, a..z at
        !! lower_base. Used for fraktur and calligraphic letters.
        character(len=1), intent(in) :: letter
        integer, intent(in) :: upper_base, lower_base
        integer, intent(out) :: cp
        logical, intent(out) :: found

        found = .true.
        select case (letter)
        case ('A':'Z')
            cp = upper_base + (iachar(letter) - iachar('A'))
        case ('a':'z')
            cp = lower_base + (iachar(letter) - iachar('a'))
        case default
            found = .false.
        end select
    end subroutine block_letter

    pure function codepoint_utf8(cp) result(s)
        !! Encode a Unicode codepoint as a UTF-8 byte string (1..4 bytes).
        integer, intent(in) :: cp
        character(len=:), allocatable :: s
        integer :: c

        c = cp
        if (c < 0) then
            s = ''
        else if (c < int(z'80')) then
            s = char(c)
        else if (c < int(z'800')) then
            s = char(ior(int(z'C0'), ishft(c, -6))) &
                //char(ior(int(z'80'), iand(c, int(z'3F'))))
        else if (c < int(z'10000')) then
            s = char(ior(int(z'E0'), ishft(c, -12))) &
                //char(ior(int(z'80'), iand(ishft(c, -6), int(z'3F')))) &
                //char(ior(int(z'80'), iand(c, int(z'3F'))))
        else
            s = char(ior(int(z'F0'), ishft(c, -18))) &
                //char(ior(int(z'80'), iand(ishft(c, -12), int(z'3F')))) &
                //char(ior(int(z'80'), iand(ishft(c, -6), int(z'3F')))) &
                //char(ior(int(z'80'), iand(c, int(z'3F'))))
        end if
    end function codepoint_utf8

end module fortmath_symbols

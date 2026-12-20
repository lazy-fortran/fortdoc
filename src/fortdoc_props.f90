module fortdoc_props
    !! Run, paragraph and cell properties of a document with "unset" for
    !! every field, so that defaults, styles, numbering and direct formatting
    !! combine in order by `merge_*(base, over)`. Lengths are twentieths of a
    !! point (twips), font sizes half points, colours 0xRRGGBB.
    implicit none
    private

    integer, parameter, public :: UNSET = -999999
    integer, parameter, public :: ALIGN_LEFT = 0, ALIGN_CENTER = 1, ALIGN_RIGHT = 2, ALIGN_BOTH = 3
    integer, parameter, public :: LINE_AUTO = 0, LINE_EXACT = 1, LINE_AT_LEAST = 2
    integer, parameter, public :: VALIGN_BASE = 0, VALIGN_SUPER = 1, VALIGN_SUB = 2
    integer, parameter, public :: BORDER_NONE = 0, BORDER_SINGLE = 1, BORDER_DOUBLE = 2, &
        BORDER_DOTTED = 3, BORDER_DASHED = 4
    integer, parameter, public :: EDGE_TOP = 1, EDGE_LEFT = 2, EDGE_BOTTOM = 3, EDGE_RIGHT = 4, &
        EDGE_INSIDE_H = 5, EDGE_INSIDE_V = 6
    integer, parameter, public :: CELL_TOP = 0, CELL_CENTER = 1, CELL_BOTTOM = 2
    integer, parameter, public :: TAB_LEFT = 1, TAB_CENTER = 2, TAB_RIGHT = 3, TAB_DECIMAL = 4, &
        TAB_BAR = 5, TAB_CLEAR = 6, MAX_TABS = 32

    type, public :: border_t
        integer :: style = UNSET        ! BORDER_*
        integer :: size = 4             ! eighths of a point
        integer :: color = -1           ! 0xRRGGBB, -1 automatic
        integer :: space = 0            ! points between border and text
    end type border_t

    type, public :: tcprops_t
        !! Cell properties, also the table-wide ones of `w:tblPr` (borders of
        !! the table's outer edges and inside lines, default cell margins).
        type(border_t) :: edge(6)
        integer :: fill = UNSET             ! 0xRRGGBB, -1 none
        integer :: valign = UNSET           ! CELL_*
        integer :: margin(4) = UNSET        ! twips, in EDGE_TOP..EDGE_RIGHT order
    end type tcprops_t

    type, public :: rprops_t
        integer :: bold = UNSET, italic = UNSET, underline = UNSET, strike = UNSET
        integer :: caps = UNSET, small_caps = UNSET, vanish = UNSET
        integer :: size = UNSET          ! half points
        integer :: color = UNSET         ! 0xRRGGBB, -1 automatic
        integer :: highlight = UNSET     ! 0xRRGGBB, -1 none
        integer :: shade = UNSET         ! w:shd fill, 0xRRGGBB, -1 none
        integer :: spacing = UNSET       ! extra space after each character, twips
        integer :: position = UNSET      ! raised (lowered when negative), half points
        integer :: kern = UNSET          ! kerning from this size on, half points (0 none)
        integer :: scale = UNSET         ! width of the characters, percent (w:w)
        ! a shadow behind the text: its colour (0xRRGGBB, -1 none), opacity in
        ! thousandths of a percent, offset right and down and blur radius in
        ! hundredths of a point
        integer :: shadow = UNSET, shadow_alpha = 100000, shadow_dx = 0, shadow_dy = 0, shadow_blur = 0
        ! right-to-left text (w:rtl) and the complex-script font, size, bold
        ! and italic that it and Arabic or Hebrew characters take
        integer :: rtl = UNSET, size_cs = UNSET, bold_cs = UNSET, italic_cs = UNSET
        integer :: valign = UNSET
        ! East Asian language Chinese, Japanese or Korean (w:lang w:eastAsia),
        ! and an East Asian font set (w:rFonts w:eastAsia or w:eastAsiaTheme):
        ! together they make Word break lines by East Asian rules
        integer :: cjk_lang = UNSET, cjk_font = UNSET
        character(len=16) :: lang = ""      ! w:lang w:val, as "de-AT", "" unset
        character(len=64) :: font = ""      ! family, "" unset
        character(len=16) :: font_theme = ""
        ! the font of East Asian characters (w:eastAsia, w:eastAsiaTheme)
        character(len=64) :: font_ea = ""
        character(len=16) :: font_ea_theme = ""
        character(len=64) :: font_cs = ""
        character(len=16) :: font_cs_theme = ""
        character(len=64) :: style = ""
    end type rprops_t

    type, public :: pprops_t
        integer :: align = UNSET
        integer :: ind_left = UNSET, ind_right = UNSET, ind_first = UNSET  ! negative: hanging
        integer :: space_before = UNSET, space_after = UNSET
        integer :: line = UNSET, line_rule = UNSET   ! auto: 240ths of a line
        integer :: keep_next = UNSET, keep_lines = UNSET, page_break_before = UNSET
        integer :: column_break_before = UNSET     ! OpenDocument's fo:break-before="column"
        integer :: no_hyphens = UNSET    ! w:suppressAutoHyphens
        integer :: snap_to_grid = UNSET  ! w:snapToGrid, 0: off the document grid
        integer :: bidi = UNSET          ! w:bidi: a right-to-left paragraph
        ! 1: the space before or after is HTML's automatic one (w:beforeAutospacing)
        integer :: auto_before = UNSET, auto_after = UNSET
        integer :: widow_control = UNSET    ! Word keeps two lines together when unset
        ! w:pBdr: top, left, bottom, right and between (EDGE_INSIDE_H)
        type(border_t) :: border(5)
        ! w:tabs: stops in twips from the text's left edge, sorted, with their
        ! TAB_* kind; a clear stop removes one of the style beneath
        integer :: n_tabs = 0
        integer :: tab_pos(MAX_TABS) = 0, tab_kind(MAX_TABS) = 0
        ! the character that fills the space before each stop: 0 none, or
        ! the code point of dots, hyphens, underscores or middle dots
        integer :: tab_leader(MAX_TABS) = 0
        integer :: contextual = UNSET
        integer :: outline = UNSET
        integer :: num_id = UNSET, ilvl = UNSET
        character(len=64) :: style = ""
    end type pprops_t

    public :: merge_r, merge_p, merge_tc, border_weight

contains

    elemental integer function pick(base, over)
        integer, intent(in) :: base, over
        pick = merge(base, over, over == UNSET)
    end function pick

    elemental type(rprops_t) function merge_r(base, over) result(r)
        type(rprops_t), intent(in) :: base, over
        r%bold = pick(base%bold, over%bold)
        r%italic = pick(base%italic, over%italic)
        r%underline = pick(base%underline, over%underline)
        r%strike = pick(base%strike, over%strike)
        r%caps = pick(base%caps, over%caps)
        r%small_caps = pick(base%small_caps, over%small_caps)
        r%vanish = pick(base%vanish, over%vanish)
        r%size = pick(base%size, over%size)
        r%color = pick(base%color, over%color)
        r%highlight = pick(base%highlight, over%highlight)
        r%shade = pick(base%shade, over%shade)
        r%spacing = pick(base%spacing, over%spacing)
        r%position = pick(base%position, over%position)
        r%kern = pick(base%kern, over%kern)
        r%scale = pick(base%scale, over%scale)
        if (over%shadow /= UNSET) then
            r%shadow = over%shadow
            r%shadow_alpha = over%shadow_alpha
            r%shadow_dx = over%shadow_dx
            r%shadow_dy = over%shadow_dy
            r%shadow_blur = over%shadow_blur
        else
            r%shadow = base%shadow
            r%shadow_alpha = base%shadow_alpha
            r%shadow_dx = base%shadow_dx
            r%shadow_dy = base%shadow_dy
            r%shadow_blur = base%shadow_blur
        end if
        r%rtl = pick(base%rtl, over%rtl)
        r%size_cs = pick(base%size_cs, over%size_cs)
        r%bold_cs = pick(base%bold_cs, over%bold_cs)
        r%italic_cs = pick(base%italic_cs, over%italic_cs)
        if (len_trim(over%font_cs) > 0) then
            r%font_cs = over%font_cs
            r%font_cs_theme = ""
        else if (len_trim(over%font_cs_theme) > 0) then
            r%font_cs = ""
            r%font_cs_theme = over%font_cs_theme
        else
            r%font_cs = base%font_cs
            r%font_cs_theme = base%font_cs_theme
        end if
        r%valign = pick(base%valign, over%valign)
        r%cjk_lang = pick(base%cjk_lang, over%cjk_lang)
        r%cjk_font = pick(base%cjk_font, over%cjk_font)
        if (len_trim(over%font_ea) > 0) then
            r%font_ea = over%font_ea
            r%font_ea_theme = ""
        else if (len_trim(over%font_ea_theme) > 0) then
            r%font_ea = ""
            r%font_ea_theme = over%font_ea_theme
        else
            r%font_ea = base%font_ea
            r%font_ea_theme = base%font_ea_theme
        end if
        if (len_trim(over%font) > 0) then
            r%font = over%font
            r%font_theme = ""
        else if (len_trim(over%font_theme) > 0) then
            r%font = ""
            r%font_theme = over%font_theme
        else
            r%font = base%font
            r%font_theme = base%font_theme
        end if
        r%style = merge(base%style, over%style, len_trim(over%style) == 0)
        r%lang = merge(base%lang, over%lang, len_trim(over%lang) == 0)
    end function merge_r

    elemental type(pprops_t) function merge_p(base, over) result(p)
        type(pprops_t), intent(in) :: base, over
        p%align = pick(base%align, over%align)
        p%ind_left = pick(base%ind_left, over%ind_left)
        p%ind_right = pick(base%ind_right, over%ind_right)
        p%ind_first = pick(base%ind_first, over%ind_first)
        p%space_before = pick(base%space_before, over%space_before)
        p%space_after = pick(base%space_after, over%space_after)
        p%line = pick(base%line, over%line)
        p%line_rule = pick(base%line_rule, over%line_rule)
        p%keep_next = pick(base%keep_next, over%keep_next)
        p%keep_lines = pick(base%keep_lines, over%keep_lines)
        p%no_hyphens = pick(base%no_hyphens, over%no_hyphens)
        p%snap_to_grid = pick(base%snap_to_grid, over%snap_to_grid)
        p%bidi = pick(base%bidi, over%bidi)
        p%auto_before = pick(base%auto_before, over%auto_before)
        p%auto_after = pick(base%auto_after, over%auto_after)
        p%widow_control = pick(base%widow_control, over%widow_control)
        p%border = merge_border(base%border, over%border)
        call merge_tabs(base, over, p)
        p%page_break_before = pick(base%page_break_before, over%page_break_before)
        p%column_break_before = pick(base%column_break_before, over%column_break_before)
        p%contextual = pick(base%contextual, over%contextual)
        p%outline = pick(base%outline, over%outline)
        p%num_id = pick(base%num_id, over%num_id)
        p%ilvl = pick(base%ilvl, over%ilvl)
        p%style = merge(base%style, over%style, len_trim(over%style) == 0)
    end function merge_p

    pure subroutine merge_tabs(base, over, p)
        !! The stops of `base` with those of `over` added, replacing a stop at
        !! the same place; clear stops of `over` remove them.
        type(pprops_t), intent(in) :: base, over
        type(pprops_t), intent(inout) :: p
        integer :: k, j, n, pos(MAX_TABS), kind(MAX_TABS), lead(MAX_TABS)
        n = base%n_tabs
        pos(1:n) = base%tab_pos(1:n)
        kind(1:n) = base%tab_kind(1:n)
        lead(1:n) = base%tab_leader(1:n)
        do k = 1, over%n_tabs
            j = findloc(pos(1:n), over%tab_pos(k), 1)
            if (j > 0) then
                pos(j:n - 1) = pos(j + 1:n)
                kind(j:n - 1) = kind(j + 1:n)
                lead(j:n - 1) = lead(j + 1:n)
                n = n - 1
            end if
            if (over%tab_kind(k) == TAB_CLEAR .or. n == MAX_TABS) cycle
            j = n + 1
            do while (j > 1)
                if (pos(j - 1) <= over%tab_pos(k)) exit
                pos(j) = pos(j - 1)
                kind(j) = kind(j - 1)
                lead(j) = lead(j - 1)
                j = j - 1
            end do
            pos(j) = over%tab_pos(k)
            kind(j) = over%tab_kind(k)
            lead(j) = over%tab_leader(k)
            n = n + 1
        end do
        p%n_tabs = n
        p%tab_pos = 0
        p%tab_kind = 0
        p%tab_pos(1:n) = pos(1:n)
        p%tab_kind(1:n) = kind(1:n)
        p%tab_leader = 0
        p%tab_leader(1:n) = lead(1:n)
    end subroutine merge_tabs

    elemental type(border_t) function merge_border(base, over) result(b)
        type(border_t), intent(in) :: base, over
        b = merge(base, over, over%style == UNSET)
    end function merge_border

    type(tcprops_t) function merge_tc(base, over) result(t)
        type(tcprops_t), intent(in) :: base, over
        t%edge = merge_border(base%edge, over%edge)
        t%fill = pick(base%fill, over%fill)
        t%valign = pick(base%valign, over%valign)
        t%margin = pick(base%margin, over%margin)
    end function merge_tc

    integer function border_weight(b) result(v)
        !! Word's order of conflicting borders: wider first, then double before single.
        type(border_t), intent(in) :: b
        v = 0
        if (b%style == UNSET .or. b%style == BORDER_NONE) return
        v = 8 * b%size
        if (b%style == BORDER_DOUBLE) v = v * 3 + 1
    end function border_weight

end module fortdoc_props

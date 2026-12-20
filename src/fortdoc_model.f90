module fortdoc_model
    !! A document as a tree of blocks: paragraphs of runs and tables of
    !! cells, each run and paragraph with its effective properties after
    !! defaults, styles, numbering and direct formatting, sections with
    !! their page geometry, headers and footers, notes and comments, and
    !! equations as fortmath math lists. Readers (Word, OpenDocument, TeX,
    !! Typst) fill it; layouts, views and writers read it. Each run and
    !! paragraph keeps the part and node it came from as an anchor for the
    !! reader's edits.
    use iso_fortran_env, only: int64
    use fortstd, only: status_t, status_fail, STD_ERR_IO
    use fortmath_list, only: math_arena_t
    use fortdoc_props, only: rprops_t, pprops_t, tcprops_t, border_t, UNSET
    use fortdoc_chart, only: chart_t
    implicit none
    private

    integer, parameter, public :: RUN_TEXT = 1, RUN_TAB = 2, RUN_BREAK = 3, RUN_PAGE_BREAK = 4, &
        RUN_IMAGE = 5, RUN_BOX = 6, RUN_MATH = 7, RUN_COLUMN_BREAK = 8
    integer, parameter, public :: BLOCK_PARA = 1, BLOCK_TABLE = 2
    integer, parameter, public :: CHANGE_NONE = 0, CHANGE_INSERT = 1, CHANGE_DELETE = 2
    integer, parameter, public :: VMERGE_NONE = 0, VMERGE_RESTART = 1, VMERGE_CONTINUE = 2

    type, public :: run_t
        integer :: kind = RUN_TEXT
        character(len=:), allocatable :: text
        type(rprops_t) :: rp
        ! Anchor: the part (1 the main document) and its w:r element.
        integer :: part = 1, node = 0
        ! Images: part name and extent in EMU (914400 per inch).
        character(len=:), allocatable :: image, link
        integer(int64) :: cx = 0, cy = 0
        logical :: floating = .false.
        ! Anchored pictures: offsets in EMU from the frame named by `*_rel`
        ! ("page", "margin", "column", "paragraph", ...), or an alignment
        ! ("left", "center", "right", "top", "bottom") instead; the wrapping
        ! ("none", "square", "tight", "through", "topAndBottom") and whether
        ! the picture lies behind the text.
        character(len=16) :: h_rel = "column", v_rel = "paragraph", h_align = "", v_align = ""
        character(len=16) :: wrap = "none"
        ! the side text wraps on ("bothSides", "left", "right", "largest")
        ! and the space kept free around the picture, left, top, right and
        ! bottom in EMU
        character(len=16) :: wrap_side = "bothSides"
        integer(int64) :: dist(4) = 0
        integer(int64) :: h_off = 0, v_off = 0
        logical :: behind = .false.
        ! The result of a field that layout computes: "page", "numpages",
        ! "sectionpages", else "".
        character(len=12) :: field = ""
        ! RUN_BOX, a shape or text box: fill and outline colour (0xRRGGBB, -1
        ! none), outline width in EMU, text insets in EMU (left, top, right,
        ! bottom), and the blocks of its text box; `box_node` and `box_part`
        ! hold the text box's element until its paragraphs are read
        integer :: fill = -1, line = -1
        integer(int64) :: line_w = 0, insets(4) = [91440_int64, 45720_int64, 91440_int64, 45720_int64]
        integer, allocatable :: blocks(:)
        integer :: box_node = 0, box_part = 0
        integer :: note = 0                 ! a footnote or endnote reference: its note
        ! a shape of a group: its offset in EMU from the group's place
        integer(int64) :: dx = 0, dy = 0
        ! RUN_MATH: the head of its equation's math list in document_t%math,
        ! and whether it is a display equation (a line of its own)
        integer :: math = 0
        logical :: display = .false.
        ! a tracked change: CHANGE_INSERT or CHANGE_DELETE, by its author; the
        ! comment whose range holds the run, the innermost where ranges overlap
        integer :: change = CHANGE_NONE
        ! the first and last child element of the w:r that the run comes from
        ! (its w:t elements, a w:tab, a w:drawing, ...), the span an edit
        ! replaces; 0 for text that layout or numbering generates
        integer :: t_first = 0, t_last = 0
        character(len=64) :: author = ""
        integer :: comment = 0
        ! pictures: the cropped share of each edge (left, top, right, bottom)
        ! in thousandths of a percent, from a:srcRect
        integer :: crop(4) = 0
    end type run_t

    type, public :: comment_t
        integer :: id = -1
        character(len=64) :: author = ""
        integer, allocatable :: blocks(:)
        ! the run its range starts before and the last run it holds; a
        ! comment on no text has last < run and stands in paragraph `para`,
        ! at its end where run is past the paragraph's runs (0: unknown)
        integer :: run = 0, last = 0, para = 0
    end type comment_t

    type, public :: note_t
        !! A footnote or endnote: its id in its part, number as referenced,
        !! whether it is an endnote, and its blocks.
        integer :: id = 0, number = 0
        logical :: endnote = .false.
        integer, allocatable :: blocks(:)
    end type note_t

    type, public :: para_t
        type(pprops_t) :: pp
        type(rprops_t) :: mark          ! properties of the paragraph's text before runs
        integer :: first_run = 1, n_runs = 0, part = 1, node = 0
        integer :: level = -1           ! outline level 0..8, -1 body text
        ! on a slide: the click that shows it and the one that removes it
        ! (0: shown from the start, never removed)
        integer :: appear = 0, leave = 0
        character(len=:), allocatable :: label  ! list number or bullet
        type(rprops_t) :: label_rp
        integer :: label_indent = 0     ! twips from the left indent to the text
        character(len=8) :: label_suffix = "tab", label_jc = "left"
        ! the font the level gives its label when it draws it in another
        ! (a Symbol or Wingdings bullet in the paragraph mark's font)
        character(len=32) :: label_face = ""
        logical :: in_box = .false.     ! in a text box, not the document's main text
        ! the paragraph mark as a tracked change: CHANGE_DELETE joins the
        ! paragraph with the next one once the change is accepted, when the
        ! next one stands in the same container (`joins_next`)
        integer :: mark_change = CHANGE_NONE
        logical :: joins_next = .false.
        ! the list the paragraph's number counts in (Word's abstract list,
        ! ODF's list style), -1 for none
        integer :: list = -1
    end type para_t

    integer, parameter, public :: WIDTH_AUTO = 0, WIDTH_TWIPS = 1, WIDTH_PCT = 2

    type, public :: cell_t
        !! `tc` holds the cell's effective properties after the table style,
        !! its conditional formats and direct formatting: its four edges with
        !! the table's outer or inside borders where the cell sets none, its
        !! margins with the table's defaults, its fill and vertical alignment.
        integer :: width = 0, span = 1, vmerge = VMERGE_NONE, fill = -1, node = 0
        integer :: col = 1                  ! first grid column
        type(tcprops_t) :: tc
        integer, allocatable :: blocks(:)
    end type cell_t

    type, public :: row_t
        type(cell_t), allocatable :: cells(:)
        integer :: height = 0, node = 0
        logical :: exact = .false., header = .false., cant_split = .false.
    end type row_t

    type, public :: table_t
        integer, allocatable :: grid(:)
        type(row_t), allocatable :: rows(:)
        integer :: indent = 0, node = 0, part = 1, align = 0
        ! Preferred width: WIDTH_TWIPS in twips, WIDTH_PCT in fiftieths of a percent.
        integer :: width_type = WIDTH_AUTO, width = 0
        logical :: fixed = .false.
        type(tcprops_t) :: tc               ! table-wide borders and cell margins
        ! w:tblpPr, a table floating at its own place with text around it:
        ! the frames its x and y count from ("text", "margin", "page"), the
        ! offsets in twips or an alignment ("left", "center", "right", "top",
        ! "bottom", ...), and the space kept free left, top, right and bottom
        logical :: floating = .false.
        character(len=8) :: h_anchor = "text", v_anchor = "text", x_spec = "", y_spec = ""
        integer :: x = 0, y = 0
        integer :: from_text(4) = 0
    end type table_t

    type, public :: block_t
        integer :: kind = BLOCK_PARA, index = 0
    end type block_t

    type, public :: section_t
        ! A4 without w:pgSz, the European default.
        integer :: page_w = 11906, page_h = 16838
        integer :: top = 1440, bottom = 1440, left = 1440, right = 1440
        integer :: header = 708, footer = 708
        ! How the section starts ("nextPage", "continuous", "evenPage",
        ! "oddPage", "nextColumn"), its columns and the space between them.
        character(len=16) :: start = "nextPage"
        integer :: columns = 1, column_space = 720
        ! w:docGrid of type lines or linesAndChars: lines snap to multiples of
        ! this pitch (twips), 0 without such a grid
        integer :: line_pitch = 0
        ! w:pgNumType: the first page number (UNSET: go on) and its format
        integer :: page_start = UNSET
        character(len=16) :: page_format = "decimal"
        integer :: last_block = 0      ! last body block of the section
        integer, allocatable :: header_blocks(:), footer_blocks(:)
        character(len=:), allocatable :: header_part, footer_part
        ! w:titlePg: the section's first page shows the "first" header and
        ! footer (none when the section has none of that type)
        logical :: title_page = .false.
        integer, allocatable :: first_header_blocks(:), first_footer_blocks(:)
        character(len=:), allocatable :: first_header_part, first_footer_part
        ! headers and footers of even pages, when the settings ask for them
        integer, allocatable :: even_header_blocks(:), even_footer_blocks(:)
        character(len=:), allocatable :: even_header_part, even_footer_part
        ! w:pgBorders: top, left, bottom, right, measured from the page's edge
        ! (`border_from_text` false) or from the text
        type(border_t) :: page_border(4)
        logical :: border_from_text = .false.
    end type section_t

    ! shapes of slides (and later of drawings): their geometry, a picture
    ! or a text body
    integer, parameter, public :: SHAPE_RECT = 1, SHAPE_ELLIPSE = 2, SHAPE_ROUND_RECT = 3, SHAPE_LINE = 4, &
        SHAPE_PICTURE = 5, SHAPE_GROUP = 6, SHAPE_TABLE = 7, SHAPE_CHART = 8, SHAPE_OTHER = 9
    integer, parameter, public :: ANCHOR_TOP = 0, ANCHOR_MIDDLE = 1, ANCHOR_BOTTOM = 2
    integer, parameter :: CELL_BOTTOM_ALIGN = 2

    ! a geometry path's segments and how it is painted
    integer, parameter, public :: PATH_MOVE = 1, PATH_LINE = 2, PATH_CUBIC = 3, PATH_CLOSE = 4
    integer, parameter, public :: PATH_FILL_NONE = 0, PATH_FILL_NORM = 1, PATH_FILL_LIGHTEN = 2, &
        PATH_FILL_LIGHTEN_LESS = 3, PATH_FILL_DARKEN = 4, PATH_FILL_DARKEN_LESS = 5

    type, public :: geom_path_t
        !! One path of a shape's outline in EMU from the frame's top left,
        !! before rotation and flips: segments `ops` (PATH_*), each taking
        !! its points from `pts` in turn (a move and a line one, a cubic
        !! three, a close none); filled as `fill` (PATH_FILL_*, the shades
        !! darken or lighten the shape's fill) and stroked or not.
        integer, allocatable :: ops(:)
        real, allocatable :: pts(:, :)
        integer :: fill = PATH_FILL_NORM
        logical :: stroke = .true.
    end type geom_path_t

    type, public :: shadow_t
        !! A shadow cast behind a shape (DrawingML's outerShdw): its colour
        !! (-1 for none) and opacity in thousandths of a percent, its blur
        !! radius and its distance in points, the direction it falls in
        !! degrees clockwise from the x axis, and its size in shares of the
        !! shape's (sx, sy).
        integer :: color = -1, alpha = 100000
        real :: blur = 0.0, dist = 0.0, dir = 0.0, sx = 1.0, sy = 1.0
    end type shadow_t

    type, public :: gradient_t
        !! A gradient fill: its stops' colours (0xRRGGBB) at positions 0 to 1
        !! along the gradient, which runs at `angle` degrees clockwise from
        !! the x axis across the filled frame, its angle taken in the unit
        !! square stretched to the frame when `scaled`, or, `radial`, from
        !! `centre` (shares of the frame) out to its farthest corner; no
        !! stops for none.
        integer, allocatable :: colours(:)
        real, allocatable :: at(:)
        ! each stop's opacity in thousandths of a percent (100000 opaque);
        ! not allocated when all are opaque
        integer, allocatable :: alphas(:)
        real :: angle = 0.0
        logical :: scaled = .false., radial = .false.
        real :: centre(2) = 0.5
    end type gradient_t

    type, public :: shape_t
        !! A shape on a slide: its frame in EMU (914400 per inch) from the
        !! slide's top left, rotation in degrees, fill and outline (0xRRGGBB,
        !! -1 none), outline width in EMU, and its text: blocks laid out
        !! inside the frame less the insets (left, top, right, bottom, EMU),
        !! anchored at the top, middle or bottom, the text's size scaled by
        !! `font_scale` and its line spacing reduced by `line_reduction` (a
        !! fitted text body), or a picture, a table or the shapes of a group.
        integer :: kind = SHAPE_RECT
        integer(int64) :: x = 0, y = 0, cx = 0, cy = 0
        real :: rotation = 0.0
        logical :: flip_h = .false., flip_v = .false.
        integer :: fill = -1, line = -1
        integer(int64) :: line_w = 12700
        integer(int64) :: insets(4) = [91440_int64, 45720_int64, 91440_int64, 45720_int64]
        integer :: anchor = ANCHOR_TOP
        logical :: wrap = .true.            ! text wraps at the frame's width
        ! the text turned a quarter clockwise (90), counterclockwise (270) or
        ! not (0), and set in this many columns with this gap (EMU)
        integer :: text_turn = 0, columns = 1
        integer(int64) :: column_gap = 0
        real :: font_scale = 1.0, line_reduction = 0.0
        integer, allocatable :: blocks(:)
        character(len=:), allocatable :: image
        integer :: table = 0
        integer, allocatable :: children(:)
        character(len=64) :: name = ""
        ! what a click on it does in a slide show: next, previous, first,
        ! last, end, slide:N (that slide) or url:ADDRESS ("" nothing)
        character(len=256) :: action = ""
        ! a picture: the share of each edge cropped (left, top, right,
        ! bottom), its opacity, brightness and contrast in thousandths of a
        ! percent (DrawingML's alphaModFix and lum), and whether it is grey
        real :: crop(4) = 0.0
        integer :: alpha = 100000, bright = 0, contrast = 0
        logical :: gray = .false.
        ! recoloured: a duotone from its first colour in the shadows to its
        ! second in the lights, and its first colour turned into its second
        ! (made transparent when the second is -1); -1 first for none
        integer :: duotone(2) = -1, recolour(2) = -1
        ! its id on the slide (p:cNvPr), the click that shows it and the one
        ! that removes it (0: shown from the start, never removed)
        integer :: id = 0, appear = 0, leave = 0
        ! a chart: its index in the document's charts
        integer :: chart = 0
        ! its outline as paths (a preset or custom geometry), empty for a
        ! plain rectangle; the box its text is laid out in (left, top,
        ! right, bottom in EMU from the frame's top left), and its
        ! connection sites (x, y in EMU)
        type(geom_path_t), allocatable :: paths(:)
        integer(int64) :: text_box(4) = -1
        real, allocatable :: sites(:, :)
        ! the outline's ends: DrawingML's arrowhead at its start (head) and
        ! end (tail), "" for none (triangle, arrow, stealth, diamond, oval),
        ! and their width and length as sm, med or lg
        character(len=8) :: head = "", tail = ""
        character(len=3) :: head_w = "med", head_len = "med", tail_w = "med", tail_len = "med"
        ! the outline's dash pattern: DrawingML's preset (dash, dot, lgDash,
        ! dashDot, sysDash, ...), "" for a solid line
        character(len=16) :: dash = ""
        ! a connector: the ids of the shapes its start and end are glued to
        ! (0 for a loose end)
        integer :: glued_from = 0, glued_to = 0
        ! a gradient fill (`fill` then holds its mean colour)
        type(gradient_t) :: gradient
        ! the shadow it casts
        type(shadow_t) :: shadow
        ! a video or sound it plays (its part, "" none), whether it is a
        ! video, and whether it starts by itself when its slide comes on
        character(len=:), allocatable :: media
        logical :: video = .false., autoplay = .false.
        ! its glow (colour, -1 none, opacity in thousandths of a percent,
        ! radius in points), soft edges (radius in points) and reflection
        ! (opacity at its top and at `reflect_end`, the share of the shape it
        ! shows, and its distance below the shape in points; no reflection
        ! when `reflect_end` is 0)
        integer :: glow = -1, glow_alpha = 100000
        real :: glow_radius = 0.0, soft_edge = 0.0
        real :: reflect_start = 0.0, reflect_stop = 0.0, reflect_end = 0.0, reflect_dist = 0.0
        ! the fill's opacity in thousandths of a percent (100000 opaque)
        integer :: fill_alpha = 100000
        ! a bevel on its top face (a:sp3d/a:bevelT): its kind (circle,
        ! angle, softRound, ...; "" none) and its width in EMU
        character(len=16) :: bevel = ""
        integer(int64) :: bevel_w = 0
    end type shape_t

    type, public :: motion_t
        !! One property an animation effect changes: its kind ("set",
        !! "filter", "anim", "scale", "rotate", "motion", "colour"), the
        !! attribute (ppt_x, ppt_y, ppt_w, ppt_h, r, style.rotation,
        !! style.opacity, style.visibility, drawProgress) or the filter
        !! (fade, wipe(down), barn(inVertical), ...) with `out` for an exit,
        !! its start and length in ms from the effect's start, its easing
        !! (shares accelerating and decelerating), repeats and reversal.
        character(len=16) :: kind = ""
        character(len=32) :: attr = ""
        character(len=40) :: filter = ""
        logical :: out = .false.
        integer :: start_ms = 0, dur_ms = 0
        real :: accel = 0.0, decel = 0.0, repeats = 1.0
        logical :: reverse = .false., discrete = .false.
        ! key times (0 to 1) and their values as formulas of #ppt_x, #ppt_y,
        ! #ppt_w, #ppt_h (shares of the slide) or texts (set's visible,
        ! hidden), each with an optional formula of $ (the time between keys)
        real, allocatable :: times(:)
        character(len=80), allocatable :: values(:), formulas(:)
        ! values without keys: from, to and by, as formulas
        character(len=80) :: from = "", to = "", by = ""
        ! scale (shares) from, to and by; rotation by in degrees
        real :: scale_from(2) = -1.0, scale_to(2) = -1.0, scale_by(2) = -1.0, turn_by = 0.0
        ! a colour change: to a colour (0xRRGGBB, -1 none), or by a turn of
        ! hue (degrees) and changes of saturation and lightness (shares)
        integer :: colour_to = -1
        real :: hsl_by(3) = 0.0
        ! a motion's path as points (x, y in shares of the slide from the
        ! shape's place), curves flattened
        real, allocatable :: path(:, :)
    end type motion_t

    type, public :: effect_t
        !! An animation effect of a slide: the shape it moves (index of the
        !! document's shapes) and, for text built by paragraph, the
        !! paragraphs first..last (indices of the document's paragraphs, 0
        !! for the whole shape); its class (entr, exit, emph, path), preset
        !! and subtype, the click it runs on (0 as the slide opens) and its
        !! start in ms after that click; then what it changes.
        integer :: shape = 0, para_first = 0, para_last = 0
        character(len=8) :: class = ""
        integer :: preset = 0, subtype = 0, step = 0, start_ms = 0
        type(motion_t), allocatable :: motions(:)
    end type effect_t

    type, public :: slide_t
        !! A slide: its shapes in drawing order, its background colour,
        !! picture (part name) or gradient (`background` its mean), the
        !! clicks of its builds, its notes and its transition.
        integer, allocatable :: shapes(:)
        integer :: steps = 0
        integer :: background = int(z'FFFFFF')
        logical :: hidden = .false.
        character(len=:), allocatable :: background_image
        type(gradient_t) :: background_gradient
        ! its speaker notes, as blocks of the document
        integer, allocatable :: notes(:)
        ! how it comes on (p:transition's effect, "" for a cut) and in how
        ! many milliseconds
        character(len=16) :: transition = ""
        integer :: transition_ms = 0
        ! the transition's direction or kind (l, r, u, d, lu, horz, vert,
        ! in, out, ...), whether it goes through black, and after how many
        ! ms the show goes on by itself (-1 on a click only)
        character(len=16) :: transition_dir = ""
        logical :: through_black = .false.
        integer :: advance_ms = -1
        ! its animation effects
        type(effect_t), allocatable :: effects(:)
    end type slide_t

    ! spreadsheets: cell kinds, horizontal alignments of cells
    integer, parameter, public :: CELL_EMPTY = 0, CELL_NUMBER = 1, CELL_STRING = 2, CELL_BOOL = 3, CELL_ERROR = 4
    integer, parameter, public :: HALIGN_GENERAL = 0, HALIGN_LEFT = 1, HALIGN_CENTER = 2, HALIGN_RIGHT = 3, &
        HALIGN_FILL = 4, HALIGN_JUSTIFY = 5

    type, public :: cell_style_t
        !! A spreadsheet cell's format: font, fill, borders (top, left, bottom,
        !! right), alignment, wrapping, indent and number format code.
        type(rprops_t) :: font
        integer :: fill = -1
        type(border_t) :: edge(4)
        integer :: h_align = HALIGN_GENERAL, v_align = CELL_BOTTOM_ALIGN
        logical :: wrap = .false.
        integer :: indent = 0, rotation = 0
        character(len=64) :: num_fmt = "General"
    end type cell_style_t

    type, public :: sheet_cell_t
        !! A cell: row and column (1-based), its kind, value, the text it
        !! shows (formatted), its style and the formula it holds.
        integer :: row = 0, col = 0, kind = CELL_EMPTY, style = 0
        real(8) :: value = 0
        character(len=:), allocatable :: text, formula
    end type sheet_cell_t

    ! the kinds of conditional formats: a colour scale, a formula that is
    ! true, a comparison of the cell's value, a data bar
    integer, parameter, public :: COND_SCALE = 1, COND_EXPRESSION = 2, COND_CELL_IS = 3, COND_BAR = 4

    type, public :: cond_format_t
        !! A conditional format of ranges (first row, first column, last row,
        !! last column, from 1). A colour scale has 2 or 3 points, each a kind
        !! (min, max, num, percent, percentile), a value and a colour
        !! (0xRRGGBB). An expression or comparison (operator between,
        !! greaterThan, equal ...) has its formulas as written for the first
        !! range's top left cell, and the look it gives: fill, font colour,
        !! bold and italic (-1 unchanged).
        integer :: kind = 0, priority = 0
        logical :: stop = .false.
        integer, allocatable :: ranges(:, :)
        integer :: n_points = 0
        character(len=12) :: point_kind(3) = ""
        real(8) :: point_value(3) = 0
        integer :: point_colour(3) = -1
        character(len=:), allocatable :: formula, formula2
        character(len=24) :: operator = ""
        integer :: fill = -1, colour = -1, bold = -1, italic = -1
    end type cond_format_t

    type, public :: cell_look_t
        !! What conditional formats make of a cell: its fill, font colour,
        !! bold and italic (-1 as its style says).
        integer :: row = 0, col = 0
        integer :: fill = -1, colour = -1, bold = -1, italic = -1
    end type cell_look_t

    type, public :: sheet_t
        !! A worksheet: its cells in reading order, column widths and row
        !! heights in points (0: the default), merged ranges (first row,
        !! first column, last row, last column), and its page setup.
        character(len=:), allocatable :: name
        type(sheet_cell_t), allocatable :: cells(:)
        integer :: n_cells = 0
        real, allocatable :: col_width(:), row_height(:)
        logical, allocatable :: col_hidden(:), row_hidden(:)
        real :: default_width = 48.0, default_height = 15.0
        integer, allocatable :: merges(:, :)
        logical :: landscape = .false., gridlines = .false., hidden = .false.
        integer :: scale = 100, fit_width = 0, fit_height = 0
        ! page size and margins (left, right, top, bottom, header, footer) in points
        real :: page_w = 595.3, page_h = 841.9
        real :: margins(6) = [50.4, 50.4, 54.0, 54.0, 21.6, 21.6]
        ! the print area: first row, first column, last row, last column (0: the used range)
        integer :: area(4) = 0
        logical :: center_h = .false., center_v = .false.
        ! the page header and footer in Excel's codes (&L, &C, &R sections;
        ! &P page, &N pages, &A sheet, &D date, &T time, &F file, && an &)
        character(len=:), allocatable :: header, footer
        ! pages numbered across, then down (Excel's overThenDown)
        logical :: across = .false.
        ! drawings on the sheet (indices of the document's shapes), their
        ! frames in EMU from the top left of cell A1
        integer, allocatable :: shapes(:)
        ! rows and columns frozen at the top and left when the sheet scrolls
        integer :: freeze_rows = 0, freeze_cols = 0
        ! the range with filter buttons on its first row: first row, first
        ! column, last row, last column (0: none)
        integer :: filter(4) = 0
        ! conditional formats, in priority order, and the looks they give
        ! cells now (worked out by the application from the cells' values)
        type(cond_format_t), allocatable :: conds(:)
        type(cell_look_t), allocatable :: looks(:)
    end type sheet_t

    type, public :: document_t
        type(run_t), allocatable :: runs(:)
        type(para_t), allocatable :: paras(:)
        type(table_t), allocatable :: tables(:)
        type(block_t), allocatable :: blocks(:)
        integer :: n_runs = 0, n_paras = 0, n_tables = 0, n_blocks = 0
        integer, allocatable :: body(:)
        type(section_t), allocatable :: sections(:)
        type(rprops_t) :: default_rp
        type(pprops_t) :: default_pp
        ! the theme's fonts, major (headings) and minor (body)
        character(len=64) :: major_font = "", minor_font = ""
        ! the theme's East Asian fonts, major (1) and minor (2): a:ea, then
        ! those of the scripts Hans, Hant, Jpan and Hang
        character(len=64) :: theme_ea(2, 5) = ""
        ! the theme's complex-script fonts (a:cs), major and minor
        character(len=64) :: theme_cs(2) = ""
        ! the East Asian language of theme fonts
        character(len=16) :: lang_ea = ""
        ! theme colours dk1, lt1, dk2, lt2, accent1..6, hlink, folHlink (0xRRGGBB)
        integer :: theme_colors(12) = [0, int(z'FFFFFF'), int(z'44546A'), int(z'E7E6E6'), &
            int(z'4472C4'), int(z'ED7D31'), int(z'A5A5A5'), int(z'FFC000'), int(z'5B9BD5'), &
            int(z'70AD47'), int(z'0563C1'), int(z'954F72')]
        ! The font table: names with their alternative name and family class
        ! ("roman", "swiss", "modern", "script", "decorative", "auto"),
        ! with a Unicode and code page signature, with a PANOSE number not 0
        character(len=64), allocatable :: font_names(:), font_alts(:), font_classes(:)
        logical, allocatable :: font_sigs(:), font_panose(:)
        type(note_t), allocatable :: notes(:)
        integer :: n_notes = 0
        ! how footnotes and endnotes are numbered, by Word's names (decimal,
        ! lowerRoman, upperRoman, lowerLetter, upperLetter)
        character(len=16) :: footnote_format = "decimal", endnote_format = "lowerRoman"
        type(comment_t), allocatable :: comments(:)
        integer :: n_comments = 0
        ! equations of all RUN_MATH runs
        type(math_arena_t) :: math
        ! Word's compatibility mode (15 for Word 2013 and later); before 15
        ! a table's left edge sits a cell margin left of its indent.
        integer :: compat = 12
        integer :: default_tab = 720        ! twips between default tab stops
        logical :: even_odd = .false.       ! different headers on even pages
        ! automatic hyphenation: on, the hyphenation zone in twips (the space
        ! a line may leave free before a word is hyphenated), capitals
        ! excluded, and the most hyphens in a row (0 any number)
        logical :: auto_hyphens = .false., no_caps_hyphens = .false.
        integer :: hyphen_zone = 360, hyphen_limit = 0
        ! HTML's automatic paragraph spacing switched off
        logical :: no_html_spacing = .false.
        ! a presentation: its slides, their shapes and the slide size (EMU)
        type(slide_t), allocatable :: slides(:)
        ! a slide show that starts again after its last slide
        logical :: show_loop = .false.
        type(shape_t), allocatable :: shapes(:)
        integer :: n_shapes = 0
        integer(int64) :: slide_w = 12192000, slide_h = 6858000
        ! a workbook: its sheets and the cell styles they refer to
        type(sheet_t), allocatable :: sheets(:)
        type(cell_style_t), allocatable :: cell_styles(:)
        ! charts of slides, sheets and pages, drawn by shapes of SHAPE_CHART
        type(chart_t), allocatable :: charts(:)
        ! the space between paragraphs is the larger of the space after and
        ! the space before (Word, LibreOffice's ParaSpaceMax), else their sum
        ! (LibreOffice's own documents)
        logical :: para_space_max = .true.
    contains
        procedure :: image => document_image
    end type document_t

    public :: doc_add_run, doc_add_para, doc_add_table, doc_add_block, doc_add_note, doc_add_section, doc_add_shape
    public :: sheet_add_cell, doc_comment_range

contains

    integer function doc_add_run(d, kind, text, rp) result(k)
        !! A new run of `kind` with its text and properties; its index.
        class(document_t), intent(inout) :: d
        integer, intent(in) :: kind
        character(*), intent(in) :: text
        type(rprops_t), intent(in) :: rp
        type(run_t), allocatable :: grown(:)
        if (.not. allocated(d%runs)) allocate (d%runs(256))
        if (d%n_runs == size(d%runs)) then
            allocate (grown(max(16, 2 * d%n_runs)))
            grown(1:d%n_runs) = d%runs(1:d%n_runs)
            call move_alloc(grown, d%runs)
        end if
        d%n_runs = d%n_runs + 1
        k = d%n_runs
        d%runs(k) = run_t(kind=kind, rp=rp)
        d%runs(k)%text = text
        d%runs(k)%link = ""
        d%runs(k)%image = ""
    end function doc_add_run

    integer function doc_add_para(d, pp, mark) result(k)
        !! A new paragraph with its properties and those of its mark, its runs
        !! the ones added after it; its index.
        class(document_t), intent(inout) :: d
        type(pprops_t), intent(in) :: pp
        type(rprops_t), intent(in) :: mark
        type(para_t), allocatable :: grown(:)
        if (.not. allocated(d%paras)) allocate (d%paras(64))
        if (d%n_paras == size(d%paras)) then
            allocate (grown(max(16, 2 * d%n_paras)))
            grown(1:d%n_paras) = d%paras(1:d%n_paras)
            call move_alloc(grown, d%paras)
        end if
        d%n_paras = d%n_paras + 1
        k = d%n_paras
        d%paras(k) = para_t(pp=pp, mark=mark, first_run=d%n_runs + 1)
        d%paras(k)%label = ""
    end function doc_add_para

    integer function doc_add_table(d) result(k)
        !! A new empty table; its index.
        class(document_t), intent(inout) :: d
        type(table_t), allocatable :: grown(:)
        if (.not. allocated(d%tables)) allocate (d%tables(8))
        if (d%n_tables == size(d%tables)) then
            allocate (grown(max(16, 2 * d%n_tables)))
            grown(1:d%n_tables) = d%tables(1:d%n_tables)
            call move_alloc(grown, d%tables)
        end if
        d%n_tables = d%n_tables + 1
        k = d%n_tables
        d%tables(k) = table_t()
        allocate (d%tables(k)%grid(0), d%tables(k)%rows(0))
    end function doc_add_table

    subroutine doc_add_block(d, kind, index, list)
        !! Block `kind` (BLOCK_PARA, BLOCK_TABLE) of paragraph or table `index`
        !! appended to `list` (the body, a cell's, a note's or a header's).
        class(document_t), intent(inout) :: d
        integer, intent(in) :: kind, index
        integer, allocatable, intent(inout) :: list(:)
        type(block_t), allocatable :: grown(:)
        if (.not. allocated(d%blocks)) allocate (d%blocks(64))
        if (d%n_blocks == size(d%blocks)) then
            allocate (grown(max(16, 2 * d%n_blocks)))
            grown(1:d%n_blocks) = d%blocks(1:d%n_blocks)
            call move_alloc(grown, d%blocks)
        end if
        d%n_blocks = d%n_blocks + 1
        d%blocks(d%n_blocks) = block_t(kind=kind, index=index)
        if (.not. allocated(list)) allocate (list(0))
        list = [list, d%n_blocks]
    end subroutine doc_add_block

    integer function doc_add_note(d, endnote) result(k)
        !! A new footnote (or endnote) numbered after the others of its kind;
        !! its index. Its blocks are added to its `blocks`.
        class(document_t), intent(inout) :: d
        logical, intent(in) :: endnote
        type(note_t), allocatable :: grown(:)
        integer :: j, number
        if (.not. allocated(d%notes)) allocate (d%notes(8))
        if (d%n_notes == size(d%notes)) then
            allocate (grown(max(16, 2 * d%n_notes)))
            grown(1:d%n_notes) = d%notes(1:d%n_notes)
            call move_alloc(grown, d%notes)
        end if
        number = 1
        do j = 1, d%n_notes
            if (d%notes(j)%endnote .eqv. endnote) number = number + 1
        end do
        d%n_notes = d%n_notes + 1
        k = d%n_notes
        d%notes(k) = note_t(id=k, number=number, endnote=endnote)
        allocate (d%notes(k)%blocks(0))
    end function doc_add_note

    integer function doc_add_shape(d, sh) result(k)
        !! Shape sh added to the document's shapes; its index.
        class(document_t), intent(inout) :: d
        type(shape_t), intent(in) :: sh
        type(shape_t), allocatable :: grown(:)
        if (.not. allocated(d%shapes)) allocate (d%shapes(16))
        if (d%n_shapes == size(d%shapes)) then
            allocate (grown(max(16, 2 * d%n_shapes)))
            grown(1:d%n_shapes) = d%shapes(1:d%n_shapes)
            call move_alloc(grown, d%shapes)
        end if
        d%n_shapes = d%n_shapes + 1
        k = d%n_shapes
        d%shapes(k) = sh
        if (.not. allocated(d%shapes(k)%blocks)) allocate (d%shapes(k)%blocks(0))
        if (.not. allocated(d%shapes(k)%children)) allocate (d%shapes(k)%children(0))
        if (.not. allocated(d%shapes(k)%image)) d%shapes(k)%image = ""
    end function doc_add_shape

    subroutine sheet_add_cell(s, c)
        !! Cell c appended to sheet s.
        type(sheet_t), intent(inout) :: s
        type(sheet_cell_t), intent(in) :: c
        type(sheet_cell_t), allocatable :: grown(:)
        if (.not. allocated(s%cells)) allocate (s%cells(64))
        if (s%n_cells == size(s%cells)) then
            allocate (grown(max(16, 2 * s%n_cells)))
            grown(1:s%n_cells) = s%cells(1:s%n_cells)
            call move_alloc(grown, s%cells)
        end if
        s%n_cells = s%n_cells + 1
        s%cells(s%n_cells) = c
        if (.not. allocated(s%cells(s%n_cells)%text)) s%cells(s%n_cells)%text = ""
        if (.not. allocated(s%cells(s%n_cells)%formula)) s%cells(s%n_cells)%formula = ""
    end subroutine sheet_add_cell

    integer function doc_add_section(d, s) result(k)
        !! Section s appended; its index.
        class(document_t), intent(inout) :: d
        type(section_t), intent(in) :: s
        if (.not. allocated(d%sections)) allocate (d%sections(0))
        d%sections = [d%sections, s]
        k = size(d%sections)
    end function doc_add_section

    subroutine doc_comment_range(d, c, first, last)
        !! The runs comment c's range holds, first to last; last < first for
        !! a comment on no text, which stands before run first.
        class(document_t), intent(in) :: d
        integer, intent(in) :: c
        integer, intent(out) :: first, last
        integer :: j
        first = d%comments(c)%run
        last = d%comments(c)%last
        if (first > 0 .and. last >= first) return
        last = first - 1
        ! a model that marks only the comment's runs
        do j = 1, d%n_runs
            if (d%runs(j)%comment /= c) cycle
            if (last < first) first = j
            last = j
        end do
    end subroutine doc_comment_range

    subroutine document_image(self, name, data, st)
        !! The bytes of picture `name`; a reader's document gives them from
        !! its package, a document built in memory has none.
        class(document_t), intent(in) :: self
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: data
        type(status_t), intent(out) :: st
        data = ""
        st = status_fail(STD_ERR_IO, "no picture " // name)
    end subroutine document_image

end module fortdoc_model

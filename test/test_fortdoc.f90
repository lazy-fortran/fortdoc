program test_fortdoc
    !! The model's property merging and an empty document.
    use fortstd, only: status_t
    use fortdoc
    use fortmath_tex, only: latex_math_parse
    use fortmath_list, only: math_field_t, FIELD_TEXT, MV_ITALIC
    implicit none
    type(rprops_t) :: base, over, r
    type(pprops_t) :: pb, po, p
    type(document_t) :: d
    character(len=:), allocatable :: data
    type(status_t) :: st
    integer :: failures = 0
    base%bold = 1
    base%size = 22
    over%size = 28
    r = merge_r(base, over)
    call check(r%bold == 1 .and. r%size == 28, "a set property overrides, an unset one keeps the base")
    base%font_ea = "SimSun"
    base%font_cs_theme = "minorBidi"
    r = merge_r(base, over)
    call check(r%font_ea == "SimSun" .and. r%font_cs_theme == "minorBidi", "script fonts unset keep the base's")
    base%shadow = 0
    base%shadow_dx = 200
    over%shadow_dy = 300
    r = merge_r(base, over)
    call check(r%shadow == 0 .and. r%shadow_dx == 200 .and. r%shadow_dy == 0, &
        "a text shadow taken whole from the base when the run sets none")
    over%shadow = int(z'FF0000')
    r = merge_r(base, over)
    call check(r%shadow == int(z'FF0000') .and. r%shadow_dx == 0 .and. r%shadow_dy == 300, &
        "a run's own text shadow replaces the base's whole")
    pb%n_tabs = 1
    pb%tab_pos(1) = 720
    pb%tab_kind(1) = TAB_LEFT
    po%n_tabs = 1
    po%tab_pos(1) = 1440
    po%tab_kind(1) = TAB_RIGHT
    p = merge_p(pb, po)
    call check(p%n_tabs == 2 .and. p%tab_pos(1) == 720 .and. p%tab_pos(2) == 1440, "tab stops of both, sorted")
    call d%image("media/a.png", data, st)
    call check(.not. st%ok() .and. len(data) == 0, "a document in memory has no pictures")
    call check(d%n_paras == 0 .and. d%compat == 12, "an empty document")
    call check_build()
    call check_motion_points()
    call check_shift_formula()
    call check_colors()
    call check_empty_arrays()
    call check_text_and_places()
    call check_diff()
    call check_next_cell()
    call check_equations()
    call check(symbol_unicode('a' // achar(239) // achar(130) // achar(176) // 'p') == &
        achar(206) // achar(177) // achar(194) // achar(176) // achar(207) // achar(128), &
        "Symbol's alpha, its private-use degree sign and pi in Unicode")
    if (failures > 0) error stop 1
    print '(a)', "fortdoc: all checks passed"
contains

    subroutine check_empty_arrays()
        !! Builders add to arrays allocated empty.
        type(document_t) :: e
        type(sheet_t) :: s
        integer :: k
        allocate (e%shapes(0), s%cells(0))
        k = doc_add_shape(e, shape_t())
        call sheet_add_cell(s, sheet_cell_t(row=1, col=1))
        call check(k == 1 .and. e%n_shapes == 1 .and. s%n_cells == 1, "adding to empty arrays")
    end subroutine check_empty_arrays

    subroutine check_colors()
        !! Series take the theme's accents in turn; the seventh the first at
        !! 60 % luminance, the thirteenth at 80 % plus 20 %.
        type(chart_t) :: c
        call check(series_color(c, 1) == int(z'4472C4') .and. series_color(c, 6) == int(z'70AD47'), &
            "series take the accents in turn")
        call check(series_color(c, 7) == int(z'294476'), "the seventh series darker")
        call check(series_color(c, 13) == int(z'698ED0'), "the thirteenth lighter")
    end subroutine check_colors
    subroutine check_build()
        !! A paragraph of two runs, a table and two footnotes built in memory.
        type(document_t) :: b
        integer :: p, r, t, n1, n2
        p = doc_add_para(b, pprops_t(), rprops_t())
        r = doc_add_run(b, RUN_TEXT, "Hello ", rprops_t())
        r = doc_add_run(b, RUN_TEXT, "world", rprops_t(bold=1))
        b%paras(p)%n_runs = b%n_runs - b%paras(p)%first_run + 1
        call doc_add_block(b, BLOCK_PARA, p, b%body)
        t = doc_add_table(b)
        call doc_add_block(b, BLOCK_TABLE, t, b%body)
        n1 = doc_add_note(b, .false.)
        n2 = doc_add_note(b, .false.)
        call check(size(b%body) == 2 .and. b%blocks(b%body(1))%kind == BLOCK_PARA .and. &
            b%blocks(b%body(2))%index == t, "two blocks in the body")
        call check(b%paras(p)%n_runs == 2 .and. b%runs(b%paras(p)%first_run + 1)%rp%bold == 1, &
            "a paragraph of two runs")
        call check(b%notes(n2)%number == 2, "footnotes numbered in turn")
        n1 = doc_add_shape(b, shape_t(kind=SHAPE_ELLIPSE, cx=914400_8, cy=457200_8))
        call check(b%n_shapes == 1 .and. b%shapes(n1)%kind == SHAPE_ELLIPSE .and. size(b%shapes(n1)%blocks) == 0, &
            "a shape without text")
        allocate (b%sheets(1))
        call sheet_add_cell(b%sheets(1), sheet_cell_t(row=2, col=3, kind=CELL_NUMBER, value=1.5d0, text="1.5"))
        call check(b%sheets(1)%n_cells == 1 .and. b%sheets(1)%cells(1)%col == 3 .and. &
            b%sheets(1)%cells(1)%formula == "", "a sheet's cell")
    end subroutine check_build

    subroutine para(d, texts, bold)
        !! A body paragraph of runs with these texts, the second one bold.
        type(document_t), intent(inout) :: d
        character(*), intent(in) :: texts(:)
        logical, intent(in) :: bold
        integer :: p, r, k
        p = doc_add_para(d, pprops_t(), rprops_t())
        do k = 1, size(texts)
            if (k == 2 .and. bold) then
                r = doc_add_run(d, RUN_TEXT, trim(texts(k)), rprops_t(bold=1))
            else
                r = doc_add_run(d, RUN_TEXT, trim(texts(k)), rprops_t())
            end if
        end do
        d%paras(p)%n_runs = d%n_runs - d%paras(p)%first_run + 1
        call doc_add_block(d, BLOCK_PARA, p, d%body)
    end subroutine para

    subroutine aside_para(d, text)
        !! A paragraph with this text as the text of comment 1.
        type(document_t), intent(inout) :: d
        character(*), intent(in) :: text
        integer :: p, r
        if (.not. allocated(d%comments)) then
            allocate (d%comments(1))
            d%n_comments = 1
            allocate (d%comments(1)%blocks(0))
        end if
        p = doc_add_para(d, pprops_t(), rprops_t())
        r = doc_add_run(d, RUN_TEXT, text, rprops_t())
        d%paras(p)%n_runs = 1
        call doc_add_block(d, BLOCK_PARA, p, d%comments(1)%blocks)
    end subroutine aside_para

    subroutine check_text_and_places()
        !! Paragraph texts, and places as byte indexes and back.
        type(document_t) :: d, e
        type(edit_place_t) :: at
        call para(d, [character(5) :: "ab", "cd"], .false.)
        call check(doc_para_text(d, 1) == "abcd", "a paragraph's text")
        call check(all(doc_body_paras(d) == [1]), "the body's paragraphs")
        at = doc_place_at(d, 1, 2)
        call check(at%run == 1 .and. at%offset == 2, "a place at a run's end stays in that run")
        at = doc_place_at(d, 1, 3)
        call check(at%run == 2 .and. at%offset == 1 .and. doc_place_index(d, at) == 3, "a place and its index")
        ! a picture and deleted text before: indexes of the paragraph's text
        call para(e, [character(5) :: "pic", "gone", "xy"], .false.)
        e%runs(1)%kind = RUN_IMAGE
        e%runs(2)%change = CHANGE_DELETE
        call check(doc_para_text(e, 1) == "xy", "a picture and deleted text are not in the text")
        at = doc_place_at(e, 1, 1)
        call check(at%run == 3 .and. at%offset == 1 .and. doc_place_index(e, at) == 1, &
            "places index the paragraph's text past a picture and deleted text")
    end subroutine check_text_and_places

    subroutine check_diff()
        !! Documents compare by text and formatting, not by their runs.
        type(document_t) :: a, b, c, e, f, g, h, k, m1, m2, t1, t2, u1, u2, v1, v2, o1, o2, s1, s2, n1, n2, c1, c2
        integer :: r
        call para(a, [character(5) :: "ab", "cd"], .false.)
        call para(b, [character(5) :: "a", "bcd"], .false.)
        call para(c, [character(5) :: "ab", "cd"], .true.)
        call para(e, [character(5) :: "ab", "cd"], .false.)
        call check(doc_diff(a, b) == "", "other run boundaries compare equal")
        call check(index(doc_diff(a, c), "formatting") > 0, "bold text differs")
        c = a
        c%runs(1)%rp%shade = int(z'FFFF00')
        b = a
        b%runs(1)%rp%highlight = int(z'FFFF00')
        call check(doc_diff(b, c) == "", "a highlight and a shading of one colour compare equal")
        a%paras(1)%pp%ind_left = 720
        e%paras(1)%pp%ind_left = 721
        call check(doc_diff(a, e) == "", "an indent a twip off compares equal")
        e%paras(1)%pp%ind_left = 360
        call check(index(doc_diff(a, e), "indents") > 0, "another indent differs")
        c = a
        c%default_rp%size = 24
        b = a
        b%default_rp%size = 24
        b%runs(1)%rp%size = 24
        call check(doc_diff(b, c) == "", "a size set as the default's compares equal to the default")
        b%runs(1)%rp%size = 20
        call check(index(doc_diff(b, c), "formatting") > 0, "another size differs")
        b = a
        b%runs(1)%rp%font_ea = "SimSun"
        call check(doc_diff(a, b) == "", "an East Asian font of Latin text compares equal")
        c = b
        c%runs(1)%text = char(228) // char(184) // char(173)
        b%runs(1)%text = c%runs(1)%text
        b%runs(1)%rp%font_ea = "MS Mincho"
        call check(index(doc_diff(b, c), "formatting") > 0, "the East Asian font of a CJK character differs")
        b = a
        b%runs(1)%link = "https://example.org"
        call check(index(doc_diff(a, b), "formatting") > 0, "a hyperlink differs")
        b = a
        b%paras(1)%pp%n_tabs = 1
        b%paras(1)%pp%tab_pos(1) = 2880
        b%paras(1)%pp%tab_kind(1) = TAB_RIGHT
        call check(index(doc_diff(a, b), "tab stops") > 0, "a tab stop differs")
        b = a
        b%runs(1)%rp%lang = "de-AT"
        call check(index(doc_diff(a, b), "formatting") > 0, "a language differs")
        call para(f, [character(5) :: "ab"], .false.)
        r = doc_add_run(f, RUN_PAGE_BREAK, "", rprops_t())
        f%paras(1)%n_runs = f%paras(1)%n_runs + 1
        call para(f, [character(5) :: "x"], .false.)
        call para(g, [character(5) :: "ab"], .false.)
        call para(g, [character(5) :: "x"], .false.)
        g%paras(2)%pp%page_break_before = 1
        call check(doc_diff(f, g) == "", "a page break ending a paragraph is one before the next")
        g%paras(2)%pp%page_break_before = 0
        call check(index(doc_diff(f, g), "break before") > 0, "a missing page break differs")
        call para(h, [character(5) :: "ab"], .false.)
        r = doc_add_run(h, RUN_TEXT, "gone", rprops_t())
        h%runs(r)%change = CHANGE_DELETE
        h%paras(1)%n_runs = h%paras(1)%n_runs + 1
        call para(h, [character(5) :: "x"], .false.)
        call para(k, [character(5) :: "ab"], .false.)
        call para(k, [character(5) :: "x"], .false.)
        call check(index(doc_diff(h, k), "tracked changes") == 1, &
            "deleted text ending a paragraph is no page break, only a change")
        ! Word's column break inside a paragraph: OpenDocument's two paragraphs
        call para(m1, [character(5) :: "ab"], .false.)
        r = doc_add_run(m1, RUN_COLUMN_BREAK, "", rprops_t())
        r = doc_add_run(m1, RUN_TEXT, "cd", rprops_t())
        m1%paras(1)%n_runs = 3
        call para(m2, [character(5) :: "ab"], .false.)
        call para(m2, [character(5) :: "cd"], .false.)
        m2%paras(2)%pp%column_break_before = 1
        call check(doc_diff(m1, m2) == "", "a column break inside a paragraph is one before its second part")
        call para(t1, [character(5) :: "a" // achar(10) // "b"], .false.)
        call para(t2, [character(5) :: "a"], .false.)
        r = doc_add_run(t2, RUN_BREAK, "", rprops_t())
        r = doc_add_run(t2, RUN_TEXT, "b", rprops_t())
        t2%paras(1)%n_runs = 3
        call check(doc_diff(t1, t2) == "", "a line feed in text is a line break")
        call para(v1, [character(5) :: "a", "b"], .false.)
        v1%runs(2)%rp%vanish = 1
        call para(v2, [character(5) :: "a"], .false.)
        call check(doc_diff(v1, v2) == "", "hidden text does not count")
        ! a list paragraph that starts with a page break shows its label after it
        call para(u1, [character(5) :: "x"], .false.)
        call para(u1, [character(5) :: "item"], .false.)
        u1%paras(2)%label = "5."
        u2 = u1
        u2%runs(2)%kind = RUN_PAGE_BREAK
        r = doc_add_run(u2, RUN_TEXT, "item", rprops_t())
        u2%paras(2)%n_runs = 2
        u1%paras(2)%pp%page_break_before = 1
        call check(doc_diff(u1, u2) == "", "a label after a page break that starts its paragraph")
        call para(e, [character(5) :: "x"], .false.)
        call check(index(doc_diff(a, e), "blocks") > 0, "another paragraph differs")
        ! a first-page header counts only where the first page shows it
        call para(h, [character(5) :: "x"], .false.)
        allocate (h%sections(1))
        k = h
        r = doc_add_para(h, pprops_t(), rprops_t())
        h%paras(r)%n_runs = 1
        h%paras(r)%first_run = doc_add_run(h, RUN_TEXT, "head", rprops_t())
        h%sections(1)%first_header_blocks = [integer ::]
        call doc_add_block(h, BLOCK_PARA, r, h%sections(1)%first_header_blocks)
        call check(doc_diff(h, k) == "", "an unshown first-page header does not count")
        h%sections(1)%title_page = .true.
        call check(index(doc_diff(h, k), "first page") > 0, "a shown first-page header differs")
        k%sections(1)%title_page = .true.
        call check(index(doc_diff(h, k), "first header") > 0, "a first-page header's text differs")
        ! comment 2 inside comment 1, and comment 2 on no text: each run shows
        ! one comment, but the ranges differ
        call para(o1, [character(5) :: "a", "b", "c"], .false.)
        allocate (o1%comments(2))
        o1%n_comments = 2
        o1%comments(1) = comment_t(id=1, run=1, last=3)
        o1%comments(2) = comment_t(id=2, run=2, last=2)
        o1%runs(1:3)%comment = [1, 2, 1]
        o2 = o1
        o2%comments(2)%last = 1
        o2%runs(2)%comment = 1
        call check(index(doc_diff(o1, o2), "formatting") > 0, "overlapping comments' ranges differ")
        o2%comments(2)%last = 2
        call check(doc_diff(o1, o2) == "", "the comment a run shows does not count, its ranges do")
        ! spaces between East Asian characters are not drawn in the East
        ! Asian font, wherever the runs split
        call para(s1, [character(16) :: "x"], .false.)
        s1%runs(1)%text = char(227) // char(128) // char(144) // "  " // char(227) // char(128) // char(145)
        s1%runs(1)%rp%font_ea = "SimSun"
        call para(s2, [character(16) :: char(227) // char(128) // char(144), "-", &
            char(227) // char(128) // char(145)], .false.)
        s2%runs(2)%text = "  "
        s2%runs([1, 3])%rp%font_ea = "SimSun"
        call check(doc_diff(s1, s2) == "", "the East Asian font counts for East Asian characters only")
        ! a comment's own text, read amid its range or after the body
        call para(n1, [character(5) :: "a"], .false.)
        call aside_para(n1, "why")
        call para(n1, [character(5) :: "b"], .false.)
        n1%comments(1)%run = 1
        n1%comments(1)%last = 3
        call para(n2, [character(5) :: "a"], .false.)
        call para(n2, [character(5) :: "b"], .false.)
        call aside_para(n2, "why")
        n2%comments(1)%run = 1
        n2%comments(1)%last = 2
        call check(doc_diff(n1, n2) == "", "a comment's range holds no runs of comments: " // doc_diff(n1, n2))
        ! tracked changes count by what they insert or delete and by whom
        call para(c1, [character(5) :: "a", "b", "c"], .false.)
        c2 = c1
        c1%runs(2)%change = CHANGE_INSERT
        c1%runs(2)%author = "A"
        call check(index(doc_diff(c1, c2), "tracked changes") > 0, "an insertion differs from plain text")
        c2%runs(2)%change = CHANGE_INSERT
        c2%runs(2)%author = "B"
        call check(index(doc_diff(c1, c2), "tracked changes") > 0, "insertions by others differ")
        c2%runs(2)%author = "A"
        c1%runs(3)%change = CHANGE_DELETE
        c2%paras(1)%n_runs = 2
        call check(index(doc_diff(c1, c2), "tracked changes") > 0, "deleted text counts")
    end subroutine check_diff

    subroutine check_next_cell()
        !! Tab moves through a table's cells across rows.
        type(document_t) :: d, e, f
        integer :: t, p(4), k, b
        integer, allocatable :: list(:)
        t = doc_add_table(d)
        deallocate (d%tables(t)%rows)
        allocate (d%tables(t)%rows(2))
        do k = 1, 2
            allocate (d%tables(t)%rows(k)%cells(2))
        end do
        allocate (list(0))
        do k = 1, 4
            p(k) = doc_add_para(d, pprops_t(), rprops_t())
            list = [integer ::]
            call doc_add_block(d, BLOCK_PARA, p(k), list)
            d%tables(t)%rows((k + 1) / 2)%cells(2 - mod(k, 2))%blocks = list
        end do
        call doc_add_block(d, BLOCK_TABLE, t, d%body)
        b = doc_add_para(d, pprops_t(), rprops_t())
        call check(doc_next_cell(d, p(1), 1) == p(2) .and. doc_next_cell(d, p(2), 1) == p(3), &
            "the next cell, also in the next row")
        call check(doc_next_cell(d, p(3), -1) == p(2) .and. doc_next_cell(d, p(4), 1) == 0 .and. &
            doc_next_cell(d, b, 1) == 0, "the cell before, the table's end, and outside a table")
        e = d
        list = e%tables(t)%rows(2)%cells(2)%blocks
        k = doc_add_para(e, pprops_t(), rprops_t())
        call doc_add_block(e, BLOCK_PARA, k, list)
        e%tables(t)%rows(2)%cells(2)%blocks = list
        call check(doc_diff(d, e) == "", "an empty paragraph ending a cell does not count")
        ! a merge that continues nowhere, and a continued cell's content
        e = d
        e%tables(t)%rows(2)%cells(1)%vmerge = VMERGE_RESTART
        call check(doc_diff(d, e) == "", "a merge that continues nowhere is none")
        e%tables(t)%rows(1)%cells(1)%vmerge = VMERGE_RESTART
        e%tables(t)%rows(2)%cells(1)%vmerge = VMERGE_CONTINUE
        k = doc_add_run(e, RUN_TEXT, "hidden", rprops_t())
        e%paras(p(3))%first_run = k
        e%paras(p(3))%n_runs = 1
        f = e
        f%tables(t)%rows(2)%cells(1)%blocks = [integer ::]
        call check(doc_diff(e, f) == "", "a continued cell's content does not count")
    end subroutine check_next_cell

    subroutine check_equations()
        !! Equations compare by what they show.
        type(document_t) :: a, b, c, e, f
        call equation(a, "x^{2}")
        call equation(b, "x^{3}")
        call equation(c, "x^{2}")
        call check(doc_diff(a, c) == "", "the same equation compares equal")
        call check(index(doc_diff(a, b), "formatting") > 0, "another equation differs")
        call equation(e, "q")
        ! one italic identifier of two letters, as MathML's mi gives it
        e%math%noads(e%runs(1)%math)%nucleus = math_field_t(kind=FIELD_TEXT, text="ab", variant=MV_ITALIC)
        call equation(f, "ab")
        call check(doc_diff(e, f) == "", "italic letters as one identifier or one each compare equal: " // doc_diff(e, f))
    end subroutine check_equations

    subroutine equation(d, latex)
        type(document_t), intent(inout) :: d
        character(*), intent(in) :: latex
        integer :: p, r, head
        call latex_math_parse(latex, d%math, head)
        p = doc_add_para(d, pprops_t(), rprops_t())
        r = doc_add_run(d, RUN_MATH, "", rprops_t())
        d%runs(r)%math = head
        d%paras(p)%n_runs = 1
        call doc_add_block(d, BLOCK_PARA, p, d%body)
    end subroutine equation

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (ok) return
        failures = failures + 1
        print '(a)', "FAIL: " // what
    end subroutine check

    subroutine check_motion_points()
        !! A motion path: a move, a line, a relative line, a curve
        !! flattened into 16 lines, and a close back to the start.
        real, allocatable :: p(:, :)
        call motion_points("M 0 0 L 0.25 0 l 0 0.1 C 0.25 0.2 0.25 0.2 0.25 0.3 Z E", p)
        call check(size(p, 2) == 20, "a point for the move, each line, each piece of the curve and the close")
        if (size(p, 2) /= 20) return
        call check(all(abs(p(:, 3) - [0.25, 0.1]) < 1e-6), "a relative line from the point before")
        call check(all(abs(p(:, 19) - [0.25, 0.3]) < 1e-6), "the curve's end")
        call check(all(abs(p(:, 20)) < 1e-6), "closed back to the start")
    end subroutine check_motion_points

    subroutine check_shift_formula()
        !! Formulas after rows and columns are inserted and deleted.
        call check(shift_formula("SUM(A1:A10)+B5", "S", "S", .true., 3, 2) == "SUM(A1:A12)+B7", &
            "two rows inserted at 3: a range grows, a cell below moves")
        call check(shift_formula("$A$4*C2", "S", "S", .true., 3, 1) == "$A$5*C2", "fixed references move too")
        call check(shift_formula("B3+B4", "S", "S", .true., 3, -1) == "#REF!+B3", &
            "a deleted row's cell is #REF!, the one below moves up")
        call check(shift_formula("SUM(A1:A10)", "S", "S", .true., 3, -2) == "SUM(A1:A8)", &
            "a range loses its deleted rows")
        call check(shift_formula("SUM(B1:D1)*D2", "S", "S", .false., 2, 1) == "SUM(C1:E1)*E2", &
            "a column inserted before B")
        call check(shift_formula("Other!A5+A5", "S", "Other", .true., 1, 1) == "Other!A6+A5", &
            "only references to the changed sheet move")
        call check(shift_formula("'My data'!A5&""A5""", "S", "My data", .true., 1, 1) == "'My data'!A6&""A5""", &
            "a quoted sheet name; texts unchanged")
        call check(shift_formula("SUM(A:A)+ROUND(A3,1)+PI()", "S", "S", .true., 2, 1) == &
            "SUM(A:A)+ROUND(A4,1)+PI()", "whole columns, functions and numbers left alone")
        call check(shift_formula("SUM(2:4)", "S", "S", .true., 3, 1) == "SUM(2:5)", "whole rows")
        call check(offset_formula("A1+$B$2+B$3+$C4+Other!D5", 2, 1) == "B3+$B$2+C$3+$C6+Other!E7", &
            "a copy two rows down, one right: relative parts move, fixed ones stay")
        call check(offset_formula("A1*2", -1, 0) == "#REF!*2", "a copy off the sheet's top")
    end subroutine check_shift_formula

end program test_fortdoc

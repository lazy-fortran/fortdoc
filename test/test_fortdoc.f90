program test_fortdoc
    !! The model's property merging and an empty document.
    use fortstd, only: status_t
    use fortdoc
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
    call check_colors()
    call check_empty_arrays()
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

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (ok) return
        failures = failures + 1
        print '(a)', "FAIL: " // what
    end subroutine check
end program test_fortdoc

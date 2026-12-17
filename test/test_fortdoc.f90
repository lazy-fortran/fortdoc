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
    if (failures > 0) error stop 1
    print '(a)', "fortdoc: all checks passed"
contains
    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (ok) return
        failures = failures + 1
        print '(a)', "FAIL: " // what
    end subroutine check
end program test_fortdoc

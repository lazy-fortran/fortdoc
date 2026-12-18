module fortdoc_compare
    !! Two documents compared as a reader sees them: the body's blocks in
    !! order, each paragraph's text with the character formatting of each
    !! stretch of it (with the document's default formatting where the
    !! text sets none), its alignment, indents, spacing and list label, and
    !! tables cell by cell, without the empty paragraphs that end cells, and
    !! equations by what they show. Run
    !! boundaries, styles and the file's markup do
    !! not count, so a document written in another format and read again
    !! compares equal to the original when it looks the same.
    use fortstd, only: builder_t
    use fortdoc_props, only: rprops_t, pprops_t, UNSET, ALIGN_LEFT, merge_r
    use fortdoc_model, only: document_t, RUN_TEXT, RUN_PAGE_BREAK, RUN_MATH, CHANGE_DELETE, BLOCK_PARA, BLOCK_TABLE
    use fortmath_markup, only: noad_to_mathml
    implicit none
    private

    ! lengths converted between units (twips, centimetres, inches) may
    ! round differently by this many twips
    integer, parameter :: TWIPS_TOLERANCE = 1

    public :: doc_diff

contains

    function doc_diff(a, b) result(msg)
        !! "" when both documents read the same, else the first difference.
        class(document_t), intent(in) :: a, b
        character(len=:), allocatable :: msg
        integer :: na, nb
        na = 0
        nb = 0
        if (allocated(a%body)) na = size(a%body)
        if (allocated(b%body)) nb = size(b%body)
        msg = ""
        if (na /= nb) then
            msg = "body blocks " // itoa(na) // " /= " // itoa(nb)
            return
        end if
        if (na == 0) return
        msg = blocks_diff(a, b, a%body, b%body, "body")
    end function doc_diff

    recursive function blocks_diff(a, b, ba, bb, where) result(msg)
        class(document_t), intent(in) :: a, b
        integer, intent(in) :: ba(:), bb(:)
        character(*), intent(in) :: where
        character(len=:), allocatable :: msg
        integer :: k
        ! a page break that ends a paragraph and one before the next
        ! paragraph are the same break (LibreOffice writes Word's as the latter)
        logical :: after_a, after_b
        msg = ""
        after_a = .false.
        after_b = .false.
        if (size(ba) /= size(bb)) then
            msg = where // ": " // itoa(size(ba)) // " /= " // itoa(size(bb)) // " blocks"
            return
        end if
        do k = 1, size(ba)
            associate (x => a%blocks(ba(k)), y => b%blocks(bb(k)))
                if (x%kind /= y%kind) then
                    msg = where // " block " // itoa(k) // ": paragraph and table"
                else if (x%kind == BLOCK_PARA) then
                    msg = para_diff(a, b, x%index, y%index, where // " paragraph " // itoa(k))
                    if (len(msg) == 0 .and. (break_before(a, x%index) .or. after_a) .neqv. &
                        (break_before(b, y%index) .or. after_b)) msg = where // " paragraph " // itoa(k) // &
                        ": page break before"
                    after_a = ends_in_break(a, x%index)
                    after_b = ends_in_break(b, y%index)
                else if (x%kind == BLOCK_TABLE) then
                    msg = table_diff(a, b, x%index, y%index, where // " table " // itoa(k))
                    after_a = .false.
                    after_b = .false.
                end if
            end associate
            if (len(msg) > 0) return
        end do
    end function blocks_diff

    recursive function table_diff(a, b, ta, tb, where) result(msg)
        class(document_t), intent(in) :: a, b
        integer, intent(in) :: ta, tb
        character(*), intent(in) :: where
        character(len=:), allocatable :: msg
        integer :: r, c
        msg = ""
        associate (x => a%tables(ta), y => b%tables(tb))
            if (size(x%rows) /= size(y%rows)) then
                msg = where // ": " // itoa(size(x%rows)) // " /= " // itoa(size(y%rows)) // " rows"
                return
            end if
            do r = 1, size(x%rows)
                if (size(x%rows(r)%cells) /= size(y%rows(r)%cells)) then
                    msg = where // " row " // itoa(r) // ": cell counts differ"
                    return
                end if
                do c = 1, size(x%rows(r)%cells)
                    if (x%rows(r)%cells(c)%span /= y%rows(r)%cells(c)%span .or. &
                        x%rows(r)%cells(c)%vmerge /= y%rows(r)%cells(c)%vmerge) then
                        msg = where // " row " // itoa(r) // " cell " // itoa(c) // ": merging differs"
                        return
                    end if
                    msg = blocks_diff(a, b, content(a, x%rows(r)%cells(c)%blocks), &
                        content(b, y%rows(r)%cells(c)%blocks), where // " row " // itoa(r) // " cell " // itoa(c))
                    if (len(msg) > 0) return
                end do
            end do
        end associate
    end function table_diff

    function content(d, blocks) result(list)
        !! A cell's blocks without the empty paragraphs that end it: Word
        !! needs one after a table and in an empty cell, OpenDocument not.
        class(document_t), intent(in) :: d
        integer, allocatable, intent(in) :: blocks(:)
        integer, allocatable :: list(:)
        integer :: n
        allocate (list(0))
        if (.not. allocated(blocks)) return
        n = size(blocks)
        do while (n > 0)
            if (d%blocks(blocks(n))%kind /= BLOCK_PARA) exit
            if (d%paras(d%blocks(blocks(n))%index)%n_runs > 0) exit
            if (allocated(d%paras(d%blocks(blocks(n))%index)%label)) then
                if (len(d%paras(d%blocks(blocks(n))%index)%label) > 0) exit
            end if
            n = n - 1
        end do
        list = blocks(1:n)
    end function content

    function para_diff(a, b, pa, pb, where) result(msg)
        class(document_t), intent(in) :: a, b
        integer, intent(in) :: pa, pb
        character(*), intent(in) :: where
        character(len=:), allocatable :: msg, ta, tb
        msg = ""
        ta = styled_text(a, pa)
        tb = styled_text(b, pb)
        if (ta /= tb .or. len(ta) /= len(tb)) then
            msg = where // ": text or formatting [" // ta // "] /= [" // tb // "]"
            return
        end if
        associate (x => a%paras(pa)%pp, y => b%paras(pb)%pp)
            if (or_default(x%align, ALIGN_LEFT) /= or_default(y%align, ALIGN_LEFT)) then
                msg = where // ": alignment"
            else if (.not. near(x%ind_left, y%ind_left) .or. .not. near(x%ind_right, y%ind_right) &
                .or. .not. near(x%ind_first, y%ind_first)) then
                msg = where // ": indents"
            else if (.not. near(x%space_before, y%space_before) .or. .not. near(x%space_after, y%space_after)) then
                msg = where // ": spacing"
            else if (or_default(x%line, 240) /= or_default(y%line, 240) .or. &
                or_default(x%line_rule, 0) /= or_default(y%line_rule, 0)) then
                msg = where // ": line spacing"
            end if
        end associate
        if (len(msg) > 0) return
        if (label(a, pa) /= label(b, pb)) msg = where // ": list label [" // label(a, pa) // "] /= [" // &
            label(b, pb) // "]"
    end function para_diff

    function styled_text(d, p) result(s)
        !! The paragraph's text with a marker of the formatting before each
        !! stretch that is formatted alike.
        class(document_t), intent(in) :: d
        integer, intent(in) :: p
        character(len=:), allocatable :: s, mark, last
        type(builder_t) :: b
        integer :: j
        last = ""
        do j = d%paras(p)%first_run, d%paras(p)%first_run + d%paras(p)%n_runs - 1
            if (d%runs(j)%change == CHANGE_DELETE) cycle
            if (j > last_text(d, p)) exit
            ! as the reader sees it: with the document's defaults
            mark = "{" // format_mark(merge_r(d%default_rp, d%runs(j)%rp)) // "}"
            if (mark /= last) call b%add(mark)
            last = mark
            if (d%runs(j)%kind == RUN_TEXT) then
                if (allocated(d%runs(j)%text)) call b%add(d%runs(j)%text)
            else if (d%runs(j)%kind == RUN_MATH) then
                call b%add("<math " // equation(d, d%runs(j)%math) // ">")
            else
                call b%add("<" // itoa(d%runs(j)%kind) // ">")
            end if
        end do
        s = b%str()
    end function styled_text

    function equation(d, head) result(s)
        !! An equation as MathML without its rows, which only group: what
        !! it shows, however a format nests it.
        class(document_t), intent(in) :: d
        integer, intent(in) :: head
        character(len=:), allocatable :: s, m
        integer :: k
        m = noad_to_mathml(d%math, head)
        s = ""
        k = 1
        do while (k <= len(m))
            if (m(k:min(len(m), k + 5)) == "<mrow>") then
                k = k + 6
            else if (m(k:min(len(m), k + 6)) == "</mrow>") then
                k = k + 7
            else if (m(k:min(len(m), k + 6)) == "<mrow/>") then
                k = k + 7
            else
                s = s // m(k:k)
                k = k + 1
            end if
        end do
    end function equation

    integer function last_text(d, p) result(j)
        !! The paragraph's last run before the page breaks that end it.
        class(document_t), intent(in) :: d
        integer, intent(in) :: p
        j = d%paras(p)%first_run + d%paras(p)%n_runs - 1
        do while (j >= d%paras(p)%first_run)
            if (d%runs(j)%kind /= RUN_PAGE_BREAK .and. d%runs(j)%change /= CHANGE_DELETE) return
            j = j - 1
        end do
    end function last_text

    logical function ends_in_break(d, p)
        !! The paragraph ends in a page break (after it only deleted text).
        class(document_t), intent(in) :: d
        integer, intent(in) :: p
        integer :: j
        ends_in_break = .false.
        do j = last_text(d, p) + 1, d%paras(p)%first_run + d%paras(p)%n_runs - 1
            if (d%runs(j)%kind == RUN_PAGE_BREAK .and. d%runs(j)%change /= CHANGE_DELETE) ends_in_break = .true.
        end do
    end function ends_in_break

    logical function break_before(d, p)
        class(document_t), intent(in) :: d
        integer, intent(in) :: p
        break_before = d%paras(p)%pp%page_break_before /= UNSET .and. d%paras(p)%pp%page_break_before > 0
    end function break_before

    function format_mark(r) result(s)
        type(rprops_t), intent(in) :: r
        character(len=:), allocatable :: s
        s = flag(r%bold, "b") // flag(r%italic, "i") // flag(r%underline, "u") // flag(r%strike, "s") // &
            flag(r%caps, "C") // flag(r%small_caps, "c") // flag(r%vanish, "h") // &
            " " // itoa(or_default(r%size, 0)) // " " // trim(r%font) // " #" // &
            itoa(or_default(r%color, -1)) // " hl" // itoa(background(r)) // &
            " v" // itoa(or_default(r%valign, 0))
    end function format_mark

    integer function background(r) result(c)
        !! The colour behind the text: the highlight, else the shading
        !! (OpenDocument has one background for both).
        type(rprops_t), intent(in) :: r
        c = or_default(r%highlight, -1)
        if (c < 0) c = or_default(r%shade, -1)
    end function background

    function label(d, p) result(s)
        class(document_t), intent(in) :: d
        integer, intent(in) :: p
        character(len=:), allocatable :: s
        s = ""
        if (allocated(d%paras(p)%label)) s = d%paras(p)%label
    end function label

    function flag(v, c) result(s)
        integer, intent(in) :: v
        character(*), intent(in) :: c
        character(len=:), allocatable :: s
        s = ""
        if (v /= UNSET .and. v > 0) s = c
    end function flag

    integer function or_default(v, default) result(r)
        integer, intent(in) :: v, default
        r = v
        if (v == UNSET) r = default
    end function or_default

    logical function near(x, y)
        integer, intent(in) :: x, y
        near = abs(or_default(x, 0) - or_default(y, 0)) <= TWIPS_TOLERANCE
    end function near

    function itoa(i) result(s)
        integer, intent(in) :: i
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write (buf, '(i0)') i
        s = trim(buf)
    end function itoa

end module fortdoc_compare

module fortdoc_compare
    !! Two documents compared as a reader sees them: the body's blocks in
    !! order, each paragraph's text with the character formatting of each
    !! stretch of it (with the document's default formatting where the
    !! text sets none), its alignment, indents, spacing and list label, and
    !! tables cell by cell, without the empty paragraphs that end cells, and
    !! equations by what they show. Paragraphs count as split at their page
    !! and column breaks, as OpenDocument breaks only before paragraphs. Run
    !! boundaries, styles and the file's markup do
    !! not count, so a document written in another format and read again
    !! compares equal to the original when it looks the same.
    use fortstd, only: builder_t
    use fortdoc_props, only: rprops_t, pprops_t, border_t, tcprops_t, UNSET, ALIGN_LEFT, BORDER_NONE, merge_r
    use fortdoc_model, only: document_t, table_t, section_t, VMERGE_NONE, VMERGE_RESTART, VMERGE_CONTINUE, RUN_TEXT, &
        doc_comment_range, &
        RUN_TAB, RUN_BREAK, RUN_PAGE_BREAK, RUN_COLUMN_BREAK, RUN_MATH, CHANGE_DELETE, CHANGE_NONE, CHANGE_INSERT, BLOCK_PARA, BLOCK_TABLE
    use fortmath_markup, only: noad_to_mathml
    implicit none
    private

    ! lengths converted between units (twips, centimetres, inches) may
    ! round differently by this many twips
    integer, parameter :: TWIPS_TOLERANCE = 1

    ! breaks before a piece of a paragraph
    integer, parameter :: BREAK_NONE = 0, BREAK_PAGE = 1, BREAK_COLUMN = 2

    type :: piece_t
        !! A table, or a paragraph's runs lo..hi between its page and column
        !! breaks, with the break before it: OpenDocument breaks only before
        !! paragraphs, so a converter splits Word's paragraphs at them.
        integer :: kind = BLOCK_PARA, index = 0, lo = 0, hi = -1, brk = BREAK_NONE
        ! the paragraph's first piece, which shows its label
        logical :: first = .false.
    end type piece_t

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
        if (na == 0 .neqv. nb == 0) then
            msg = "body blocks " // itoa(na) // " /= " // itoa(nb)
            return
        end if
        if (na > 0) msg = blocks_diff(a, b, a%body, b%body, "body")
        if (len(msg) == 0) msg = changes_diff(a, b)
        if (len(msg) == 0) msg = notes_diff(a, b)
        if (len(msg) == 0) msg = comments_diff(a, b)
        if (len(msg) == 0) msg = sections_diff(a, b)
    end function doc_diff

    function changes_diff(a, b) result(msg)
        !! The tracked changes of the body, its notes and its comments in
        !! turn: what each inserts or deletes, and by whom.
        class(document_t), intent(in) :: a, b
        character(len=:), allocatable :: msg, ca, cb
        integer :: i
        msg = ""
        ca = changes(a)
        cb = changes(b)
        if (ca == cb .and. len(ca) == len(cb)) return
        i = 1
        do while (i <= min(len(ca), len(cb)))
            if (ca(i:i) /= cb(i:i)) exit
            i = i + 1
        end do
        msg = "tracked changes: [" // ca(max(1, i - 40):min(len(ca), i + 40)) // "] /= [" // &
            cb(max(1, i - 40):min(len(cb), i + 40)) // "]"
    end function changes_diff

    function changes(d) result(s)
        class(document_t), intent(in) :: d
        character(len=:), allocatable :: s
        type(builder_t) :: b
        character(len=:), allocatable :: last
        integer :: k
        last = ""
        if (allocated(d%body)) call changes_in(d, d%body, b, last)
        do k = 1, d%n_notes
            if (allocated(d%notes(k)%blocks)) call changes_in(d, d%notes(k)%blocks, b, last)
        end do
        do k = 1, d%n_comments
            if (allocated(d%comments(k)%blocks)) call changes_in(d, d%comments(k)%blocks, b, last)
        end do
        s = b%str()
    end function changes

    recursive subroutine changes_in(d, list, b, last)
        !! "{+author}" or "{-author}" before each changed stretch and its
        !! text, "{}" before unchanged text, a paragraph's mark as "/".
        class(document_t), intent(in) :: d
        integer, intent(in) :: list(:)
        type(builder_t), intent(inout) :: b
        character(len=:), allocatable, intent(inout) :: last
        character(len=:), allocatable :: mark
        integer :: k, r, c, x, j
        do k = 1, size(list)
            x = d%blocks(list(k))%index
            if (d%blocks(list(k))%kind == BLOCK_PARA) then
                do j = d%paras(x)%first_run, d%paras(x)%first_run + d%paras(x)%n_runs - 1
                    ! empty text changes nothing
                    if (d%runs(j)%kind == RUN_TEXT .and. len(plain_text(d, j)) == 0) cycle
                    mark = change_mark(d%runs(j)%change, d%runs(j)%author)
                    if (mark /= last) call b%add(mark)
                    last = mark
                    if (d%runs(j)%change /= CHANGE_NONE) call b%add(plain_text(d, j))
                end do
                mark = change_mark(d%paras(x)%mark_change, "")
                if (mark /= last) call b%add(mark)
                last = mark
                if (d%paras(x)%mark_change /= CHANGE_NONE) call b%add("/")
            else if (d%blocks(list(k))%kind == BLOCK_TABLE .and. allocated(d%tables(x)%rows)) then
                do r = 1, size(d%tables(x)%rows)
                    if (.not. allocated(d%tables(x)%rows(r)%cells)) cycle
                    do c = 1, size(d%tables(x)%rows(r)%cells)
                        if (allocated(d%tables(x)%rows(r)%cells(c)%blocks)) &
                            call changes_in(d, d%tables(x)%rows(r)%cells(c)%blocks, b, last)
                    end do
                end do
            end if
        end do
    end subroutine changes_in

    function change_mark(change, author) result(s)
        integer, intent(in) :: change
        character(*), intent(in) :: author
        character(len=:), allocatable :: s
        select case (change)
        case (CHANGE_INSERT)
            s = "{+" // trim(author) // "}"
        case (CHANGE_DELETE)
            s = "{-" // trim(author) // "}"
        case default
            s = "{}"
        end select
    end function change_mark

    recursive function notes_diff(a, b) result(msg)
        !! Footnotes and endnotes in turn: their kind and text.
        class(document_t), intent(in) :: a, b
        character(len=:), allocatable :: msg
        integer :: k
        msg = ""
        if (a%n_notes /= b%n_notes) then
            msg = "notes: " // itoa(a%n_notes) // " /= " // itoa(b%n_notes)
            return
        end if
        do k = 1, a%n_notes
            if (a%notes(k)%endnote .neqv. b%notes(k)%endnote) then
                msg = "note " // itoa(k) // ": footnote and endnote"
                return
            end if
            msg = list_diff(a, b, a%notes(k)%blocks, b%notes(k)%blocks, "note " // itoa(k))
            if (len(msg) > 0) return
        end do
    end function notes_diff

    recursive function comments_diff(a, b) result(msg)
        !! Comments in turn: their author and text.
        class(document_t), intent(in) :: a, b
        character(len=:), allocatable :: msg
        integer :: k
        msg = ""
        if (a%n_comments /= b%n_comments) then
            msg = "comments: " // itoa(a%n_comments) // " /= " // itoa(b%n_comments)
            return
        end if
        do k = 1, a%n_comments
            if (trim(a%comments(k)%author) /= trim(b%comments(k)%author)) then
                msg = "comment " // itoa(k) // ": author " // trim(a%comments(k)%author) // " /= " // &
                    trim(b%comments(k)%author)
                return
            end if
            msg = list_diff(a, b, a%comments(k)%blocks, b%comments(k)%blocks, "comment " // itoa(k))
            if (len(msg) > 0) return
        end do
    end function comments_diff

    recursive function sections_diff(a, b) result(msg)
        !! Sections in turn: page size, margins, columns, and their headers
        !! and footers (default, and first-page and even-page ones where
        !! they show).
        class(document_t), intent(in) :: a, b
        character(len=:), allocatable :: msg, at
        integer :: k, na, nb
        msg = ""
        na = 0
        nb = 0
        if (allocated(a%sections)) na = size(a%sections)
        if (allocated(b%sections)) nb = size(b%sections)
        if (na /= nb) then
            msg = "sections: " // itoa(na) // " /= " // itoa(nb)
            return
        end if
        do k = 1, na
            at = "section " // itoa(k)
            associate (x => a%sections(k), y => b%sections(k))
                if (.not. near(x%page_w, y%page_w) .or. .not. near(x%page_h, y%page_h)) then
                    msg = at // ": page size"
                else if (.not. near(x%top, y%top) .or. .not. near(x%bottom, y%bottom) .or. &
                    .not. near(x%left, y%left) .or. .not. near(x%right, y%right)) then
                    msg = at // ": margins"
                else if (x%columns /= y%columns) then
                    msg = at // ": columns"
                else if (x%title_page .neqv. y%title_page) then
                    msg = at // ": first page's own header"
                else if (a%even_odd .neqv. b%even_odd) then
                    msg = at // ": even pages' own headers"
                end if
                if (len(msg) > 0) return
                msg = list_diff(a, b, x%header_blocks, y%header_blocks, at // " header")
                if (len(msg) == 0) msg = list_diff(a, b, x%footer_blocks, y%footer_blocks, at // " footer")
                ! first-page and even-page ones only where they show
                if (x%title_page) then
                    if (len(msg) == 0) msg = list_diff(a, b, x%first_header_blocks, y%first_header_blocks, &
                        at // " first header")
                    if (len(msg) == 0) msg = list_diff(a, b, x%first_footer_blocks, y%first_footer_blocks, &
                        at // " first footer")
                end if
                if (a%even_odd) then
                    if (len(msg) == 0) msg = list_diff(a, b, x%even_header_blocks, y%even_header_blocks, &
                        at // " even header")
                    if (len(msg) == 0) msg = list_diff(a, b, x%even_footer_blocks, y%even_footer_blocks, &
                        at // " even footer")
                end if
            end associate
            if (len(msg) > 0) return
        end do
    end function sections_diff

    recursive function list_diff(a, b, la, lb, where) result(msg)
        !! Two block lists that may be missing (as empty).
        class(document_t), intent(in) :: a, b
        integer, allocatable, intent(in) :: la(:), lb(:)
        character(*), intent(in) :: where
        character(len=:), allocatable :: msg
        msg = blocks_diff(a, b, content(a, la), content(b, lb), where)
    end function list_diff

    recursive function blocks_diff(a, b, ba, bb, where) result(msg)
        class(document_t), intent(in) :: a, b
        integer, intent(in) :: ba(:), bb(:)
        character(*), intent(in) :: where
        character(len=:), allocatable :: msg, at
        type(piece_t), allocatable :: pa(:), pb(:)
        integer :: k
        msg = ""
        pa = pieces(a, ba)
        pb = pieces(b, bb)
        if (size(pa) /= size(pb)) then
            msg = where // ": " // itoa(size(pa)) // " /= " // itoa(size(pb)) // " blocks"
            return
        end if
        do k = 1, size(pa)
            if (pa(k)%kind /= pb(k)%kind) then
                msg = where // " block " // itoa(k) // ": paragraph and table"
            else if (pa(k)%kind == BLOCK_TABLE) then
                msg = table_diff(a, b, pa(k)%index, pb(k)%index, where // " table " // itoa(k))
            else
                at = where // " paragraph " // itoa(k)
                msg = para_diff(a, b, pa(k), pb(k), at)
                if (len(msg) == 0 .and. pa(k)%brk /= pb(k)%brk) msg = at // ": page or column break before"
            end if
            if (len(msg) > 0) return
        end do
    end function blocks_diff

    function pieces(d, list) result(out)
        !! The blocks as pieces: tables, and paragraphs split at their page
        !! and column breaks; a break with nothing after it in its paragraph
        !! goes before the next piece.
        class(document_t), intent(in) :: d
        integer, intent(in) :: list(:)
        type(piece_t), allocatable :: out(:)
        integer :: k, p, j, lo, pending, n_out, before
        allocate (out(2 * size(list) + 1))
        n_out = 0
        pending = BREAK_NONE
        do k = 1, size(list)
            if (d%blocks(list(k))%kind == BLOCK_TABLE) then
                call add(piece_t(kind=BLOCK_TABLE, index=d%blocks(list(k))%index))
                pending = BREAK_NONE
                cycle
            end if
            p = d%blocks(list(k))%index
            pending = max(pending, own_break(d, p))
            before = n_out
            lo = d%paras(p)%first_run
            do j = d%paras(p)%first_run, d%paras(p)%first_run + d%paras(p)%n_runs - 1
                if (d%runs(j)%change == CHANGE_DELETE) cycle
                if (d%runs(j)%kind /= RUN_PAGE_BREAK .and. d%runs(j)%kind /= RUN_COLUMN_BREAK) cycle
                if (has_text(d, lo, j - 1) .or. (lo == d%paras(p)%first_run .and. .not. starts_with_break(d, p))) then
                    call add(piece_t(index=p, lo=lo, hi=j - 1, brk=pending))
                    pending = BREAK_NONE
                end if
                pending = max(pending, merge(BREAK_PAGE, BREAK_COLUMN, d%runs(j)%kind == RUN_PAGE_BREAK))
                lo = j + 1
            end do
            j = d%paras(p)%first_run + d%paras(p)%n_runs - 1
            if (has_text(d, lo, j) .or. lo == d%paras(p)%first_run) then
                call add(piece_t(index=p, lo=lo, hi=j, brk=pending))
                pending = BREAK_NONE
            end if
            if (n_out > before) out(before + 1)%first = .true.
        end do
        out = out(1:n_out)
    contains
        subroutine add(x)
            type(piece_t), intent(in) :: x
            type(piece_t), allocatable :: grown(:)
            if (n_out == size(out)) then
                allocate (grown(2 * n_out))
                grown(1:n_out) = out(1:n_out)
                call move_alloc(grown, out)
            end if
            n_out = n_out + 1
            out(n_out) = x
        end subroutine add
    end function pieces

    logical function has_text(d, lo, hi)
        !! Runs lo..hi hold something other than deleted text.
        class(document_t), intent(in) :: d
        integer, intent(in) :: lo, hi
        integer :: j
        has_text = .false.
        do j = lo, hi
            if (d%runs(j)%change /= CHANGE_DELETE) has_text = .true.
        end do
    end function has_text

    logical function starts_with_break(d, p)
        class(document_t), intent(in) :: d
        integer, intent(in) :: p
        integer :: j
        starts_with_break = .false.
        do j = d%paras(p)%first_run, d%paras(p)%first_run + d%paras(p)%n_runs - 1
            if (d%runs(j)%change == CHANGE_DELETE) cycle
            starts_with_break = d%runs(j)%kind == RUN_PAGE_BREAK .or. d%runs(j)%kind == RUN_COLUMN_BREAK
            return
        end do
    end function starts_with_break

    integer function own_break(d, p) result(k)
        class(document_t), intent(in) :: d
        integer, intent(in) :: p
        k = BREAK_NONE
        if (d%paras(p)%pp%column_break_before /= UNSET .and. d%paras(p)%pp%column_break_before > 0) k = BREAK_COLUMN
        if (d%paras(p)%pp%page_break_before /= UNSET .and. d%paras(p)%pp%page_break_before > 0) k = BREAK_PAGE
    end function own_break

    recursive function table_diff(a, b, ta, tb, where) result(msg)
        class(document_t), intent(in) :: a, b
        integer, intent(in) :: ta, tb
        character(*), intent(in) :: where
        character(len=:), allocatable :: msg
        integer :: r, c
        msg = ""
        associate (x => a%tables(ta), y => b%tables(tb))
            if (allocated(x%grid) .and. allocated(y%grid)) then
                if (size(x%grid) /= size(y%grid)) then
                    msg = where // ": columns " // itoa(size(x%grid)) // " /= " // itoa(size(y%grid))
                    return
                end if
                do c = 1, size(x%grid)
                    if (.not. near(x%grid(c), y%grid(c))) then
                        msg = where // ": column " // itoa(c) // " width " // itoa(x%grid(c)) // " /= " // itoa(y%grid(c))
                        return
                    end if
                end do
            end if
            if (size(x%rows) /= size(y%rows)) then
                msg = where // ": " // itoa(size(x%rows)) // " /= " // itoa(size(y%rows)) // " rows"
                return
            end if
            do r = 1, size(x%rows)
                if (size(x%rows(r)%cells) /= size(y%rows(r)%cells)) then
                    msg = where // " row " // itoa(r) // ": cell counts differ"
                    return
                end if
                if (.not. near(x%rows(r)%height, y%rows(r)%height) .or. (x%rows(r)%height > 0 .and. &
                    (x%rows(r)%exact .neqv. y%rows(r)%exact))) then
                    msg = where // " row " // itoa(r) // ": height"
                    return
                end if
                do c = 1, size(x%rows(r)%cells)
                    if (x%rows(r)%cells(c)%span /= y%rows(r)%cells(c)%span .or. &
                        vmerge(x, r, c) /= vmerge(y, r, c)) then
                        msg = where // " row " // itoa(r) // " cell " // itoa(c) // ": merging differs"
                        return
                    end if
                    ! a continued cell's content does not show (Word keeps an
                    ! empty paragraph there, OpenDocument nothing)
                    if (vmerge(x, r, c) == VMERGE_CONTINUE) cycle
                    msg = cell_props_diff(x%rows(r)%cells(c)%tc, y%rows(r)%cells(c)%tc)
                    if (len(msg) > 0) then
                        msg = where // " row " // itoa(r) // " cell " // itoa(c) // ": " // msg
                        return
                    end if
                    msg = blocks_diff(a, b, content(a, x%rows(r)%cells(c)%blocks), &
                        content(b, y%rows(r)%cells(c)%blocks), where // " row " // itoa(r) // " cell " // itoa(c))
                    if (len(msg) > 0) return
                end do
            end do
        end associate
    end function table_diff

    integer function vmerge(t, r, c) result(v)
        !! A cell's vertical merging as it shows: the start of a merge only
        !! where the next row continues it.
        type(table_t), intent(in) :: t
        integer, intent(in) :: r, c
        integer :: j
        v = t%rows(r)%cells(c)%vmerge
        if (v /= VMERGE_RESTART) return
        v = VMERGE_NONE
        if (r == size(t%rows)) return
        do j = 1, size(t%rows(r + 1)%cells)
            if (t%rows(r + 1)%cells(j)%col == t%rows(r)%cells(c)%col .and. &
                t%rows(r + 1)%cells(j)%vmerge == VMERGE_CONTINUE) v = VMERGE_RESTART
        end do
    end function vmerge

    function cell_props_diff(x, y) result(msg)
        !! A cell's fill, vertical alignment, borders and margins.
        type(tcprops_t), intent(in) :: x, y
        character(len=:), allocatable :: msg
        integer :: e
        msg = ""
        if (or_default(x%fill, -1) /= or_default(y%fill, -1)) then
            msg = "fill"
        else if (or_default(x%valign, 0) /= or_default(y%valign, 0)) then
            msg = "vertical alignment"
        else
            do e = 1, 4
                if (.not. same_border(x%edge(e), y%edge(e))) msg = "border " // itoa(e)
                if (.not. near(x%margin(e), y%margin(e))) msg = "margin " // itoa(e)
                if (len(msg) > 0) return
            end do
        end if
    end function cell_props_diff

    logical function same_border(x, y)
        !! Borders that look alike: both none, or of one style, width (to an
        !! eighth of a point) and colour.
        type(border_t), intent(in) :: x, y
        logical :: nx, ny
        nx = x%style == UNSET .or. x%style == BORDER_NONE
        ny = y%style == UNSET .or. y%style == BORDER_NONE
        same_border = nx .and. ny
        if (nx .or. ny) return
        same_border = x%style == y%style .and. abs(x%size - y%size) <= 1 .and. max(0, x%color) == max(0, y%color)
    end function same_border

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

    function para_diff(a, b, xa, xb, where) result(msg)
        class(document_t), intent(in) :: a, b
        type(piece_t), intent(in) :: xa, xb
        character(*), intent(in) :: where
        character(len=:), allocatable :: msg, ta, tb, la, lb
        integer :: pa, pb
        msg = ""
        pa = xa%index
        pb = xb%index
        ta = styled_text(a, xa)
        tb = styled_text(b, xb)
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
            else if (tabs(x) /= tabs(y)) then
                msg = where // ": tab stops [" // tabs(x) // "] /= [" // tabs(y) // "]"
            else if (.not. (same_border(x%border(1), y%border(1)) .and. same_border(x%border(2), y%border(2)) .and. &
                same_border(x%border(3), y%border(3)) .and. same_border(x%border(4), y%border(4)))) then
                msg = where // ": borders"
            else if (or_default(x%keep_next, 0) /= or_default(y%keep_next, 0) .or. &
                or_default(x%keep_lines, 0) /= or_default(y%keep_lines, 0)) then
                msg = where // ": keeping with the next or together"
            end if
        end associate
        if (len(msg) > 0) return
        ! a label belongs to its paragraph's first piece
        la = ""
        lb = ""
        if (xa%first) la = label(a, pa)
        if (xb%first) lb = label(b, pb)
        if (la /= lb) msg = where // ": list label [" // la // "] /= [" // lb // "]"
    end function para_diff

    function styled_text(d, x) result(s)
        !! A piece's text with a marker of the formatting before each
        !! stretch that is formatted alike.
        class(document_t), intent(in) :: d
        type(piece_t), intent(in) :: x
        character(len=:), allocatable :: s, mark, last, t, tail
        type(builder_t) :: b
        type(rprops_t) :: rp
        integer :: j, k, e
        last = ""
        do j = x%lo, x%hi
            if (d%runs(j)%change == CHANGE_DELETE) cycle
            ! hidden text does not show (Word's reader leaves it out)
            rp = merge_r(d%default_rp, d%runs(j)%rp)
            if (rp%vanish == 1) cycle
            ! as the reader sees it: with the document's defaults
            tail = link_of(d, j) // comments_on(d, j) // "}"
            if (d%runs(j)%kind == RUN_TEXT) then
                ! each stretch of one script with its font; a tab or line
                ! feed in text is a tab or a line break
                t = plain_text(d, j)
                k = 1
                do while (k <= len(t))
                    e = script_end(t, k)
                    mark = "{" // format_mark(rp, t(k:e)) // tail
                    if (mark /= last) call b%add(mark)
                    last = mark
                    call b%add(controls(t(k:e)))
                    k = e + 1
                end do
                cycle
            end if
            mark = "{" // format_mark(rp, plain_text(d, j)) // tail
            if (mark /= last) call b%add(mark)
            last = mark
            if (d%runs(j)%kind == RUN_MATH) then
                call b%add("<math " // equation(d, d%runs(j)%math) // ">")
            else
                call b%add("<" // itoa(d%runs(j)%kind) // ">")
            end if
        end do
        s = b%str()
    end function styled_text

    function comments_on(d, j) result(s)
        !! " comment" and the numbers of the comments whose ranges hold run j,
        !! "" for none.
        class(document_t), intent(in) :: d
        integer, intent(in) :: j
        character(len=:), allocatable :: s
        integer :: c, first, last
        s = ""
        do c = 1, d%n_comments
            call doc_comment_range(d, c, first, last)
            if (j < first .or. j > last) cycle
            ! a reader may read notes' and comments' runs amid the range's
            if (aside(d, j)) return
            if (len(s) == 0) then
                s = " comment " // itoa(c)
            else
                s = s // "," // itoa(c)
            end if
        end do
    end function comments_on

    logical function aside(d, j)
        !! Whether run j is in a note or a comment.
        class(document_t), intent(in) :: d
        integer, intent(in) :: j
        integer :: k
        aside = .true.
        do k = 1, d%n_notes
            if (allocated(d%notes(k)%blocks)) then
                if (in_blocks(d, d%notes(k)%blocks, j)) return
            end if
        end do
        do k = 1, d%n_comments
            if (allocated(d%comments(k)%blocks)) then
                if (in_blocks(d, d%comments(k)%blocks, j)) return
            end if
        end do
        aside = .false.
    end function aside

    recursive logical function in_blocks(d, list, j) result(yes)
        !! Whether run j is in a paragraph of these blocks, also in tables.
        class(document_t), intent(in) :: d
        integer, intent(in) :: list(:), j
        integer :: k, r, c, x
        yes = .true.
        do k = 1, size(list)
            x = d%blocks(list(k))%index
            if (d%blocks(list(k))%kind == BLOCK_PARA) then
                if (j >= d%paras(x)%first_run .and. j < d%paras(x)%first_run + d%paras(x)%n_runs) return
            else if (d%blocks(list(k))%kind == BLOCK_TABLE .and. allocated(d%tables(x)%rows)) then
                do r = 1, size(d%tables(x)%rows)
                    if (.not. allocated(d%tables(x)%rows(r)%cells)) cycle
                    do c = 1, size(d%tables(x)%rows(r)%cells)
                        if (.not. allocated(d%tables(x)%rows(r)%cells(c)%blocks)) cycle
                        if (in_blocks(d, d%tables(x)%rows(r)%cells(c)%blocks, j)) return
                    end do
                end do
            end if
        end do
        yes = .false.
    end function in_blocks

    function controls(t) result(s)
        character(*), intent(in) :: t
        character(len=:), allocatable :: s
        integer :: k
        s = ""
        do k = 1, len(t)
            select case (t(k:k))
            case (achar(9)); s = s // "<" // itoa(RUN_TAB) // ">"
            case (achar(10)); s = s // "<" // itoa(RUN_BREAK) // ">"
            case default; s = s // t(k:k)
            end select
        end do
    end function controls

    function link_of(d, j) result(s)
        class(document_t), intent(in) :: d
        integer, intent(in) :: j
        character(len=:), allocatable :: s
        s = ""
        if (allocated(d%runs(j)%link)) then
            if (len(d%runs(j)%link) > 0) s = " @" // d%runs(j)%link
        end if
    end function link_of

    function equation(d, head) result(s)
        !! An equation as MathML without its rows, which only group: what
        !! it shows, however a format nests it.
        class(document_t), intent(in) :: d
        integer, intent(in) :: head
        character(len=:), allocatable :: s, m
        integer :: k, j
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
            else if (m(k:min(len(m), k + 24)) == '<mi mathvariant="italic">') then
                ! italic letters as one identifier or one each look the same
                j = index(m(k:), "</mi>") + k - 1
                call letters(m(k + 25:j - 1))
                k = j + 5
            else
                s = s // m(k:k)
                k = k + 1
            end if
        end do
    contains
        subroutine letters(t)
            character(*), intent(in) :: t
            integer :: i, n
            i = 1
            do while (i <= len(t))
                n = 1
                if (iachar(t(i:i)) >= 240) then
                    n = 4
                else if (iachar(t(i:i)) >= 224) then
                    n = 3
                else if (iachar(t(i:i)) >= 192) then
                    n = 2
                end if
                s = s // "<mi>" // t(i:min(len(t), i + n - 1)) // "</mi>"
                i = i + n
            end do
        end subroutine letters
    end function equation


    function tabs(p) result(s)
        !! The tab stops: position (to 2 twips), kind and leader.
        type(pprops_t), intent(in) :: p
        character(len=:), allocatable :: s
        integer :: k
        s = ""
        do k = 1, p%n_tabs
            s = s // itoa(p%tab_pos(k) / 2) // ":" // itoa(p%tab_kind(k)) // ":" // itoa(p%tab_leader(k)) // " "
        end do
    end function tabs

    function plain_text(d, j) result(t)
        class(document_t), intent(in) :: d
        integer, intent(in) :: j
        character(len=:), allocatable :: t
        t = ""
        if (d%runs(j)%kind == RUN_TEXT .and. allocated(d%runs(j)%text)) t = d%runs(j)%text
    end function plain_text

    function format_mark(r, text) result(s)
        !! The formatting of a run with `text`. The East Asian and complex
        !! script fonts count only where the text has such characters, the
        !! only text drawn in them.
        type(rprops_t), intent(in) :: r
        character(*), intent(in) :: text
        character(len=:), allocatable :: s, ea, cs
        ea = ""
        cs = ""
        if (has_script(text, .true.)) ea = trim(r%font_ea)
        if (has_script(text, .false.)) cs = trim(r%font_cs)
        s = flag(r%bold, "b") // flag(r%italic, "i") // flag(r%underline, "u") // flag(r%strike, "s") // &
            flag(r%caps, "C") // flag(r%small_caps, "c") // &
            " " // itoa(or_default(r%size, 0)) // " " // trim(r%font) // " #" // &
            itoa(or_default(r%color, -1)) // " hl" // itoa(background(r)) // &
            " v" // itoa(or_default(r%valign, 0)) // " sp" // itoa(or_default(r%spacing, 0)) // &
            " w" // itoa(or_default(r%scale, 100)) // " k" // itoa(merge(1, 0, or_default(r%kern, 0) > 0)) // &
            " " // trim(r%lang) // " ea:" // ea // " cs:" // cs
    end function format_mark

    integer function script_end(t, k) result(e)
        !! The end of the stretch of UTF-8 text t from byte k whose
        !! characters are all East Asian, all complex-script or all neither.
        character(*), intent(in) :: t
        integer, intent(in) :: k
        integer :: n, kind
        kind = -1
        e = k - 1
        do while (e < len(t))
            n = 1
            if (iachar(t(e + 1:e + 1)) >= 240) then
                n = 4
            else if (iachar(t(e + 1:e + 1)) >= 224) then
                n = 3
            else if (iachar(t(e + 1:e + 1)) >= 192) then
                n = 2
            end if
            n = min(n, len(t) - e)
            if (kind == -1) then
                kind = script_of(t(e + 1:e + n))
            else if (script_of(t(e + 1:e + n)) /= kind) then
                return
            end if
            e = e + n
        end do
    end function script_end

    integer function script_of(c) result(kind)
        !! 1 for an East Asian character, 2 for a complex-script one, else 0.
        character(*), intent(in) :: c
        kind = 0
        if (has_script(c, .true.)) then
            kind = 1
        else if (has_script(c, .false.)) then
            kind = 2
        end if
    end function script_of

    logical function has_script(text, east_asian) result(yes)
        !! Whether UTF-8 `text` has East Asian characters (Hangul, CJK,
        !! kana, full-width forms), or else complex-script ones (Hebrew to
        !! the Indic scripts, Thai and Lao, Arabic presentation forms).
        character(*), intent(in) :: text
        logical, intent(in) :: east_asian
        integer :: k, n, cp, j
        yes = .false.
        k = 1
        do while (k <= len(text))
            cp = iachar(text(k:k))
            n = 1
            if (cp >= 240) then
                cp = iand(cp, 7); n = 4
            else if (cp >= 224) then
                cp = iand(cp, 15); n = 3
            else if (cp >= 192) then
                cp = iand(cp, 31); n = 2
            end if
            do j = 1, min(n, len(text) - k + 1) - 1
                cp = cp * 64 + iand(iachar(text(k + j:k + j)), 63)
            end do
            if (east_asian) then
                yes = (cp >= int(z'1100') .and. cp <= int(z'11FF')) .or. (cp >= int(z'2E80') .and. &
                    cp <= int(z'A4CF')) .or. (cp >= int(z'AC00') .and. cp <= int(z'D7AF')) .or. &
                    (cp >= int(z'F900') .and. cp <= int(z'FAFF')) .or. (cp >= int(z'FE30') .and. &
                    cp <= int(z'FE4F')) .or. (cp >= int(z'FF00') .and. cp <= int(z'FFEF')) .or. cp >= int(z'20000')
            else
                yes = (cp >= int(z'0590') .and. cp <= int(z'0EFF')) .or. (cp >= int(z'FB1D') .and. &
                    cp <= int(z'FDFF')) .or. (cp >= int(z'FE70') .and. cp <= int(z'FEFF'))
            end if
            if (yes) return
            k = k + n
        end do
    end function has_script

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

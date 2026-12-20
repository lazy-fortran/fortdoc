module fortdoc_edit
    !! Editing a document independently of its file format. A place is a
    !! byte offset in a run of a paragraph. A format's document type extends
    !! `editable_t` and changes only the elements of its file that an edit
    !! touches, so everything else is saved as it was read. Run and paragraph
    !! properties are named by the PROP_* and PARA_* codes below with values
    !! in points, 0xRRGGBB colours as six hex digits, and "on" or "off".
    use iso_fortran_env, only: int8, int64
    use fortstd, only: status_t, builder_t, status_fail, STD_ERR_ARGUMENT
    use fortdoc_model, only: document_t, RUN_TEXT, RUN_TAB, RUN_BREAK, RUN_PAGE_BREAK, &
        RUN_COLUMN_BREAK, CHANGE_DELETE, BLOCK_PARA, BLOCK_TABLE
    implicit none
    private

    type, public :: edit_place_t
        !! Run 0 stands for the paragraph's start, also in a paragraph
        !! without runs.
        integer :: para = 0, run = 0, offset = 0
    end type edit_place_t

    ! run properties: on/off ones, size in points, colour and highlight as
    ! RRGGBB ("" automatic or none), font family, vertical position
    ! ("super", "sub" or "")
    integer, parameter, public :: PROP_BOLD = 1, PROP_ITALIC = 2, PROP_UNDERLINE = 3, &
        PROP_STRIKE = 4, PROP_SIZE = 5, PROP_COLOR = 6, PROP_HIGHLIGHT = 7, PROP_FONT = 8, &
        PROP_VALIGN = 9
    ! paragraph properties: alignment ("left", "center", "right", "justify"),
    ! indents and spaces in points (a negative first-line indent hangs),
    ! line spacing as a multiple of single lines
    integer, parameter, public :: PARA_ALIGN = 1, PARA_INDENT_LEFT = 2, PARA_INDENT_RIGHT = 3, &
        PARA_INDENT_FIRST = 4, PARA_SPACE_BEFORE = 5, PARA_SPACE_AFTER = 6, PARA_LINE = 7

    type, abstract, extends(document_t), public :: editable_t
        !! A document read from a file that edits its own file. After each
        !! edit the model is read again from the edited parts, so it always
        !! shows the file as it would be saved.
    contains
        procedure(insert_i), deferred :: insert
        procedure(range_i), deferred :: delete
        procedure(split_i), deferred :: split
        procedure(format_i), deferred :: format
        procedure(para_style_i), deferred :: para_style
        procedure(para_prop_i), deferred :: para_prop
        procedure(list_i), deferred :: list
        procedure(review_i), deferred :: review
        procedure(picture_i), deferred :: insert_picture
        procedure(table_i), deferred :: insert_table
        procedure(row_i), deferred :: insert_row
        procedure(para_i), deferred :: delete_row
        procedure(save_i), deferred :: save
        procedure(n_parts_i), deferred :: part_count
        procedure(part_i), deferred :: part_text
        procedure(restore_i), deferred :: restore
        procedure :: page_setup => no_page_setup
    end type editable_t

    abstract interface
        subroutine insert_i(d, at, text, st, author)
            !! `text` inserted at a place in the formatting of the text
            !! there; TAB a tab, LF a line break. With `author` a tracked
            !! insertion. Text a field or numbering generates, and text of a
            !! tracked deletion, is not edited.
            import :: editable_t, edit_place_t, status_t
            class(editable_t), intent(inout) :: d
            type(edit_place_t), intent(in) :: at
            character(*), intent(in) :: text
            type(status_t), intent(out) :: st
            character(*), intent(in), optional :: author
        end subroutine insert_i
        subroutine range_i(d, from, to, st, author)
            !! The text between two places removed, across paragraphs too.
            !! With `author` a tracked deletion.
            import :: editable_t, edit_place_t, status_t
            class(editable_t), intent(inout) :: d
            type(edit_place_t), intent(in) :: from, to
            type(status_t), intent(out) :: st
            character(*), intent(in), optional :: author
        end subroutine range_i
        subroutine split_i(d, at, st, author)
            !! The paragraph split at a place, the second part keeping its
            !! properties. With `author` a tracked paragraph mark.
            import :: editable_t, edit_place_t, status_t
            class(editable_t), intent(inout) :: d
            type(edit_place_t), intent(in) :: at
            type(status_t), intent(out) :: st
            character(*), intent(in), optional :: author
        end subroutine split_i
        subroutine format_i(d, from, to, prop, value, st)
            !! Run property `prop` (PROP_*) set on the text between two places.
            import :: editable_t, edit_place_t, status_t
            class(editable_t), intent(inout) :: d
            type(edit_place_t), intent(in) :: from, to
            integer, intent(in) :: prop
            character(*), intent(in) :: value
            type(status_t), intent(out) :: st
        end subroutine format_i
        subroutine para_style_i(d, para, style, st)
            !! The paragraph style shown as `style` ("Heading 1") set on a
            !! paragraph, "" for the default one.
            import :: editable_t, status_t
            class(editable_t), intent(inout) :: d
            integer, intent(in) :: para
            character(*), intent(in) :: style
            type(status_t), intent(out) :: st
        end subroutine para_style_i
        subroutine para_prop_i(d, para, prop, value, st)
            !! Paragraph property `prop` (PARA_*) set on a paragraph, ""
            !! removing it.
            import :: editable_t, status_t
            class(editable_t), intent(inout) :: d
            integer, intent(in) :: para, prop
            character(*), intent(in) :: value
            type(status_t), intent(out) :: st
        end subroutine para_prop_i
        subroutine list_i(d, first, last, kind, st)
            !! Paragraphs first..last made a "bullet" or "number" list, or
            !! taken out of their list ("").
            import :: editable_t, status_t
            class(editable_t), intent(inout) :: d
            integer, intent(in) :: first, last
            character(*), intent(in) :: kind
            type(status_t), intent(out) :: st
        end subroutine list_i
        subroutine review_i(d, accept, first, last, st)
            !! Tracked changes in paragraphs first..last (0 and 0: all)
            !! accepted or rejected.
            import :: editable_t, status_t
            class(editable_t), intent(inout) :: d
            logical, intent(in) :: accept
            integer, intent(in) :: first, last
            type(status_t), intent(out) :: st
        end subroutine review_i
        subroutine picture_i(d, at, bytes, ext, cx, cy, st)
            !! A picture inline at a place, `bytes` of a file with extension
            !! `ext`, shown cx by cy EMU.
            import :: editable_t, edit_place_t, status_t, int8, int64
            class(editable_t), intent(inout) :: d
            type(edit_place_t), intent(in) :: at
            integer(int8), intent(in) :: bytes(:)
            character(*), intent(in) :: ext
            integer(int64), intent(in) :: cx, cy
            type(status_t), intent(out) :: st
        end subroutine picture_i
        subroutine table_i(d, para, rows, cols, st)
            !! A table of empty cells after a paragraph.
            import :: editable_t, status_t
            class(editable_t), intent(inout) :: d
            integer, intent(in) :: para, rows, cols
            type(status_t), intent(out) :: st
        end subroutine table_i
        subroutine row_i(d, para, below, st)
            !! An empty row above or below the row that holds a paragraph.
            import :: editable_t, status_t
            class(editable_t), intent(inout) :: d
            integer, intent(in) :: para
            logical, intent(in) :: below
            type(status_t), intent(out) :: st
        end subroutine row_i
        subroutine para_i(d, para, st)
            !! The row that holds a paragraph removed.
            import :: editable_t, status_t
            class(editable_t), intent(inout) :: d
            integer, intent(in) :: para
            type(status_t), intent(out) :: st
        end subroutine para_i
        subroutine save_i(d, path, st)
            !! The file with its edited parts; parts not edited byte for byte
            !! as read.
            import :: editable_t, status_t
            class(editable_t), intent(in) :: d
            character(*), intent(in) :: path
            type(status_t), intent(out) :: st
        end subroutine save_i
        integer function n_parts_i(d)
            !! The number of parts an edit may change (for undo).
            import :: editable_t
            class(editable_t), intent(in) :: d
        end function n_parts_i
        subroutine part_i(d, k, name, text)
            !! Part k's name and its current text.
            import :: editable_t
            class(editable_t), intent(in) :: d
            integer, intent(in) :: k
            character(len=:), allocatable, intent(out) :: name, text
        end subroutine part_i
        subroutine restore_i(d, name, text, st)
            !! A part set back to an earlier text, the model read again.
            import :: editable_t, status_t
            class(editable_t), intent(inout) :: d
            character(*), intent(in) :: name, text
            type(status_t), intent(out) :: st
        end subroutine restore_i
    end interface

    public :: doc_para_text, doc_body_paras, doc_place_index, doc_place_at, doc_run_length, doc_next_cell

contains

    subroutine no_page_setup(d, width, height, margins, st)
        !! Every section's page `width` by `height` points (landscape when
        !! wider than high) with `margins` top, right, bottom and left in
        !! points; a value below 0 keeps the section's own. Formats without
        !! it say so.
        class(editable_t), intent(inout) :: d
        real, intent(in) :: width, height, margins(4)
        type(status_t), intent(out) :: st
        st = status_fail(STD_ERR_ARGUMENT, "this document's pages cannot be set up")
    end subroutine no_page_setup

    function doc_para_text(d, k) result(s)
        !! Text of paragraph k without tracked deletions: tabs as TAB, breaks
        !! as LF, pictures left out.
        class(document_t), intent(in) :: d
        integer, intent(in) :: k
        character(len=:), allocatable :: s
        type(builder_t) :: b
        integer :: j
        do j = d%paras(k)%first_run, d%paras(k)%first_run + d%paras(k)%n_runs - 1
            if (d%runs(j)%change == CHANGE_DELETE) cycle
            select case (d%runs(j)%kind)
            case (RUN_TEXT)
                if (allocated(d%runs(j)%text)) call b%add(d%runs(j)%text)
            case (RUN_TAB)
                call b%add(achar(9))
            case (RUN_BREAK, RUN_PAGE_BREAK, RUN_COLUMN_BREAK)
                call b%add(achar(10))
            end select
        end do
        s = b%str()
    end function doc_para_text

    function doc_body_paras(d) result(list)
        !! Paragraphs directly in the body, in order (tables left out).
        class(document_t), intent(in) :: d
        integer, allocatable :: list(:)
        integer :: k, n
        allocate (list(0))
        if (.not. allocated(d%body)) return
        n = count(d%blocks(d%body)%kind == BLOCK_PARA)
        deallocate (list)
        allocate (list(n))
        n = 0
        do k = 1, size(d%body)
            if (d%blocks(d%body(k))%kind /= BLOCK_PARA) cycle
            n = n + 1
            list(n) = d%blocks(d%body(k))%index
        end do
    end function doc_body_paras

    integer function doc_run_length(d, j) result(n)
        !! A run's length in a paragraph's text: its bytes, one for a tab,
        !! break or picture.
        class(document_t), intent(in) :: d
        integer, intent(in) :: j
        n = 1
        if (d%runs(j)%kind /= RUN_TEXT) return
        n = 0
        if (allocated(d%runs(j)%text)) n = len(d%runs(j)%text)
    end function doc_run_length

    integer function doc_place_index(d, at) result(k)
        !! The place as a byte index in its paragraph's text, which edits
        !! inside the paragraph keep.
        class(document_t), intent(in) :: d
        type(edit_place_t), intent(in) :: at
        integer :: j
        k = 0
        if (at%para < 1 .or. at%para > d%n_paras .or. at%run == 0) return
        do j = d%paras(at%para)%first_run, at%run - 1
            k = k + text_length(d, j)
        end do
        k = k + min(at%offset, text_length(d, at%run))
    end function doc_place_index

    integer function text_length(d, j) result(n)
        !! A run's length in doc_para_text: none for deleted text, pictures,
        !! shapes and equations.
        class(document_t), intent(in) :: d
        integer, intent(in) :: j
        n = 0
        if (d%runs(j)%change == CHANGE_DELETE) return
        select case (d%runs(j)%kind)
        case (RUN_TEXT, RUN_TAB, RUN_BREAK, RUN_PAGE_BREAK, RUN_COLUMN_BREAK)
            n = doc_run_length(d, j)
        end select
    end function text_length

    type(edit_place_t) function doc_place_at(d, para, index) result(at)
        !! The place at byte `index` of a paragraph's text: in the run that
        !! holds it, at the end of a run rather than the start of the next.
        class(document_t), intent(in) :: d
        integer, intent(in) :: para, index
        integer :: j, k, n
        at = edit_place_t(para, 0, 0)
        if (para < 1 .or. para > d%n_paras) return
        k = 0
        do j = d%paras(para)%first_run, d%paras(para)%first_run + d%paras(para)%n_runs - 1
            n = text_length(d, j)
            at = edit_place_t(para, j, min(n, index - k))
            if (index - k <= n .and. d%runs(j)%kind == RUN_TEXT) return
            if (index - k < n) return
            k = k + n
        end do
    end function doc_place_at

    integer function doc_next_cell(d, para, dir) result(k)
        !! The first paragraph of the cell after (dir 1) or before (dir -1)
        !! the cell that holds a paragraph, across rows; 0 outside a table
        !! and at its ends.
        class(document_t), intent(in) :: d
        integer, intent(in) :: para, dir
        integer :: t, r, c, j
        k = 0
        do t = 1, d%n_tables
            if (.not. allocated(d%tables(t)%rows)) cycle
            do r = 1, size(d%tables(t)%rows)
                do c = 1, size(d%tables(t)%rows(r)%cells)
                    associate (cell => d%tables(t)%rows(r)%cells(c))
                        if (.not. allocated(cell%blocks)) cycle
                        do j = 1, size(cell%blocks)
                            if (d%blocks(cell%blocks(j))%kind /= BLOCK_PARA) cycle
                            if (d%blocks(cell%blocks(j))%index /= para) cycle
                            k = neighbour(t, r, c)
                            return
                        end do
                    end associate
                end do
            end do
        end do
    contains
        integer function neighbour(t, r, c) result(p)
            integer, intent(in) :: t, r, c
            integer :: rr, cc
            rr = r
            cc = c + dir
            p = 0
            do
                if (cc < 1) then
                    rr = rr - 1
                    if (rr < 1) return
                    cc = size(d%tables(t)%rows(rr)%cells)
                    cycle
                else if (cc > size(d%tables(t)%rows(rr)%cells)) then
                    rr = rr + 1
                    if (rr > size(d%tables(t)%rows)) return
                    cc = 1
                    cycle
                end if
                exit
            end do
            p = first_para(d%tables(t)%rows(rr)%cells(cc)%blocks)
        end function neighbour

        recursive integer function first_para(blocks) result(p)
            !! The first paragraph of blocks, inside tables too.
            integer, allocatable, intent(in) :: blocks(:)
            integer :: j, tt
            p = 0
            if (.not. allocated(blocks)) return
            do j = 1, size(blocks)
                if (d%blocks(blocks(j))%kind == BLOCK_PARA) then
                    p = d%blocks(blocks(j))%index
                    return
                end if
                tt = d%blocks(blocks(j))%index
                if (d%blocks(blocks(j))%kind == BLOCK_TABLE .and. allocated(d%tables(tt)%rows)) then
                    if (size(d%tables(tt)%rows) > 0) then
                        if (size(d%tables(tt)%rows(1)%cells) > 0) p = first_para(d%tables(tt)%rows(1)%cells(1)%blocks)
                    end if
                    if (p > 0) return
                end if
            end do
        end function first_para
    end function doc_next_cell

end module fortdoc_edit

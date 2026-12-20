module fortdoc_shift
    !! A1-style formulas (as xlsx stores them, without the =) changed for
    !! rows or columns inserted into or deleted from a sheet: references at
    !! or after the place move, references into deleted cells become #REF!,
    !! ranges that lose some of their cells shrink. Texts in quotes and
    !! references to other sheets stay as they are.
    implicit none
    private
    public :: shift_formula, offset_formula

    ! a reference's row or column that is a whole row or column's other end
    integer, parameter :: WHOLE = -1

contains

    function offset_formula(f, dr, dc) result(s)
        !! Formula f copied dr rows down and dc columns right: its relative
        !! references move with it, fixed ($) ones stay; references moved
        !! off the sheet become #REF!.
        character(*), intent(in) :: f
        integer, intent(in) :: dr, dc
        character(len=:), allocatable :: s
        s = shift_formula(f, "", "", .true., 0, 0, dr, dc)
    end function offset_formula

    function shift_formula(f, here, target, rows, at, n, dr, dc) result(s)
        !! Formula f of a cell on sheet `here` after n rows (rows true) or
        !! columns were inserted (n > 0) or deleted (n < 0) on sheet
        !! `target`, from row or column `at` on.
        character(*), intent(in) :: f, here, target
        logical, intent(in) :: rows
        integer, intent(in) :: at, n
        ! a copy's offset instead: relative references move by dr rows and
        ! dc columns, on any sheet
        integer, intent(in), optional :: dr, dc
        character(len=:), allocatable :: s, sheet, a, b
        integer :: k, j, e, odr, odc
        logical :: quoted, applies, copying
        copying = present(dr) .and. present(dc)
        odr = 0
        odc = 0
        if (copying) then
            odr = dr
            odc = dc
        end if
        s = ""
        k = 1
        quoted = .false.
        do while (k <= len(f))
            if (f(k:k) == '"') then
                quoted = .not. quoted
                s = s // f(k:k)
                k = k + 1
                cycle
            end if
            if (quoted) then
                s = s // f(k:k)
                k = k + 1
                cycle
            end if
            ! a sheet name before a reference: Name! or 'Name'!
            sheet = ""
            j = k
            if (f(k:k) == "'") then
                e = index(f(k + 1:), "'!")
                if (e > 0) then
                    sheet = f(k + 1:k + e - 1)
                    j = k + e + 2
                end if
            else if (is_letter(f(k:k)) .and. starts_name(k)) then
                e = k
                do while (e <= len(f))
                    if (.not. (is_letter(f(e:e)) .or. is_digit(f(e:e)) .or. f(e:e) == "_" .or. f(e:e) == ".")) exit
                    e = e + 1
                end do
                if (e <= len(f)) then
                    if (f(e:e) == "!") then
                        sheet = f(k:e - 1)
                        j = e + 1
                    end if
                end if
            end if
            if (j <= len(f) .and. (len(sheet) > 0 .or. starts_name(k))) then
                a = corner_at(j)
                if (len(a) > 0) then
                    e = j + len(a)
                    b = ""
                    if (e <= len(f)) then
                        if (f(e:e) == ":") then
                            b = corner_at(e + 1)
                            if (len(b) > 0) e = e + 1 + len(b)
                        end if
                    end if
                    ! a whole row or column only as one end of a range
                    if (.not. (has_letter(a) .and. has_digit(a)) .and. len(b) == 0) then
                        s = s // f(k:k)
                        k = k + 1
                        cycle
                    end if
                    ! not a function's name (a letter run before "(")
                    if (e <= len(f)) then
                        if (f(e:e) == "(") then
                            s = s // f(k:e - 1)
                            k = e
                            cycle
                        end if
                    end if
                    applies = lower(sheet) == lower(target) .or. (len(sheet) == 0 .and. lower(here) == lower(target))
                    s = s // f(k:j - 1)
                    if (copying) then
                        s = s // copied(a, b)
                    else if (applies) then
                        s = s // moved(a, b)
                    else
                        s = s // a
                        if (len(b) > 0) s = s // ":" // b
                    end if
                    k = e
                    cycle
                end if
            end if
            s = s // f(k:k)
            k = k + 1
        end do
    contains
        logical function starts_name(i)
            !! Whether a name may start at i: not inside a longer word.
            integer, intent(in) :: i
            starts_name = .true.
            if (i > 1) starts_name = .not. (is_letter(f(i - 1:i - 1)) .or. is_digit(f(i - 1:i - 1)) .or. &
                f(i - 1:i - 1) == "_" .or. f(i - 1:i - 1) == "." .or. f(i - 1:i - 1) == "$")
        end function starts_name

        function corner_at(i) result(c)
            !! The reference corner at i: [$]letters[$]digits, [$]letters
            !! (a column) or [$]digits (a row); "" for none.
            integer, intent(in) :: i
            character(len=:), allocatable :: c
            integer :: p, l0, d0
            c = ""
            p = i
            if (p > len(f)) return
            if (f(p:p) == "$") p = p + 1
            l0 = p
            do while (p <= len(f))
                if (.not. is_letter(f(p:p))) exit
                p = p + 1
            end do
            if (p - l0 > 3) return
            if (p <= len(f)) then
                if (f(p:p) == "$") p = p + 1
            end if
            d0 = p
            do while (p <= len(f))
                if (.not. is_digit(f(p:p))) exit
                p = p + 1
            end do
            if (p == l0) return
            if (d0 == p .and. p - l0 == 0) return
            ! letters only or digits only are whole columns or rows; they
            ! need the other corner, which the caller checks by ":"
            if (p <= len(f)) then
                if (is_letter(f(p:p)) .or. f(p:p) == "_") return
            end if
            c = f(i:p - 1)
            if (d0 == p .and. f(p - 1:p - 1) == "$") c = ""
        end function corner_at

        function moved(a, b) result(t)
            !! Corners a (and b) moved; #REF! where they were deleted.
            character(*), intent(in) :: a, b
            character(len=:), allocatable :: t
            integer :: a1, b1, a2, b2
            logical :: whole
            call split(a, a1, a2)
            if (len(b) > 0) then
                call split(b, b1, b2)
            else
                b1 = a1
                b2 = a2
            end if
            ! the coordinates that move: rows or columns
            whole = .false.
            if (rows) then
                call place(a1, b1, whole)
            else
                call place(a2, b2, whole)
            end if
            if (whole) then
                t = "#REF!"
                return
            end if
            t = rebuilt(a, a1, a2)
            if (len(b) > 0) t = t // ":" // rebuilt(b, b1, b2)
        end function moved

        function copied(a, b) result(t)
            !! Corners a (and b) moved by the copy's offset where relative.
            character(*), intent(in) :: a, b
            character(len=:), allocatable :: t
            t = corner_copied(a)
            if (len(b) > 0) t = t // ":" // corner_copied(b)
            if (index(t, "#REF!") > 0) t = "#REF!"
        end function copied

        function corner_copied(c) result(t)
            character(*), intent(in) :: c
            character(len=:), allocatable :: t
            integer :: row, col, p
            logical :: fix_col, fix_row
            call split(c, row, col)
            fix_col = c(1:1) == "$"
            fix_row = .false.
            do p = 2, len(c)
                if (c(p:p) == "$") fix_row = .true.
            end do
            if (col == WHOLE .and. fix_col) fix_row = .true.
            if (row /= WHOLE .and. .not. fix_row) row = row + odr
            if (col /= WHOLE .and. .not. fix_col) col = col + odc
            if ((row /= WHOLE .and. row < 1) .or. (col /= WHOLE .and. col < 1)) then
                t = "#REF!"
                return
            end if
            t = rebuilt(c, row, col)
        end function corner_copied

        subroutine place(p, q, gone)
            !! A reference's first and last row (or column) p and q after
            !! the change; gone when all of it was deleted.
            integer, intent(inout) :: p, q
            logical, intent(out) :: gone
            integer :: last
            gone = .false.
            if (p == WHOLE .or. q == WHOLE) return
            if (n > 0) then
                if (p >= at) p = p + n
                if (q >= at) q = q + n
                return
            end if
            last = at - n - 1
            if (p >= at .and. q <= last) then
                gone = .true.
                return
            end if
            if (p > last) then
                p = p + n
            else if (p >= at) then
                p = at
            end if
            if (q > last) then
                q = q + n
            else if (q >= at) then
                q = at - 1
            end if
        end subroutine place

        subroutine split(c, row, col)
            !! A corner's row and column (WHOLE where it names none).
            character(*), intent(in) :: c
            integer, intent(out) :: row, col
            integer :: p, ios
            character(len=:), allocatable :: letters, digits
            letters = ""
            digits = ""
            do p = 1, len(c)
                if (is_letter(c(p:p))) letters = letters // c(p:p)
                if (is_digit(c(p:p))) digits = digits // c(p:p)
            end do
            col = WHOLE
            row = WHOLE
            if (len(letters) > 0) col = column_number(letters)
            if (len(digits) > 0) read (digits, *, iostat=ios) row
        end subroutine split

        function rebuilt(c, row, col) result(t)
            !! Corner c with its new row and column, its $ signs kept.
            character(*), intent(in) :: c
            integer, intent(in) :: row, col
            character(len=:), allocatable :: t
            character(len=12) :: num
            logical :: fix_col, fix_row
            integer :: p
            fix_col = c(1:1) == "$"
            fix_row = .false.
            do p = 2, len(c)
                if (c(p:p) == "$") fix_row = .true.
            end do
            t = ""
            if (col /= WHOLE) then
                if (fix_col) t = "$"
                t = t // column_name(col)
            end if
            if (row /= WHOLE) then
                if (fix_row .or. (col == WHOLE .and. fix_col)) t = t // "$"
                write (num, '(i0)') row
                t = t // trim(num)
            end if
        end function rebuilt
    end function shift_formula

    pure logical function has_letter(c)
        character(*), intent(in) :: c
        integer :: k
        has_letter = .false.
        do k = 1, len(c)
            if (is_letter(c(k:k))) has_letter = .true.
        end do
    end function has_letter

    pure logical function has_digit(c)
        character(*), intent(in) :: c
        integer :: k
        has_digit = .false.
        do k = 1, len(c)
            if (is_digit(c(k:k))) has_digit = .true.
        end do
    end function has_digit

    pure logical function is_letter(c)
        character, intent(in) :: c
        is_letter = (c >= "A" .and. c <= "Z") .or. (c >= "a" .and. c <= "z")
    end function is_letter

    pure logical function is_digit(c)
        character, intent(in) :: c
        is_digit = c >= "0" .and. c <= "9"
    end function is_digit

    function column_name(col) result(s)
        integer, intent(in) :: col
        character(len=:), allocatable :: s
        integer :: c
        s = ""
        c = col
        do while (c > 0)
            s = achar(iachar("A") + modulo(c - 1, 26)) // s
            c = (c - 1) / 26
        end do
    end function column_name

    integer function column_number(letters) result(col)
        character(*), intent(in) :: letters
        integer :: k, c
        col = 0
        do k = 1, len(letters)
            c = iachar(letters(k:k))
            if (c >= iachar("a")) c = c - 32
            col = col * 26 + c - iachar("A") + 1
        end do
    end function column_number

    pure function lower(s) result(u)
        character(*), intent(in) :: s
        character(len=len(s)) :: u
        integer :: k
        u = s
        do k = 1, len(s)
            if (s(k:k) >= "A" .and. s(k:k) <= "Z") u(k:k) = achar(iachar(s(k:k)) + 32)
        end do
    end function lower
end module fortdoc_shift

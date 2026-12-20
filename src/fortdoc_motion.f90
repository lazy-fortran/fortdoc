module fortdoc_motion
    !! Motion paths of animation effects, as PresentationML (p:animMotion)
    !! and OpenDocument (anim:animateMotion) write them.
    implicit none
    private
    public :: motion_points

contains

    subroutine motion_points(path, pts)
        !! A motion path (M, L, C, Z and their relative forms m, l, c, z; E
        !! ends it) as points, each curve flattened into 16 lines.
        character(*), intent(in) :: path
        real, allocatable, intent(out) :: pts(:, :)
        real :: cur(2), start(2), c1(2), c2(2), e(2), v(6), t
        integer :: at, k, need, n
        character :: op
        logical :: rel
        allocate (pts(2, 64))
        n = 0
        cur = 0.0
        start = 0.0
        at = 1
        op = "M"
        do
            call skip()
            if (at > len_trim(path)) exit
            if (index("MLCZEmlcz", path(at:at)) > 0) then
                op = path(at:at)
                at = at + 1
                if (op == "E") exit
                if (op == "Z" .or. op == "z") then
                    cur = start
                    call add(cur)
                    cycle
                end if
            end if
            rel = op == "m" .or. op == "l" .or. op == "c"
            need = merge(6, 2, op == "C" .or. op == "c")
            do k = 1, need
                if (.not. number(v(k))) exit
            end do
            if (k <= need) exit
            if (rel) v(1:need) = v(1:need) + [(cur, k = 1, need / 2)]
            select case (op)
            case ("M", "m")
                cur = v(1:2)
                start = cur
                call add(cur)
                op = merge("l", "L", rel)
            case ("L", "l")
                cur = v(1:2)
                call add(cur)
            case ("C", "c")
                c1 = v(1:2)
                c2 = v(3:4)
                e = v(5:6)
                do k = 1, 16
                    t = real(k) / 16.0
                    call add((1.0 - t)**3 * cur + 3.0 * (1.0 - t)**2 * t * c1 + 3.0 * (1.0 - t) * t**2 * c2 + &
                        t**3 * e)
                end do
                cur = e
            end select
        end do
        pts = pts(:, :n)
    contains
        subroutine add(q)
            real, intent(in) :: q(2)
            real, allocatable :: grown(:, :)
            if (n == size(pts, 2)) then
                allocate (grown(2, 2 * n))
                grown(:, :n) = pts
                call move_alloc(grown, pts)
            end if
            n = n + 1
            pts(:, n) = q
        end subroutine add

        logical function number(x)
            real, intent(out) :: x
            integer :: s0, ios
            call skip()
            s0 = at
            do while (at <= len(path))
                if (index("0123456789.-+eE", path(at:at)) == 0) exit
                if (at > s0 .and. (path(at:at) == "-" .or. path(at:at) == "+")) then
                    if (path(at - 1:at - 1) /= "e" .and. path(at - 1:at - 1) /= "E") exit
                end if
                at = at + 1
            end do
            number = at > s0
            x = 0.0
            if (.not. number) return
            read (path(s0:at - 1), *, iostat=ios) x
            number = ios == 0
        end function number

        subroutine skip()
            do while (at <= len(path))
                if (path(at:at) /= " " .and. path(at:at) /= ",") exit
                at = at + 1
            end do
        end subroutine skip
    end subroutine motion_points
end module fortdoc_motion

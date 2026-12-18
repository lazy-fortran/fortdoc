module fortdoc_symbol
    !! Text in the Symbol font as Unicode, as readers of all formats give
    !! it: Word and OpenDocument store Symbol's Greek letters and signs at
    !! their byte codes or at U+F020 to U+F0FF.
    use fortstd, only: utf8_encode
    implicit none
    private
    public :: symbol_unicode

contains

    function symbol_unicode(s) result(t)
        !! UTF-8 text in the Symbol font (its characters at U+F020 to U+F0FF or
        !! at their byte codes) in Unicode: a is alpha, b beta, and so on.
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        integer, parameter :: UPPER(65:90) = [913, 914, 935, 916, 917, 934, 915, 919, 921, 977, 922, 923, &
            924, 925, 927, 928, 920, 929, 931, 932, 933, 962, 937, 926, 936, 918]
        integer, parameter :: LOWER(97:122) = [945, 946, 967, 948, 949, 966, 947, 951, 953, 981, 954, 955, &
            956, 957, 959, 960, 952, 961, 963, 964, 965, 982, 969, 958, 968, 950]
        integer, parameter :: HIGH(160:254) = [8364, 978, 8242, 8804, 8260, 8734, 402, 9827, 9830, 9829, &
            9824, 8596, 8592, 8593, 8594, 8595, 176, 177, 8243, 8805, 215, 8733, 8706, 8226, 247, 8800, &
            8801, 8776, 8230, 9168, 9135, 8629, 8501, 8465, 8476, 8472, 8855, 8853, 8709, 8745, 8746, &
            8835, 8839, 8836, 8834, 8838, 8712, 8713, 8736, 8711, 174, 169, 8482, 8719, 8730, 8901, 172, &
            8743, 8744, 8660, 8656, 8657, 8658, 8659, 9674, 9001, 174, 169, 8482, 8721, 9115, 9116, 9117, &
            9121, 9122, 9123, 9127, 9128, 9129, 9130, 63743, 9002, 8747, 8992, 9134, 8993, 9118, 9119, &
            9120, 9124, 9125, 9126, 9131, 9132, 9133]
        integer :: i, c, n, b0, k
        t = ""
        i = 1
        do while (i <= len(s))
            b0 = iachar(s(i:i))
            if (b0 < 128) then
                n = 0
                c = b0
            else if (b0 >= 240) then
                n = 3
                c = iand(b0, 7)
            else if (b0 >= 224) then
                n = 2
                c = iand(b0, 15)
            else
                n = 1
                c = iand(b0, 31)
            end if
            do k = 1, n
                if (i + k <= len(s)) c = c * 64 + iand(iachar(s(i + k:i + k)), 63)
            end do
            i = i + n + 1
            if (c >= 61472 .and. c <= 61695) c = c - 61440
            select case (c)
            case (65:90)
                c = UPPER(c)
            case (97:122)
                c = LOWER(c)
            case (160:254)
                c = HIGH(c)
            case (34)
                c = 8704
            case (36)
                c = 8707
            case (39)
                c = 8715
            case (42)
                c = 8727
            case (45)
                c = 8722
            case (64)
                c = 8773
            case (92)
                c = 8756
            case (94)
                c = 8869
            case (96)
                c = 8254
            case (126)
                c = 8764
            end select
            t = t // utf8_encode(c)
        end do
    end function symbol_unicode

end module fortdoc_symbol

module fortdoc_chart
    !! Charts as Office and LibreOffice draw them: the chart type and its
    !! grouping, series of values over categories (or over x values for
    !! scatter charts), the axes, title and legend. Colours are 0xRRGGBB, -1
    !! for the application's automatic colour; lengths in points.
    implicit none
    private

    integer, parameter, public :: CHART_COLUMN = 1, CHART_BAR = 2, CHART_LINE = 3, CHART_PIE = 4, &
        CHART_DOUGHNUT = 5, CHART_AREA = 6, CHART_SCATTER = 7, CHART_RADAR = 8, CHART_OTHER = 9
    integer, parameter, public :: GROUP_CLUSTERED = 0, GROUP_STACKED = 1, GROUP_PERCENT = 2
    integer, parameter, public :: LEGEND_NONE = 0, LEGEND_RIGHT = 1, LEGEND_LEFT = 2, LEGEND_TOP = 3, &
        LEGEND_BOTTOM = 4

    type, public :: label_t
        character(len=:), allocatable :: s
    end type label_t

    type, public :: series_t
        !! One series: its name, values (NaN where a point is missing), the
        !! x values of a scatter chart, its fill and line colour, line width,
        !! markers, and the fills of single points (pie slices, -1 automatic).
        character(len=:), allocatable :: name
        real(8), allocatable :: values(:), x(:)
        ! the series' index, which picks its automatic colour
        integer :: idx = 0
        integer :: fill = -1, line = -1
        real :: line_width = 0.0
        logical :: markers = .false., smooth = .false., no_line = .false.
        integer, allocatable :: point_fill(:)
        ! data labels: the value, the share of the whole (pies) and the
        ! category at each point
        logical :: label_value = .false., label_percent = .false., label_category = .false.
        ! pie slices pulled out from the centre, in percent of the radius:
        ! all of them, and single points (-1 as the series)
        integer :: explosion = 0
        integer, allocatable :: point_explosion(:)
    end type series_t

    type, public :: axis_t
        !! An axis: whether it shows, its major gridlines, its bounds and
        !! major unit where set (else automatic), number format and title.
        logical :: shown = .true., gridlines = .false.
        ! a date axis: categories are date serials, shown in date order
        logical :: date = .false.
        logical :: auto_min = .true., auto_max = .true., auto_major = .true.
        real(8) :: min = 0, max = 0, major = 0
        character(len=:), allocatable :: num_fmt, title
        logical :: labels = .true.
    end type axis_t

    type, public :: chart_t
        !! A chart: its type and grouping, the categories, the series, the
        !! category (x) and value (y) axes, the title (none when ""), the
        !! legend's position, the space between bar groups and the overlap
        !! of bars in percent of a bar's width, a doughnut's hole in percent,
        !! colours of the chart and plot areas, the text size and colours of
        !! points varied by category.
        integer :: kind = CHART_COLUMN, grouping = GROUP_CLUSTERED
        ! category labels; numbers (shown in the category axis's format) or text
        type(label_t), allocatable :: categories(:)
        logical :: numeric_categories = .false.
        type(series_t), allocatable :: series(:)
        type(axis_t) :: cat_axis, val_axis
        character(len=:), allocatable :: title
        integer :: legend = LEGEND_RIGHT
        integer :: gap = 150, overlap = 0, hole = 50
        integer :: area_fill = int(z'FFFFFF'), plot_fill = -1, area_line = -1
        real :: text_size = 10.0
        ! the plot area's place as laid out by hand (c:manualLayout): left,
        ! top, width and height in shares of the chart (-1: automatic)
        real :: plot(4) = -1.0
        logical :: vary_colors = .false.
        ! the theme's accent colours, in the order series take them
        integer :: palette(6) = [int(z'4472C4'), int(z'ED7D31'), int(z'A5A5A5'), int(z'FFC000'), &
            int(z'5B9BD5'), int(z'70AD47')]
    end type chart_t

    public :: series_color

contains

    integer function series_color(c, k) result(rgb)
        !! The colour series (or point) k takes: its own, else the palette's,
        !! with Office's luminance changes for every round past the sixth
        !! (60 %; 80 % + 20 %; 80 %; 60 % + 40 %; 50 %), applied to each
        !! channel.
        type(chart_t), intent(in) :: c
        integer, intent(in) :: k
        real, parameter :: LUM_MOD(5) = [0.6, 0.8, 0.8, 0.6, 0.5], LUM_OFF(5) = [0.0, 0.2, 0.0, 0.4, 0.0]
        integer :: base, round, ch(3), j
        base = c%palette(mod(k - 1, size(c%palette)) + 1)
        round = (k - 1) / size(c%palette)
        rgb = base
        if (round == 0) return
        round = mod(round - 1, 5) + 1
        ch = [ishft(base, -16), iand(ishft(base, -8), 255), iand(base, 255)]
        do j = 1, 3
            ch(j) = min(255, nint(ch(j) * LUM_MOD(round) + 255 * LUM_OFF(round)))
        end do
        rgb = ior(ior(ishft(ch(1), 16), ishft(ch(2), 8)), ch(3))
    end function series_color

end module fortdoc_chart

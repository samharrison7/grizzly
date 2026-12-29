module print_mod
    !! Lay out text as a table, for printing dataframes and columns.
    !!
    !! This only deals with text. column_mod turns values into cells, and dataframe_mod decides
    !! which columns there's room for. Widths are in characters, not bytes, by counting the
    !! bytes that start a UTF-8 character. Emoji and some languages have characters that are
    !! twice as wide, so tables with those can be slightly out.
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, ieee_is_finite
    use notebook_mod, only: IN_NOTEBOOK, show_html
    implicit none
    private

    public :: cells_t, table_t, rows_to_show, page_width, display_width, cut, is_style, default_style, write_table, &
        show_table, choose_format, real_text

    integer, parameter :: MAX_ROWS = 20         !! Longer tables are cut short
    integer, parameter :: SHORT_ROWS = 10       !! to this many
    integer, parameter :: MAX_WIDTH = 30        !! Longer text is cut
    integer, parameter :: PAGE = 100            !! Width of the table, if nothing else says
    integer, parameter :: HTML_PAGE = 200       !! The same for HTML, which can be scrolled
    integer, parameter :: DIGITS = 6            !! Significant figures
    character(*), parameter :: HEX = '0123456789abcdef'

    type :: text_t
        character(:), allocatable :: s
    end type

    type :: cells_t
        !! A column that's ready to print
        type(text_t) :: name, dtype
        type(text_t), allocatable :: rows(:)
        logical :: right = .false.              !! Align to the right, for numbers
        integer :: width = 0
      contains
        procedure :: set
    end type

    type :: table_t
        type(cells_t), allocatable :: columns(:)
        integer, allocatable :: show(:)         !! Which columns, with 0 for a gap
        integer, allocatable :: rows(:)         !! Which rows, with 0 for a gap
        character(5) :: style = 'box'
        character(:), allocatable :: footer
      contains
        procedure :: nlines
        procedure :: line
    end type

  contains

    ! ---- What to show ----

    pure logical function is_style(style)
        character(*), intent(in) :: style
        is_style = style == 'box' .or. style == 'plain' .or. style == 'html'
    end function

    pure function default_style(unit) result(style)
        !! The style to use if there isn't a choice. unit is where to print to, if it was given
        integer, intent(in), optional :: unit
        character(5) :: style
        style = 'box'
        if (IN_NOTEBOOK .and. .not. present(unit)) style = 'html'
    end function

    pure function rows_to_show(nrows, rows) result(which)
        !! Row numbers, with a 0 where some are left out. `rows` is the most to show, or
        !! everything if it's negative
        integer, intent(in) :: nrows
        integer, intent(in), optional :: rows
        integer, allocatable :: which(:)
        integer :: i, n, most

        most = MAX_ROWS
        n = SHORT_ROWS
        if (present(rows)) then
            most = merge(nrows, rows, rows < 0)
            n = most
        end if
        if (nrows <= most) then
            which = [(i, i = 1, nrows)]
        else
            which = [(i, i = 1, (n + 1) / 2), 0, (i, i = nrows - n/2 + 1, nrows)]
        end if
    end function

    integer function page_width(width, style)
        !! The most characters in a line. It's `width` if that's present (no limit if it's
        !! negative), then the COLUMNS environment variable, which HTML ignores
        integer, intent(in), optional :: width
        character(*), intent(in) :: style
        character(20) :: text
        integer :: stat

        if (present(width)) then
            page_width = merge(huge(1), width, width < 0)
            return
        end if
        page_width = merge(HTML_PAGE, PAGE, style == 'html')
        if (style == 'html') return
        call get_environment_variable('COLUMNS', text, status=stat)
        if (stat /= 0) return
        read(text, '(i20)', iostat=stat) page_width
        if (stat /= 0 .or. page_width < 1) page_width = PAGE
    end function

    ! ---- Text ----

    pure integer function display_width(s)
        !! How many characters are in some UTF-8 text
        character(*), intent(in) :: s
        integer :: i
        display_width = 0
        do i = 1, len(s)
            if (iand(ichar(s(i:i)), 192) /= 128) display_width = display_width + 1
        end do
    end function

    pure function cut(s, plain) result(t)
        !! Text that's safe to put in a table: on one line, and not too long
        character(*), intent(in) :: s
        logical, intent(in) :: plain
        character(:), allocatable :: t
        integer :: code, i, keep, n

        t = ''
        n = 0               ! Characters so far
        keep = 0            ! Length of t to keep if it's too long
        do i = 1, len(s)
            code = ichar(s(i:i))
            if (iand(code, 192) == 128) then
                t = t//s(i:i)
            else if (code < 32 .or. code == 127) then
                select case (code)
                case (9);     t = t//'\t'
                case (10);    t = t//'\n'
                case (13);    t = t//'\r'
                case default; t = t//'\x'//HEX(code/16+1:code/16+1)//HEX(mod(code, 16)+1:mod(code, 16)+1)
                end select
                n = n + merge(2, 4, any(code == [9, 10, 13]))
            else
                t = t//s(i:i)
                n = n + 1
            end if
            if (n > MAX_WIDTH) then
                t = t(:keep)//dots(plain)
                return
            end if
            if (n <= MAX_WIDTH - merge(3, 1, plain)) keep = len(t)
        end do
    end function

    pure function dots(plain) result(t)
        logical, intent(in) :: plain
        character(:), allocatable :: t
        t = '…'
        if (plain) t = '...'
    end function

    subroutine set(self, k, s)
        !! Set the text of row k
        class(cells_t), intent(inout) :: self
        integer, intent(in) :: k
        character(*), intent(in) :: s
        self%rows(k)%s = s
        self%width = max(self%width, display_width(s))
    end subroutine

    ! ---- Reals ----

    subroutine choose_format(x, decimals, scientific)
        !! How to show a column of reals, so that they all have the same number of decimals.
        !! There are enough for the significant figures of the largest, and at least three
        !! for the smallest
        real(real64), intent(in) :: x(:)
        integer, intent(out) :: decimals
        logical, intent(out) :: scientific
        integer :: i, exponent, figures, largest, smallest, most

        decimals = 1
        most = 1            ! Figures that the longest one needs
        largest = -huge(1)
        smallest = huge(1)
        do i = 1, size(x)
            if (.not. ieee_is_finite(x(i))) cycle
            if (.not. abs(x(i)) > 0) cycle
            call round_figures(x(i), exponent, figures)
            largest = max(largest, exponent)
            smallest = min(smallest, exponent)
            most = max(most, figures)
            decimals = max(decimals, figures - 1 - exponent)
        end do
        scientific = .false.
        if (smallest > largest) return          ! They're all zero
        scientific = largest > 9 .or. smallest < -5
        if (scientific) then
            decimals = most - 1
        else
            decimals = max(1, min(decimals, max(DIGITS - 1 - largest, 2 - smallest)))
        end if
    end subroutine

    subroutine round_figures(x, exponent, figures, mantissa)
        !! The power of ten of x once it's rounded, and how many figures it then has
        real(real64), intent(in) :: x
        integer, intent(out) :: exponent, figures
        character(DIGITS+2), intent(out), optional :: mantissa      !! Such as -1.23450
        character(DIGITS+8) :: text

        write(text, '(es14.5e4)') x
        read(text(DIGITS+4:), '(i5)') exponent
        figures = DIGITS
        do while (figures > 1 .and. text(figures+2:figures+2) == '0')
            figures = figures - 1
        end do
        if (present(mantissa)) mantissa = text(:DIGITS+2)
    end subroutine

    function real_text(x, decimals, scientific) result(s)
        !! x in the format from choose_format
        real(real64), intent(in) :: x
        integer, intent(in) :: decimals
        logical, intent(in) :: scientific
        character(:), allocatable :: s
        character(DIGITS+2) :: mantissa
        character(40) :: text
        integer :: exponent, figures, n

        if (ieee_is_nan(x)) then
            s = 'NaN'
        else if (.not. ieee_is_finite(x)) then
            s = 'Infinity'
            if (x < 0) s = '-Infinity'
        else if (scientific) then
            call round_figures(x, exponent, figures, mantissa)
            n = 2 + decimals + merge(1, 0, decimals > 0)
            write(text, '(a,a,i0.2)') mantissa(:n), merge('e-', 'e+', exponent < 0), abs(exponent)
            s = trim(adjustl(text))
        else
            write(text, '(f40.'//achar(iachar('0') + decimals)//')') x
            s = trim(adjustl(text))
        end if
    end function

    ! ---- The table ----

    integer function nlines(self)
        !! How many lines there are, including the footer
        class(table_t), intent(in) :: self
        nlines = 1
        if (size(self%show) == 0) return
        select case (self%style)
        case ('plain'); nlines = size(self%rows) + 2
        case ('html');  nlines = size(self%rows) + 5
        case default;   nlines = size(self%rows) + 6
        end select
    end function

    function line(self, k) result(s)
        !! Line k of the table
        class(table_t), intent(in) :: self
        integer, intent(in) :: k
        character(:), allocatable :: s
        integer :: header

        if (self%style == 'html') then
            s = html_line(self, k)
        else if (k == self%nlines()) then
            s = self%footer
        else if (self%style == 'plain') then
            s = trim(cells_line(self, k - 1))
        else
            header = 4
            if (k == 1) then
                s = rule(self, '┌', '┬', '┐')
            else if (k == header) then
                s = rule(self, '├', '┼', '┤')
            else if (k == self%nlines() - 1) then
                s = rule(self, '└', '┴', '┘')
            else if (k < header) then
                s = cells_line(self, k - 3)
            else
                s = cells_line(self, k - header)
            end if
        end if
    end function

    function html_line(self, k) result(s)
        !! Line k of the table as HTML. The styles are here, not in a stylesheet, as notebooks
        !! have their own and it would clash
        type(table_t), intent(in) :: self
        integer, intent(in) :: k
        character(:), allocatable :: s
        integer :: c, j, row

        row = k - 3
        if (k == self%nlines()) then
            s = '<p>'//escaped(self%footer)//'</p>'
        else if (k == 1) then
            s = '<table class="dataframe" cellpadding="5">'   ! As in Pandas, so that themes know it
        else if (k == 3) then
            s = '<tbody>'
        else if (row > size(self%rows)) then
            s = '</tbody></table>'
        else
            s = '<tr>'
            if (k == 2) s = '<thead><tr>'
            do j = 1, size(self%show)
                c = self%show(j)
                if (c == 0) then
                    s = s//merge('<th>', '<td>', k == 2)//'…'//merge('</th>', '</td>', k == 2)
                    cycle
                end if
                s = s//merge('<th', '<td', k == 2)//' style="text-align: '
                if (self%columns(c)%right) then
                    s = s//'right">'
                else
                    s = s//'left">'
                end if
                if (k == 2) then
                    s = s//escaped(self%columns(c)%name%s)//'<br><small style="font-weight: normal">'// &
                        escaped(self%columns(c)%dtype%s)//'</small></th>'
                else if (self%rows(row) == 0) then
                    s = s//'…</td>'
                else
                    s = s//escaped(self%columns(c)%rows(row)%s)//'</td>'
                end if
            end do
            s = s//'</tr>'
            if (k == 2) s = s//'</thead>'
        end if
    end function

    pure function escaped(text) result(s)
        !! Text that's safe to put in HTML
        character(*), intent(in) :: text
        character(:), allocatable :: s
        integer :: i
        s = ''
        do i = 1, len(text)
            select case (text(i:i))
            case ('&');   s = s//'&amp;'
            case ('<');   s = s//'&lt;'
            case ('>');   s = s//'&gt;'
            case default; s = s//text(i:i)
            end select
        end do
    end function

    function rule(self, left, middle, right) result(s)
        !! A line between or around rows
        class(table_t), intent(in) :: self
        character(*), intent(in) :: left, middle, right
        character(:), allocatable :: s
        integer :: j, width

        s = left
        do j = 1, size(self%show)
            width = 1
            if (self%show(j) > 0) width = self%columns(self%show(j))%width
            if (j > 1) s = s//middle
            s = s//repeat('─', width + 2)
        end do
        s = s//right
    end function

    function cells_line(self, i) result(s)
        !! The i-th row that's shown. In a box, -1 is the names and 0 is the types. If it's
        !! plain, 0 is the names
        class(table_t), intent(in) :: self
        integer, intent(in) :: i
        character(:), allocatable :: s
        integer :: j, c
        logical :: plain

        plain = self%style == 'plain'
        s = ''
        do j = 1, size(self%show)
            c = self%show(j)
            if (plain) then
                if (j > 1) s = s//'  '
            else
                s = s//'│ '
            end if
            if (c == 0) then
                if (i == 0 .and. .not. plain) then
                    s = s//' '
                else
                    s = s//dots(plain)
                end if
            else if (i > 0) then
                if (self%rows(i) == 0) then
                    s = s//aligned(dots(plain), self%columns(c))
                else
                    s = s//aligned(self%columns(c)%rows(i)%s, self%columns(c))
                end if
            else if (i == 0 .and. .not. plain) then
                s = s//aligned(self%columns(c)%dtype%s, self%columns(c))
            else
                s = s//aligned(self%columns(c)%name%s, self%columns(c))
            end if
            if (.not. plain) s = s//' '
        end do
        if (.not. plain) s = s//'│'
    end function

    function aligned(text, column) result(s)
        character(*), intent(in) :: text
        type(cells_t), intent(in) :: column
        character(:), allocatable :: s
        integer :: space
        space = max(0, column%width - display_width(text))
        if (column%right) then
            s = repeat(' ', space)//text
        else
            s = text//repeat(' ', space)
        end if
    end function

    subroutine show_table(table)
        !! Show a table as HTML in a notebook
        type(table_t), intent(in) :: table
        character(:), allocatable :: html, line, tmp
        integer :: k, n

        n = 0
        allocate(character(len=10000) :: html)
        do k = 1, table%nlines()
            line = table%line(k)
            if (n + len(line) > len(html)) then
                allocate(character(len=2*(n + len(line))) :: tmp)
                tmp(:n) = html(:n)
                call move_alloc(tmp, html)
            end if
            html(n+1:n+len(line)) = line
            n = n + len(line)
        end do
        call show_html(html(:n))
    end subroutine

    subroutine write_table(table, unit, iotype, iostat, iomsg)
        !! Write a table to a unit. `iotype` is only for a write(formatted) procedure, which
        !! can't end its last line
        type(table_t), intent(in) :: table
        integer, intent(in) :: unit
        character(*), intent(in), optional :: iotype
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        integer :: k, n

        iostat = 0
        n = table%nlines()
        if (present(iotype)) then
            ! Some compilers put a space before the first line, so start another one
            if (iotype == 'LISTDIRECTED') write(unit, '(/)', iostat=iostat, iomsg=iomsg)
            do k = 1, n - 1
                if (iostat /= 0) return
                write(unit, '(a,/)', iostat=iostat, iomsg=iomsg) table%line(k)
            end do
            if (iostat == 0) write(unit, '(a)', iostat=iostat, iomsg=iomsg) table%line(n)
        else
            do k = 1, n
                if (iostat /= 0) return
                write(unit, '(a)', iostat=iostat, iomsg=iomsg) table%line(k)
            end do
        end if
    end subroutine

end module

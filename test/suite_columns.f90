module suite_columns
    !! Columns, and dataframes made from them
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64, sp => real32, dp => real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, ieee_negative_inf, ieee_quiet_nan, ieee_value
    use testdrive, only: error_type, new_unittest, unittest_type
    use grizzly
    use helpers, only: check, example, from_csv, identical, ids, same, LF
    implicit none
    private
    public :: collect_columns

  contains

    subroutine collect_columns(tests)
        !! List the tests in this suite
        type(unittest_type), allocatable, intent(out) :: tests(:)
        tests = [ &
            new_unittest('columns', test_columns), &
            new_unittest('get', test_get), &
            new_unittest('get_errors', test_get_errors), &
            new_unittest('view', test_view), &
            new_unittest('print', test_print), &
            new_unittest('print_reals', test_print_reals), &
            new_unittest('dataframe_errors', test_dataframe_errors), &
            new_unittest('names', test_names), &
            new_unittest('in_place', test_in_place), &
            new_unittest('copies', test_copies), &
            new_unittest('drop_nulls', test_drop_nulls), &
            new_unittest('head_tail', test_head_tail), &
            new_unittest('concat', test_concat)]
    end subroutine

    subroutine test_columns(error)
        !! The buffers should be exactly as Arrow specifies
        type(error_type), allocatable, intent(out) :: error
        type(column_t) :: c, t
        integer :: i

        c = column_t(['a  ', 'bcd', '   ', 'ef '], 'x', valid=[.true., .true., .true., .false.])
        call check(error, all(c%offsets == [0, 1, 4, 4, 4]), 'string offsets')
        call check(error, c%chars == 'abcd' .and. len(c%chars) == 4, 'string bytes')
        call check(error, size(c%validity) == 1 .and. c%validity(1) == 7_int8, 'validity bits')
        call check(error, c%null_count == 1, 'null count')
        call check(error, .not. allocated(c%i32) .and. .not. allocated(c%r64), 'only one storage allocated')

        c = column_t([(i, i=1,10)], 'x', valid=[(mod(i, 9) /= 0, i=1,10)])
        call check(error, c%validity(1) == -1_int8 .and. c%validity(2) == 2_int8, 'validity across bytes')
        c = column_t([1, 2], 'x', valid=[.true., .true.])
        call check(error, .not. allocated(c%validity), 'no bitmap without nulls')

        c = column_t(['a  ', 'bcd', '   ', 'ef '], 'x', valid=[.true., .true., .true., .false.])
        call c%take([4, 2, 2], t)
        call check(error, t%chars == 'bcdbcd' .and. all(t%offsets == [0, 0, 3, 6]), 'take strings')
        call check(error, .not. t%is_valid(1) .and. t%is_valid(2), 'take nulls')
        call c%take([integer ::], t)
        call check(error, t%nrows == 0 .and. len(t%chars) == 0, 'take nothing')
    end subroutine

    subroutine test_get(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df
        integer(int32), allocatable :: i4(:)
        integer(int64), allocatable :: i8(:)
        real(sp), allocatable :: r4(:)
        real(dp), allocatable :: r8(:)
        logical, allocatable :: l(:), valid(:)
        character(:), allocatable :: s(:)

        df = example()
        call check(error, all(df%shape == [4, 4]), 'shape')
        call check(error, df%columns(3)%name == 'river', 'column order is kept')
        call df%get('id', i4);    call check(error, all(i4 == [1, 2, 3, 4]), 'get int32')
        call df%get('id', i8);    call check(error, all(i8 == [1, 2, 3, 4]), 'get int32 as int64')
        call df%get('id', r8);    call check(error, all(r8 == [1, 2, 3, 4]), 'get int32 as real64')
        call df%get('tidal', l);  call check(error, all(l .eqv. [.true., .false., .true., .true.]), 'get logical')
        call df%get('river', s);  call check(error, len(s) == 6 .and. s(2) == 'Wye', 'get strings')
        call df%get('flow', r8);  call check(error, r8(1) == 0.5_dp .and. ieee_is_nan(r8(3)), 'null real is NaN')
        call df%get('flow', r4, valid=valid)
        call check(error, r4(4) == 3.5 .and. .not. valid(3) .and. count(valid) == 3, &
                   'get real64 as real32, with valid')

        df = dataframe_t([column_t([1, 2], 'a', valid=[.false., .true.])])
        call df%get('a', i4, valid=valid)
        call check(error, i4(1) == 0 .and. .not. valid(1) .and. valid(2), 'null integers with valid')
    end subroutine

    subroutine test_get_errors(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df
        integer, allocatable :: i4(:)
        real(sp), allocatable :: r4(:)
        character(:), allocatable :: s(:)
        character(200) :: msg
        integer :: stat

        df = dataframe_t([column_t([huge(1_int64), 1_int64], 'big'), column_t([1e300_dp, 0.0_dp], 'huge'), &
                          column_t([1, 2], 'gap', valid=[.true., .false.])])
        call df%get('nope', i4, stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. msg == 'no column called "nope"', 'missing column')
        call df%get('big', i4, stat=stat);  call check(error, stat /= 0 .and. .not. allocated(i4), 'int32 overflow')
        call df%get('huge', r4, stat=stat); call check(error, stat /= 0, 'real32 overflow')
        call df%get('huge', i4, stat=stat); call check(error, stat /= 0, 'real as integer')
        call df%get('big', s, stat=stat);   call check(error, stat /= 0, 'integer as string')
        call df%get('gap', i4, stat=stat);  call check(error, stat /= 0, 'null integers without valid')
        call df%get('gap', r4, stat=stat);  call check(error, stat == 0, 'stat is reset')
    end subroutine

    subroutine test_view(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t), target :: df
        real(dp), pointer :: x(:)
        integer, pointer :: i(:)
        integer(int64), pointer :: i8(:)
        logical, pointer :: l(:)
        logical, allocatable :: valid(:)
        real(dp), allocatable :: copy(:)
        integer :: stat

        df = example()
        call df%view('id', i)
        call check(error, same(i, [1, 2, 3, 4]), 'view integers')
        call check(error, associated(i, df%columns(1)%i32), 'view does not copy')
        call df%view('flow', x, valid=valid)
        call check(error, .not. valid(3) .and. count(valid) == 3, 'view with nulls')
        x = x * 2
        call df%get('flow', copy)
        call check(error, copy(4) == 7.0_dp .and. ieee_is_nan(copy(3)), 'write through a view')
        call df%view('tidal', l);             call check(error, count(l) == 3, 'view logicals')
        call df%view('flow', x, stat=stat)
        call check(error, stat /= 0 .and. .not. associated(x), 'view nulls without valid')
        call df%view('id', i8, stat=stat)
        call check(error, stat /= 0 .and. .not. associated(i8), 'view as wrong type')
        call df%view('nope', i, stat=stat);   call check(error, stat /= 0, 'view missing column')
    end subroutine

    function printed(df, rows, width, style) result(text)
        !! What df%print writes, with | instead of the vertical lines
        type(dataframe_t), intent(in) :: df
        integer, intent(in), optional :: rows, width
        character(*), intent(in), optional :: style
        character(:), allocatable :: text
        character(1000) :: line
        integer :: unit, ios, i
        open(newunit=unit, file='grizzly_print.txt', status='replace', recl=1000)
        if (present(width)) then
            call df%print(rows, width, style, unit)
        else
            call df%print(rows, 100, style, unit)
        end if
        rewind(unit)
        text = ''
        do
            read(unit, '(a)', iostat=ios) line
            if (ios /= 0) exit
            do
                i = index(line, '│')
                if (i == 0) exit
                line = line(:i-1)//'|'//line(i+len('│'):)
            end do
            text = text//trim(line)//LF
        end do
        close(unit, status='delete')
    end function

    subroutine test_print(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, wide
        character(:), allocatable :: text
        character(80) :: name
        integer :: stat, i, unit

        df = example()
        text = printed(df)
        call check(error, text == &
          '┌───────┬────────┬────────┬─────────┐'//LF// &
          '|    id |   flow | river  | tidal   |'//LF// &
          '| int32 | real64 | string | logical |'//LF// &
          '├───────┼────────┼────────┼─────────┤'//LF// &
          '|     1 |    0.5 | Thames | true    |'//LF// &
          '|     2 |    1.5 | Wye    | false   |'//LF// &
          '|     3 |   null | Severn | true    |'//LF// &
          '|     4 |    3.5 | Wye    | true    |'//LF// &
          '└───────┴────────┴────────┴─────────┘'//LF// &
          '[4 rows x 4 columns]'//LF, 'a whole table: '//LF//text)
        text = printed(df, rows=3, width=19, style='plain')
        call check(error, text == &
          ' id  ...  tidal'//LF// &
            '  1  ...  true'//LF// &
            '  2  ...  false'//LF// &
            '...  ...  ...'//LF// &
            '  4  ...  true'//LF// &
            '[4 rows x 4 columns]'//LF, 'cut short, in plain style: '//LF//text)
        call check(error, index(printed(df, width=1), '|    id | … |') > 0, 'at least one column')

        ! There's room for b but not the wide column before it
        wide = dataframe_t([column_t([1], 'a'), column_t(['12345678901234567890'], 'x'), column_t([1], 'b'), &
                            column_t([1], 'c')])
        call check(error, index(printed(wide, width=36), '|     a | … |     b |     c |') > 0, 'try both ends')

        wide = dataframe_t([column_t([(i, i=1,21)], 'i')])
        text = printed(wide)
        call check(error, index(text, '|     5 |'//LF//'|     … |'//LF//'|    17 |') > 0, 'the first and last rows')
        call check(error, index(printed(wide, rows=-1), '|    11 |') > 0, 'every row')
        call check(error, index(printed(wide%filter(col('i') < 21)), '|    11 |') > 0, '20 rows are all shown')
        call check(error, index(printed(wide%filter(col('i') > 21)), '[0 rows x 1 column]') > 0, 'no rows')

        df = from_csv('s'//LF//'Severn é'//LF//'"two'//LF//'lines"'//LF//'123456789012345678901234567890é'//LF// &
                      '12345678901234567890123456789é'//LF)
        text = printed(df)
        call check(error, index(text, '| Severn é                       |') > 0, 'count characters, not bytes')
        call check(error, index(text, '| two\nlines                     |') > 0, 'new lines')
        call check(error, index(text, '| 12345678901234567890123456789… |') > 0, 'cut long text')
        call check(error, index(text, '| 12345678901234567890123456789é |') > 0, 'only cut what is too long')
        call check(error, index(printed(df, style='plain'), LF//'123456789012345678901234567...'//LF) > 0, &
                   'cut long text in plain style')

        ! describe fits with 100,000 rows and values in the thousands. With a longer name, only std
        ! is left out
        df = dataframe_t([column_t([(1000 + mod(i * 7919_int64, 100003_int64) / 13.0_dp, i = 1, 100000)], 'flow')])
        text = printed(df%describe())
        call check(error, index(text, ' std ') > 0 .and. index(text, '…') == 0, 'all of describe: '//LF//text)
        df = df%rename('flow', 'river_flow')
        text = printed(df%describe())
        call check(error, index(text, '|    mean | … |     min |') > 0, 'describe without std: '//LF//text)

        df = dataframe_t([column_t(['a<b & c>d', 'x        '], 'name'), column_t([1.5_dp, 2.25_dp], 'x & y', &
                                                                                 valid=[.true., .false.])])
        text = printed(df, style='html')
        call check(error, text == '<table class="dataframe" cellpadding="5">'//LF// &
            '<thead><tr><th style="text-align: left">name<br><small style="font-weight: normal">string</small></th>'// &
            '<th style="text-align: right">x &amp; y<br><small style="font-weight: normal">real64</small></th>'// &
            '</tr></thead>'//LF//'<tbody>'//LF// &
            '<tr><td style="text-align: left">a&lt;b &amp; c&gt;d</td><td style="text-align: right">1.5</td></tr>'//LF// &
            '<tr><td style="text-align: left">x</td><td style="text-align: right">null</td></tr>'//LF// &
            '</tbody></table>'//LF//'<p>[2 rows x 2 columns]</p>'//LF, 'html: '//LF//text)
        text = printed(wide, rows=2, style='html')
        call check(error, index(text, '1</td></tr>'//LF//'<tr><td style="text-align: right">…</td></tr>'//LF) > 0, &
                   'html with rows left out: '//LF//text)
        text = printed(example(), width=1, style='html')
        call check(error, index(text, '</th><th>…</th></tr>') > 0 .and. index(text, '1</td><td>…</td></tr>') > 0, &
                   'html with columns left out: '//LF//text)

        call df%print(style='fancy', stat=stat)
        call check(error, stat /= 0, 'unknown style')

        ! As used in most programs. The name is on the third line, as the first is blank
        df = example()
        open(newunit=unit, file='grizzly_print.txt', status='replace', recl=1000)
        write(unit, *) df
        write(unit, *) df%columns(2)
        rewind(unit)
        read(unit, '(//,a)') name
        call check(error, index(name, '│    id │') == 1, 'write(unit, *)')
        close(unit, status='delete')
        print *, df%columns(2)
    end subroutine

    subroutine test_print_reals(error)
        !! All of a column has the same number of decimals
        type(error_type), allocatable, intent(out) :: error
        character(:), allocatable :: text
        text = numbers([2.5_dp, 7.25_dp, 0.0_dp])
        call check(error, text == '2.50 7.25 0.00', 'as many as needed: '//text)
        text = numbers([1.0_dp, 20.0_dp, -3.0_dp])
        call check(error, text == '1.0 20.0 -3.0', 'always one: '//text)
        text = numbers([1234567.891_dp, 1.0_dp])
        call check(error, text == '1234567.9 1.0', 'large: '//text)
        text = numbers([1234.5678_dp, 0.123456_dp])
        call check(error, text == '1234.568 0.123', 'different sizes: '//text)
        text = numbers([999999.96_dp, 1.0_dp])
        call check(error, text == '1000000.0 1.0', 'rounded up: '//text)
        text = numbers([1.5e20_dp, -1.0_dp])
        call check(error, text == '1.5e+20 -1.0e+00', 'very large: '//text)
        text = numbers([1e-300_dp, 0.0_dp])
        call check(error, text == '1e-300 0e+00', 'very small: '//text)
        text = numbers([huge(1.0_dp), 1.0_dp])
        call check(error, text == '1.79769e+308 1.00000e+00', 'the largest: '//text)
        text = numbers([ieee_value(1.0_dp, ieee_quiet_nan), ieee_value(1.0_dp, ieee_negative_inf), 0.5_dp])
        call check(error, text == 'NaN -Infinity 0.5', 'not finite: '//text)

      contains

        function numbers(x) result(text)
            !! The values as they're printed, with one space between them
            real(dp), intent(in) :: x(:)
            character(:), allocatable :: text, all
            integer :: i, k
            all = printed(dataframe_t([column_t(x, 'x')]), style='plain')
            all = all(index(all, LF)+1:index(all, '[')-1)
            text = ''
            do i = 1, size(x)
                k = index(all, LF)
                text = text//trim(adjustl(all(:k-1)))//' '
                all = all(k+1:)
            end do
            text = trim(text)
        end function

    end subroutine

    subroutine test_dataframe_errors(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df
        integer :: stat
        df = dataframe_t([column_t([1, 2], 'a'), column_t([1, 2, 3], 'b')], stat)
        call check(error, stat /= 0, 'columns of different lengths')
        df = dataframe_t([column_t([1, 2], 'a'), column_t([1, 2], 'a')], stat)
        call check(error, stat /= 0, 'duplicate names')
        df = dataframe_t([column_t ::], stat)
        call check(error, stat /= 0, 'no columns')
    end subroutine

    subroutine test_names(error)
        !! names, drop and rename
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, out, none
        character(:), allocatable :: names(:)
        character(200) :: msg
        integer :: stat

        df = example()
        names = df%names()
        call check(error, size(names) == 4 .and. len(names) == 5, 'size of names')
        call check(error, all(names == ['id   ', 'flow ', 'river', 'tidal']), 'names')
        call check(error, size(none%names()) == 0, 'names of an empty dataframe')

        call check(error, identical(df%drop('flow, tidal'), df%select('id,river')), 'drop a list')
        call check(error, identical(df%drop(['flow ', 'tidal']), df%select('id,river')), 'drop an array')
        out = df%drop('x', stat, msg)
        call check(error, stat /= 0 .and. index(msg, '"x"') > 0, 'drop a missing column')
        out = df%drop(df%names(), stat, msg);   call check(error, stat /= 0, 'drop every column')
        out = df%drop('id', stat, msg);         call check(error, stat == 0, 'stat is zero if it works')

        out = df%rename('flow', 'discharge')
        call check(error, out%column_index('discharge') == 2 .and. out%column_index('flow') == 0, 'rename')
        call check(error, df%column_index('flow') == 2, 'the original is unchanged')
        call check(error, identical(out%rename('discharge', 'flow'), df), 'rename keeps the data')
        out = df%rename(['id  ', 'flow'], ['flow', 'id  '])
        call check(error, out%column_index('flow') == 1 .and. out%column_index('id') == 2, 'swap names')
        out = df%rename('x', 'y', stat, msg);       call check(error, stat /= 0, 'rename a missing column')
        out = df%rename('id', 'flow', stat, msg);   call check(error, stat /= 0, 'rename to an existing name')
        out = df%rename('id', ' ', stat, msg);      call check(error, stat /= 0, 'rename to nothing')
        out = df%rename(['id', 'id'], ['a', 'b'], stat, msg)
        call check(error, stat /= 0, 'rename twice')
        out = df%rename(['id'], ['a', 'b'], stat, msg)
        call check(error, stat /= 0, 'rename with too many names')
    end subroutine

    subroutine test_in_place(error)
        !! add_columns, keep_columns, drop_columns and rename_columns should give the same as the
        !! functions that make a copy, and change nothing if there's an error
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, none
        type(dataframe_t), target :: large
        type(expr_t) :: new(2)
        type(column_t) :: columns(2), blank(1)
        integer, parameter :: N = 100000
        integer, pointer :: before(:), after(:)
        integer :: i, stat(12)

        new = [col('id') * 2 .as. 'double', col('flow') + 1 .as. 'flow']      ! One replaces a column
        df = example()
        call df%add_columns(new)
        call check(error, identical(df, reshaped(new)) .and. all(df%shape == [4, 5]), 'add expressions')
        columns(1) = column_t(['a', 'b', 'c', 'd'], 'river')
        columns(2) = column_t([1, 2, 3, 4], 'n', valid=[.true., .false., .true., .true.])
        df = example()
        call df%add_columns(columns)
        call check(error, identical(df, with_these(columns)), 'add columns')
        call check(error, columns(1)%name == 'river' .and. columns(1)%nrows == 4, 'the new columns are copied')
        call none%add_columns(columns)
        call check(error, identical(none, dataframe_t(columns)), 'add columns to an empty dataframe')

        df = example()
        call df%keep_columns('tidal,id')
        call check(error, identical(df, selected('tidal,id')) .and. all(df%shape == [4, 2]), 'keep a list')
        df = example()
        call df%keep_columns(['flow ', 'river'])
        call check(error, identical(df, selected('flow,river')), 'keep an array')
        df = example()
        call df%drop_columns('flow, tidal')
        call check(error, identical(df, selected('id,river')), 'drop a list')
        df = example()
        call df%drop_columns(['river'])
        call check(error, identical(df, selected('id,flow,tidal')), 'drop an array')
        call df%rename_columns('id', 'number')
        call check(error, df%column_index('number') == 1 .and. df%column_index('id') == 0, 'rename')
        call df%rename_columns(['number', 'flow  '], ['flow  ', 'number'])
        call check(error, df%column_index('flow') == 1 .and. df%column_index('number') == 2, 'swap names')

        df = example()
        stat = 0
        call df%add_columns([col('id') .as. 'a', col('nope') .as. 'b'], stat(1))
        call df%add_columns([col('id') + 1], stat(2))
        call df%add_columns([column_t([1, 2], 'short')], stat(3))
        call df%add_columns(blank, stat(4))
        call df%keep_columns('id,nope', stat(5))
        call df%keep_columns('id,id', stat(6))
        call df%drop_columns('nope', stat(7))
        call df%drop_columns(df%names(), stat(8))
        call df%rename_columns('nope', 'a', stat(9))
        call df%rename_columns('id', 'flow', stat(10))
        call df%rename_columns(['id   ', 'river'], ['a', 'a'], stat(11))
        call df%rename_columns('id', ' ', stat(12))
        call check(error, all(stat /= 0), 'errors')
        call check(error, identical(df, example()), 'nothing changes if there is an error')
        call df%drop_columns('id', stat(1))
        call check(error, stat(1) == 0, 'stat is zero if it works')

        blank(1) = column_t([(i, i=1,N)], 'id')
        large = dataframe_t(blank)
        call large%view('id', before)
        call large%add_columns([col('id') * 2 .as. 'double'])
        call large%rename_columns('id', 'number')
        call large%drop_columns('double')
        call large%view('number', after)
        call check(error, associated(before, after), 'the data stays where it is')

      contains

        function reshaped(new) result(out)
            type(expr_t), intent(in) :: new(:)
            type(dataframe_t) :: out
            out = example()
            out = out%with_columns(new)
        end function

        function with_these(new) result(out)
            type(column_t), intent(in) :: new(:)
            type(dataframe_t) :: out
            out = example()
            out = out%with_columns(new)
        end function

        function selected(names) result(out)
            character(*), intent(in) :: names
            type(dataframe_t) :: out
            out = example()
            out = out%select(names)
        end function
    end subroutine

    subroutine test_copies(error)
        !! Copies are shared between threads by column or by row, depending on how many there are
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: ROWS(4) = [10, 3000, 60000, 60000], COLS(4) = [70, 70, 70, 3]
        type(dataframe_t) :: df, out
        type(column_t), allocatable :: columns(:)
        integer, allocatable :: x(:)
        character(8), allocatable :: text(:)
        character(8) :: name
        integer :: i, j, k

        do k = 1, size(ROWS)
            x = [(i, i=1,ROWS(k))]
            allocate(text(ROWS(k)), columns(COLS(k)))
            do i = 1, ROWS(k)
                write(text(i), '(i0)') i * 7
            end do
            do j = 1, COLS(k)
                write(name, '(a,i0)') 'c', j
                select case (mod(j, 3))
                case (0); columns(j) = column_t(x * j, name)
                case (1); columns(j) = column_t(real(x, dp) / j, name, valid=mod(x, j + 1) /= 0)
                case (2); columns(j) = column_t(text, name, valid=mod(x, j + 3) /= 0)
                end select
            end do
            df = dataframe_t(columns)
            do j = 1, COLS(k)
                call check(error, same_column(df, j, columns(j)), 'dataframe_t')
            end do
            out = df%with_columns([lit(1) .as. 'new', lit(2) .as. 'c2'])
            call check(error, out%ncols == COLS(k) + 1, 'with_columns')
            do j = 1, COLS(k)
                if (j /= 2) call check(error, same_column(out, j, columns(j)), 'with_columns')
            end do
            out = df%drop('c1')
            do j = 2, COLS(k)
                call check(error, same_column(out, j - 1, columns(j)), 'drop')
            end do
            out = concat([df, df])
            call check(error, out%nrows == 2 * ROWS(k), 'concat')
            call check(error, identical(out%filter([(i <= ROWS(k), i=1,2*ROWS(k))]), df), 'concat, first half')
            call check(error, identical(out%filter([(i > ROWS(k), i=1,2*ROWS(k))]), df), 'concat, second half')
            deallocate(text, columns)
        end do

      contains

        logical function same_column(df, j, column)
            type(dataframe_t), intent(in) :: df
            integer, intent(in) :: j
            type(column_t), intent(in) :: column
            type(dataframe_t) :: a, b
            allocate(a%columns(1), b%columns(1))
            a%columns(1) = df%columns(j)
            b%columns(1) = column
            a%ncols = 1
            b%ncols = 1
            same_column = identical(a, b)
        end function
    end subroutine

    subroutine test_head_tail(error)
        !! The first and last rows, including nulls and strings, which don't start at a multiple of 8
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, none, out
        integer, allocatable :: id(:)
        character(12), allocatable :: text(:)
        integer :: i, n

        id = [(i, i=1,20)]
        allocate(text(size(id)))
        do i = 1, size(id)
            write(text(i), '(a, i0)') repeat('x', mod(i, 5)), i
        end do
        df = dataframe_t([column_t(id, 'id'), column_t(text, 'text'), &
            column_t(real(id, dp), 'x', valid=mod(id, 3) /= 0), column_t(mod(id, 2) == 0, 'even')])

        do n = 0, 20
            call check(error, identical(df%head(n), df%filter(id <= n)), 'head')
            call check(error, identical(df%tail(n), df%filter(id > 20 - n)), 'tail')
            if (n == 0) cycle
            call check(error, identical(df%head(-n), df%filter(id <= 20 - n)), 'all but the last')
            call check(error, identical(df%tail(-n), df%filter(id > n)), 'all but the first')
        end do
        call check(error, same(ids(df%head()), [1, 2, 3, 4, 5]), 'head is 5 rows by default')
        call check(error, same(ids(df%tail()), [16, 17, 18, 19, 20]), 'tail is 5 rows by default')
        call check(error, identical(df%head(21), df), 'head of more rows than there are')
        call check(error, identical(df%tail(huge(1)), df), 'tail of more rows than there are')
        out = df%head(0)
        call check(error, out%nrows == 0 .and. out%ncols == 4, 'no rows, but still the columns')
        out = df%head(-huge(1) - 1)
        call check(error, out%nrows == 0 .and. out%ncols == 4, 'all but more rows than there are')
        out = df%tail(-21)
        call check(error, out%nrows == 0 .and. out%ncols == 4, 'all but more rows than there are, from the end')
        out = none%head()
        call check(error, out%nrows == 0 .and. out%ncols == 0, 'head of an empty dataframe')
        out = none%tail(-1)
        call check(error, out%nrows == 0 .and. out%ncols == 0, 'tail of an empty dataframe')
    end subroutine

    subroutine test_drop_nulls(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, out, none
        type(column_t) :: columns(3)
        integer, parameter :: N = 200000
        integer, allocatable :: x(:)
        logical, allocatable :: a(:), b(:)
        character(200) :: msg
        integer :: i, stat

        df = from_csv('id,a,b'//LF//'1,2,x'//LF//'2,,y'//LF//'3,4,'//LF//'4,,'//LF)
        call check(error, same(ids(df%drop_nulls()), [1]), 'any column')
        call check(error, same(ids(df%drop_nulls('a')), [1, 3]), 'one column')
        call check(error, same(ids(df%drop_nulls('a,b')), [1]), 'a list')
        call check(error, same(ids(df%drop_nulls(['b', 'a'])), [1]), 'an array')
        call check(error, same(ids(df%drop_nulls('id')), [1, 2, 3, 4]), 'no nulls to drop')
        out = df%drop_nulls('x', stat, msg);            call check(error, stat /= 0, 'missing column')
        out = none%drop_nulls(stat=stat, errmsg=msg);   call check(error, stat /= 0, 'empty dataframe')
        out = df%drop_nulls(stat=stat, errmsg=msg);     call check(error, stat == 0, 'stat is zero if it works')

        x = [(i, i=1,N)]
        a = mod(x, 3) /= 0
        b = mod(x, 7) /= 0
        columns(1) = column_t(x, 'id')
        columns(2) = column_t(x, 'a', a)
        columns(3) = column_t(x, 'b', b)
        df = dataframe_t(columns)
        call check(error, same(ids(df%drop_nulls()), pack(x, a .and. b)), 'many rows')
    end subroutine

    subroutine test_concat(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, out, frames(3), none
        type(column_t) :: c(1)
        real(dp), allocatable :: x(:)
        integer(int64), allocatable :: k(:)
        character(:), allocatable :: s(:)
        logical, allocatable :: valid(:)
        character(200) :: msg
        integer :: i, stat

        df = example()
        frames(1) = df%filter(col('id') <= 1)
        frames(2) = df%filter(col('id') > 1 .and. col('id') < 4)
        frames(3) = df%filter(col('id') == 4)
        call check(error, identical(concat(frames), df), 'put the parts back together')
        call check(error, frames(2)%nrows == 2, 'the parts are unchanged')
        call check(error, identical(concat(frames(2:2)), frames(2)), 'only one')
        frames(2) = frames(2)%select('tidal,flow,id,river')
        call check(error, identical(concat(frames), df), 'columns in a different order')
        frames(2) = df%filter(col('id') > 100)
        out = concat(frames)
        call check(error, same(ids(out), [1, 4]), 'one with no rows')

        ! Different types
        frames(1) = from_csv('x,s'//LF//'1,'//LF//',')
        frames(2) = from_csv('x,s'//LF//'2.5,a'//LF)
        frames(3) = from_csv('x,s'//LF//'3,bc'//LF)
        out = concat(frames)
        call out%get('x', x, valid)
        call check(error, out%columns(1)%dtype == DT_REAL64 .and. all(x([1, 3, 4]) == [1.0_dp, 2.5_dp, 3.0_dp]), &
                   'integers and reals')
        call check(error, all(valid .eqv. [.true., .false., .true., .true.]), 'nulls in different types')
        call out%get('s', s, valid)
        call check(error, out%columns(2)%dtype == DT_STRING .and. all(s(3:) == ['a ', 'bc']), &
                   'a column with no values fits strings')
        call check(error, all(valid .eqv. [.false., .false., .true., .true.]), 'and is still null')
        c(1) = column_t([1, 2], 'x')
        frames(1) = dataframe_t(c)
        c(1) = column_t([3_int64], 'x')
        frames(2) = dataframe_t(c)
        out = concat(frames(:2))
        call out%get('x', k)
        call check(error, out%columns(1)%dtype == DT_INT64 .and. all(k == [1, 2, 3]), 'int32 and int64')

        ! Large enough for threads
        c(1) = column_t([(i, i=1,100001)], 'x', [(mod(i, 5) > 0, i=1,100001)])
        frames(1) = dataframe_t(c)
        frames(2) = frames(1)
        out = concat(frames(:2))
        call out%get('x', k, valid)
        call check(error, size(k) == 200002 .and. k(100002) == 1 .and. k(200002) == 100001 .and. &
                   count(.not. valid) == 40000, 'many rows')
        call check(error, .not. valid(100006), 'nulls not at the start of a byte')

        frames(1) = example()
        frames(2) = frames(1)%drop('flow')
        out = concat(frames(:2), stat, msg)
        call check(error, stat /= 0 .and. index(msg, '"flow"') > 0, 'missing column')
        frames(2) = frames(1)%rename('flow', 'x')
        out = concat(frames(:2), stat, msg);    call check(error, stat /= 0, 'different names')
        frames(2) = frames(1)%with_columns([col('id') .as. 'x'])
        out = concat(frames(:2), stat, msg)
        call check(error, stat /= 0 .and. index(msg, '"x"') > 0, 'extra column')
        frames(2) = frames(1)%with_columns([col('id') .as. 'river'])
        out = concat(frames(:2), stat, msg)
        call check(error, stat /= 0 .and. msg == 'column "river" is string in one dataframe and int32 in another', &
                   'types that do not fit')
        out = concat(frames(:0), stat, msg);        call check(error, stat /= 0, 'nothing to join')
        out = concat([none], stat, msg);            call check(error, stat /= 0, 'no columns')
        out = concat(frames(1:1), stat, msg);       call check(error, stat == 0, 'stat is zero if it works')
    end subroutine

end module

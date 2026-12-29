module lazy_mod
    !! Work through files that are too large for memory.
    !!
    !! A lazyframe_t is a CSV file and a list of steps, which are only done when the result is
    !! asked for. The file is read a batch of rows at a time. Each batch becomes an ordinary
    !! dataframe that goes through the steps, and only what's left of it is kept. Grouping
    !! keeps a few partial results for each group, such as a sum and a count for the mean,
    !! which are merged as more batches arrive. Any steps after that are done on the result.
    !! A join is to a dataframe in memory, so it can be done for each batch separately.
    !!
    !! head stops reading once it has enough rows. tail can't start near the end, as only the
    !! text before a newline says whether it's inside quotes, so it reads everything but only
    !! keeps enough of the latest rows. With negative numbers, tail skips the first rows, and head
    !! holds back the latest ones until there are enough after them.
    !!
    !! Column types come from a sample of the file, so they could be wrong. If they are, the
    !! rest of the file is used to find the right types, without calculating anything, and
    !! then everything starts again. So the result is always the same as if every value had
    !! been checked first, but usually without the extra pass through the file.
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use column_mod
    use csv_reader_mod
    use csv_writer_mod, only: csv_writer_t, open_writer, write_rows, close_writer
    use dataframe_mod, only: dataframe_t, move_column, move_columns, move_frame, stack
    use expr_mod
    use group_mod, only: plan_t, make_groups, one_group
    use aggregate_mod, only: aggregate
    use errors_mod, only: raise, clear_error
    implicit none
    private

    public :: lazyframe_t, scan_csv

    integer, parameter :: FILTER_STEP = 1, WITH_STEP = 2, GROUP_STEP = 3, SELECT_STEP = 4, JOIN_STEP = 5, &
        HEAD_STEP = 6, TAIL_STEP = 7

    type :: step_t
        integer :: kind = 0
        type(expr_t), allocatable :: expressions(:)
        type(expr_t), allocatable :: keys(:)
            !! Names to group by, select or join on, as col(name). To aggregate everything, it's a
            !! group_by with none of them
        logical :: is_list = .false.            !! There's one key, which may be a comma-separated list
        type(dataframe_t) :: other                !! What to join to, and how
        character(:), allocatable :: how, suffix
        integer :: n = 0                        !! How many rows, for head and tail
    end type

    type :: lazyframe_t
        private
        type(csv_source_t) :: source
        logical :: reread = .true.
        type(step_t), allocatable :: steps(:)       !! Not allocated unless scan_csv worked
      contains
        procedure :: filter
            !! `scan%filter(col("x") > 1)` adds a step that keeps the rows where the condition
            !! is true
        procedure :: with_columns
            !! `scan%with_columns([col("x") * 2 .as. "double"])` adds a step that calculates
            !! new columns
        procedure, private :: select_one, select_many
        generic :: select => select_one, select_many
            !! `scan%select("river,flow")` adds a step that only keeps these columns
        procedure, private :: group_by_one, group_by_many
        generic :: group_by => group_by_one, group_by_many
            !! `scan%group_by("site", [mean(col("flow"))])` adds a step that summarises groups
        procedure :: aggregate => aggregate_all
            !! `scan%aggregate([mean(col("flow"))])` adds a step that gives one row, which
            !! summarises everything
        procedure, private :: join_one, join_many
        generic :: join => join_one, join_many
            !! `scan%join(sites, "site")` adds a step that joins to a dataframe
        procedure :: head
            !! `scan%head(10)` adds a step that keeps the first 10 rows, or 5 by default. The
            !! file isn't read any further than that needs. `scan%head(-10)` is all but the last 10
        procedure :: tail
            !! `scan%tail(10)` adds a step that keeps the last 10 rows, and `scan%tail(-10)` is all
            !! but the first 10. These read the whole file
        procedure :: collect
            !! `df = scan%collect()` reads the file, does the steps and gives a dataframe
        procedure :: write_csv
            !! `call scan%write_csv("out.csv")` does the same, but writes the result to a
            !! file. Without group_by, the result can also be larger than memory
    end type

    type :: result_t
        !! How to work out one of the results of group_by from the merged columns
        integer :: op = 0
        integer :: first = 0        !! The first merged column that it uses
    end type

    type :: groups_t
        !! Groups so far. Each part has the keys and then the columns to be merged
        type(dataframe_t) :: template         !! The final result, but with no rows
        integer :: nkeys = 0
        type(expr_t), allocatable :: partials(:)    !! What to calculate for each batch
        integer, allocatable :: merge_op(:)
            !! How to merge each one. OP_VAR stands for three columns in a row: the count, mean
            !! and sum of squared differences from the mean. It's 0 for the second and third
        type(result_t), allocatable :: results(:)
        integer(int64) :: limit = 0                 !! Merge when there are this many rows
    end type

    type :: parts_t
        !! A list of dataframes with the same columns
        type(dataframe_t), allocatable :: frames(:)
        integer :: n = 0
        integer(int64) :: nrows = 0
    end type

    type :: limit_t
        !! How far head or tail has got on this pass through the file
        integer :: left = 0         !! Rows that head can still keep, or that tail(-n) still has to skip
        type(parts_t) :: held       !! The latest rows, which head(-n) might not keep
    end type

    integer(int64), parameter :: MIN_MERGE = 100000

  contains

    function scan_csv(path, delimiter, has_header, null_values, columns, string_columns, &
                      real_columns, integer_columns, logical_columns, date_columns, datetime_columns, &
                      reread, stat, errmsg) result(scan)
        !! Get ready to read a CSV file, without reading it yet. The arguments are the same as
        !! for read_csv, plus reread. If it's false, then it's an error if a value doesn't fit
        !! the type found from the sample, rather than starting again with the right one
        character(*), intent(in) :: path
        character, intent(in), optional :: delimiter
        logical, intent(in), optional :: has_header, reread
        character(*), intent(in), optional :: null_values(:), columns(:), string_columns(:), &
            real_columns(:), integer_columns(:), logical_columns(:), date_columns(:), datetime_columns(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(lazyframe_t) :: scan
        character(:), allocatable :: err

        call clear_error(stat)
        err = ''
        call open_source(path, scan%source, err, delimiter, has_header, null_values, columns, &
                         string_columns, real_columns, integer_columns, logical_columns, &
                         date_columns, datetime_columns)
        if (len(err) > 0) then
            call raise('reading "'//trim(path)//'": '//err, stat, errmsg)
            return
        end if
        if (present(reread)) scan%reread = reread
        allocate(scan%steps(0))
    end function

    ! ---- Adding steps ----

    function filter(self, condition) result(out)
        class(lazyframe_t), intent(in) :: self
        type(expr_t), intent(in) :: condition
        type(lazyframe_t) :: out
        call add_step(self, FILTER_STEP, [condition], out)
    end function

    function with_columns(self, expressions) result(out)
        class(lazyframe_t), intent(in) :: self
        type(expr_t), intent(in) :: expressions(:)
        type(lazyframe_t) :: out
        call add_step(self, WITH_STEP, expressions, out)
    end function

    function select_one(self, name) result(out)
        class(lazyframe_t), intent(in) :: self
        character(*), intent(in) :: name
        type(lazyframe_t) :: out
        type(expr_t), allocatable :: none(:)    ! Not none(0), as ifx tries to deallocate what's in it
        allocate(none(0))
        call add_step(self, SELECT_STEP, none, out, [name])
        if (allocated(out%steps)) out%steps(size(out%steps))%is_list = .true.
    end function

    function select_many(self, names) result(out)
        class(lazyframe_t), intent(in) :: self
        character(*), intent(in) :: names(:)
        type(lazyframe_t) :: out
        type(expr_t), allocatable :: none(:)    ! Not none(0), as ifx tries to deallocate what's in it
        allocate(none(0))
        call add_step(self, SELECT_STEP, none, out, names)
    end function

    function group_by_one(self, name, aggregates) result(out)
        class(lazyframe_t), intent(in) :: self
        character(*), intent(in) :: name
        type(expr_t), intent(in) :: aggregates(:)
        type(lazyframe_t) :: out
        call add_step(self, GROUP_STEP, aggregates, out, [name])
        if (allocated(out%steps)) out%steps(size(out%steps))%is_list = .true.
    end function

    function group_by_many(self, names, aggregates) result(out)
        class(lazyframe_t), intent(in) :: self
        character(*), intent(in) :: names(:)
        type(expr_t), intent(in) :: aggregates(:)
        type(lazyframe_t) :: out
        call add_step(self, GROUP_STEP, aggregates, out, names)
    end function

    function aggregate_all(self, aggregates) result(out)
        class(lazyframe_t), intent(in) :: self
        type(expr_t), intent(in) :: aggregates(:)
        type(lazyframe_t) :: out
        character(1) :: none(0)
        call add_step(self, GROUP_STEP, aggregates, out, none)
    end function

    function join_one(self, other, on, how, suffix) result(out)
        class(lazyframe_t), intent(in) :: self
        type(dataframe_t), intent(in) :: other
        character(*), intent(in) :: on
        character(*), intent(in), optional :: how, suffix
        type(lazyframe_t) :: out
        out = join_many(self, other, [on], how, suffix)
        if (allocated(out%steps)) out%steps(size(out%steps))%is_list = .true.
    end function

    function join_many(self, other, on, how, suffix) result(out)
        class(lazyframe_t), intent(in) :: self
        type(dataframe_t), intent(in) :: other
        character(*), intent(in) :: on(:)
        character(*), intent(in), optional :: how, suffix
        type(lazyframe_t) :: out
        type(expr_t), allocatable :: none(:)    ! Not none(0), as ifx tries to deallocate what's in it
        integer :: n
        allocate(none(0))
        call add_step(self, JOIN_STEP, none, out, on)
        if (.not. allocated(out%steps)) return
        n = size(out%steps)
        out%steps(n)%other = other
        out%steps(n)%how = 'inner'
        if (present(how)) out%steps(n)%how = trim(how)
        out%steps(n)%suffix = '_right'
        if (present(suffix)) out%steps(n)%suffix = trim(suffix)
    end function

    function head(self, n) result(out)
        class(lazyframe_t), intent(in) :: self
        integer, intent(in), optional :: n
        type(lazyframe_t) :: out
        call add_limit(self, HEAD_STEP, out, n)
    end function

    function tail(self, n) result(out)
        class(lazyframe_t), intent(in) :: self
        integer, intent(in), optional :: n
        type(lazyframe_t) :: out
        call add_limit(self, TAIL_STEP, out, n)
    end function

    subroutine add_limit(self, kind, out, n)
        class(lazyframe_t), intent(in) :: self
        integer, intent(in) :: kind
        type(lazyframe_t), intent(inout) :: out
        integer, intent(in), optional :: n
        type(expr_t), allocatable :: none(:)    ! Not none(0), as ifx tries to deallocate what's in it
        allocate(none(0))
        call add_step(self, kind, none, out)
        if (.not. allocated(out%steps)) return
        out%steps(size(out%steps))%n = 5
        if (present(n)) out%steps(size(out%steps))%n = n
    end subroutine

    subroutine add_step(self, kind, expressions, out, keys)
        !! Copy a scan and add a step to the end
        class(lazyframe_t), intent(in) :: self
        integer, intent(in) :: kind
        type(expr_t), intent(in) :: expressions(:)
        type(lazyframe_t), intent(inout) :: out
        character(*), intent(in), optional :: keys(:)
        integer :: i, k, n

        if (.not. allocated(self%steps)) return     ! collect will give an error
        out%source = self%source
        out%reread = self%reread
        n = size(self%steps)
        allocate(out%steps(n + 1))
        do k = 1, n
            out%steps(k) = self%steps(k)
        end do
        out%steps(n+1)%kind = kind
        allocate(out%steps(n+1)%expressions(size(expressions)))
        do i = 1, size(expressions)
            out%steps(n+1)%expressions(i) = expressions(i)
        end do
        if (.not. present(keys)) return
        allocate(out%steps(n+1)%keys(size(keys)))
        do i = 1, size(keys)
            out%steps(n+1)%keys(i) = col(keys(i))
        end do
    end subroutine

    ! ---- Getting the result ----

    function collect(self, stat, errmsg) result(df)
        class(lazyframe_t), intent(in) :: self
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: df
        type(csv_writer_t) :: writer
        character(:), allocatable :: err

        call clear_error(stat)
        err = ''
        call run(self, df, writer, err)
        if (len(err) > 0) call raise(err, stat, errmsg)
    end function

    subroutine write_csv(self, path, delimiter, has_header, null_value, stat, errmsg)
        class(lazyframe_t), intent(in) :: self
        character(*), intent(in) :: path
        character, intent(in), optional :: delimiter
        logical, intent(in), optional :: has_header
        character(*), intent(in), optional :: null_value
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: df
        type(csv_writer_t) :: writer
        character(:), allocatable :: err

        call clear_error(stat)
        err = ''
        call run(self, df, writer, err, path, delimiter, has_header, null_value)
        if (len(err) > 0) call raise(err, stat, errmsg)
    end subroutine

    subroutine run(self, out, writer, err, path, delimiter, has_header, null_value)
        !! Read the file and do the steps. If there's a path, write the result to it
        class(lazyframe_t), intent(in) :: self
        type(dataframe_t), intent(inout) :: out
        type(csv_writer_t), intent(inout) :: writer
        character(:), allocatable, intent(inout) :: err
        character(*), intent(in), optional :: path, null_value
        character, intent(in), optional :: delimiter
        logical, intent(in), optional :: has_header
        type(csv_reader_t) :: reader
        character(500) :: msg
        integer :: k, stat, group

        if (.not. allocated(self%steps)) then
            err = 'scan_csv has not been used'
            return
        end if
        ! The first group_by or tail, which is where the batches come together
        group = size(self%steps) + 1
        do k = size(self%steps), 1, -1
            if (needs_all(self%steps(k))) group = k
        end do

        call start_pass(reader, self%source, err)
        if (len(err) > 0) then
            err = 'reading "'//self%source%path//'": '//err
        else
            call read_all(self, reader, group, out, writer, err, path, delimiter, has_header, null_value)
        end if
        call close_reader(reader)       ! First, as the writer might replace the same file
        call close_writer(writer, keep=len(err) == 0, err=err)
        do k = group + 1, size(self%steps)
            if (len(err) > 0) return
            call do_step(self%steps(k), out, err)
        end do
        if (len(err) > 0 .or. .not. present(path) .or. group > size(self%steps)) return
        call out%write_csv(path, delimiter, has_header, null_value, stat, msg)
        if (stat /= 0) err = trim(msg)
    end subroutine

    subroutine read_all(self, reader, group, out, writer, err, path, delimiter, has_header, null_value)
        !! Go through the file, and do the steps up to and including number `group`
        class(lazyframe_t), intent(in) :: self
        type(csv_reader_t), intent(inout) :: reader
        integer, intent(in) :: group
        type(dataframe_t), intent(inout) :: out
        type(csv_writer_t), intent(inout) :: writer
        character(:), allocatable, intent(inout) :: err
        character(*), intent(in), optional :: path, null_value
        character, intent(in), optional :: delimiter
        logical, intent(in), optional :: has_header
        integer, parameter :: MAX_PASSES = 5
            !! Three are always enough, unless the file changes while it's being read
        type(builder_t), allocatable :: columns(:)      !! The columns and their types so far
        type(block_t), allocatable :: blocks(:)
        logical, allocatable :: needed(:)
        type(dataframe_t) :: batch, before, empty
            !! The last two have no rows, and are what there is before and after the grouping
        type(parts_t) :: parts
        type(groups_t) :: groups
        type(limit_t), allocatable :: limits(:)     !! For each step before the group
        character(150), allocatable :: reasons(:)   !! Why the types of columns changed
        logical :: misfit, to_file, is_grouped, stopped
        integer :: first, j, k, pass

        to_file = present(path) .and. group > size(self%steps)
        call find_needed(self, needed)
        allocate(columns, source=self%source%columns)
        columns%active = needed
        if (.not. all(columns%fixed .or. .not. needed)) then
            call sample_types(reader, self%source, columns, err)
            if (len(err) > 0) return
            if (.not. self%reread) columns%fixed = columns%fixed .or. needed
        end if

        allocate(reasons(size(columns)))
        reasons = ''
        do pass = 1, MAX_PASSES
            columns%active = needed
            call check_steps(self, columns, pass > 1, before, empty, misfit, err)
            if (len(err) > 0) then
                do j = 1, size(columns)
                    if (is_used(self, columns(j)%name)) err = err//trim(reasons(j))
                end do
                return
            end if
            is_grouped = .false.
            if (group <= size(self%steps) .and. .not. misfit) then
                if (self%steps(group)%kind == GROUP_STEP) call prepare_groups(self, group, before, groups, is_grouped)
            end if
            if (allocated(limits)) deallocate(limits)
            allocate(limits(group - 1))
            do k = 1, group - 1
                limits(k)%left = abs(max(self%steps(k)%n, -huge(1)))
            end do
            stopped = .false.
            call start_pass(reader, self%source, err)
            if (to_file .and. .not. misfit) then
                call open_writer(writer, path, empty%columns, err, delimiter, has_header, null_value, &
                                 temporary=.true.)
                if (len(err) > 0) err = 'writing "'//trim(path)//'": '//err
            end if
            do
                if (len(err) > 0) return
                if (.not. misfit) then
                    ! Is there a head that has all of its rows?
                    do k = 1, group - 1
                        if (self%steps(k)%kind /= HEAD_STEP .or. self%steps(k)%n < 0) cycle
                        if (limits(k)%left == 0) stopped = .true.
                    end do
                    if (stopped) exit
                end if
                call next_batch(reader, self%source, columns, blocks, err)
                if (len(err) > 0) then
                    err = 'reading "'//self%source%path//'": '//err
                    return
                end if
                if (.not. allocated(blocks)) exit
                call update_types(columns, blocks, misfit, reasons)
                if (misfit) then
                    ! The only thing left to do is to find the right types, so forget the rest
                    call empty_parts(parts)
                    call close_writer(writer, keep=.false., err=err)
                    if (.not. any(columns%active)) exit
                    cycle
                end if

                first = 1
                if (starts_with_filter(self)) then
                    call filter_blocks(self%source, columns, blocks, self%steps(1)%expressions(1), batch, err)
                    if (len(err) > 0) return
                    first = 2
                else
                    call to_frame(self%source, columns, blocks, batch)
                end if
                do k = first, min(group, size(self%steps))
                    if (k == group .and. is_grouped) then
                        call add_groups(groups, batch, parts, err)
                    else if (k < group) then
                        if (any(self%steps(k)%kind == [HEAD_STEP, TAIL_STEP])) then
                            call limit_batch(self%steps(k), limits(k), batch)
                        else
                            call do_step(self%steps(k), batch, err)
                        end if
                    end if
                    if (len(err) > 0) return
                end do
                if (is_grouped .or. batch%nrows == 0) cycle
                if (to_file) then
                    call write_rows(writer, batch%columns, err)
                    if (len(err) > 0) err = 'writing "'//trim(path)//'": '//err
                else
                    call add_part(parts, batch)
                    if (group <= size(self%steps)) then
                        if (self%steps(group)%kind == TAIL_STEP) call keep_last(parts, self%steps(group)%n)
                    end if
                    if (parts%nrows > huge(1) - 1) err = 'the result has too many rows for a dataframe'
                end if
            end do

            ! If it stopped early, the sample says more about the file than the rows that were read
            if (.not. (misfit .or. stopped)) then
                ! Did the sample say that a column needs a type which takes more than it does?
                do j = 1, size(columns)
                    if (.not. (needed(j) .and. columns(j)%sampled) .or. columns(j)%seen == columns(j)%dtype) cycle
                    misfit = .true.
                    columns(j)%dtype = columns(j)%seen
                    if (.not. self%reread) then
                        err = 'the sample of the file gave the wrong type for column "'//columns(j)%name// &
                              '": give its type, or use reread=.true.'
                        return
                    end if
                end do
            end if
            if (.not. misfit) exit
            call empty_parts(parts)
            columns%seen = DT_NONE
        end do
        if (pass > MAX_PASSES) then
            err = '"'//self%source%path//'" changed while it was being read'
            return
        end if

        if (to_file) return
        if (is_grouped) then
            call finish_groups(groups, parts, out, err)
        else
            if (parts%n == 0) then
                call move_frame(before, out)
            else
                call stack(parts%frames(:parts%n), out)
            end if
            if (group <= size(self%steps)) call do_step(self%steps(group), out, err)
        end if
    end subroutine

    subroutine find_needed(self, needed)
        !! Which columns of the file are used? The first select or group_by leaves only the
        !! columns that it names, so later steps can't use any others. If there isn't one, all
        !! of the columns that were asked for are part of the result. Joining changes the name of
        !! a column if the file has one that's the same, so those are needed too
        class(lazyframe_t), intent(in) :: self
        logical, allocatable, intent(out) :: needed(:)
        integer :: i, k, last

        allocate(needed(size(self%source%columns)), source=.false.)
        do last = 1, size(self%steps)
            if (any(self%steps(last)%kind == [SELECT_STEP, GROUP_STEP])) exit
        end do
        if (last > size(self%steps)) then
            needed(self%source%wanted) = .true.
            return
        end if
        do k = 1, last
            do i = 1, size(self%steps(k)%expressions)
                call add_used(self%steps(k)%expressions(i))
            end do
            if (.not. allocated(self%steps(k)%keys)) cycle
            do i = 1, size(self%steps(k)%keys)
                call add_used(self%steps(k)%keys(i))
                if (self%steps(k)%is_list) call add_list(self%steps(k)%keys(i)%tokens(1)%s)
            end do
            do i = 1, self%steps(k)%other%ncols
                call add_name(self%steps(k)%other%columns(i)%name)
            end do
        end do
        ! Something has to be read, to count the rows
        if (.not. any(needed)) needed(self%source%wanted(1)) = .true.

      contains

        subroutine add_used(e)
            type(expr_t), intent(in) :: e
            integer :: t
            if (.not. allocated(e%tokens)) return
            do t = 1, size(e%tokens)
                if (e%tokens(t)%op == OP_COL) call add_name(e%tokens(t)%s)
            end do
        end subroutine

        subroutine add_list(list)
            character(*), intent(in) :: list
            integer :: first, last
            first = 1
            do last = 1, len(list)
                if (list(last:last) /= ',') cycle
                call add_name(adjustl(list(first:last-1)))
                first = last + 1
            end do
            call add_name(adjustl(list(first:)))
        end subroutine

        subroutine add_name(name)
            character(*), intent(in) :: name
            integer :: j
            do j = 1, size(self%source%wanted)
                associate (w => self%source%wanted(j))
                    if (self%source%columns(w)%name == name) needed(w) = .true.
                end associate
            end do
        end subroutine

    end subroutine

    pure logical function is_used(self, name)
        !! Is this column in any of the expressions, or in a dataframe that's joined? That
        !! includes the keys
        class(lazyframe_t), intent(in) :: self
        character(*), intent(in) :: name
        integer :: i, k
        is_used = .false.
        do k = 1, size(self%steps)
            do i = 1, size(self%steps(k)%expressions)
                is_used = is_used .or. uses(self%steps(k)%expressions(i), name)
            end do
            is_used = is_used .or. self%steps(k)%other%column_index(name) > 0
        end do
    end function

    subroutine check_steps(self, columns, certain, before, after, unsure, err)
        !! Try the steps on a dataframe with no rows, so that mistakes are found before reading
        !! the file. This also gives the types of the results. unsure is true if the types
        !! are needed first, because there's nothing in the sample for a column that a step uses
        class(lazyframe_t), intent(in) :: self
        type(builder_t), intent(in) :: columns(:)
        logical, intent(in) :: certain      !! The types are from the whole file
        type(dataframe_t), intent(inout) :: before, after
        logical, intent(out) :: unsure
        character(:), allocatable, intent(inout) :: err
        integer :: j

        unsure = .false.
        call try_steps(self, columns, before, after, err)
        ! A missing column is a mistake whatever the types are
        if (len(err) == 0 .or. certain .or. index(err, 'no column called') > 0) return
        do j = 1, size(columns)
            if (.not. columns(j)%active .or. columns(j)%dtype /= DT_NONE) cycle
            if (.not. is_used(self, columns(j)%name)) cycle
            if (self%reread) then
                unsure = .true.
                err = ''
            else
                err = err//'. There were no values for column "'//columns(j)%name// &
                      '" in a sample of the file: give its type, or use reread=.true.'
            end if
            return
        end do
    end subroutine

    subroutine try_steps(self, columns, before, after, err)
        class(lazyframe_t), intent(in) :: self
        type(builder_t), intent(in) :: columns(:)
        type(dataframe_t), intent(inout) :: before, after
        character(:), allocatable, intent(inout) :: err
        type(block_t), allocatable :: blocks(:)
        integer :: k
        logical :: grouped

        allocate(blocks(1))
        allocate(blocks(1)%builders, source=columns)
        call to_frame(self%source, columns, blocks, after)
        grouped = .false.
        do k = 1, size(self%steps)
            if (needs_all(self%steps(k)) .and. .not. grouped) then
                before = after
                grouped = .true.
            end if
            if (self%steps(k)%kind == JOIN_STEP .and. .not. grouped) then
                if (self%steps(k)%how == 'full') then
                    err = 'a scan can only have a full join after group_by or tail, as it needs all of the rows'
                    return
                end if
            end if
            call do_step(self%steps(k), after, err)
            if (len(err) > 0) return
        end do
        if (.not. grouped) before = after
    end subroutine

    subroutine update_types(columns, blocks, misfit, reasons)
        !! See whether the types of any columns had to change for this batch
        type(builder_t), intent(inout) :: columns(:)
        type(block_t), intent(in) :: blocks(:)
        logical, intent(inout) :: misfit
        character(*), intent(inout) :: reasons(:)
        character(20) :: number
        integer(int64) :: row       ! Rows in the blocks before this one
        integer :: dtype, j, k

        do j = 1, size(columns)
            if (.not. columns(j)%active) cycle
            do k = 1, size(blocks)
                columns(j)%seen = common_type(columns(j)%seen, blocks(k)%builders(j)%seen)
            end do
            dtype = common_type(columns(j)%dtype, blocks(1)%builders(j)%dtype)
            if (dtype /= columns(j)%dtype) then
                misfit = .true.
                columns(j)%dtype = dtype
                row = 0
                do k = 1, size(blocks)
                    associate (b => blocks(k)%builders(j))
                        if (b%misfit_row > 0) then
                            write(number, '(i0)') row + b%misfit_row
                            reasons(j) = '. Column "'//b%name//'" is '//dtype_name(dtype)//', because of "'// &
                                     trim(b%misfit)//'" in row '//trim(number)
                            exit
                        end if
                    end associate
                    row = row + blocks(k)%nrows
                end do
            end if
        end do
        ! Strings can't change to anything else, so there's no need to look at them again
        if (misfit) where (columns%dtype == DT_STRING .or. columns%fixed) columns%active = .false.
    end subroutine

    subroutine to_frame(source, columns, blocks, df)
        !! Join the blocks to make a dataframe of the columns that are being read
        type(csv_source_t), intent(in) :: source
        type(builder_t), intent(in) :: columns(:)
        type(block_t), intent(inout) :: blocks(:)
        type(dataframe_t), intent(inout) :: df
        type(column_t), allocatable :: new(:)
        integer :: j, k, n

        allocate(new(count(columns%active)))
        n = 0
        do k = 1, size(source%wanted)
            j = source%wanted(k)
            if (.not. columns(j)%active) cycle
            n = n + 1
            call join(blocks, j, columns(j)%dtype, new(n))
        end do
        call move_alloc(new, df%columns)
        df%ncols = n
        df%nrows = df%columns(1)%nrows
        df%shape = [df%nrows, df%ncols]
    end subroutine

    pure logical function starts_with_filter(self)
        class(lazyframe_t), intent(in) :: self
        starts_with_filter = .false.
        if (size(self%steps) > 0) starts_with_filter = self%steps(1)%kind == FILTER_STEP
    end function

    subroutine filter_blocks(source, columns, blocks, condition, df, err)
        !! Do to_frame and then filter, without putting together the rows that aren't kept.
        !! Only the columns in the condition are needed to know which those are
        type(csv_source_t), intent(in) :: source
        type(builder_t), intent(in) :: columns(:)
        type(block_t), intent(inout) :: blocks(:)
        type(expr_t), intent(in) :: condition
        type(dataframe_t), intent(inout) :: df
        character(:), allocatable, intent(inout) :: err
        type(builder_t), allocatable :: tested(:)
        type(dataframe_t) :: part
        type(column_t) :: result
        type(column_t), allocatable :: new(:), rest(:)
        logical, allocatable :: keep(:)
        integer, allocatable :: which(:)
        character(500) :: msg
        integer :: from, j, k, n, stat

        allocate(tested, source=columns)
        do j = 1, size(columns)
            tested(j)%active = columns(j)%active .and. uses(condition, columns(j)%name)
        end do
        if (.not. any(tested%active)) then      ! Such as filter(lit(.true.))
            call to_frame(source, columns, blocks, df)
            part = df%filter(condition, stat=stat, errmsg=msg)
            if (stat /= 0) err = trim(msg)
            call move_frame(part, df)
            return
        end if
        call to_frame(source, tested, blocks, part)
        result = part%eval(condition, stat=stat, errmsg=msg)
        if (stat == 0 .and. .not. allocated(result%bool)) then
            df = part%filter(condition, stat=stat, errmsg=msg)      ! To get the error
        else if (stat == 0) then
            keep = result%bool
            if (result%null_count > 0) keep = keep .and. result%valid_mask()
            df = part%filter(keep, stat=stat, errmsg=msg)
        end if
        if (stat /= 0) then
            err = trim(msg)
            return
        end if

        which = pack([(j, j = 1, size(columns))], columns%active .and. .not. tested%active)
        allocate(rest(size(which)))
        if (size(which) > 0) call join_kept(blocks, which, columns(which)%dtype, keep, rest)
        ! Put them back in the right order
        allocate(new(count(columns%active)))
        n = 0
        from = 0
        do k = 1, size(source%wanted)
            j = source%wanted(k)
            if (.not. columns(j)%active) cycle
            n = n + 1
            if (tested(j)%active) then
                from = from + 1
                call move_column(df%columns(from), new(n))
            else
                call move_column(rest(findloc(which, j, dim=1)), new(n))
            end if
        end do
        call move_alloc(new, df%columns)
        df%ncols = n
        df%shape = [df%nrows, df%ncols]
    end subroutine

    pure logical function uses(e, name)
        !! Is this column in an expression?
        type(expr_t), intent(in) :: e
        character(*), intent(in) :: name
        integer :: t
        uses = .false.
        if (.not. allocated(e%tokens)) return
        do t = 1, size(e%tokens)
            if (e%tokens(t)%op == OP_COL) uses = uses .or. e%tokens(t)%s == name
        end do
    end function

    subroutine do_step(step, df, err)
        !! Replace a dataframe with the result of a step
        type(step_t), intent(in) :: step
        type(dataframe_t), intent(inout) :: df
        character(:), allocatable, intent(inout) :: err
        type(dataframe_t) :: new
        character(500) :: msg
        character(:), allocatable :: names(:)
        integer :: stat

        stat = 0
        select case (step%kind)
        case (FILTER_STEP)
            new = df%filter(step%expressions(1), stat=stat, errmsg=msg)
        case (WITH_STEP)
            new = df%with_columns(step%expressions, stat=stat, errmsg=msg)
        case (SELECT_STEP)
            if (step%is_list) then
                new = df%select(step%keys(1)%tokens(1)%s, stat=stat, errmsg=msg)
            else
                call key_names(step, names)
                new = df%select(names, stat=stat, errmsg=msg)
            end if
        case (HEAD_STEP)
            new = df%head(step%n)
        case (TAIL_STEP)
            new = df%tail(step%n)
        case (JOIN_STEP)
            if (step%is_list) then
                new = df%join(step%other, step%keys(1)%tokens(1)%s, step%how, step%suffix, stat, msg)
            else
                call key_names(step, names)
                new = df%join(step%other, names, step%how, step%suffix, stat, msg)
            end if
        case (GROUP_STEP)
            if (step%is_list) then
                new = df%group_by(step%keys(1)%tokens(1)%s, step%expressions, stat=stat, errmsg=msg)
            else if (size(step%keys) == 0) then
                new = df%aggregate(step%expressions, stat=stat, errmsg=msg)
            else
                call key_names(step, names)
                new = df%group_by(names, step%expressions, stat=stat, errmsg=msg)
            end if
        end select
        if (stat /= 0) then
            err = trim(msg)
        else
            call move_frame(new, df)
        end if
    end subroutine

    pure logical function needs_all(step)
        !! Does this step need the batches to come together? Then the steps after it are done on
        !! a dataframe
        type(step_t), intent(in) :: step
        needs_all = step%kind == GROUP_STEP .or. (step%kind == TAIL_STEP .and. step%n >= 0)
    end function

    subroutine limit_batch(step, limit, df)
        !! Do head or tail(-n) for one batch
        type(step_t), intent(in) :: step
        type(limit_t), intent(inout) :: limit
        type(dataframe_t), intent(inout) :: df
        type(dataframe_t) :: new
        integer :: n

        if (step%kind == HEAD_STEP .and. step%n < 0) then
            call hold_back(limit%held, limit%left, df)
            return
        end if
        n = min(limit%left, df%nrows)
        if (step%kind == HEAD_STEP) then
            if (n < df%nrows) new = df%head(n)
        else
            if (n > 0) new = df%tail(-n)
        end if
        if (allocated(new%columns)) call move_frame(new, df)
        limit%left = limit%left - n
    end subroutine

    subroutine hold_back(held, n, df)
        !! Add a batch to the held rows. Replace it with those that aren't in the last n any more
        type(parts_t), intent(inout) :: held
        integer, intent(in) :: n
        type(dataframe_t), intent(inout) :: df
        type(parts_t) :: ready
        type(dataframe_t) :: empty, part
        integer(int64) :: spare
        integer :: k, used

        if (df%nrows == 0) return
        empty = df%head(0)
        call add_part(held, df)
        spare = held%nrows - n
        used = 0
        do k = 1, held%n
            if (held%frames(k)%nrows > spare) exit
            spare = spare - held%frames(k)%nrows
            call add_part(ready, held%frames(k))
            used = k
        end do
        if (spare > 0) then
            part = held%frames(used+1)%head(int(spare))
            call add_part(ready, part)
            part = held%frames(used+1)%tail(-int(spare))
            call move_frame(part, held%frames(used+1))
        end if
        held%nrows = held%nrows - ready%nrows
        call drop_parts(held, used)
        if (ready%n == 0) then
            call move_frame(empty, df)
        else
            call stack(ready%frames(:ready%n), df)
        end if
    end subroutine

    subroutine keep_last(parts, n)
        !! Drop the parts that aren't needed for the last n rows
        type(parts_t), intent(inout) :: parts
        integer, intent(in) :: n
        integer :: k, used
        used = 0
        do k = 1, parts%n
            if (parts%nrows - parts%frames(k)%nrows < n) exit
            parts%nrows = parts%nrows - parts%frames(k)%nrows
            used = k
        end do
        call drop_parts(parts, used)
    end subroutine

    subroutine drop_parts(parts, n)
        !! Remove the first n dataframes from a list, whose rows aren't in parts%nrows any more
        type(parts_t), intent(inout) :: parts
        integer, intent(in) :: n
        integer :: k
        if (n == 0) return
        do k = 1, parts%n
            if (k <= parts%n - n) then
                call move_frame(parts%frames(k+n), parts%frames(k))
            else if (allocated(parts%frames(k)%columns)) then
                deallocate(parts%frames(k)%columns)
            end if
        end do
        parts%n = parts%n - n
    end subroutine

    subroutine key_names(step, names)
        type(step_t), intent(in) :: step
        character(:), allocatable, intent(out) :: names(:)
        integer :: k, longest
        longest = 0
        do k = 1, size(step%keys)
            longest = max(longest, len(step%keys(k)%tokens(1)%s))
        end do
        allocate(character(len=longest) :: names(size(step%keys)))
        do k = 1, size(step%keys)
            names(k) = step%keys(k)%tokens(1)%s
        end do
    end subroutine

    subroutine empty_parts(parts)
        type(parts_t), intent(out) :: parts
        parts%n = 0
    end subroutine

    subroutine add_part(parts, df)
        !! Move a dataframe to the end of a list
        type(parts_t), intent(inout) :: parts
        type(dataframe_t), intent(inout) :: df
        type(dataframe_t), allocatable :: tmp(:)
        integer :: k

        if (.not. allocated(parts%frames)) allocate(parts%frames(16))
        if (parts%n == size(parts%frames)) then
            allocate(tmp(2 * parts%n))
            do k = 1, parts%n
                call move_frame(parts%frames(k), tmp(k))
            end do
            call move_alloc(tmp, parts%frames)
        end if
        parts%n = parts%n + 1
        parts%nrows = parts%nrows + df%nrows
        call move_frame(df, parts%frames(parts%n))
    end subroutine

    ! ---- Grouping a batch at a time ----

    subroutine prepare_groups(self, group, before, groups, ok)
        !! Work out what to calculate for each batch. ok is false if that isn't possible,
        !! because a median or quantile needs all of the values
        class(lazyframe_t), intent(in) :: self
        integer, intent(in) :: group
        type(dataframe_t), intent(in) :: before       !! What will be grouped, but with no rows
        type(groups_t), intent(out) :: groups
        logical, intent(out) :: ok
        type(expr_t) :: e, inner
        type(column_t) :: tmp
        character(:), allocatable :: err
        integer :: k, n, op, i

        associate (step => self%steps(group))
            ok = .true.
            err = ''
            allocate(groups%partials(3 * size(step%expressions)), groups%merge_op(3 * size(step%expressions)))
            allocate(groups%results(size(step%expressions)))
            n = 0
            do k = 1, size(step%expressions)
                e = step%expressions(k)
                op = e%tokens(size(e%tokens))%op
                if (op == OP_MEDIAN .or. op == OP_QUANTILE) ok = .false.
                groups%results(k)%op = op
                groups%results(k)%first = n + 1
                if (allocated(inner%tokens)) deallocate(inner%tokens)
                allocate(inner%tokens(size(e%tokens) - 1))
                do i = 1, size(inner%tokens)
                    inner%tokens(i) = e%tokens(i)
                end do
                select case (op)
                case (OP_COUNT, OP_ROW_COUNT)
                    call add(e, OP_SUM)
                case (OP_MEAN)
                    call duration_to_real()
                    tmp = before%eval(inner)
                    ! As reals, because the sum could be too large for an integer
                    if (tmp%dtype == DT_INT64) then
                        call add(unary(OP_SUM, binary(OP_MUL, inner, lit(1.0_real64))), OP_SUM)
                    else
                        call add(unary(OP_SUM, inner), OP_SUM)
                    end if
                    call add(unary(OP_COUNT, inner), OP_SUM)
                case (OP_STD, OP_VAR)
                    call duration_to_real()
                    call add(unary(OP_COUNT, inner), OP_VAR)
                    call add(unary(OP_MEAN, inner), 0)
                    call add(unary(OP_VAR, inner), 0)
                case default
                    call add(e, op)
                end select
            end do
        end associate
        if (.not. ok) return
        groups%partials = groups%partials(:n)
        groups%template = before
        call do_step(self%steps(group), groups%template, err)
        groups%nkeys = groups%template%ncols - size(groups%results)
        groups%limit = MIN_MERGE

      contains

        subroutine duration_to_real()
            !! finish_groups turns the result back into a duration
            tmp = before%eval(inner)
            if (tmp%dtype == DT_DURATION) inner = unary(OP_TOTAL_MICROSECONDS, inner)
        end subroutine

        subroutine add(partial, merge_op)
            type(expr_t), intent(in) :: partial
            integer, intent(in) :: merge_op
            character(12) :: name
            n = n + 1
            ! Names that can't clash with the keys
            write(name, '(a,i0)') achar(1), n
            groups%partials(n) = partial
            groups%partials(n)%name = trim(name)
            groups%merge_op(n) = merge_op
        end subroutine

    end subroutine

    subroutine add_groups(groups, df, parts, err)
        !! Group a batch and add it to the groups so far
        type(groups_t), intent(inout) :: groups
        type(dataframe_t), intent(in) :: df
        type(parts_t), intent(inout) :: parts
        character(:), allocatable, intent(inout) :: err
        type(dataframe_t) :: new
        character(500) :: msg
        character(:), allocatable :: names(:)
        integer :: k, longest, stat

        if (df%nrows == 0) return
        longest = 0
        do k = 1, groups%nkeys
            longest = max(longest, len(groups%template%columns(k)%name))
        end do
        allocate(character(len=longest) :: names(groups%nkeys))
        do k = 1, groups%nkeys
            names(k) = groups%template%columns(k)%name
        end do
        if (groups%nkeys == 0) then
            new = df%aggregate(groups%partials, stat=stat, errmsg=msg)
        else
            new = df%group_by(names, groups%partials, stat=stat, errmsg=msg)
        end if
        if (stat /= 0) then
            err = trim(msg)
            return
        end if
        do k = 1, size(groups%partials)
            if (groups%merge_op(k) /= OP_VAR) cycle
            ! From the variance to the sum of squares. Where they're null, both are zero
            associate (m => new%columns(groups%nkeys + k + 1), v => new%columns(groups%nkeys + k + 2))
                v%r64 = v%r64 * max(new%columns(groups%nkeys + k)%i64 - 1, 0_int64)
                v%null_count = 0
                if (allocated(v%validity)) deallocate(v%validity)
                m%null_count = 0
                if (allocated(m%validity)) deallocate(m%validity)
            end associate
        end do
        call add_part(parts, new)
        if (parts%nrows > groups%limit) then
            call merge_groups(groups, parts, err)
            groups%limit = max(MIN_MERGE, 2 * parts%nrows)
        end if
    end subroutine

    subroutine merge_groups(groups, parts, err)
        !! Merge everything so far into a single part
        type(groups_t), intent(in) :: groups
        type(parts_t), intent(inout) :: parts
        character(:), allocatable, intent(inout) :: err
        type(dataframe_t) :: all, merged
        type(column_t), allocatable :: columns(:), results(:)
        type(expr_t), allocatable :: merges(:)
        type(plan_t) :: plan
        integer, allocatable :: simple(:)       ! Those that aren't part of a variance
        integer :: j, k

        if (parts%n <= 1) return
        if (parts%nrows > huge(1) - 1) then
            err = 'there are too many groups'
            return
        end if
        call stack(parts%frames(:parts%n), all)
        call empty_parts(parts)
        if (groups%nkeys == 0) then
            call one_group(all%nrows, plan)
        else
            call make_groups(all%columns, [(k, k = 1, groups%nkeys)], plan)
        end if
        allocate(columns(all%ncols))
        do k = 1, groups%nkeys
            call all%columns(k)%take(plan%key_rows, columns(k))
        end do
        associate (op => groups%merge_op(:size(groups%partials)))
            simple = pack([(k, k = 1, size(op))], op /= OP_VAR .and. op /= 0)
        end associate
        allocate(merges(size(simple)), results(size(simple)))
        do k = 1, size(simple)
            associate (name => all%columns(groups%nkeys+simple(k))%name)
                merges(k) = unary(groups%merge_op(simple(k)), col(name)) .as. name
            end associate
        end do
        call aggregate(all%columns, all%nrows, merges, plan, results, err)
        if (len(err) > 0) return
        do k = 1, size(simple)
            columns(groups%nkeys+simple(k)) = results(k)
        end do
        do k = 1, size(groups%partials)
            j = groups%nkeys + k
            if (groups%merge_op(k) == OP_VAR) call merge_moments(plan, all%columns(j:j+2), columns(j:j+2))
        end do
        call move_columns(columns, merged)
        call add_part(parts, merged)
    end subroutine

    subroutine merge_moments(plan, from, to)
        !! Merge counts, means and sums of squared differences from the mean. This is Chan's
        !! method, which avoids subtracting numbers that are almost the same
        type(plan_t), intent(in) :: plan
        type(column_t), intent(in) :: from(3)
        type(column_t), intent(inout) :: to(3)
        integer(int64), allocatable :: n(:)
        real(real64), allocatable :: mean(:), squares(:)
        real(real64) :: difference, share
        integer(int64) :: total
        integer :: i, g, k, p

        allocate(n(plan%ngroups), source=0_int64)
        allocate(mean(plan%ngroups), squares(plan%ngroups), source=0.0_real64)
        do p = 1, plan%npieces
            do k = plan%start(p), plan%start(p+1) - 1
                i = k
                if (allocated(plan%rows)) i = plan%rows(k)
                if (from(1)%i64(i) == 0) cycle
                g = 1
                if (allocated(plan%group)) g = plan%group(k)
                if (allocated(plan%base)) g = g + plan%base(p)
                total = n(g) + from(1)%i64(i)
                share = real(from(1)%i64(i), real64) / real(total, real64)
                difference = from(2)%r64(i) - mean(g)
                if (n(g) == 0) then
                    mean(g) = from(2)%r64(i)
                    squares(g) = from(3)%r64(i)
                else
                    mean(g) = mean(g) + difference * share
                    squares(g) = squares(g) + from(3)%r64(i) + difference**2 * share * real(n(g), real64)
                end if
                n(g) = total
            end do
        end do
        n = n(plan%order)
        mean = mean(plan%order)
        squares = squares(plan%order)
        to(1) = column_t(n, from(1)%name)
        to(2) = column_t(mean, from(2)%name)
        to(3) = column_t(squares, from(3)%name)
    end subroutine

    subroutine finish_groups(groups, parts, out, err)
        !! Turn the merged columns into the results
        type(groups_t), intent(in) :: groups
        type(parts_t), intent(inout) :: parts
        type(dataframe_t), intent(inout) :: out
        character(:), allocatable, intent(inout) :: err
        type(column_t), allocatable :: columns(:)
        real(real64), allocatable :: x(:)
        integer(int64), allocatable :: n(:)
        character(:), allocatable :: name
        integer :: j, k

        call merge_groups(groups, parts, err)
        if (len(err) > 0) return
        if (parts%n == 0) then
            out = groups%template
            return
        end if
        allocate(columns(groups%template%ncols))
        associate (merged => parts%frames(1)%columns)
            do k = 1, groups%nkeys
                columns(k) = merged(k)
            end do
            do k = 1, size(groups%results)
                name = groups%template%columns(groups%nkeys+k)%name
                j = groups%nkeys + groups%results(k)%first
                select case (groups%results(k)%op)
                case (OP_MEAN)
                    n = merged(j+1)%i64
                    if (merged(j)%dtype == DT_INT64) then
                        x = real(merged(j)%i64, real64)
                    else
                        x = merged(j)%r64
                    end if
                    x = x / max(n, 1_int64)
                    call store(n > 0)
                case (OP_VAR, OP_STD)
                    n = merged(j)%i64
                    x = merged(j+2)%r64 / max(n - 1, 1_int64)
                    if (groups%results(k)%op == OP_STD) x = sqrt(x)
                    call store(n > 1)
                case default
                    columns(groups%nkeys+k) = merged(j)
                    columns(groups%nkeys+k)%name = name
                end select
            end do
        end associate
        call move_columns(columns, out)

      contains

        subroutine store(keep)
            logical, intent(in) :: keep(:)
            if (groups%template%columns(groups%nkeys+k)%dtype == DT_DURATION) then
                columns(groups%nkeys+k) = duration_column(x, name, keep)
            else
                columns(groups%nkeys+k) = column_t(x, name, keep)
            end if
        end subroutine

    end subroutine

end module

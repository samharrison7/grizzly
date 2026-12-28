module mapping_mod
    !! Map files into memory, so that every thread can read them without a copy being made.
    !!
    !! This uses functions that Linux and macOS have, but Windows doesn't. There, map_file never
    !! works, so anything that uses it needs another way to read the file. It's a .F90 file so
    !! that it's preprocessed, as programs that mention the functions can't be linked on Windows.
    !!
    !! If another program shortens a file while it's mapped, reading the part that's gone stops
    !! this program ("bus error"). There's no good way to prevent that.
    use, intrinsic :: iso_c_binding, only: c_int, c_long, c_size_t, c_char, c_ptr, c_null_ptr, &
        c_null_char, c_intptr_t, c_associated
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    private

    public :: map_file, unmap_file

! gfortran doesn't say which system it's for, but only Windows has 4 byte longs with 8 byte
! pointers. Longs also have to be 8 bytes for c_long to be right for off_t
#if !defined(_WIN32) && (!defined(__GFORTRAN__) || __SIZEOF_LONG__ == 8)
#define HAS_MMAP
#endif

#ifdef HAS_MMAP
    ! These are the same on Linux and macOS
    integer(c_int), parameter :: O_RDONLY = 0, SEEK_END = 2, PROT_READ = 1, MAP_PRIVATE = 2

    interface
        integer(c_int) function c_open(path, flags) bind(C, name='open')
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int), value :: flags
        end function
        integer(c_int) function c_close(file) bind(C, name='close')
            import :: c_int
            integer(c_int), value :: file
        end function
        integer(c_long) function c_lseek(file, offset, whence) bind(C, name='lseek')
            import :: c_int, c_long
            integer(c_int), value :: file, whence
            integer(c_long), value :: offset
        end function
        type(c_ptr) function c_mmap(address, length, protection, flags, file, offset) bind(C, name='mmap')
            import :: c_int, c_long, c_size_t, c_ptr
            type(c_ptr), value :: address
            integer(c_size_t), value :: length
            integer(c_int), value :: protection, flags, file
            integer(c_long), value :: offset
        end function
        integer(c_int) function c_munmap(address, length) bind(C, name='munmap')
            import :: c_int, c_size_t, c_ptr
            type(c_ptr), value :: address
            integer(c_size_t), value :: length
        end function
    end interface
#endif

  contains

    subroutine map_file(path, size, address)
        !! Map all of a file, which should be `size` bytes. address is null if that isn't possible
        character(*), intent(in) :: path
        integer(int64), intent(in) :: size
        type(c_ptr), intent(out) :: address
#ifdef HAS_MMAP
        integer(c_int) :: file, ignored

        address = c_null_ptr
        if (size <= 0) return
        file = c_open(path//c_null_char, O_RDONLY)
        if (file < 0) return
        if (c_lseek(file, 0_c_long, SEEK_END) == size) then
            address = c_mmap(c_null_ptr, int(size, c_size_t), PROT_READ, MAP_PRIVATE, file, 0_c_long)
            if (transfer(address, 0_c_intptr_t) == -1) address = c_null_ptr     ! MAP_FAILED
        end if
        ignored = c_close(file)     ! It stays mapped
#else
        address = c_null_ptr
#endif
    end subroutine

    subroutine unmap_file(address, size)
        !! Does nothing if address is null
        type(c_ptr), intent(inout) :: address
        integer(int64), intent(in) :: size
#ifdef HAS_MMAP
        integer(c_int) :: ignored
        if (c_associated(address)) ignored = c_munmap(address, int(size, c_size_t))
#endif
        address = c_null_ptr
    end subroutine

end module

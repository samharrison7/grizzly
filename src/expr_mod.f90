module expr_mod
    !! Expressions such as `col("flow") > 2.0`, which describe a calculation on columns
    !! without doing it. The operators are in expr_ops_mod, and eval_mod evaluates them.
    !!
    !! An expression is a flat list of tokens in postfix order. A tree of allocatable
    !! nodes would be more obvious, but it crashed under gfortran 11.
    use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
    implicit none
    private

    public :: expr_t, token_t, col, lit, is_null, is_not_null, unary, binary

    integer, parameter, public :: OP_COL = 1, OP_LIT_INT = 2, OP_LIT_REAL = 3, &
        OP_LIT_LOGICAL = 4, OP_LIT_STRING = 5
    integer, parameter, public :: OP_EQ = 11, OP_NE = 12, OP_LT = 13, OP_LE = 14, &
        OP_GT = 15, OP_GE = 16
    integer, parameter, public :: OP_ADD = 21, OP_SUB = 22, OP_MUL = 23, OP_DIV = 24
    integer, parameter, public :: OP_AND = 31, OP_OR = 32
    integer, parameter, public :: OP_NOT = 41, OP_NEG = 42, OP_IS_NULL = 43

    type :: token_t
        integer :: op = 0
        integer(int64) :: i = 0
        real(real64) :: r = 0
        logical :: l = .false.
        character(:), allocatable :: s      !! Column name or string literal
    end type

    type :: expr_t
        type(token_t), allocatable :: tokens(:)
    end type

    interface lit
        !! A constant. Only needed where there is no column on either side of an operator
        module procedure lit_i32, lit_i64, lit_r32, lit_r64, lit_logical, lit_string
    end interface

  contains

    function col(name) result(e)
        !! Refer to a column by name
        character(*), intent(in) :: name
        type(expr_t) :: e
        allocate(e%tokens(1))
        e%tokens(1)%op = OP_COL
        e%tokens(1)%s = trim(name)
    end function

    function is_null(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_IS_NULL, a)
    end function

    function is_not_null(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_NOT, is_null(a))
    end function

    function lit_i32(x) result(e)
        integer(int32), intent(in) :: x
        type(expr_t) :: e
        e = lit_i64(int(x, int64))
    end function

    function lit_i64(x) result(e)
        integer(int64), intent(in) :: x
        type(expr_t) :: e
        allocate(e%tokens(1))
        e%tokens(1)%op = OP_LIT_INT
        e%tokens(1)%i = x
    end function

    function lit_r32(x) result(e)
        real(real32), intent(in) :: x
        type(expr_t) :: e
        e = lit_r64(real(x, real64))
    end function

    function lit_r64(x) result(e)
        real(real64), intent(in) :: x
        type(expr_t) :: e
        allocate(e%tokens(1))
        e%tokens(1)%op = OP_LIT_REAL
        e%tokens(1)%r = x
    end function

    function lit_logical(x) result(e)
        logical, intent(in) :: x
        type(expr_t) :: e
        allocate(e%tokens(1))
        e%tokens(1)%op = OP_LIT_LOGICAL
        e%tokens(1)%l = x
    end function

    function lit_string(x) result(e)
        character(*), intent(in) :: x
        type(expr_t) :: e
        allocate(e%tokens(1))
        e%tokens(1)%op = OP_LIT_STRING
        e%tokens(1)%s = x
    end function

    function unary(op, a) result(e)
        integer, intent(in) :: op
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        integer :: i, n
        n = size(a%tokens)
        allocate(e%tokens(n + 1))
        do i = 1, n
            e%tokens(i) = a%tokens(i)
        end do
        e%tokens(n+1)%op = op
    end function

    function binary(op, a, b) result(e)
        integer, intent(in) :: op
        type(expr_t), intent(in) :: a, b
        type(expr_t) :: e
        integer :: i, na, nb
        na = size(a%tokens)
        nb = size(b%tokens)
        allocate(e%tokens(na + nb + 1))
        do i = 1, na
            e%tokens(i) = a%tokens(i)
        end do
        do i = 1, nb
            e%tokens(na+i) = b%tokens(i)
        end do
        e%tokens(na+nb+1)%op = op
    end function

end module

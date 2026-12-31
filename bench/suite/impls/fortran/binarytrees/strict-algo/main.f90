program main
  implicit none
  type :: node
    type(node), pointer :: left => null(), right => null()
  end type
  integer :: n = 10
  character(32) :: arg
  integer :: depth
  integer(8) :: iterations, total, i
  type(node), pointer :: long_lived
  character, parameter :: tab = achar(9)

  if (command_argument_count() > 0) then
    call get_command_argument(1, arg)
    read(arg,*) n
  end if
  n = max(n, 6)
  print '(a,i0,a,i0)', 'stretch tree of depth ', n+1, tab//' check: ', temporary(n+1)
  long_lived => build(n)
  do depth = 4, n, 2
    iterations = shiftl(1_8, n-depth+4)
    total = 0
    do i = 1, iterations
      total = total + temporary(depth)
    end do
    print '(i0,a,i0,a,i0)', iterations, tab//' trees of depth ', depth, tab//' check: ', total
  end do
  print '(a,i0,a,i0)', 'long lived tree of depth ', n, tab//' check: ', check(long_lived)
  call release(long_lived)
contains
  recursive function build(d) result(p)
    integer, intent(in) :: d
    type(node), pointer :: p
    allocate(p)
    if (d > 0) then
      p%left => build(d-1)
      p%right => build(d-1)
    end if
  end function

  recursive function check(p) result(count)
    type(node), intent(in) :: p
    integer(8) :: count
    count = 1
    if (associated(p%left)) count = 1 + check(p%left) + check(p%right)
  end function

  recursive subroutine release(p)
    type(node), pointer :: p
    if (associated(p%left)) then
      call release(p%left)
      call release(p%right)
    end if
    deallocate(p)
  end subroutine

  function temporary(d) result(count)
    integer, intent(in) :: d
    type(node), pointer :: p
    integer(8) :: count
    p => build(d)
    count = check(p)
    call release(p)
  end function
end program

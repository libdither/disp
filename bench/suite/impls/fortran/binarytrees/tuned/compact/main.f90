program main
  implicit none
  type :: node
    type(node), pointer :: l => null(), r => null()
  end type
  integer :: n = 10, d
  integer(8) :: it, s, i
  type(node), pointer :: long, p
  character(32) :: a
  character, parameter :: tab = achar(9)

  if (command_argument_count() > 0) then
    call get_command_argument(1, a); read(a, *) n
  end if
  n = max(n, 6)
  p => mk(n + 1)
  print '(a,i0,a,i0)', 'stretch tree of depth ', n + 1, tab//' check: ', chk(p)
  long => mk(n)
  do d = 4, n, 2
    it = shiftl(1_8, n - d + 4); s = 0
    do i = 1, it
      p => mk(d); s = s + chk(p)
    end do
    print '(i0,a,i0,a,i0)', it, tab//' trees of depth ', d, tab//' check: ', s
  end do
  print '(a,i0,a,i0)', 'long lived tree of depth ', n, tab//' check: ', chk(long)
contains
  recursive function mk(dep) result(p)
    integer, intent(in) :: dep
    type(node), pointer :: p
    allocate(p)
    if (dep > 0) then
      p%l => mk(dep - 1); p%r => mk(dep - 1)
    end if
  end function

  recursive integer(8) function chk(p) result(c)
    type(node), pointer :: p
    c = 1
    if (associated(p%l)) c = 1 + chk(p%l) + chk(p%r)
    deallocate(p)
  end function
end program

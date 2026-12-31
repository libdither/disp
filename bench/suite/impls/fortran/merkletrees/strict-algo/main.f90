program main
  implicit none
  type :: node
    unsigned(8) :: hash
    type(node), pointer :: left => null(), right => null()
  end type
  integer :: n = 10
  character(32) :: arg
  type(node), pointer :: root
  integer(8) :: verified
  unsigned(8) :: hash

  if (command_argument_count() > 0) then
    call get_command_argument(1, arg)
    read(arg,*) n
  end if
  root => build(n, 0u_8)
  hash = root%hash
  verified = verify(root)
  print '(a,1x,i0)', hex(hash), verified
contains
  function hex(x) result(h)
    unsigned(8), intent(in) :: x
    character(16) :: h
    character(*), parameter :: digits = '0123456789abcdef'
    integer :: j, k
    do j = 1, 16
      k = int(ibits(x, 64-4*j, 4)) + 1
      h(j:j) = digits(k:k)
    end do
  end function

  unsigned(8) function mix(x)
    unsigned(8), intent(in) :: x
    unsigned(8) :: a, b
    a = ieor(x,shiftr(x,30))*uint(z'bf58476d1ce4e5b9',8)
    b = ieor(a,shiftr(a,27))*uint(z'94d049bb133111eb',8)
    mix = ieor(b,shiftr(b,31))
  end function

  unsigned(8) function combine(a,b)
    unsigned(8), intent(in) :: a, b
    combine = mix(ieor(ieor(a,ishftc(b,17)),uint(z'd1b54a32d192ed03',8)))
  end function

  recursive function build(depth, idx) result(p)
    integer, intent(in) :: depth
    unsigned(8), intent(in) :: idx
    type(node), pointer :: p
    allocate(p)
    if (depth == 0) then
      p%hash = mix(ieor(idx,uint(z'9e3779b97f4a7c15',8)))
    else
      p%left => build(depth-1, shiftl(idx,1))
      p%right => build(depth-1, shiftl(idx,1)+1u_8)
      p%hash = combine(p%left%hash,p%right%hash)
    end if
  end function

  recursive function verify(p) result(count)
    type(node), pointer :: p
    integer(8) :: count, l, r
    logical :: ok
    count = 1
    if (associated(p%left)) then
      ok = p%hash == combine(p%left%hash,p%right%hash)
      l = verify(p%left)
      r = verify(p%right)
      count = merge(1+l+r, 0_8, ok .and. l > 0 .and. r > 0)
    end if
    deallocate(p)
  end function
end program

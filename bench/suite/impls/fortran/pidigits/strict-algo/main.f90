program main
  implicit none
  type :: natural
    integer(8), allocatable :: limb(:)
  end type
  integer(8), parameter :: base = 2_8**32
  integer :: n = 30
  character(32) :: arg
  type(natural) :: x, num, den, rem, temp
  character(10) :: line
  integer :: k, d, i

  if (command_argument_count() > 0) then
    call get_command_argument(1, arg)
    read(arg,*) n
  end if
  ! Store x = acc + 3*num so even after digit elimination all limbs are unsigned.
  x%limb = [3_8]
  num%limb = [1_8]
  den%limb = [1_8]
  k = 0
  i = 0
  line = ''
  do while (i < n)
    k = k+1
    call scale(x, 2*k+1)
    temp = num
    call scale(temp, k-1)
    call add(x, temp)
    call scale(num, k)
    call scale(den, 2*k+1)
    temp = num
    call scale(temp, 4)
    if (less(x, temp)) cycle

    rem = x
    d = 0
    do while (.not.less(rem, den))
      call subtract(rem, den)
      d = d+1
    end do
    ! The two quotients agree iff the remainder plus num is still below den.
    temp = rem
    call add(temp, num)
    if (.not.less(temp, den)) cycle
    i = i+1
    line(mod(i-1,10)+1:mod(i-1,10)+1) = achar(48+d)
    if (mod(i,10) == 0 .or. i == n) then
      print '(a,a,i0)', line, achar(9)//':', i
      line = ''
    end if
    x = rem
    call scale(x, 10)
    call scale(num, 10)
  end do
contains
  subroutine scale(a, factor)
    type(natural), intent(inout) :: a
    integer, intent(in) :: factor
    integer(8) :: carry, v
    integer :: i
    carry = 0
    do i = 1, size(a%limb)
      v = a%limb(i)*factor + carry
      a%limb(i) = mod(v,base)
      carry = v/base
    end do
    if (carry > 0) a%limb = [a%limb,carry]
  end subroutine

  subroutine add(a,b)
    type(natural), intent(inout) :: a
    type(natural), intent(in) :: b
    integer(8) :: carry, v
    integer :: i
    if (size(a%limb) < size(b%limb)) a%limb = [a%limb,(0_8,i=size(a%limb)+1,size(b%limb))]
    carry = 0
    do i = 1, size(a%limb)
      v = a%limb(i) + carry
      if (i <= size(b%limb)) v = v + b%limb(i)
      a%limb(i) = mod(v,base)
      carry = v/base
    end do
    if (carry > 0) a%limb = [a%limb,carry]
  end subroutine

  logical function less(a,b)
    type(natural), intent(in) :: a,b
    integer :: i
    less = size(a%limb) < size(b%limb)
    if (size(a%limb) /= size(b%limb)) return
    do i = size(a%limb), 1, -1
      if (a%limb(i) /= b%limb(i)) then
        less = a%limb(i) < b%limb(i)
        return
      end if
    end do
  end function

  subroutine subtract(a,b)
    type(natural), intent(inout) :: a
    type(natural), intent(in) :: b
    integer(8) :: borrow, v
    integer :: i
    borrow = 0
    do i = 1, size(a%limb)
      v = a%limb(i)-borrow
      if (i <= size(b%limb)) v = v-b%limb(i)
      borrow = merge(1_8,0_8,v < 0)
      a%limb(i) = v + borrow*base
    end do
    i = size(a%limb)
    do while (i > 1)
      if (a%limb(i) /= 0) exit
      i = i-1
    end do
    if (i < size(a%limb)) a%limb = a%limb(:i)
  end subroutine
end program

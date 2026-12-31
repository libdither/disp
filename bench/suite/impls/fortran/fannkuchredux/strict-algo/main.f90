program main
  implicit none
  integer :: n = 7
  character(32) :: arg
  integer, allocatable :: p(:), work(:), count(:)
  integer :: i, r, k, first, flips, best, sign
  integer(8) :: checksum

  if (command_argument_count() > 0) then
    call get_command_argument(1, arg)
    read(arg,*) n
  end if
  allocate(p(0:n-1), work(0:n-1), count(0:n-1))
  p = [(i, i=0,n-1)]
  count = p+1
  best = 0
  checksum = 0
  sign = 1
  do
    work = p
    flips = 0
    do while (work(0) /= 0)
      k = work(0)
      work(:k) = work(k:0:-1)
      flips = flips+1
    end do
    best = max(best, flips)
    checksum = checksum + sign*flips
    sign = -sign
    do r = 1, n-1
      first = p(0)
      p(:r-1) = p(1:r)
      p(r) = first
      count(r) = count(r)-1
      if (count(r) > 0) exit
      count(r) = r+1
    end do
    if (r == n) exit
  end do
  print '(i0)', checksum
  print '(a,i0,a,i0)', 'Pfannkuchen(', n, ') = ', best
end program

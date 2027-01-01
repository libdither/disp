program main
  implicit none
  integer :: n = 7, i, r, k, f, best = 0, sign = 1, p(0:31), w(0:31), c(0:31)
  integer(8) :: sum = 0
  character(32) :: a

  if (command_argument_count() > 0) then
    call get_command_argument(1, a); read(a, *) n
  end if
  do i = 0, n - 1; p(i) = i; c(i) = i + 1; end do
  do
    w(:n - 1) = p(:n - 1); f = 0
    do while (w(0) /= 0)
      k = w(0); w(:k) = w(k:0:-1); f = f + 1
    end do
    best = max(best, f); sum = sum + sign * f; sign = -sign
    do r = 1, n - 1
      k = p(0); p(:r - 1) = p(1:r); p(r) = k
      c(r) = c(r) - 1
      if (c(r) > 0) exit
      c(r) = r + 1
    end do
    if (r == n) exit
  end do
  print '(i0,/,a,i0,a,i0)', sum, 'Pfannkuchen(', n, ') = ', best
end program

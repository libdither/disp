program main
  implicit none
  integer :: n = 200, u, x, y, k, b
  character(32) :: a, hdr
  real(8) :: inv, cr, ci, zr, zi, tr, ti

  if (command_argument_count() > 0) then
    call get_command_argument(1, a); read(a, *) n
  end if
  open(newunit=u, file='/dev/stdout', access='stream', form='unformatted', action='write')
  write(hdr, '(a,i0,1x,i0)') 'P4'//achar(10), n, n
  write(u) trim(hdr)//achar(10)
  inv = 2.0_8 / n
  do y = 0, n - 1
    ci = y * inv - 1; b = 0
    do x = 0, n - 1
      cr = x * inv - 1.5_8; zr = cr; zi = ci
      do k = 1, 50
        tr = zr * zr; ti = zi * zi
        if (tr + ti > 4) exit
        zi = 2 * zr * zi + ci; zr = tr - ti + cr
      end do
      if (k > 50) b = ibset(b, 7 - mod(x, 8))
      if (mod(x, 8) == 7 .or. x + 1 == n) then
        write(u) achar(b); b = 0
      end if
    end do
  end do
  close(u)
end program

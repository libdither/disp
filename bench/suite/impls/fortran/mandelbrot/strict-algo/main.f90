program main
  implicit none
  integer :: n = 200
  character(32) :: arg
  integer :: unit, x, y, j, k
  character(64) :: header
  character(:), allocatable :: row
  real(8) :: inv, cr, ci, zr, zi, tr, ti

  if (command_argument_count() > 0) then
    call get_command_argument(1, arg)
    read(arg,*) n
  end if
  open(newunit=unit, file='/dev/stdout', access='stream', form='unformatted', action='write')
  write(header,'(a,i0,1x,i0)') 'P4'//achar(10), n, n
  write(unit) trim(header)//achar(10)
  allocate(character((n+7)/8) :: row)
  inv = 2.0_8 / n
  do y = 0, n-1
    ci = y*inv - 1.0_8
    row(:) = repeat(achar(0),len(row))
    do x = 0, n-1
      cr = x*inv - 1.5_8
      zr = cr
      zi = ci
      do k = 1, 50
        tr = zr*zr
        ti = zi*zi
        if (tr+ti > 4.0_8) exit
        zi = (zr+zr)*zi + ci
        zr = tr-ti + cr
      end do
      j = x/8+1
      if (k > 50) row(j:j) = achar(ibset(iachar(row(j:j)),7-mod(x,8)))
    end do
    write(unit) row
  end do
  close(unit)
end program

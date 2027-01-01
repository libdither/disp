program main
  implicit none
  character(*), parameter :: src = 'ABCDGHKMNRSTUVWY', dst = 'TVGHCDMKNYSAABWR'
  character :: lut(0:255), ch
  character(:), allocatable :: dat, tmp, seq
  integer :: uin, uout, n = 0, sz = 0, i, s, st, c

  do i = 0, 255; lut(i) = achar(i); end do
  do i = 1, 16
    c = iachar(src(i:i)); lut(c) = dst(i:i); lut(c + 32) = dst(i:i)
  end do
  open(newunit=uin, file='/dev/stdin', access='stream', form='unformatted', action='read')
  allocate(character(65536) :: dat)
  do
    read(uin, iostat=st) ch
    if (st /= 0) exit
    if (n == len(dat)) then
      allocate(character(n * 2) :: tmp); tmp(:n) = dat; call move_alloc(tmp, dat)
    end if
    n = n + 1; dat(n:n) = ch
  end do
  close(uin)

  allocate(character(n) :: seq)
  open(newunit=uout, file='/dev/stdout', access='stream', form='unformatted', action='write')
  i = 1
  do while (i <= n)
    s = i
    do while (i <= n)
      if (dat(i:i) == achar(10)) exit
      i = i + 1
    end do
    if (i <= n) i = i + 1
    if (dat(s:s) == '>') then
      call flush(); write(uout) dat(s:i - 1)
    else
      do c = s, i - 1
        if (dat(c:c) /= achar(10) .and. dat(c:c) /= achar(13)) then
          sz = sz + 1; seq(sz:sz) = lut(iachar(dat(c:c)))
        end if
      end do
    end if
  end do
  call flush(); close(uout)
contains
  subroutine flush()
    integer :: j, k, m
    character(60) :: row
    do j = sz, 1, -60
      m = min(60, j)
      do k = 1, m; row(k:k) = seq(j - k + 1:j - k + 1); end do
      write(uout) row(:m), achar(10)
    end do
    sz = 0
  end subroutine
end program

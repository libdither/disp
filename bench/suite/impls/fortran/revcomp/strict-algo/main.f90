program main
  implicit none
  character(*), parameter :: src = 'ABCDGHKMNRSTUVWYabcdghkmnrstuvwy', dst = 'TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR'
  character :: table(0:255)
  character(:), allocatable :: data, seq
  integer :: n, i, start, last, size, unit

  call read_all(data,n)
  allocate(character(n) :: seq)
  do i = 0, 255
    table(i) = achar(i)
  end do
  do i = 1, len(src)
    table(iachar(src(i:i))) = dst(i:i)
  end do
  open(newunit=unit, file='/dev/stdout', access='stream', form='unformatted', action='write')
  size = 0
  i = 1
  do while (i <= n)
    start = i
    do while (i <= n)
      if (data(i:i) == achar(10) .or. data(i:i) == achar(13)) exit
      i = i+1
    end do
    last = i-1
    if (i <= n) then
      if (data(i:i) == achar(13)) i = i+1
    end if
    if (i <= n) then
      if (data(i:i) == achar(10)) i = i+1
    end if
    if (data(start:start) == '>') then
      call flush_sequence()
      write(unit) data(start:i-1)
    else
      seq(size+1:size+last-start+1) = data(start:last)
      size = size+last-start+1
    end if
  end do
  call flush_sequence()
  close(unit)
contains
  subroutine flush_sequence()
    integer :: j, k, m
    character(60) :: row
    do j = size, 1, -60
      m = min(60,j)
      do k = 1, m
        row(k:k) = table(iachar(seq(j-k+1:j-k+1)))
      end do
      write(unit) row(:m), achar(10)
    end do
    size = 0
  end subroutine

  subroutine read_all(data, n)
    character(:), allocatable, intent(out) :: data
    integer, intent(out) :: n
    character(:), allocatable :: larger
    integer :: unit, stat
    open(newunit=unit, file='/dev/stdin', access='stream', form='unformatted', action='read')
    allocate(character(65536) :: data)
    n = 0
    do
      if (n == len(data)) then
        allocate(character(n*2) :: larger)
        larger(:n) = data
        call move_alloc(larger, data)
      end if
      read(unit, iostat=stat) data(n+1:n+1)
      if (is_iostat_end(stat)) exit
      if (stat /= 0) error stop 'stdin read failed'
      n = n+1
    end do
    close(unit)
  end subroutine
end program

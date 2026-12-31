program main
  implicit none
  character(*), parameter :: alphabet = 'ACGT'
  character(18), parameter :: patterns(*) = [character(18) :: 'GGT','GGTA','GGTATT','GGTATTTTAATT','GGTATTTTAATTTATAGT']
  character(:), allocatable :: data
  integer(1), allocatable :: seq(:)
  integer(8) :: one(0:3) = 0, two(0:15) = 0
  integer :: n, bytes, i, start, b
  logical :: active = .false.

  call read_all(data,bytes)
  allocate(seq(bytes))
  n = 0
  i = 1
  do while (i <= bytes)
    start = i
    do while (i <= bytes)
      if (data(i:i) == achar(10) .or. data(i:i) == achar(13)) exit
      i = i+1
    end do
    if (data(start:start) == '>') then
      if (active) exit
      active = index(data(start:i-1),'>THREE') == 1
    else if (active) then
      do while (start < i)
        b = index('acgt',achar(ior(iachar(data(start:start)),32)))-1
        if (b >= 0) then
          n = n+1
          seq(n) = int(b,1)
        end if
        start = start+1
      end do
    end if
    i = i+1
  end do
  do i = 1, n
    b = seq(i)
    one(b) = one(b)+1
    if (i > 1) then
      b = 4*seq(i-1)+b
      two(b) = two(b)+1
    end if
  end do
  call frequencies(one,max(1,n))
  call frequencies(two,max(1,n-1))
  do i = 1, size(patterns)
    call query(trim(patterns(i)))
  end do
contains
  subroutine frequencies(counts,total)
    integer(8) :: counts(0:), pct
    integer, intent(in) :: total
    integer :: k, j, a, b
    character(2) :: key
    do j = 1, size(counts)
      k = maxloc(counts,dim=1)-1
      a = k/4+1
      b = mod(k,4)+1
      key = alphabet(b:b)
      if (size(counts) == 16) key = alphabet(a:a)//alphabet(b:b)
      pct = (200000_8*counts(k)+total)/(2_8*total)
      print '(a,1x,i0,a,i3.3)', trim(key), pct/1000, '.', mod(pct,1000_8)
      counts(k) = -1
    end do
    print '(a)', ''
  end subroutine

  subroutine query(pattern)
    character(*), intent(in) :: pattern
    integer(8), allocatable :: keys(:), counts(:)
    integer(8) :: code, mask, capacity, pos
    integer :: k, j
    k = len(pattern)
    mask = shiftl(1_8,2*k)-1
    capacity = 2
    do while (capacity < 2*min(int(n,8),mask+1))
      capacity = capacity*2
    end do
    allocate(keys(0:capacity-1), counts(0:capacity-1))
    keys = -1
    counts = 0
    code = 0
    do j = 1, n
      code = iand(shiftl(code,2)+seq(j),mask)
      if (j < k) cycle
      pos = slot(code,keys)
      keys(pos) = code
      counts(pos) = counts(pos)+1
    end do
    code = 0
    do j = 1, k
      code = shiftl(code,2) + index(alphabet,pattern(j:j))-1
    end do
    print '(i0,a,a)', counts(slot(code,keys)), achar(9), pattern
  end subroutine

  integer(8) function slot(key,keys)
    integer(8), intent(in) :: key, keys(0:)
    integer(8) :: mask
    mask = size(keys,kind=8)-1
    slot = iand(ieor(key,shiftr(key,17))*1000003_8,mask)
    do while (keys(slot) /= -1 .and. keys(slot) /= key)
      slot = iand(slot+1,mask)
    end do
  end function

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

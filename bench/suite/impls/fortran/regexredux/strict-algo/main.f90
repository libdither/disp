program main
  implicit none
  character(26), parameter :: patterns(*) = [character(26) :: &
      "agggtaaa|tttaccct", &
      "[cgt]gggtaaa|tttaccc[acg]", &
      "a[act]ggtaaa|tttacc[agt]t", &
      "ag[act]gtaaa|tttac[agt]ct", &
      "agg[act]taaa|ttta[agt]cct", &
      "aggg[acg]aaa|ttt[cgt]ccct", &
      "agggt[cgt]aa|tt[acg]accct", &
      "agggta[cgt]a|t[acg]taccct", &
      "agggtaa[cgt]|[acg]ttaccct"]
  character(:), allocatable :: a, b, tmp
  integer :: bytes, n, clen, start, i, j, pass, m
  integer :: table(0:65535) = 0, counts(9) = 0, next(9) = 0
  integer :: key, run, p, base, strand, change, shift
  integer, parameter :: seeds(2) = [int(b'0010101011000000'),int(b'1111110001010111')]

  call read_all(a, bytes)
  n = 0
  start = 1
  do i = 1, bytes
    if (a(i:i) /= achar(10)) cycle
    do j = start, i-1
      if (a(j:j) == '>') exit
      n = n+1
      a(n:n) = a(j:j)
    end do
    start = i+1
  end do
  a(n+1:n+bytes-start+1) = a(start:bytes)
  n = n+bytes-start+1
  clen = n

  ! Encode both exact 8-mers and the three possible changes at each position.
  do strand = 1, 2
    key = seeds(strand)
    table(key) = 1
    do i = 0, 7
      shift = 2*merge(7-i,i,strand == 1)
      do change = 1, 3
        table(ieor(key,shiftl(change,shift))) = i+2
      end do
    end do
  end do
  key = 0
  run = 0
  do i = 1, n
    base = index('acgt',achar(ior(iachar(a(i:i)),32)))-1
    if (base < 0) then
      run = 0
      cycle
    end if
    run = run+1
    key = iand(key*4+base,65535)
    p = table(key)
    if (run < 8 .or. p == 0) cycle
    if (i >= next(p)) then
      counts(p) = counts(p)+1
      next(p) = i+8
    end if
  end do
  do i = 1, 9
    print '(a,1x,i0)', trim(patterns(i)), counts(i)
  end do

  allocate(character(2*n+1) :: b)
  do pass = 1, 5
    call substitute(a(:n), b, pass, m)
    call move_alloc(a,tmp)
    call move_alloc(b,a)
    call move_alloc(tmp,b)
    n = m
  end do
  print '(a)', ''
  print '(i0)', bytes, clen, n
contains
  subroutine substitute(src,dst,pass,m)
    character(*), intent(in) :: src
    character(*), intent(out) :: dst
    integer, intent(in) :: pass
    integer, intent(out) :: m
    integer :: i, j, width
    character(3), parameter :: repl(3) = ['<4>','<3>','<2>']
    character :: opening, closing
    i = 1
    m = 0
    do while (i <= len(src))
      width = 0
      select case (pass)
      case (1)
        select case (src(i:min(i+3,len(src))))
        case ('tHaN','tHat')
          width = 4
        end select
      case (2)
        select case (src(i:min(i+2,len(src))))
        case ('aND','caN','HaD','HaS','WaS')
          width = 3
        end select
      case (3)
        select case (src(i:min(i+1,len(src))))
        case ('aN','aS','at','BY')
          width = 2
        end select
      case (4,5)
        opening = merge('<','|',pass == 4)
        closing = merge('>','|',pass == 4)
        if (src(i:i) == opening) then
          j = index(src(i+1:),closing)
          if (j == 0) then
            dst(m+1:m+len(src)-i+1) = src(i:)
            m = m+len(src)-i+1
            return
          else if (pass == 4 .or. j > 1) then
            m = m+1
            dst(m:m) = merge('|','-',pass == 4)
            i = i+j+1
            cycle
          end if
        end if
      end select
      if (width > 0) then
        dst(m+1:m+3) = repl(pass)
        m = m+3
        i = i+width
      else
        m = m+1
        dst(m:m) = src(i:i)
        i = i+1
      end if
    end do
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

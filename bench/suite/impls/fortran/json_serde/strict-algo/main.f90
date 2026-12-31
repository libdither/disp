program main
  implicit none
  ! Preorder storage. The first child follows its parent, and after skips the subtree.
  type :: node
    character :: kind
    integer :: after
    character(:), allocatable :: key, text
    unsigned(8) :: value = 0u_8
  end type
  integer :: n = 50
  character(32) :: arg
  type(node), allocatable :: tree(:)
  character(:), allocatable :: raw, output
  character(32) :: opt
  character(160) :: item
  integer :: used, i, size, pos, last
  integer(8) :: count
  unsigned(8) :: total, hash

  if (command_argument_count() > 0) then
    call get_command_argument(1, arg)
    read(arg,*) n
  end if
  allocate(character(160*n+64) :: output)
  allocate(tree(12*n+3))
  used = 0
  call put('{"items":[')
  do i = 0, n-1
    if (i > 0) call put(',')
    opt = 'null'
    if (mod(i,5) /= 0) write(opt,'(i0)') mod(i*17+3,1000)
    write(item,'(*(g0))') '{"id":',i,',"active":',trim(merge('true ','false',mod(i,2) == 0)), &
      ',"name":"item_',i,'","tags":[',mod(i,7),',',mod(i+1,7),',',mod(i+2,7), &
      '],"meta":{"score":',mod(i*37+11,10000),',"opt":',trim(opt),'}}'
    call put(trim(item))
  end do
  write(item,'(*(g0))') '],"count":',n,'}'
  call put(trim(item))
  call move_alloc(output,raw)
  size = used
  allocate(character(size) :: output)
  used = 0
  pos = 1
  last = 0
  call parse('')
  count = 0
  total = 0u_8
  call walk(1)
  call serialize(1)
  if (pos /= size+1 .or. used /= size .or. output /= raw(:size)) error stop 'roundtrip failed'
  hash = uint(z'cbf29ce484222325',8)
  do i = 1, size
    hash = ieor(hash,uint(iachar(output(i:i)),8))*1099511628211u_8
  end do
  print '(3(i0,1x),a)', size, count, total, hex(hash)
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

  subroutine put(s)
    character(*), intent(in) :: s
    output(used+1:used+len(s)) = s
    used = used+len(s)
  end subroutine

  function quoted() result(s)
    character(:), allocatable :: s
    integer :: finish
    if (raw(pos:pos) /= '"') error stop 'expected string'
    finish = pos + index(raw(pos+1:size),'"')
    s = raw(pos+1:finish-1)
    pos = finish+1
  end function

  recursive subroutine parse(key)
    character(*), intent(in) :: key
    character(:), allocatable :: name
    character :: c, closing
    integer :: idx, digit
    last = last+1
    idx = last
    tree(idx)%key = key
    c = raw(pos:pos)
    tree(idx)%kind = c
    select case (c)
    case ('{','[')
      closing = merge('}',']',c == '{')
      pos = pos+1
      do while (raw(pos:pos) /= closing)
        if (last > idx) then
          if (raw(pos:pos) /= ',') error stop 'expected comma'
          pos = pos+1
        end if
        name = ''
        if (c == '{') then
          name = quoted()
          if (raw(pos:pos) /= ':') error stop 'expected colon'
          pos = pos+1
        end if
        call parse(name)
      end do
      pos = pos+1
    case ('"')
      tree(idx)%text = quoted()
    case ('t','f','n')
      pos = pos+merge(5,4,c == 'f')
    case ('0':'9')
      tree(idx)%kind = 'i'
      do
        digit = iachar(raw(pos:pos))-48
        if (digit < 0 .or. digit > 9) exit
        tree(idx)%value = tree(idx)%value*10u_8+uint(digit,8)
        pos = pos+1
      end do
    case default
      error stop 'unexpected token'
    end select
    tree(idx)%after = last+1
  end subroutine

  recursive subroutine walk(idx)
    integer, intent(in) :: idx
    integer :: child
    count = count+1
    if (tree(idx)%kind == 'i') total = total+tree(idx)%value
    child = idx+1
    do while (child < tree(idx)%after)
      call walk(child)
      child = tree(child)%after
    end do
  end subroutine

  recursive subroutine serialize(idx)
    integer, intent(in) :: idx
    integer :: child
    character :: c
    character(20) :: number
    c = tree(idx)%kind
    select case (c)
    case ('{','[')
      call put(c)
      child = idx+1
      do while (child < tree(idx)%after)
        if (child > idx+1) call put(',')
        if (c == '{') call put('"'//tree(child)%key//'":')
        call serialize(child)
        child = tree(child)%after
      end do
      call put(merge('}',']',c == '{'))
    case ('"')
      call put('"'//tree(idx)%text//'"')
    case ('i')
      write(number,'(i0)') tree(idx)%value
      call put(trim(number))
    case ('t')
      call put('true')
    case ('f')
      call put('false')
    case ('n')
      call put('null')
    end select
  end subroutine
end program

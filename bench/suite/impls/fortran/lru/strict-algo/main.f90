program main
  implicit none
  type :: entry
    integer :: prev = -1, next = -1
    logical :: present = .false.
    unsigned(8) :: value
  end type
  integer :: n = 2000
  character(32) :: arg
  type(entry) :: cache(0:511)
  integer :: head = -1, tail = -1, hits = 0, misses = 0, evictions = 0, size = 0, k, step
  unsigned(8) :: state = uint(z'123456789abcdef0',8), hash = uint(z'cbf29ce484222325',8)
  unsigned(8), parameter :: prime = 1099511628211u_8

  if (command_argument_count() > 0) then
    call get_command_argument(1, arg)
    read(arg,*) n
  end if
  do step = 0, n-1
    state = state*6364136223846793005u_8 + 1442695040888963407u_8
    k = int(ibits(state,16,9))
    if (mod(shiftr(state,32),10u_8) < 6u_8) then
      if (.not.cache(k)%present) then
        misses = misses+1
        hash = ieor(hash,uint(k+1,8))*prime
        cycle
      end if
      hits = hits+1
      hash = ieor(hash,cache(k)%value)*prime
    else
      cache(k)%value = ibits(ieor(shiftr(state,8),uint(step,8)),0,32)
    end if
    if (cache(k)%present) then
      call unlink(k)
    else if (size == 256) then
      call unlink(tail)
      evictions = evictions+1
    else
      size = size+1
    end if
    cache(k)%present = .true.
    cache(k)%prev = -1
    cache(k)%next = head
    if (head >= 0) cache(head)%prev = k
    if (head < 0) tail = k
    head = k
  end do
  k = head
  do while (k >= 0)
    hash = ieor(hash,ior(shiftl(uint(k,8),32),cache(k)%value))*prime
    k = cache(k)%next
  end do
  print '(4(i0,1x),a)', hits, misses, evictions, size, hex(hash)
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

  subroutine unlink(key)
    integer, value :: key
    integer :: p, q
    p = cache(key)%prev
    q = cache(key)%next
    if (p >= 0) cache(p)%next = q
    if (p < 0) head = q
    if (q >= 0) cache(q)%prev = p
    if (q < 0) tail = p
    cache(key)%present = .false.
  end subroutine
end program

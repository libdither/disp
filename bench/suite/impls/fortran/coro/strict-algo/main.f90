program main
  implicit none
  type :: filter
    integer :: prime, next = 0
  end type
  type(filter), allocatable :: stages(:)
  integer :: n = 100
  character(32) :: arg
  integer :: x, head, stage, tail

  if (command_argument_count() > 0) then
    call get_command_argument(1, arg)
    read(arg,*) n
  end if
  allocate(stages(n))
  head = 0
  tail = 0
  x = 2
  do while (tail < n)
    stage = head
    do while (stage /= 0)
      if (mod(x, stages(stage)%prime) == 0) exit
      stage = stages(stage)%next
    end do
    if (stage == 0) then
      print '(i0)', x
      if (tail > 0) stages(tail)%next = tail+1
      tail = tail+1
      stages(tail)%prime = x
      head = 1
    end if
    x = x+1
  end do
end program

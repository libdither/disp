program main
  implicit none
  type :: body
    real(8) :: p(3), v(3), mass
  end type
  integer :: n = 1000
  character(32) :: arg
  integer :: i, j, step
  real(8) :: d(3), mag, d2, momentum(3)
  ! Initial velocities and masses already scaled to the oracle's year and solar mass.
  type(body) :: b(5) = [ &
      body([0.0_8, 0.0_8, 0.0_8], &
           [0.0_8, 0.0_8, 0.0_8], 39.47841760435743_8), &
      body([4.841431442464721_8, -1.1603200440274284_8, -0.10362204447112311_8], &
           [0.606326392995832_8, 2.81198684491626_8, -0.02521836165988763_8], 0.03769367487038949_8), &
      body([8.34336671824458_8, 4.124798564124305_8, -0.4035234171143214_8], &
           [-1.0107743461787924_8, 1.8256623712304119_8, 0.008415761376584154_8], 0.011286326131968767_8), &
      body([12.894369562139131_8, -15.111151401698631_8, -0.22330757889265573_8], &
           [1.0827910064415354_8, 0.8687130181696082_8, -0.010832637401363636_8], 0.0017237240570597112_8), &
      body([15.379697114850917_8, -25.919314609987964_8, 0.17925877295037118_8], &
           [0.979090732243898_8, 0.5946989986476762_8, -0.034755955504078104_8], 0.0020336868699246304_8) ]

  if (command_argument_count() > 0) then
    call get_command_argument(1, arg)
    read(arg,*) n
  end if
  momentum = 0
  do i = 1, 5
    momentum = momentum + b(i)%v * b(i)%mass
  end do
  b(1)%v = -momentum / b(1)%mass
  print '(f12.9)', energy()
  do step = 1, n
    do i = 1, 5
      do j = i+1, 5
        d = b(i)%p - b(j)%p
        d2 = squared(d)
        mag = 0.01_8 / (d2*sqrt(d2))
        b(i)%v = b(i)%v - (d*b(j)%mass)*mag
        b(j)%v = b(j)%v + (d*b(i)%mass)*mag
      end do
    end do
    do i = 1, 5
      b(i)%p = b(i)%p + 0.01_8*b(i)%v
    end do
  end do
  print '(f12.9)', energy()
contains
  real(8) function squared(x)
    real(8), intent(in) :: x(3)
    squared = x(1)*x(1) + x(2)*x(2) + x(3)*x(3)
  end function

  real(8) function energy()
    integer :: i, j
    energy = 0
    do i = 1, 5
      energy = energy + 0.5_8*b(i)%mass*squared(b(i)%v)
      do j = i+1, 5
        energy = energy - (b(i)%mass*b(j)%mass)/sqrt(squared(b(i)%p-b(j)%p))
      end do
    end do
  end function
end program

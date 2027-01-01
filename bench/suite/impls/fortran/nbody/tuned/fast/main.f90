program main
  implicit none
  integer :: n = 1000, step, i
  character(32) :: arg
  real(8) :: px(5) = [0.0_8, 4.841431442464721_8, 8.34336671824458_8, 12.894369562139131_8, 15.379697114850917_8]
  real(8) :: py(5) = [0.0_8, -1.1603200440274284_8, 4.124798564124305_8, -15.111151401698631_8, -25.919314609987964_8]
  real(8) :: pz(5) = [0.0_8, -0.10362204447112311_8, -0.4035234171143214_8, -0.22330757889265573_8, 0.17925877295037118_8]
  real(8) :: vx(5) = [0.0_8, 0.606326392995832_8, -1.0107743461787924_8, 1.0827910064415354_8, 0.979090732243898_8]
  real(8) :: vy(5) = [0.0_8, 2.81198684491626_8, 1.8256623712304119_8, 0.8687130181696082_8, 0.5946989986476762_8]
  real(8) :: vz(5) = [0.0_8, -0.02521836165988763_8, 0.008415761376584154_8, -0.010832637401363636_8, -0.034755955504078104_8]
  real(8), parameter :: m(5) = [39.47841760435743_8, 0.03769367487038949_8, 0.011286326131968767_8, &
    0.0017237240570597112_8, 0.0020336868699246304_8]
  real(8) :: dx(10), dy(10), dz(10), d2(10), mag(10), mx, my, mz

  if (command_argument_count() > 0) then
    call get_command_argument(1, arg)
    read(arg, *) n
  end if

  mx = 0.0_8; my = 0.0_8; mz = 0.0_8
  do i = 2, 5
    mx = mx + vx(i) * m(i); my = my + vy(i) * m(i); mz = mz + vz(i) * m(i)
  end do
  vx(1) = -mx / m(1); vy(1) = -my / m(1); vz(1) = -mz / m(1)

  print '(f12.9)', energy()
  do step = 1, n
    dx(1)=px(1)-px(2); dy(1)=py(1)-py(2); dz(1)=pz(1)-pz(2)
    dx(2)=px(1)-px(3); dy(2)=py(1)-py(3); dz(2)=pz(1)-pz(3)
    dx(3)=px(1)-px(4); dy(3)=py(1)-py(4); dz(3)=pz(1)-pz(4)
    dx(4)=px(1)-px(5); dy(4)=py(1)-py(5); dz(4)=pz(1)-pz(5)
    dx(5)=px(2)-px(3); dy(5)=py(2)-py(3); dz(5)=pz(2)-pz(3)
    dx(6)=px(2)-px(4); dy(6)=py(2)-py(4); dz(6)=pz(2)-pz(4)
    dx(7)=px(2)-px(5); dy(7)=py(2)-py(5); dz(7)=pz(2)-pz(5)
    dx(8)=px(3)-px(4); dy(8)=py(3)-py(4); dz(8)=pz(3)-pz(4)
    dx(9)=px(3)-px(5); dy(9)=py(3)-py(5); dz(9)=pz(3)-pz(5)
    dx(10)=px(4)-px(5); dy(10)=py(4)-py(5); dz(10)=pz(4)-pz(5)

    d2 = dx*dx + dy*dy + dz*dz
    mag = 0.01_8 / (d2 * sqrt(d2))

    vx(1) = vx(1) - (dx(1)*m(2))*mag(1) - (dx(2)*m(3))*mag(2) - (dx(3)*m(4))*mag(3) - (dx(4)*m(5))*mag(4)
    vy(1) = vy(1) - (dy(1)*m(2))*mag(1) - (dy(2)*m(3))*mag(2) - (dy(3)*m(4))*mag(3) - (dy(4)*m(5))*mag(4)
    vz(1) = vz(1) - (dz(1)*m(2))*mag(1) - (dz(2)*m(3))*mag(2) - (dz(3)*m(4))*mag(3) - (dz(4)*m(5))*mag(4)

    vx(2) = vx(2) + (dx(1)*m(1))*mag(1) - (dx(5)*m(3))*mag(5) - (dx(6)*m(4))*mag(6) - (dx(7)*m(5))*mag(7)
    vy(2) = vy(2) + (dy(1)*m(1))*mag(1) - (dy(5)*m(3))*mag(5) - (dy(6)*m(4))*mag(6) - (dy(7)*m(5))*mag(7)
    vz(2) = vz(2) + (dz(1)*m(1))*mag(1) - (dz(5)*m(3))*mag(5) - (dz(6)*m(4))*mag(6) - (dz(7)*m(5))*mag(7)

    vx(3) = vx(3) + (dx(2)*m(1))*mag(2) + (dx(5)*m(2))*mag(5) - (dx(8)*m(4))*mag(8) - (dx(9)*m(5))*mag(9)
    vy(3) = vy(3) + (dy(2)*m(1))*mag(2) + (dy(5)*m(2))*mag(5) - (dy(8)*m(4))*mag(8) - (dy(9)*m(5))*mag(9)
    vz(3) = vz(3) + (dz(2)*m(1))*mag(2) + (dz(5)*m(2))*mag(5) - (dz(8)*m(4))*mag(8) - (dz(9)*m(5))*mag(9)

    vx(4) = vx(4) + (dx(3)*m(1))*mag(3) + (dx(6)*m(2))*mag(6) + (dx(8)*m(3))*mag(8) - (dx(10)*m(5))*mag(10)
    vy(4) = vy(4) + (dy(3)*m(1))*mag(3) + (dy(6)*m(2))*mag(6) + (dy(8)*m(3))*mag(8) - (dy(10)*m(5))*mag(10)
    vz(4) = vz(4) + (dz(3)*m(1))*mag(3) + (dz(6)*m(2))*mag(6) + (dz(8)*m(3))*mag(8) - (dz(10)*m(5))*mag(10)

    vx(5) = vx(5) + (dx(4)*m(1))*mag(4) + (dx(7)*m(2))*mag(7) + (dx(9)*m(3))*mag(9) + (dx(10)*m(4))*mag(10)
    vy(5) = vy(5) + (dy(4)*m(1))*mag(4) + (dy(7)*m(2))*mag(7) + (dy(9)*m(3))*mag(9) + (dy(10)*m(4))*mag(10)
    vz(5) = vz(5) + (dz(4)*m(1))*mag(4) + (dz(7)*m(2))*mag(7) + (dz(9)*m(3))*mag(9) + (dz(10)*m(4))*mag(10)

    px = px + 0.01_8 * vx
    py = py + 0.01_8 * vy
    pz = pz + 0.01_8 * vz
  end do
  print '(f12.9)', energy()
contains
  real(8) function energy()
    integer :: i1, i2
    real(8) :: ex, ey, ez
    energy = 0.0_8
    do i1 = 1, 5
      energy = energy + 0.5_8 * m(i1) * (vx(i1)*vx(i1) + vy(i1)*vy(i1) + vz(i1)*vz(i1))
      do i2 = i1 + 1, 5
        ex = px(i1) - px(i2); ey = py(i1) - py(i2); ez = pz(i1) - pz(i2)
        energy = energy - (m(i1) * m(i2)) / sqrt(ex*ex + ey*ey + ez*ez)
      end do
    end do
  end function
end program

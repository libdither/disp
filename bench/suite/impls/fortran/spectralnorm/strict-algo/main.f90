program main
  implicit none
  integer :: n = 100
  character(32) :: arg
  real(8), allocatable :: u(:), v(:), tmp(:)
  real(8) :: uv, vv
  integer :: i

  if (command_argument_count() > 0) then
    call get_command_argument(1, arg)
    read(arg,*) n
  end if
  allocate(u(n), v(n), tmp(n))
  u = 1.0_8
  do i = 1, 10
    call mul(u, tmp, .false.)
    call mul(tmp, v, .true.)
    call mul(v, tmp, .false.)
    call mul(tmp, u, .true.)
  end do
  uv = 0
  vv = 0
  do i = 1, n
    uv = uv + u(i)*v(i)
    vv = vv + v(i)*v(i)
  end do
  print '(f0.9)', sqrt(uv/vv)
contains
  subroutine mul(src, dst, trans)
    real(8), intent(in) :: src(0:)
    real(8), intent(out) :: dst(0:)
    logical, intent(in) :: trans
    integer(8) :: i, j, k, denom
    real(8) :: s
    do i = 0, n-1
      s = 0
      do j = 0, n-1
        k = i+j
        denom = k*(k+1)/2 + merge(j,i,trans) + 1
        s = s + (1.0_8 / real(denom,8)) * src(j)
      end do
      dst(i) = s
    end do
  end subroutine
end program

program main
  implicit none
  integer :: n = 100, i
  character(32) :: a
  real(8), allocatable :: u(:), v(:), t(:)

  if (command_argument_count() > 0) then
    call get_command_argument(1, a); read(a, *) n
  end if
  allocate(u(n), v(n), t(n))
  u = 1
  do i = 1, 10
    call mul(u, t, .false.); call mul(t, v, .true.)
    call mul(v, t, .false.); call mul(t, u, .true.)
  end do
  print '(f0.9)', sqrt(dot_product(u, v) / dot_product(v, v))
contains
  subroutine mul(src, dst, tr)
    real(8), intent(in) :: src(0:)
    real(8), intent(out) :: dst(0:)
    logical, intent(in) :: tr
    integer(8) :: i, j, k
    real(8) :: s
    do i = 0, n - 1
      s = 0
      do j = 0, n - 1
        k = i + j
        s = s + src(j) / real(k * (k + 1) / 2 + merge(j, i, tr) + 1, 8)
      end do
      dst(i) = s
    end do
  end subroutine
end program

module sn_mod
  use iso_c_binding
  implicit none
  type, bind(c) :: job_t
    type(c_ptr) :: src
    type(c_ptr) :: dst
    integer(c_int) :: n
    integer(c_int) :: lo
    integer(c_int) :: hi
    integer(c_int) :: trans
  end type
contains
  recursive function mul_range(arg) bind(c) result(ret)
    type(c_ptr), value :: arg
    type(c_ptr) :: ret
    type(job_t), pointer :: j
    real(8), pointer :: src(:), dst(:)
    integer :: n, n4, i, col
    integer(8) :: i0, d, step, d0, d1, d2, d3
    real(8) :: s0, s1, s2, s3

    call c_f_pointer(arg, j)
    n = j%n
    call c_f_pointer(j%src, src, [n])
    call c_f_pointer(j%dst, dst, [n])
    n4 = (n / 4) * 4

    if (j%trans /= 0) then
      do i = j%lo, j%hi - 1
        i0 = int(i, 8)
        d = i0 * (i0 + 1_8) / 2_8 + 1_8
        step = i0 + 2_8
        s0 = 0.0_8; s1 = 0.0_8; s2 = 0.0_8; s3 = 0.0_8
        do col = 1, n4, 4
          d0 = d; d = d + step; step = step + 1_8
          d1 = d; d = d + step; step = step + 1_8
          d2 = d; d = d + step; step = step + 1_8
          d3 = d; d = d + step; step = step + 1_8
          s0 = s0 + src(col) / real(d0, 8)
          s1 = s1 + src(col + 1) / real(d1, 8)
          s2 = s2 + src(col + 2) / real(d2, 8)
          s3 = s3 + src(col + 3) / real(d3, 8)
        end do
        s0 = (s0 + s1) + (s2 + s3)
        do col = n4 + 1, n
          s0 = s0 + src(col) / real(d, 8)
          d = d + step; step = step + 1_8
        end do
        dst(i + 1) = s0
      end do
    else
      do i = j%lo, j%hi - 1
        i0 = int(i, 8)
        d = i0 * (i0 + 1_8) / 2_8 + i0 + 1_8
        step = i0 + 1_8
        s0 = 0.0_8; s1 = 0.0_8; s2 = 0.0_8; s3 = 0.0_8
        do col = 1, n4, 4
          d0 = d; d = d + step; step = step + 1_8
          d1 = d; d = d + step; step = step + 1_8
          d2 = d; d = d + step; step = step + 1_8
          d3 = d; d = d + step; step = step + 1_8
          s0 = s0 + src(col) / real(d0, 8)
          s1 = s1 + src(col + 1) / real(d1, 8)
          s2 = s2 + src(col + 2) / real(d2, 8)
          s3 = s3 + src(col + 3) / real(d3, 8)
        end do
        s0 = (s0 + s1) + (s2 + s3)
        do col = n4 + 1, n
          s0 = s0 + src(col) / real(d, 8)
          d = d + step; step = step + 1_8
        end do
        dst(i + 1) = s0
      end do
    end if
    ret = c_null_ptr
  end function
end module

program main
  use iso_c_binding
  use sn_mod
  implicit none
  interface
    function pthread_create(th, attr, fn, arg) bind(c, name='pthread_create')
      import :: c_int, c_int64_t, c_ptr, c_funptr
      integer(c_int64_t), intent(out) :: th
      type(c_ptr), value :: attr, arg
      type(c_funptr), value :: fn
      integer(c_int) :: pthread_create
    end function
    function pthread_join(th, retval) bind(c, name='pthread_join')
      import :: c_int, c_int64_t, c_ptr
      integer(c_int64_t), value :: th
      type(c_ptr), value :: retval
      integer(c_int) :: pthread_join
    end function
    function sysconf(name) bind(c, name='sysconf')
      import :: c_int, c_long
      integer(c_int), value :: name
      integer(c_long) :: sysconf
    end function
  end interface

  integer :: n = 100, i, cpus, nt
  real(8), allocatable, target :: u(:), v(:), tmp(:)
  character(32) :: arg

  if (command_argument_count() > 0) then
    call get_command_argument(1, arg)
    read(arg, *) n
  end if
  allocate(u(n), v(n), tmp(n))
  u = 1.0_8; v = 0.0_8; tmp = 0.0_8
  cpus = int(max(1_c_long, min(16_c_long, sysconf(84_c_int))))
  if (n >= 128) then
    nt = min(cpus, n / 32)
  else
    nt = 1
  end if

  do i = 1, 10
    call mul_par(u, tmp, 0)
    call mul_par(tmp, v, 1)
    call mul_par(v, tmp, 0)
    call mul_par(tmp, u, 1)
  end do
  print '(f0.9)', sqrt(dot_product(u, v) / dot_product(v, v))
  deallocate(u, v, tmp)
contains
  subroutine mul_par(src, dst, trans)
    real(8), target, intent(in) :: src(:)
    real(8), target, intent(out) :: dst(:)
    integer, intent(in) :: trans
    type(job_t), target :: jobs(16)
    integer(c_int64_t) :: threads(16)
    type(c_ptr) :: dummy
    integer :: t, rc
    if (nt <= 1) then
      jobs(1) = job_t(c_loc(src(1)), c_loc(dst(1)), n, 0, n, trans)
      dummy = mul_range(c_loc(jobs(1)))
      return
    end if
    do t = 1, nt
      jobs(t) = job_t(c_loc(src(1)), c_loc(dst(1)), n, (n * (t - 1)) / nt, (n * t) / nt, trans)
      if (t < nt) then
        rc = pthread_create(threads(t), c_null_ptr, c_funloc(mul_range), c_loc(jobs(t)))
      end if
    end do
    dummy = mul_range(c_loc(jobs(nt)))
    do t = 1, nt - 1
      rc = pthread_join(threads(t), c_null_ptr)
    end do
  end subroutine
end program

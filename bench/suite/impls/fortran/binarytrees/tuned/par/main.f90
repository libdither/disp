module bt_mod
  use iso_c_binding
  implicit none
  type, bind(c) :: job_t
    integer(c_int) :: depth
    integer(c_int64_t) :: iters
    integer(c_int64_t) :: total
  end type
contains
  recursive integer function build(l, r, top, d) result(idx)
    integer, intent(inout) :: l(:), r(:), top
    integer, intent(in) :: d
    top = top + 1
    idx = top
    if (d > 0) then
      l(idx) = build(l, r, top, d - 1)
      r(idx) = build(l, r, top, d - 1)
    else
      l(idx) = 0
      r(idx) = 0
    end if
  end function

  recursive integer(8) function check(l, r, idx) result(c)
    integer, intent(in) :: l(:), r(:), idx
    c = 1_8
    if (l(idx) > 0) c = 1_8 + check(l, r, l(idx)) + check(l, r, r(idx))
  end function

  recursive function run_job(arg) bind(c) result(ret)
    type(c_ptr), value :: arg
    type(c_ptr) :: ret
    type(job_t), pointer :: j
    integer, allocatable :: l(:), r(:)
    integer :: top, root, sz
    integer(8) :: i, s
    call c_f_pointer(arg, j)
    sz = ishft(1, j%depth + 1)
    allocate(l(sz), r(sz))
    s = 0_8
    do i = 1_8, j%iters
      top = 0
      root = build(l, r, top, j%depth)
      s = s + check(l, r, root)
    end do
    deallocate(l, r)
    j%total = s
    ret = c_null_ptr
  end function
end module

program main
  use iso_c_binding
  use bt_mod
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

  integer :: n = 10, d, top, sroot, lroot, cpus, nt, t, rc
  integer(8) :: iters, total, lo, hi
  integer, allocatable :: sl(:), sr(:), ll(:), lr(:)
  type(job_t), target :: jobs(16)
  integer(c_int64_t) :: threads(16)
  type(c_ptr) :: dummy
  character(32) :: arg
  character, parameter :: tab = achar(9)

  if (command_argument_count() > 0) then
    call get_command_argument(1, arg)
    read(arg, *) n
  end if
  n = max(n, 6)
  cpus = int(max(1_c_long, min(16_c_long, sysconf(84_c_int))))

  allocate(sl(ishft(1, n + 2)), sr(ishft(1, n + 2)))
  top = 0; sroot = build(sl, sr, top, n + 1)
  print '(a,i0,a,i0)', 'stretch tree of depth ', n + 1, tab//' check: ', check(sl, sr, sroot)
  deallocate(sl, sr)

  allocate(ll(ishft(1, n + 1)), lr(ishft(1, n + 1)))
  top = 0; lroot = build(ll, lr, top, n)

  do d = 4, n, 2
    iters = shiftl(1_8, n - d + 4)
    nt = int(min(int(cpus, 8), iters))
    if (nt > 1 .and. iters >= 8_8) then
      do t = 1, nt
        lo = (iters * int(t - 1, 8)) / int(nt, 8)
        hi = (iters * int(t, 8)) / int(nt, 8)
        jobs(t)%depth = d
        jobs(t)%iters = hi - lo
        jobs(t)%total = 0_8
        if (t < nt) then
          rc = pthread_create(threads(t), c_null_ptr, c_funloc(run_job), c_loc(jobs(t)))
        end if
      end do
      dummy = run_job(c_loc(jobs(nt)))
      total = jobs(nt)%total
      do t = 1, nt - 1
        rc = pthread_join(threads(t), c_null_ptr)
        total = total + jobs(t)%total
      end do
    else
      jobs(1)%depth = d
      jobs(1)%iters = iters
      jobs(1)%total = 0_8
      dummy = run_job(c_loc(jobs(1)))
      total = jobs(1)%total
    end if
    print '(i0,a,i0,a,i0)', iters, tab//' trees of depth ', d, tab//' check: ', total
  end do

  print '(a,i0,a,i0)', 'long lived tree of depth ', n, tab//' check: ', check(ll, lr, lroot)
  deallocate(ll, lr)
end program

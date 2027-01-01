module fk_mod
  use iso_c_binding
  implicit none
  type, bind(c) :: chunk_t
    integer(c_int) :: n
    integer(c_int64_t) :: start_idx
    integer(c_int64_t) :: end_idx
    integer(c_int64_t) :: fact(21)
    integer(c_int64_t) :: checksum
    integer(c_int64_t) :: max_flips
  end type
contains
  recursive function run_chunk(arg) bind(c) result(ret)
    type(c_ptr), value :: arg
    type(c_ptr) :: ret
    type(chunk_t), pointer :: ch
    integer(1) :: p(0:31), pp(0:31), cnt(0:31), tmp(0:31), t, p0, q0
    integer :: n, i, j, k, d, m, q, qq, lo, hi
    integer(8) :: rem, idx, flips, checksum, max_flips

    call c_f_pointer(arg, ch)
    n = ch%n
    p = 0_1; pp = 0_1; cnt = 0_1
    do i = 0, n - 1
      p(i) = int(i, 1)
    end do

    rem = ch%start_idx
    do k = n - 1, 1, -1
      d = int(rem / ch%fact(k + 1))
      rem = mod(rem, ch%fact(k + 1))
      cnt(k) = int(d, 1)
      if (d > 0) then
        m = k + 1
        do i = 0, m - 1
          tmp(i) = p(mod(i + d, m))
        end do
        do i = 0, m - 1
          p(i) = tmp(i)
        end do
      end if
    end do

    checksum = 0_8
    max_flips = 0_8
    idx = ch%start_idx
    do
      q0 = p(0)
      if (q0 /= 0_1) then
        flips = 1_8
        if (p(int(q0)) /= 0_1) then
          do i = 0, n - 1
            pp(i) = p(i)
          end do
          q = int(q0)
          do
            qq = int(pp(q))
            if (qq == 0) exit
            pp(q) = int(q, 1)
            if (q >= 3) then
              lo = 1; hi = q - 1
              do while (lo < hi)
                t = pp(lo); pp(lo) = pp(hi); pp(hi) = t
                lo = lo + 1; hi = hi - 1
              end do
            end if
            q = qq
            flips = flips + 1_8
          end do
        end if
        if (flips > max_flips) max_flips = flips
        if (iand(idx, 1_8) == 0_8) then
          checksum = checksum + flips
        else
          checksum = checksum - flips
        end if
      end if

      idx = idx + 1_8
      if (idx == ch%end_idx) exit

      if (cnt(1) == 0_1) then
        t = p(0); p(0) = p(1); p(1) = t
        cnt(1) = 1_1
      else
        t = p(0); p(0) = p(1); p(1) = t
        cnt(1) = 0_1
        do i = 2, n - 1
          p0 = p(0)
          do j = 0, i - 1
            p(j) = p(j + 1)
          end do
          p(i) = p0
          cnt(i) = cnt(i) + 1_1
          if (int(cnt(i)) <= i) exit
          cnt(i) = 0_1
        end do
      end if
    end do

    ch%checksum = checksum
    ch%max_flips = max_flips
    ret = c_null_ptr
  end function
end module

program main
  use iso_c_binding
  use fk_mod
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

  integer :: n = 7, i, cpus, nt, t, rc
  integer(8) :: fact(21), total, lo, hi, checksum = 0_8, max_flips = 0_8
  type(chunk_t), target :: chunks(16)
  integer(c_int64_t) :: threads(16)
  type(c_ptr) :: dummy
  character(32) :: arg

  if (command_argument_count() > 0) then
    call get_command_argument(1, arg)
    read(arg, *) n
  end if

  if (n >= 2) then
    fact = 1_8
    do i = 1, min(n, 20)
      fact(i + 1) = fact(i) * int(i, 8)
    end do
    total = fact(n + 1)
    cpus = int(max(1_c_long, min(16_c_long, sysconf(84_c_int))))
    if (n >= 8 .and. cpus > 1) then
      nt = min(cpus, n)
      do t = 1, nt
        lo = (total * int(t - 1, 8)) / int(nt, 8)
        hi = (total * int(t, 8)) / int(nt, 8)
        chunks(t)%n = n
        chunks(t)%start_idx = lo
        chunks(t)%end_idx = hi
        chunks(t)%fact = fact
        chunks(t)%checksum = 0_8
        chunks(t)%max_flips = 0_8
        if (t < nt) then
          rc = pthread_create(threads(t), c_null_ptr, c_funloc(run_chunk), c_loc(chunks(t)))
        end if
      end do
      dummy = run_chunk(c_loc(chunks(nt)))
      do t = 1, nt - 1
        rc = pthread_join(threads(t), c_null_ptr)
      end do
      do t = 1, nt
        checksum = checksum + chunks(t)%checksum
        if (chunks(t)%max_flips > max_flips) max_flips = chunks(t)%max_flips
      end do
    else
      chunks(1)%n = n
      chunks(1)%start_idx = 0_8
      chunks(1)%end_idx = total
      chunks(1)%fact = fact
      chunks(1)%checksum = 0_8
      chunks(1)%max_flips = 0_8
      dummy = run_chunk(c_loc(chunks(1)))
      checksum = chunks(1)%checksum
      max_flips = chunks(1)%max_flips
    end if
  end if
  print '(i0)', checksum
  print '(a,i0,a,i0)', 'Pfannkuchen(', n, ') = ', max_flips
end program

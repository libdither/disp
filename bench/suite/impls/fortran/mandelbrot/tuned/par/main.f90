module mb_mod
  use iso_c_binding
  implicit none
  type, bind(c) :: job_t
    type(c_ptr) :: pixels
    type(c_ptr) :: cr
    integer(c_int) :: n
    integer(c_int) :: row_bytes
    integer(c_int) :: total_bytes
    integer(c_int) :: padded_n
    integer(c_int) :: y0
    integer(c_int) :: y1
    real(c_double) :: inv_n
  end type
contains
  recursive integer function mandel8(cr_arr, off, ci) result(b)
    real(8), intent(in) :: cr_arr(:)
    integer, intent(in) :: off
    real(8), intent(in) :: ci
    real(8) :: c0, c1, c2, c3, c4, c5, c6, c7
    real(8) :: zr0, zi0, tr0, ti0, zr1, zi1, tr1, ti1
    real(8) :: zr2, zi2, tr2, ti2, zr3, zi3, tr3, ti3
    real(8) :: zr4, zi4, tr4, ti4, zr5, zi5, tr5, ti5
    real(8) :: zr6, zi6, tr6, ti6, zr7, zi7, tr7, ti7
    integer :: outer, inner

    c0 = cr_arr(off + 1); c1 = cr_arr(off + 2); c2 = cr_arr(off + 3); c3 = cr_arr(off + 4)
    c4 = cr_arr(off + 5); c5 = cr_arr(off + 6); c6 = cr_arr(off + 7); c7 = cr_arr(off + 8)
    zr0 = c0; zi0 = ci; tr0 = zr0*zr0; ti0 = zi0*zi0
    zr1 = c1; zi1 = ci; tr1 = zr1*zr1; ti1 = zi1*zi1
    zr2 = c2; zi2 = ci; tr2 = zr2*zr2; ti2 = zi2*zi2
    zr3 = c3; zi3 = ci; tr3 = zr3*zr3; ti3 = zi3*zi3
    zr4 = c4; zi4 = ci; tr4 = zr4*zr4; ti4 = zi4*zi4
    zr5 = c5; zi5 = ci; tr5 = zr5*zr5; ti5 = zi5*zi5
    zr6 = c6; zi6 = ci; tr6 = zr6*zr6; ti6 = zi6*zi6
    zr7 = c7; zi7 = ci; tr7 = zr7*zr7; ti7 = zi7*zi7

    do outer = 1, 7
      if (.not. (tr0+ti0 <= 4.0_8 .or. tr1+ti1 <= 4.0_8 .or. tr2+ti2 <= 4.0_8 .or. tr3+ti3 <= 4.0_8 &
            .or. tr4+ti4 <= 4.0_8 .or. tr5+ti5 <= 4.0_8 .or. tr6+ti6 <= 4.0_8 .or. tr7+ti7 <= 4.0_8)) then
        b = 0
        return
      end if
      do inner = 1, 7
        zi0 = (zr0+zr0)*zi0 + ci; zr0 = tr0-ti0 + c0; tr0 = zr0*zr0; ti0 = zi0*zi0
        zi1 = (zr1+zr1)*zi1 + ci; zr1 = tr1-ti1 + c1; tr1 = zr1*zr1; ti1 = zi1*zi1
        zi2 = (zr2+zr2)*zi2 + ci; zr2 = tr2-ti2 + c2; tr2 = zr2*zr2; ti2 = zi2*zi2
        zi3 = (zr3+zr3)*zi3 + ci; zr3 = tr3-ti3 + c3; tr3 = zr3*zr3; ti3 = zi3*zi3
        zi4 = (zr4+zr4)*zi4 + ci; zr4 = tr4-ti4 + c4; tr4 = zr4*zr4; ti4 = zi4*zi4
        zi5 = (zr5+zr5)*zi5 + ci; zr5 = tr5-ti5 + c5; tr5 = zr5*zr5; ti5 = zi5*zi5
        zi6 = (zr6+zr6)*zi6 + ci; zr6 = tr6-ti6 + c6; tr6 = zr6*zr6; ti6 = zi6*zi6
        zi7 = (zr7+zr7)*zi7 + ci; zr7 = tr7-ti7 + c7; tr7 = zr7*zr7; ti7 = zi7*zi7
      end do
    end do
    b = 0
    if (tr0 + ti0 <= 4.0_8) b = ior(b, 128)
    if (tr1 + ti1 <= 4.0_8) b = ior(b, 64)
    if (tr2 + ti2 <= 4.0_8) b = ior(b, 32)
    if (tr3 + ti3 <= 4.0_8) b = ior(b, 16)
    if (tr4 + ti4 <= 4.0_8) b = ior(b, 8)
    if (tr5 + ti5 <= 4.0_8) b = ior(b, 4)
    if (tr6 + ti6 <= 4.0_8) b = ior(b, 2)
    if (tr7 + ti7 <= 4.0_8) b = ior(b, 1)
  end function

  recursive function render_job(arg) bind(c) result(ret)
    type(c_ptr), value :: arg
    type(c_ptr) :: ret
    type(job_t), pointer :: j
    character(kind=c_char), pointer :: pix(:)
    real(8), pointer :: cr_arr(:)
    integer :: y, bx, full_bytes, rem_bits, mask, base
    real(8) :: ci

    call c_f_pointer(arg, j)
    call c_f_pointer(j%pixels, pix, [j%total_bytes])
    call c_f_pointer(j%cr, cr_arr, [j%padded_n])
    full_bytes = j%n / 8
    rem_bits = mod(j%n, 8)
    if (rem_bits == 0) then
      mask = 255
    else
      mask = iand(ishft(255, 8 - rem_bits), 255)
    end if
    do y = j%y0, j%y1 - 1
      ci = real(y, 8) * j%inv_n - 1.0_8
      base = y * j%row_bytes
      do bx = 0, full_bytes - 1
        pix(base + bx + 1) = achar(mandel8(cr_arr, bx * 8, ci))
      end do
      if (rem_bits > 0) then
        pix(base + full_bytes + 1) = achar(iand(mandel8(cr_arr, full_bytes * 8, ci), mask))
      end if
    end do
    ret = c_null_ptr
  end function
end module

program main
  use iso_c_binding
  use mb_mod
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

  integer :: n = 200, row_bytes, padded_n, total_bytes, x, cpus, nt, t, rc, uout
  real(8) :: inv_n
  real(8), allocatable, target :: cr_arr(:)
  character(kind=c_char), allocatable, target :: pixels(:)
  type(job_t), target :: jobs(16)
  integer(c_int64_t) :: threads(16)
  type(c_ptr) :: dummy
  character(32) :: arg
  character(64) :: hdr

  if (command_argument_count() > 0) then
    call get_command_argument(1, arg)
    read(arg, *) n
  end if
  inv_n = 2.0_8 / real(n, 8)
  row_bytes = (n + 7) / 8
  padded_n = row_bytes * 8
  total_bytes = max(1, n * row_bytes)

  allocate(cr_arr(padded_n), pixels(total_bytes))
  do x = 0, n - 1
    cr_arr(x + 1) = real(x, 8) * inv_n - 1.5_8
  end do
  do x = n, padded_n - 1
    cr_arr(x + 1) = 4.0_8
  end do

  cpus = int(max(1_c_long, min(16_c_long, sysconf(84_c_int))))
  if (n >= 64 .and. cpus > 1) then
    nt = min(cpus, n / 16)
    do t = 1, nt
      jobs(t) = job_t(c_loc(pixels(1)), c_loc(cr_arr(1)), n, row_bytes, total_bytes, padded_n, &
                      (n * (t - 1)) / nt, (n * t) / nt, inv_n)
      if (t < nt) then
        rc = pthread_create(threads(t), c_null_ptr, c_funloc(render_job), c_loc(jobs(t)))
      end if
    end do
    dummy = render_job(c_loc(jobs(nt)))
    do t = 1, nt - 1
      rc = pthread_join(threads(t), c_null_ptr)
    end do
  else
    jobs(1) = job_t(c_loc(pixels(1)), c_loc(cr_arr(1)), n, row_bytes, total_bytes, padded_n, 0, n, inv_n)
    dummy = render_job(c_loc(jobs(1)))
  end if

  open(newunit=uout, file='/dev/stdout', access='stream', form='unformatted', action='write')
  write(hdr, '(a,i0,1x,i0)') 'P4'//achar(10), n, n
  write(uout) trim(hdr)//achar(10)
  if (n * row_bytes > 0) write(uout) pixels(1:n * row_bytes)
  close(uout)
  deallocate(cr_arr, pixels)
end program

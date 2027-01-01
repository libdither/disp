module rc_mod
  use iso_c_binding
  implicit none
  interface
    function c_malloc(sz) bind(c, name='malloc')
      import :: c_size_t, c_ptr
      integer(c_size_t), value :: sz
      type(c_ptr) :: c_malloc
    end function
    subroutine c_free(p) bind(c, name='free')
      import :: c_ptr
      type(c_ptr), value :: p
    end subroutine
  end interface

  type, bind(c) :: sec_t
    type(c_ptr) :: dat
    type(c_ptr) :: lut
    type(c_ptr) :: out_ptr
    integer(c_int) :: dat_len
    integer(c_int) :: h_lo
    integer(c_int) :: h_hi
    integer(c_int) :: b_lo
    integer(c_int) :: b_hi
    integer(c_int) :: out_len
  end type
contains
  recursive function process_sec(arg) bind(c) result(ret)
    type(c_ptr), value :: arg
    type(c_ptr) :: ret
    type(sec_t), pointer :: s
    character(kind=c_char), pointer :: dat(:), lut(:), dst(:)
    integer :: blen, cap, op, col, need, i, k, ch_i
    character(kind=c_char) :: ch

    call c_f_pointer(arg, s)
    blen = s%b_hi - s%b_lo + 1
    if (blen <= 0) then
      s%out_ptr = c_null_ptr
      s%out_len = 0
      ret = c_null_ptr
      return
    end if
    call c_f_pointer(s%dat, dat, [s%dat_len])
    call c_f_pointer(s%lut, lut, [256])
    cap = blen + blen / 60 + 4
    s%out_ptr = c_malloc(int(cap, c_size_t))
    call c_f_pointer(s%out_ptr, dst, [cap])

    op = 0; col = 0; i = s%b_hi
    do while (i >= s%b_lo)
      need = 60 - col
      if (i - s%b_lo + 1 >= need) then
        do k = 1, need
          ch = dat(i)
          i = i - 1
          ch_i = iachar(ch)
          if (ch_i <= 13) then
            if (ch_i == 10 .or. ch_i == 13) exit
          end if
          op = op + 1
          dst(op) = lut(ch_i + 1)
          col = col + 1
        end do
        if (col == 60) then
          op = op + 1
          dst(op) = achar(10)
          col = 0
        end if
      else
        ch = dat(i)
        i = i - 1
        ch_i = iachar(ch)
        if (ch_i /= 10 .and. ch_i /= 13) then
          op = op + 1
          dst(op) = lut(ch_i + 1)
          col = col + 1
          if (col == 60) then
            op = op + 1
            dst(op) = achar(10)
            col = 0
          end if
        end if
      end if
    end do
    if (col > 0) then
      op = op + 1
      dst(op) = achar(10)
    end if
    s%out_len = op
    ret = c_null_ptr
  end function
end module

program main
  use iso_c_binding
  use rc_mod
  implicit none
  interface
    function c_read(fd, buf, cnt) bind(c, name='read')
      import :: c_int, c_size_t, c_ptr
      integer(c_int), value :: fd
      type(c_ptr), value :: buf
      integer(c_size_t), value :: cnt
      integer(c_size_t) :: c_read
    end function
    function c_write(fd, buf, cnt) bind(c, name='write')
      import :: c_int, c_size_t, c_ptr
      integer(c_int), value :: fd
      type(c_ptr), value :: buf
      integer(c_size_t), value :: cnt
      integer(c_size_t) :: c_write
    end function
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
  end interface

  character(*), parameter :: src = 'ABCDGHKMNRSTUVWY', dst = 'TVGHCDMKNYSAABWR'
  character(kind=c_char), target :: lut(256), chunk(65536)
  character(kind=c_char), allocatable, target :: dat(:), tmp(:)
  type(sec_t), allocatable, target :: secs(:), tmp_secs(:)
  integer(c_int64_t) :: threads(16)
  type(c_ptr) :: dummy
  integer :: i, c, cap, n, pos, h_lo, h_hi, b_lo, b_hi, sec_cap, nsec, spawned, rc
  integer(c_size_t) :: got

  do i = 0, 255
    lut(i + 1) = achar(i)
  end do
  do i = 1, 16
    c = iachar(src(i:i))
    lut(c + 1) = dst(i:i)
    lut(c + 33) = dst(i:i)
  end do

  cap = 65536; n = 0
  allocate(dat(cap))
  do
    got = c_read(0_c_int, c_loc(chunk(1)), 65536_c_size_t)
    if (got <= 0_c_size_t) exit
    if (n + int(got) > cap) then
      do while (n + int(got) > cap)
        cap = cap * 2
      end do
      allocate(tmp(cap))
      if (n > 0) tmp(1:n) = dat(1:n)
      call move_alloc(tmp, dat)
    end if
    dat(n + 1:n + int(got)) = chunk(1:int(got))
    n = n + int(got)
  end do

  if (n == 0) then
    deallocate(dat)
    stop
  end if

  sec_cap = 16; nsec = 0
  allocate(secs(sec_cap))
  pos = 1
  do while (pos <= n)
    h_lo = 1; h_hi = 0
    if (dat(pos) == '>') then
      h_lo = pos
      do while (pos <= n)
        if (dat(pos) == achar(10)) exit
        pos = pos + 1
      end do
      if (pos <= n) pos = pos + 1
      h_hi = pos - 1
    end if
    b_lo = pos
    do while (pos <= n)
      if (dat(pos) == '>') exit
      pos = pos + 1
    end do
    b_hi = pos - 1
    if (nsec == sec_cap) then
      sec_cap = sec_cap * 2
      allocate(tmp_secs(sec_cap))
      tmp_secs(1:nsec) = secs(1:nsec)
      call move_alloc(tmp_secs, secs)
    end if
    nsec = nsec + 1
    secs(nsec) = sec_t(c_loc(dat(1)), c_loc(lut(1)), c_null_ptr, n, h_lo, h_hi, b_lo, b_hi, 0)
  end do

  spawned = 0
  if (nsec > 1 .and. n >= 256 * 1024) then
    do i = 1, nsec - 1
      if (spawned < 16) then
        spawned = spawned + 1
        rc = pthread_create(threads(spawned), c_null_ptr, c_funloc(process_sec), c_loc(secs(i)))
      else
        dummy = process_sec(c_loc(secs(i)))
      end if
    end do
    dummy = process_sec(c_loc(secs(nsec)))
    do i = 1, spawned
      rc = pthread_join(threads(i), c_null_ptr)
    end do
  else
    do i = 1, nsec
      dummy = process_sec(c_loc(secs(i)))
    end do
  end if

  do i = 1, nsec
    if (secs(i)%h_hi >= secs(i)%h_lo) then
      call write_all(c_loc(dat(secs(i)%h_lo)), secs(i)%h_hi - secs(i)%h_lo + 1)
    end if
    if (secs(i)%out_len > 0) then
      call write_all(secs(i)%out_ptr, secs(i)%out_len)
      call c_free(secs(i)%out_ptr)
    end if
  end do
  deallocate(secs, dat)
contains
  subroutine write_all(ptr, cnt)
    type(c_ptr), intent(in) :: ptr
    integer, intent(in) :: cnt
    character(kind=c_char), pointer :: buf(:)
    integer :: off
    integer(c_size_t) :: w
    call c_f_pointer(ptr, buf, [cnt])
    off = 0
    do while (off < cnt)
      w = c_write(1_c_int, c_loc(buf(off + 1)), int(cnt - off, c_size_t))
      if (w <= 0_c_size_t) exit
      off = off + int(w)
    end do
  end subroutine
end program

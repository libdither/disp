program main
  implicit none
  integer, parameter :: IM = 139968, IA = 3877, IC = 29573, BUFSZ = 65536
  character(*), parameter :: alu = &
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGG" // &
    "TCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCG" // &
    "GGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGG" // &
    "AGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTC" // &
    "TCAAAAA"
  character(len=len(alu) + 60), parameter :: alu_ext = alu // alu(1:60)
  integer :: i, n = 1000, seed = 42, uout, used = 0
  real(8), parameter :: iub(15) = [0.27_8, 0.12_8, 0.12_8, 0.27_8, (0.02_8, i = 1, 11)]
  real(8), parameter :: hs(4) = [0.3029549426680_8, 0.1979883004921_8, 0.1975473066391_8, 0.3015094502008_8]
  character(BUFSZ) :: buf
  character :: lut(0:IM - 1)
  character(32) :: arg

  if (command_argument_count() > 0) then
    call get_command_argument(1, arg)
    read(arg, *) n
  end if
  open(newunit=uout, file='/dev/stdout', access='stream', form='unformatted', action='write')

  call write_str('>ONE Homo sapiens alu'//achar(10))
  call write_repeat(2 * n)
  call write_str('>TWO IUB ambiguity codes'//achar(10))
  call build_lut('acgtBDHKMNRSVWY', iub)
  call write_random(3 * n)
  call write_str('>THREE Homo sapiens frequency'//achar(10))
  call build_lut('acgt', hs)
  call write_random(5 * n)
  call flush_buf()
  close(uout)
contains
  subroutine flush_buf()
    if (used > 0) then
      write(uout) buf(1:used)
      used = 0
    end if
  end subroutine

  subroutine write_str(s)
    character(*), intent(in) :: s
    if (used + len(s) > BUFSZ) call flush_buf()
    buf(used + 1:used + len(s)) = s
    used = used + len(s)
  end subroutine

  subroutine write_repeat(count)
    integer, intent(in) :: count
    integer :: pos, rem, m
    pos = 1
    rem = count
    do while (rem > 0)
      m = min(60, rem)
      if (used + m + 1 > BUFSZ) call flush_buf()
      buf(used + 1:used + m) = alu_ext(pos:pos + m - 1)
      buf(used + m + 1:used + m + 1) = achar(10)
      used = used + m + 1
      pos = pos + m
      if (pos > len(alu)) pos = pos - len(alu)
      rem = rem - m
    end do
  end subroutine

  subroutine build_lut(letters, p)
    character(*), intent(in) :: letters
    real(8), intent(in) :: p(:)
    real(8) :: cum
    integer :: j, lo, hi, s
    cum = 0.0_8
    lo = 0
    do j = 1, size(p)
      cum = cum + p(j)
      if (j == size(p)) then
        hi = IM
      else
        hi = int(cum * real(IM, 8))
        do while (hi < IM)
          if (real(hi, 8) / real(IM, 8) >= cum) exit
          hi = hi + 1
        end do
        do while (hi > 0)
          if (real(hi - 1, 8) / real(IM, 8) < cum) exit
          hi = hi - 1
        end do
      end if
      do s = lo, hi - 1
        lut(s) = letters(j:j)
      end do
      lo = hi
    end do
  end subroutine

  subroutine write_random(count)
    integer, intent(in) :: count
    integer :: s, rem, m, base, k
    s = seed
    rem = count
    do while (rem > 0)
      m = min(60, rem)
      if (used + m + 1 > BUFSZ) call flush_buf()
      base = used
      do k = 1, m
        s = mod(s * IA + IC, IM)
        buf(base + k:base + k) = lut(s)
      end do
      buf(base + m + 1:base + m + 1) = achar(10)
      used = base + m + 1
      rem = rem - m
    end do
    seed = s
  end subroutine
end program

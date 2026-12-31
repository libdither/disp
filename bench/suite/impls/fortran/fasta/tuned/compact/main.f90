program main
  implicit none
  character(*), parameter :: alu = &
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGG" // &
    "TCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCG" // &
    "GGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGG" // &
    "AGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTC" // &
    "TCAAAAA"
  integer :: n = 1000, seed = 42, i
  character(32) :: a

  if (command_argument_count() > 0) then
    call get_command_argument(1, a); read(a, *) n
  end if
  call emit('>ONE Homo sapiens alu', 2 * n, [real(8) ::])
  call emit('>TWO IUB ambiguity codes', 3 * n, [0.27_8, 0.12_8, 0.12_8, 0.27_8, (0.02_8, i = 1, 11)])
  call emit('>THREE Homo sapiens frequency', 5 * n, [0.3029549426680_8, 0.1979883004921_8, 0.1975473066391_8, 0.3015094502008_8])
contains
  subroutine emit(hdr, cnt, p)
    character(*), intent(in) :: hdr
    integer, intent(in) :: cnt
    real(8), intent(in) :: p(:)
    character(*), parameter :: abc = 'acgtBDHKMNRSVWY'
    character(60) :: ln
    real(8) :: c(size(p)), r
    integer :: i, j, k, m
    print '(a)', hdr
    if (size(p) > 0) then
      c(1) = p(1); do k = 2, size(p); c(k) = c(k - 1) + p(k); end do
    end if
    do i = 1, cnt, 60
      m = min(60, cnt - i + 1)
      do j = 1, m
        if (size(p) == 0) then
          k = mod(i + j - 2, len(alu)) + 1; ln(j:j) = alu(k:k)
        else
          seed = mod(seed * 3877 + 29573, 139968); r = real(seed, 8) / 139968
          do k = 1, size(p); if (r < c(k)) exit; end do
          ln(j:j) = abc(k:k)
        end if
      end do
      print '(a)', ln(:m)
    end do
  end subroutine
end program

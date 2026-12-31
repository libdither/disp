program main
  implicit none
  integer :: n = 1000
  character(32) :: arg
  integer :: i
  character(*), parameter :: alu = "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGG" // &
      "TCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCG" // &
      "GGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGG" // &
      "AGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTC" // &
      "TCAAAAA"
  real(8), parameter :: iub(15) = [0.27_8,0.12_8,0.12_8,0.27_8, (0.02_8, i=1,11)]
  real(8), parameter :: human(4) = [0.3029549426680_8,0.1979883004921_8,0.1975473066391_8,0.3015094502008_8]
  integer :: seed = 42, j, k, m
  character(60) :: line

  if (command_argument_count() > 0) then
    call get_command_argument(1, arg)
    read(arg,*) n
  end if
  print '(a)', '>ONE Homo sapiens alu'
  do i = 1, 2*n, 60
    m = min(60, 2*n-i+1)
    do j = 1, m
      k = mod(i+j-2,len(alu))+1
      line(j:j) = alu(k:k)
    end do
    print '(a)', line(:m)
  end do
  print '(a)', '>TWO IUB ambiguity codes'
  call random_lines(3*n, iub)
  print '(a)', '>THREE Homo sapiens frequency'
  call random_lines(5*n, human)
contains
  subroutine random_lines(length, prob)
    integer, intent(in) :: length
    real(8), intent(in) :: prob(:)
    character(*), parameter :: letters = 'acgtBDHKMNRSVWY'
    integer :: i, j, k, m
    real(8) :: cum(size(prob)), r
    cum(1) = prob(1)
    do k = 2, size(prob)
      cum(k) = cum(k-1)+prob(k)
    end do
    do i = 1, length, 60
      m = min(60,length-i+1)
      do j = 1, m
        seed = mod(seed*3877+29573,139968)
        r = real(seed,8)/139968
        do k = 1, size(prob)
          if (r < cum(k)) exit
        end do
        line(j:j) = letters(k:k)
      end do
      print '(a)', line(:m)
    end do
  end subroutine
end program

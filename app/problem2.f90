program main
  use aoc_utilities
  implicit none

  character(len=:),allocatable :: program
  integer :: iunit, i, idist, imove
  character(len=1) :: c  ! current character
  character(len=*),parameter :: waypoints = 'roygbv'

  call clk%tic()

  open(unit=iunit, file='inputs/day2.txt', status='old')
  program = read_line(iunit)
  idist = 0
  i = 1
  c = 'r'
  do i = 1, len(program)
    imove = move(c, program(i:i))
    idist = idist + imove
    c = program(i:i)
  end do
  print*, '2a', idist

  call clk%toc('2')

  contains

    integer function move(c, d)
      character(len=*), intent(in) :: c  !! current character
      character(len=*), intent(in) :: d  !! destination character
      move = mod(code(d) - code(c), 6)
     if (move<=0) move = 6 + move
    end function move
    integer function code(c)
      character(len=*), intent(in) :: c
      code = index(waypoints, c) - 1  ! index in list
    end function code

 end program main

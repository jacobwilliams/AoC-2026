program main
  use aoc_utilities
  implicit none

  character(len=1),dimension(:),allocatable :: program
  integer :: iunit, i, idist, imove
  character(len=1) :: c  ! current character
  character(len=*),parameter :: waypoints = 'roygbv'
  integer,dimension(6) :: icounts

  call clk%tic()

  ! part 2:
  open(unit=iunit, file='inputs/day2.txt', status='old')
  program = str_to_array(read_line(iunit))
  call go()
  print*, '2a', idist

  ! part 2:
  icounts(1) = count(program == 'r')
  icounts(2) = count(program == 'o')
  icounts(3) = count(program == 'y')
  icounts(4) = count(program == 'g')
  icounts(5) = count(program == 'b')
  icounts(6) = count(program == 'v')
  program = repeat('r', icounts(1)) // repeat('v', icounts(6)) // repeat('b', icounts(5)) // &
            repeat('g', icounts(4)) // repeat('y', icounts(3)) // repeat('o', icounts(2))
  call go()
  print*, '2b', idist

  call clk%toc('2')

  contains

    subroutine go()
      idist = 0
      i = 1
      c = 'r'
      do i = 1, size(program)
        imove = move(c, program(i))
        idist = idist + imove
        c = program(i)
      end do
    end subroutine go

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

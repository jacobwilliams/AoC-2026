program main
  use aoc_utilities
  implicit none

  character(len=1),dimension(:,:),allocatable :: array
  integer :: i, j, d, nrows, ncols, isquares

  array = read_file_to_char_array('inputs/day3.txt')
  nrows = size(array, 1)
  ncols = size(array, 2)

  isquares = 0 ! count of the squares
    do i = 1, nrows-1
      do j = 1, ncols-1
        ! i,j is the top-left of potential square
        if (array(i,j)/='#') cycle ! not a square
        do d = 1, min(nrows-i, ncols-j)  ! look for all squares
          if (array(i,j)=='#' .and. &
              array(i+d,j)=='#' .and. &
              array(i,j+d)=='#' .and. &
              array(i+d,j+d)=='#') then
            isquares = isquares + 1
            print*, 'Square found at: ', i, j
          end if
        end do
      end do
    end do

  print*, '3a', isquares

  call clk%tic()



  call clk%toc('3')

 end program main

program main
  use aoc_utilities
  implicit none

  integer,dimension(:),allocatable :: iarray, iarray_unique, icount
  integer :: i

  call clk%tic()

  iarray = read_file_to_integer_array('inputs/day1.txt')
  iarray_unique = unique(iarray)
  allocate(icount(size(iarray_unique)))
  icount = [(count(iarray==iarray_unique(i)), i = 1, size(iarray_unique))]
  call sort(icount, iarray_unique)

  print*, '1a', product(iarray_unique(size(iarray_unique)-2:size(iarray_unique)))  ! most common
  print*, '1b', product(iarray_unique(1:3))  ! least common

  call clk%toc('1')

 end program main

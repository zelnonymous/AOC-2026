module day3_solver
  use aoc_utils
  implicit none
  private
  character(len=:), allocatable :: lines(:)
  type :: square
    integer :: x
    integer :: y
    integer :: w
  end type
  type(square), allocatable :: squares(:)
  public :: run
contains
  subroutine run()
    integer :: x, y, x2, w, square_count
    lines = read_input("inputs/day3.txt")
    if (size(lines) == 0) then
      print *, "Fatal error: input file appears to be invalid."
      error stop
    end if
    square_count = 0
    allocate(squares(size(lines) * len_trim(lines(1))))
    ! First, lets walk the grid.  We will test each '#'
    ! to see if it is the top left corner of a square by searching 
    ! the rest of that row for additional '#' (the corresponding top
    ! right corner).  When we find one, take the distance between the two (w)
    ! and check that w spaces down the grid at each of the two x indexes is also
    ! a #.  If it is, we've found a square.
    ! Since 
    do y = 1, size(lines)
      inner: do x = 1, len_trim(lines(y))
        if (lines(y)(x:x) /= "#") cycle inner
        find_squares: do x2 = x + 1, len_trim(lines(y))
          if (lines(y)(x2:x2) /= "#") cycle find_squares
          w = x2 - x
          if (y + w > size(lines)) cycle find_squares
          if (lines(y + w)(x:x) == "#" .and. lines(y + w)(x2:x2) == "#") then
            square_count = square_count + 1
            squares(square_count) = square(x, y, w)
          end if
        end do find_squares
      end do inner
    end do
    print *, "Part 1: ", square_count

  end subroutine run
end module day3_solver

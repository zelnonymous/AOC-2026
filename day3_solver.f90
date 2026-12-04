module day3_solver
  use aoc_utils
  implicit none
  private
  character(len=:), allocatable :: lines(:)
  public :: run
contains
  subroutine run()
    integer :: x, y
    integer :: square_count, square_count_all
    lines = read_input("inputs/day3.txt")
    if (size(lines) == 0) then
      print *, "Fatal error: input file appears to be invalid."
      error stop
    end if
    square_count = 0
    square_count_all = 0
    ! First, lets walk the grid.  We will test each '#' to see if it is a square
    do y = 1, size(lines)
      inner: do x = 1, len_trim(lines(y))
        if (lines(y)(x:x) /= "#") cycle inner
        square_count = square_count + count_squares(x, y)
        square_count_all = square_count_all + count_all_squares(x, y)
      end do inner
    end do
    print *, "Part 1: ", square_count
    print *, "Part 2: ", square_count_all
  end subroutine run
  ! Part 1:
  ! Test if this '#' is the top left corner of a square. To do this, we walk the remainder
  ! of the row and look for an additional '#' that could represent to top right corner of
  ! the square. To determine if this is the case, we take the traveled width (w) and 
  ! check for the presence of the bottom corners (provided that vertical travel wouldn't
  ! be checking out of bounds).
  function count_squares(x, y) result(cnt)
    integer, intent(in) :: x, y
    integer :: x2, w
    integer :: cnt
    cnt = 0
    do x2 = x + 1, len_trim(lines(y))
      if (lines(y)(x2:x2) /= "#") cycle
      w = x2 - x
      if (y + w > size(lines)) cycle
      if (lines(y + w)(x:x) == "#" .and. lines(y + w)(x2:x2) == "#") then
        cnt = cnt + 1
      end if
    end do
  end function
  ! Part 2: Now squares can be angled, too.  When we run our square detection,
  ! we are still getting the 'top left' vertices (in a full on diamond, this
  ! would be the vertex at the top).  To find the second vertex, we have to walk
  ! both horizontally and vertically from the point of the initial #.  We can then
  ! use the changes in x and y between the two points to calculate where the other
  ! vertices should be.
  function count_all_squares(x, y) result(cnt)
    integer, intent(in) :: x, y
    integer :: x2, y2, x3, y3, x4, y4
    integer :: rise, run
    integer :: cnt
    cnt = 0
    do x2 = x + 1, len_trim(lines(y))
      do y2 = y, size(lines)
        if (lines(y2)(x2:x2) /= "#") cycle
        rise = y2 - y
        run = x2 - x
        x3 = x - rise
        y3 = y + run
        x4 = x2 - rise
        y4 = y2 + run
        ! OOB checks
        if (y3 > size(lines)) cycle
        if (y4 > size(lines)) cycle
        if (y3 < 1) cycle
        if (y4 < 1) cycle
        if (x3 > len_trim(lines(y3))) cycle
        if (x3 < 1) cycle
        if (x4 > len_trim(lines(y4))) cycle
        if (x4 < 1) cycle
        ! Check the bottom vertexes
        if (lines(y3)(x3:x3) == "#" .and. lines(y4)(x4:x4) == "#") then
          cnt = cnt + 1
        end if
      end do
    end do
  end function
end module day3_solver

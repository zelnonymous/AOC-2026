module day2_solver
  use aoc_utils
  implicit none
  private
  character(len=:), allocatable :: lines(:)
  character(len=:), allocatable :: prog
  character(len=1), parameter :: prog_chars(6) = &
    [ "r", "o", "y", "g", "b", "v" ]
  character(len=1), parameter :: prog_chars_by_dist(6) = &
      [ "r", "v", "b", "g", "y", "o" ]
  integer :: prog_char_cnts(6)
  public :: run
contains
  subroutine run()
    character(len=1) :: char_current
    integer :: i, c, distance, total_distance
    character(len=1) :: next_char
    lines = read_input("inputs/day2.txt")
    prog = lines(1)
    ! This will be used for "re-organizing" the program in part 2.
    ! They are counts for occurrences of characters in the program.
    prog_char_cnts = 0
    total_distance = 0
    ! The robot always starts at a red waypoint.
    char_current = "r"
    do i = 1, len_trim(prog)
      ! Get the distance to the next program character, skipping
      ! the one the cursor is currently at
      distance = 0
      do while (char_current /= prog(i:i) .or. distance == 0)
        char_current = get_next_char(char_current)
        distance = distance + 1
      end do
      ! For debugging the distance tracking:
      ! print *, "Distance to ", prog(i:i), " : ", distance
      total_distance = total_distance + distance
      ! For part 2, we need the count of each distinct character
      ! in the program
      call update_prog_char_counts(prog(i:i))
    end do
    print *, "Part 1: ", total_distance
    ! In part two, we'll run the program again, but rather than
    ! processing the instructions sequentially like we did in part 1,
    ! we'll determine the best next character from the program at each
    ! iteration and use that as the next instruction.
    ! We'll also decrement prog_char_cnts for that character to indicate
    ! that it has been consumed.
    total_distance = 0
    char_current = "r"
    do i = 1, len_trim(prog)
      next_char = prog(i:i)
      find_best_char: do c = 1, size(prog_char_cnts)
        if (prog_char_cnts(c) == 0) cycle find_best_char
        prog_char_cnts(c) = prog_char_cnts(c) - 1
        next_char = prog_chars_by_dist(c)
        exit find_best_char
      end do find_best_char
      distance = 0
      do while (char_current /= next_char .or. distance == 0)
        char_current = get_next_char(char_current)
        distance = distance + 1
      end do
      total_distance = total_distance + distance
    end do
    print *, "Part 2: ", total_distance
  end subroutine run
  function get_next_char(cchar) result(nchar)
    character(len=1), intent(in) :: cchar
    character(len=1) :: nchar
    nchar = "r"
    if (cchar == "r") nchar = "o"
    if (cchar == "o") nchar = "y"
    if (cchar == "y") nchar = "g"
    if (cchar == "g") nchar = "b"
    if (cchar == "b") nchar = "v"
  end function get_next_char
  function get_char_cnt_idx(char) result(idx)
    character(len=1), intent(in) :: char
    integer :: idx, i
    idx = 0
    do i = 1, size(prog_chars)
      if (prog_chars(i) == char) then
        idx = i
        return
      end if
    end do
  end function get_char_cnt_idx
  subroutine update_prog_char_counts(char)
    character(len=1), intent(in) :: char
    integer :: idx
    idx = get_char_cnt_idx(char)
    prog_char_cnts(idx) = prog_char_cnts(idx) + 1
  end subroutine update_prog_char_counts
end module day2_solver

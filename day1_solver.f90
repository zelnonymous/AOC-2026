module day1_solver
  use aoc_utils
  implicit none
  private
  character(len=:), allocatable :: lines(:)
  integer, allocatable :: ids(:)
  integer :: top_ids(3)
  integer :: least_ids(3)
  integer :: top_counts(3)
  integer :: least_counts(3)
  integer :: most_product, least_product
  public :: run
contains
  subroutine run()
    integer :: i, last_id, cnt
    top_ids = 0
    least_ids = 0
    top_counts = 0
    least_counts = 0
    lines = read_input("inputs/day1.txt")
    if (allocated(ids)) deallocate(ids)
    allocate(ids(size(lines)))
    do i = 1, size(lines)
    read(lines(i), *) ids(i)
    end do
    call quicksort(ids, 1, size(ids))
    last_id = -1
    cnt = 0
    do i = 1, size(ids)
    if (ids(i) == last_id) then
      cnt = cnt + 1
    else
      call update_top_counts(last_id, cnt)
      last_id = ids(i)
      cnt = 1
    end if
    end do
    call update_top_counts(last_id, cnt)
    print *, "Most Common: ", top_ids
    print *, "Least Common: ", least_ids
    most_product = top_ids(1) * top_ids(2) * top_ids(3)
    least_product = least_ids(1) * least_ids(2) * least_ids(3)
    print *, "Part 1: ", most_product
    print *, "Part 2: ", least_product
  end subroutine run
  subroutine update_top_counts(id, id_cnt)
    integer, intent(in) :: id, id_cnt
    if (id_cnt >= top_counts(1)) then
      top_counts(3) = top_counts(2)
      top_counts(2) = top_counts(1)
      top_counts(1) = id_cnt
      top_ids(3) = top_ids(2)
      top_ids(2) = top_ids(1)
      top_ids(1) = id
    else if (id_cnt >= top_counts(2)) then
      top_counts(3) = top_counts(2)
      top_counts(2) = id_cnt
      top_ids(3) = top_ids(2)
      top_ids(2) = id
    else if (id_cnt >= top_counts(3)) then
      top_counts(3) = id_cnt
      top_ids(3) = id
    end if
    if (id_cnt <= least_counts(1) .or. least_counts(1) == 0) then
      least_counts(3) = least_counts(2)
      least_counts(2) = least_counts(1)
      least_counts(1) = id_cnt
      least_ids(3) = least_ids(2)
      least_ids(2) = least_ids(1)
      least_ids(1) = id
    else if (id_cnt <= least_counts(2) .or. least_counts(2) == 0) then
      least_counts(3) = least_counts(2)
      least_counts(2) = id_cnt
      least_ids(3) = least_ids(2)
      least_ids(2) = id
    else if (id_cnt <= least_counts(3) .or. least_counts(3) == 0) then
      least_counts(3) = id_cnt
      least_ids(3) = id
    end if
  end subroutine
end module day1_solver

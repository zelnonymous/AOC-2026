module aoc_utils
  implicit none
  private
  public read_input, quicksort
contains
  function read_input(file_name) result(lines)
    character(len=*), intent(in) :: file_name
    character(len=:), allocatable :: lines(:)
    integer :: unit, ios, line_count, max_len, i, line_len
    character(10000) :: buffer
    
    open(newunit=unit, file=file_name, status="old", action="read")
    line_count = 0
    max_len = 0
    do
      read(unit, '(A)', iostat=ios) buffer
      if (ios /= 0) exit
      line_count = line_count + 1
      line_len = len_trim(buffer)
      if (line_len > max_len) then
        max_len = line_len
      end if
    end do
    allocate(character(len=max_len) :: lines(line_count))
    rewind(unit)
    do i = 1, line_count
      read(unit, '(A)') lines(i)
    end do
    close(unit)
  end function read_input

  recursive subroutine quicksort(v, l, r)
    integer, intent(inout) :: v(:)
    integer, intent(in) :: l, r
    integer :: i, j, pivot, temp
    if (l >= r) return
    i = l
    j = r
    pivot = v((l + r) / 2)
    do
      do while (v(i) < pivot)
        i = i + 1
      end do
      do while (v(j) > pivot)
          j = j - 1
      end do
      if (i <= j) then
        temp = v(i)
        v(i) = v(j)
        v(j) = temp
        i = i + 1
        j = j - 1
      end if
      if (i > j) exit
    end do
    if (l < j) call quicksort(v, l, j)
    if (i < r) call quicksort(v, i, r)
  end subroutine quicksort
end module aoc_utils

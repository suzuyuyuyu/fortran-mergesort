#ifndef DEFAULT_INT
#  define DEFAULT_INT int32
#endif
#ifndef DEFAULT_REAL
#  define DEFAULT_REAL real64
#endif

module merge_sort_mod
  use, intrinsic :: iso_fortran_env
  implicit none
  integer(DEFAULT_INT), parameter :: short = int16, long = int32, llong = int64, sp = real32, dp = real64, qp = real128

  character(len=*), parameter :: SORTING_METHOD = 'merge Sort'
  private
  public :: SORTING_METHOD

  interface sort
    module procedure msort_int8
    module procedure msort_int16
    module procedure msort_int32
    module procedure msort_int64
    module procedure msort_real32
    module procedure msort_real64
    module procedure msort_real128
    module procedure msort_int8_hist
    module procedure msort_int16_hist
    module procedure msort_int32_hist
    module procedure msort_int64_hist
    module procedure msort_real32_hist
    module procedure msort_real64_hist
    module procedure msort_real128_hist
  end interface sort

  interface reverse
    module procedure reverse_int8
    module procedure reverse_int16
    module procedure reverse_int32
    module procedure reverse_int64
    module procedure reverse_real32
    module procedure reverse_real64
    module procedure reverse_real128
    module procedure reverse_int8_hist
    module procedure reverse_int16_hist
    module procedure reverse_int32_hist
    module procedure reverse_int64_hist
    module procedure reverse_real32_hist
    module procedure reverse_real64_hist
    module procedure reverse_real128_hist
  end interface reverse
  public :: sort, reverse

contains

  subroutine msort_int8(arr, reverse)
    implicit none
    integer(int8), intent(inout) :: arr(:)
    integer :: left, mid, right

    logical, intent(in), optional :: reverse

    left = 1; right = size(arr)

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_int8(arr, left, mid)
      call msort_recurs_int8(arr, mid + 1, right)
      call merge_int8(arr, left, mid, right)
    end if

    if (present(reverse)) then
      if (reverse) then
        call reverse_int8(arr)
      end if
    end if
  end subroutine msort_int8

  recursive subroutine msort_recurs_int8(arr, left, right)
    implicit none
    integer(int8), intent(inout) :: arr(:)
    integer(DEFAULT_INT), intent(in) :: left, right

    integer(DEFAULT_INT) :: mid

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_int8(arr, left, mid)
      call msort_recurs_int8(arr, mid + 1, right)
      call merge_int8(arr, left, mid, right)
    end if
  end subroutine msort_recurs_int8

  subroutine msort_int16(arr, reverse)
    implicit none
    integer(int16), intent(inout) :: arr(:)
    integer :: left, mid, right

    logical, intent(in), optional :: reverse

    left = 1; right = size(arr)

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_int16(arr, left, mid)
      call msort_recurs_int16(arr, mid + 1, right)
      call merge_int16(arr, left, mid, right)
    end if

    if (present(reverse)) then
      if (reverse) then
        call reverse_int16(arr)
      end if
    end if
  end subroutine msort_int16

  recursive subroutine msort_recurs_int16(arr, left, right)
    implicit none
    integer(int16), intent(inout) :: arr(:)
    integer(DEFAULT_INT), intent(in) :: left, right

    integer(DEFAULT_INT) :: mid

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_int16(arr, left, mid)
      call msort_recurs_int16(arr, mid + 1, right)
      call merge_int16(arr, left, mid, right)
    end if
  end subroutine msort_recurs_int16

  subroutine msort_int32(arr, reverse)
    implicit none
    integer(int32), intent(inout) :: arr(:)
    integer :: left, mid, right

    logical, intent(in), optional :: reverse

    left = 1; right = size(arr)

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_int32(arr, left, mid)
      call msort_recurs_int32(arr, mid + 1, right)
      call merge_int32(arr, left, mid, right)
    end if

    if (present(reverse)) then
      if (reverse) then
        call reverse_int32(arr)
      end if
    end if
  end subroutine msort_int32

  recursive subroutine msort_recurs_int32(arr, left, right)
    implicit none
    integer(int32), intent(inout) :: arr(:)
    integer(DEFAULT_INT), intent(in) :: left, right

    integer(DEFAULT_INT) :: mid

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_int32(arr, left, mid)
      call msort_recurs_int32(arr, mid + 1, right)
      call merge_int32(arr, left, mid, right)
    end if
  end subroutine msort_recurs_int32

  subroutine msort_int64(arr, reverse)
    implicit none
    integer(int64), intent(inout) :: arr(:)
    integer :: left, mid, right

    logical, intent(in), optional :: reverse

    left = 1; right = size(arr)

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_int64(arr, left, mid)
      call msort_recurs_int64(arr, mid + 1, right)
      call merge_int64(arr, left, mid, right)
    end if

    if (present(reverse)) then
      if (reverse) then
        call reverse_int64(arr)
      end if
    end if
  end subroutine msort_int64

  recursive subroutine msort_recurs_int64(arr, left, right)
    implicit none
    integer(int64), intent(inout) :: arr(:)
    integer(DEFAULT_INT), intent(in) :: left, right

    integer(DEFAULT_INT) :: mid

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_int64(arr, left, mid)
      call msort_recurs_int64(arr, mid + 1, right)
      call merge_int64(arr, left, mid, right)
    end if
  end subroutine msort_recurs_int64

  subroutine msort_real32(arr, reverse)
    implicit none
    real(real32), intent(inout) :: arr(:)
    integer :: left, mid, right

    logical, intent(in), optional :: reverse

    left = 1; right = size(arr)

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_real32(arr, left, mid)
      call msort_recurs_real32(arr, mid + 1, right)
      call merge_real32(arr, left, mid, right)
    end if

    if (present(reverse)) then
      if (reverse) then
        call reverse_real32(arr)
      end if
    end if
  end subroutine msort_real32

  recursive subroutine msort_recurs_real32(arr, left, right)
    implicit none
    real(real32), intent(inout) :: arr(:)
    integer(DEFAULT_INT), intent(in) :: left, right

    integer(DEFAULT_INT) :: mid

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_real32(arr, left, mid)
      call msort_recurs_real32(arr, mid + 1, right)
      call merge_real32(arr, left, mid, right)
    end if
  end subroutine msort_recurs_real32

  subroutine msort_real64(arr, reverse)
    implicit none
    real(real64), intent(inout) :: arr(:)
    integer :: left, mid, right

    logical, intent(in), optional :: reverse

    left = 1; right = size(arr)

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_real64(arr, left, mid)
      call msort_recurs_real64(arr, mid + 1, right)
      call merge_real64(arr, left, mid, right)
    end if

    if (present(reverse)) then
      if (reverse) then
        call reverse_real64(arr)
      end if
    end if
  end subroutine msort_real64

  recursive subroutine msort_recurs_real64(arr, left, right)
    implicit none
    real(real64), intent(inout) :: arr(:)
    integer(DEFAULT_INT), intent(in) :: left, right

    integer(DEFAULT_INT) :: mid

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_real64(arr, left, mid)
      call msort_recurs_real64(arr, mid + 1, right)
      call merge_real64(arr, left, mid, right)
    end if
  end subroutine msort_recurs_real64

  subroutine msort_real128(arr, reverse)
    implicit none
    real(real128), intent(inout) :: arr(:)
    integer :: left, mid, right

    logical, intent(in), optional :: reverse

    left = 1; right = size(arr)

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_real128(arr, left, mid)
      call msort_recurs_real128(arr, mid + 1, right)
      call merge_real128(arr, left, mid, right)
    end if

    if (present(reverse)) then
      if (reverse) then
        call reverse_real128(arr)
      end if
    end if
  end subroutine msort_real128

  recursive subroutine msort_recurs_real128(arr, left, right)
    implicit none
    real(real128), intent(inout) :: arr(:)
    integer(DEFAULT_INT), intent(in) :: left, right

    integer(DEFAULT_INT) :: mid

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_real128(arr, left, mid)
      call msort_recurs_real128(arr, mid + 1, right)
      call merge_real128(arr, left, mid, right)
    end if
  end subroutine msort_recurs_real128

  subroutine msort_int8_hist(arr, history, reverse)
    implicit none
    integer(int8), intent(inout) :: arr(:)
    integer :: left, mid, right
    integer(DEFAULT_INT), intent(inout) :: history(:)
    logical, intent(in), optional :: reverse

    left = 1; right = size(arr)

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_int8_hist(arr, left, mid, history)
      call msort_recurs_int8_hist(arr, mid + 1, right, history)
      call merge_int8_hist(arr, left, mid, right, history)
    end if

    if (present(reverse)) then
      if (reverse) then
        call reverse_int8_hist(arr, history)
      end if
    end if
  end subroutine msort_int8_hist

  recursive subroutine msort_recurs_int8_hist(arr, left, right, history)
    implicit none
    integer(int8), intent(inout) :: arr(:)
    integer(DEFAULT_INT), intent(in) :: left, right
    integer(DEFAULT_INT), intent(inout) :: history(:)
    integer(DEFAULT_INT) :: mid

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_int8_hist(arr, left, mid, history)
      call msort_recurs_int8_hist(arr, mid + 1, right, history)
      call merge_int8_hist(arr, left, mid, right, history)
    end if
  end subroutine msort_recurs_int8_hist

  subroutine msort_int16_hist(arr, history, reverse)
    implicit none
    integer(int16), intent(inout) :: arr(:)
    integer :: left, mid, right
    integer(DEFAULT_INT), intent(inout) :: history(:)
    logical, intent(in), optional :: reverse

    left = 1; right = size(arr)

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_int16_hist(arr, left, mid, history)
      call msort_recurs_int16_hist(arr, mid + 1, right, history)
      call merge_int16_hist(arr, left, mid, right, history)
    end if

    if (present(reverse)) then
      if (reverse) then
        call reverse_int16_hist(arr, history)
      end if
    end if
  end subroutine msort_int16_hist

  recursive subroutine msort_recurs_int16_hist(arr, left, right, history)
    implicit none
    integer(int16), intent(inout) :: arr(:)
    integer(DEFAULT_INT), intent(in) :: left, right
    integer(DEFAULT_INT), intent(inout) :: history(:)
    integer(DEFAULT_INT) :: mid

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_int16_hist(arr, left, mid, history)
      call msort_recurs_int16_hist(arr, mid + 1, right, history)
      call merge_int16_hist(arr, left, mid, right, history)
    end if
  end subroutine msort_recurs_int16_hist

  subroutine msort_int32_hist(arr, history, reverse)
    implicit none
    integer(int32), intent(inout) :: arr(:)
    integer :: left, mid, right
    integer(DEFAULT_INT), intent(inout) :: history(:)
    logical, intent(in), optional :: reverse

    left = 1; right = size(arr)

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_int32_hist(arr, left, mid, history)
      call msort_recurs_int32_hist(arr, mid + 1, right, history)
      call merge_int32_hist(arr, left, mid, right, history)
    end if

    if (present(reverse)) then
      if (reverse) then
        call reverse_int32_hist(arr, history)
      end if
    end if
  end subroutine msort_int32_hist

  recursive subroutine msort_recurs_int32_hist(arr, left, right, history)
    implicit none
    integer(int32), intent(inout) :: arr(:)
    integer(DEFAULT_INT), intent(in) :: left, right
    integer(DEFAULT_INT), intent(inout) :: history(:)
    integer(DEFAULT_INT) :: mid

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_int32_hist(arr, left, mid, history)
      call msort_recurs_int32_hist(arr, mid + 1, right, history)
      call merge_int32_hist(arr, left, mid, right, history)
    end if
  end subroutine msort_recurs_int32_hist

  subroutine msort_int64_hist(arr, history, reverse)
    implicit none
    integer(int64), intent(inout) :: arr(:)
    integer :: left, mid, right
    integer(DEFAULT_INT), intent(inout) :: history(:)
    logical, intent(in), optional :: reverse

    left = 1; right = size(arr)

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_int64_hist(arr, left, mid, history)
      call msort_recurs_int64_hist(arr, mid + 1, right, history)
      call merge_int64_hist(arr, left, mid, right, history)
    end if

    if (present(reverse)) then
      if (reverse) then
        call reverse_int64_hist(arr, history)
      end if
    end if
  end subroutine msort_int64_hist

  recursive subroutine msort_recurs_int64_hist(arr, left, right, history)
    implicit none
    integer(int64), intent(inout) :: arr(:)
    integer(DEFAULT_INT), intent(in) :: left, right
    integer(DEFAULT_INT), intent(inout) :: history(:)
    integer(DEFAULT_INT) :: mid

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_int64_hist(arr, left, mid, history)
      call msort_recurs_int64_hist(arr, mid + 1, right, history)
      call merge_int64_hist(arr, left, mid, right, history)
    end if
  end subroutine msort_recurs_int64_hist

  subroutine msort_real32_hist(arr, history, reverse)
    implicit none
    real(real32), intent(inout) :: arr(:)
    integer :: left, mid, right
    integer(DEFAULT_INT), intent(inout) :: history(:)
    logical, intent(in), optional :: reverse

    left = 1; right = size(arr)

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_real32_hist(arr, left, mid, history)
      call msort_recurs_real32_hist(arr, mid + 1, right, history)
      call merge_real32_hist(arr, left, mid, right, history)
    end if

    if (present(reverse)) then
      if (reverse) then
        call reverse_real32_hist(arr, history)
      end if
    end if
  end subroutine msort_real32_hist

  recursive subroutine msort_recurs_real32_hist(arr, left, right, history)
    implicit none
    real(real32), intent(inout) :: arr(:)
    integer(DEFAULT_INT), intent(in) :: left, right
    integer(DEFAULT_INT), intent(inout) :: history(:)
    integer(DEFAULT_INT) :: mid

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_real32_hist(arr, left, mid, history)
      call msort_recurs_real32_hist(arr, mid + 1, right, history)
      call merge_real32_hist(arr, left, mid, right, history)
    end if
  end subroutine msort_recurs_real32_hist

  subroutine msort_real64_hist(arr, history, reverse)
    implicit none
    real(real64), intent(inout) :: arr(:)
    integer :: left, mid, right
    integer(DEFAULT_INT), intent(inout) :: history(:)
    logical, intent(in), optional :: reverse

    left = 1; right = size(arr)

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_real64_hist(arr, left, mid, history)
      call msort_recurs_real64_hist(arr, mid + 1, right, history)
      call merge_real64_hist(arr, left, mid, right, history)
    end if

    if (present(reverse)) then
      if (reverse) then
        call reverse_real64_hist(arr, history)
      end if
    end if
  end subroutine msort_real64_hist

  recursive subroutine msort_recurs_real64_hist(arr, left, right, history)
    implicit none
    real(real64), intent(inout) :: arr(:)
    integer(DEFAULT_INT), intent(in) :: left, right
    integer(DEFAULT_INT), intent(inout) :: history(:)
    integer(DEFAULT_INT) :: mid

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_real64_hist(arr, left, mid, history)
      call msort_recurs_real64_hist(arr, mid + 1, right, history)
      call merge_real64_hist(arr, left, mid, right, history)
    end if
  end subroutine msort_recurs_real64_hist

  subroutine msort_real128_hist(arr, history, reverse)
    implicit none
    real(real128), intent(inout) :: arr(:)
    integer :: left, mid, right
    integer(DEFAULT_INT), intent(inout) :: history(:)
    logical, intent(in), optional :: reverse

    left = 1; right = size(arr)

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_real128_hist(arr, left, mid, history)
      call msort_recurs_real128_hist(arr, mid + 1, right, history)
      call merge_real128_hist(arr, left, mid, right, history)
    end if

    if (present(reverse)) then
      if (reverse) then
        call reverse_real128_hist(arr, history)
      end if
    end if
  end subroutine msort_real128_hist

  recursive subroutine msort_recurs_real128_hist(arr, left, right, history)
    implicit none
    real(real128), intent(inout) :: arr(:)
    integer(DEFAULT_INT), intent(in) :: left, right
    integer(DEFAULT_INT), intent(inout) :: history(:)
    integer(DEFAULT_INT) :: mid

    if (left < right) then
      mid = (left + right) / 2
      call msort_recurs_real128_hist(arr, left, mid, history)
      call msort_recurs_real128_hist(arr, mid + 1, right, history)
      call merge_real128_hist(arr, left, mid, right, history)
    end if
  end subroutine msort_recurs_real128_hist


  subroutine merge_int8(arr, left, mid, right)
    implicit none
    integer(int8), intent(inout) :: arr(:)
    integer, intent(in) :: left, mid, right

    integer(int8), allocatable :: temp(:)
    integer(DEFAULT_INT), allocatable :: temp_hist(:)
    integer(DEFAULT_INT) :: i, j, k
    logical :: IS_NON_DECREASING

    allocate(temp(left:right))
    temp(left:right) = arr(left:right)

    allocate(temp_hist(left:right))

    i = left; j = mid + 1; k = left

    do while (i <= mid .and. j <= right)
      IS_NON_DECREASING = temp(i) <= temp(j)

      if (IS_NON_DECREASING) then
        arr(k) = temp(i)
        i = i + 1
      else
        arr(k) = temp(j)
        j = j + 1
      end if
      k = k + 1
    end do

    do while (i <= mid)
      arr(k) = temp(i)
      i = i + 1
      k = k + 1
    end do

    do while (j <= right)
      arr(k) = temp(j)
      j = j + 1
      k = k + 1
    end do

    deallocate(temp)
    if (allocated(temp_hist)) deallocate(temp_hist)

  end subroutine merge_int8
  subroutine merge_int16(arr, left, mid, right)
    implicit none
    integer(int16), intent(inout) :: arr(:)
    integer, intent(in) :: left, mid, right

    integer(int16), allocatable :: temp(:)
    integer(DEFAULT_INT), allocatable :: temp_hist(:)
    integer(DEFAULT_INT) :: i, j, k
    logical :: IS_NON_DECREASING

    allocate(temp(left:right))
    temp(left:right) = arr(left:right)

    allocate(temp_hist(left:right))

    i = left; j = mid + 1; k = left

    do while (i <= mid .and. j <= right)
      IS_NON_DECREASING = temp(i) <= temp(j)

      if (IS_NON_DECREASING) then
        arr(k) = temp(i)
        i = i + 1
      else
        arr(k) = temp(j)
        j = j + 1
      end if
      k = k + 1
    end do

    do while (i <= mid)
      arr(k) = temp(i)
      i = i + 1
      k = k + 1
    end do

    do while (j <= right)
      arr(k) = temp(j)
      j = j + 1
      k = k + 1
    end do

    deallocate(temp)
    if (allocated(temp_hist)) deallocate(temp_hist)

  end subroutine merge_int16
  subroutine merge_int32(arr, left, mid, right)
    implicit none
    integer(int32), intent(inout) :: arr(:)
    integer, intent(in) :: left, mid, right

    integer(int32), allocatable :: temp(:)
    integer(DEFAULT_INT), allocatable :: temp_hist(:)
    integer(DEFAULT_INT) :: i, j, k
    logical :: IS_NON_DECREASING

    allocate(temp(left:right))
    temp(left:right) = arr(left:right)

    allocate(temp_hist(left:right))

    i = left; j = mid + 1; k = left

    do while (i <= mid .and. j <= right)
      IS_NON_DECREASING = temp(i) <= temp(j)

      if (IS_NON_DECREASING) then
        arr(k) = temp(i)
        i = i + 1
      else
        arr(k) = temp(j)
        j = j + 1
      end if
      k = k + 1
    end do

    do while (i <= mid)
      arr(k) = temp(i)
      i = i + 1
      k = k + 1
    end do

    do while (j <= right)
      arr(k) = temp(j)
      j = j + 1
      k = k + 1
    end do

    deallocate(temp)
    if (allocated(temp_hist)) deallocate(temp_hist)

  end subroutine merge_int32
  subroutine merge_int64(arr, left, mid, right)
    implicit none
    integer(int64), intent(inout) :: arr(:)
    integer, intent(in) :: left, mid, right

    integer(int64), allocatable :: temp(:)
    integer(DEFAULT_INT), allocatable :: temp_hist(:)
    integer(DEFAULT_INT) :: i, j, k
    logical :: IS_NON_DECREASING

    allocate(temp(left:right))
    temp(left:right) = arr(left:right)

    allocate(temp_hist(left:right))

    i = left; j = mid + 1; k = left

    do while (i <= mid .and. j <= right)
      IS_NON_DECREASING = temp(i) <= temp(j)

      if (IS_NON_DECREASING) then
        arr(k) = temp(i)
        i = i + 1
      else
        arr(k) = temp(j)
        j = j + 1
      end if
      k = k + 1
    end do

    do while (i <= mid)
      arr(k) = temp(i)
      i = i + 1
      k = k + 1
    end do

    do while (j <= right)
      arr(k) = temp(j)
      j = j + 1
      k = k + 1
    end do

    deallocate(temp)
    if (allocated(temp_hist)) deallocate(temp_hist)

  end subroutine merge_int64
  subroutine merge_real32(arr, left, mid, right)
    implicit none
    real(real32), intent(inout) :: arr(:)
    integer, intent(in) :: left, mid, right

    real(real32), allocatable :: temp(:)
    integer(DEFAULT_INT), allocatable :: temp_hist(:)
    integer(DEFAULT_INT) :: i, j, k
    logical :: IS_NON_DECREASING

    allocate(temp(left:right))
    temp(left:right) = arr(left:right)

    allocate(temp_hist(left:right))

    i = left; j = mid + 1; k = left

    do while (i <= mid .and. j <= right)
      IS_NON_DECREASING = temp(i) <= temp(j)

      if (IS_NON_DECREASING) then
        arr(k) = temp(i)
        i = i + 1
      else
        arr(k) = temp(j)
        j = j + 1
      end if
      k = k + 1
    end do

    do while (i <= mid)
      arr(k) = temp(i)
      i = i + 1
      k = k + 1
    end do

    do while (j <= right)
      arr(k) = temp(j)
      j = j + 1
      k = k + 1
    end do

    deallocate(temp)
    if (allocated(temp_hist)) deallocate(temp_hist)

  end subroutine merge_real32
  subroutine merge_real64(arr, left, mid, right)
    implicit none
    real(real64), intent(inout) :: arr(:)
    integer, intent(in) :: left, mid, right

    real(real64), allocatable :: temp(:)
    integer(DEFAULT_INT), allocatable :: temp_hist(:)
    integer(DEFAULT_INT) :: i, j, k
    logical :: IS_NON_DECREASING

    allocate(temp(left:right))
    temp(left:right) = arr(left:right)

    allocate(temp_hist(left:right))

    i = left; j = mid + 1; k = left

    do while (i <= mid .and. j <= right)
      IS_NON_DECREASING = temp(i) <= temp(j)

      if (IS_NON_DECREASING) then
        arr(k) = temp(i)
        i = i + 1
      else
        arr(k) = temp(j)
        j = j + 1
      end if
      k = k + 1
    end do

    do while (i <= mid)
      arr(k) = temp(i)
      i = i + 1
      k = k + 1
    end do

    do while (j <= right)
      arr(k) = temp(j)
      j = j + 1
      k = k + 1
    end do

    deallocate(temp)
    if (allocated(temp_hist)) deallocate(temp_hist)

  end subroutine merge_real64
  subroutine merge_real128(arr, left, mid, right)
    implicit none
    real(real128), intent(inout) :: arr(:)
    integer, intent(in) :: left, mid, right

    real(real128), allocatable :: temp(:)
    integer(DEFAULT_INT), allocatable :: temp_hist(:)
    integer(DEFAULT_INT) :: i, j, k
    logical :: IS_NON_DECREASING

    allocate(temp(left:right))
    temp(left:right) = arr(left:right)

    allocate(temp_hist(left:right))

    i = left; j = mid + 1; k = left

    do while (i <= mid .and. j <= right)
      IS_NON_DECREASING = temp(i) <= temp(j)

      if (IS_NON_DECREASING) then
        arr(k) = temp(i)
        i = i + 1
      else
        arr(k) = temp(j)
        j = j + 1
      end if
      k = k + 1
    end do

    do while (i <= mid)
      arr(k) = temp(i)
      i = i + 1
      k = k + 1
    end do

    do while (j <= right)
      arr(k) = temp(j)
      j = j + 1
      k = k + 1
    end do

    deallocate(temp)
    if (allocated(temp_hist)) deallocate(temp_hist)

  end subroutine merge_real128
  subroutine merge_int8_hist(arr, left, mid, right, history)
    implicit none
    integer(int8), intent(inout) :: arr(:)
    integer, intent(in) :: left, mid, right
    integer(DEFAULT_INT), intent(inout) :: history(:)
    integer(int8), allocatable :: temp(:)
    integer(DEFAULT_INT), allocatable :: temp_hist(:)
    integer(DEFAULT_INT) :: i, j, k
    logical :: IS_NON_DECREASING

    allocate(temp(left:right))
    temp(left:right) = arr(left:right)

    allocate(temp_hist(left:right))
    temp_hist(left:right) = history(left:right)

    i = left; j = mid + 1; k = left

    do while (i <= mid .and. j <= right)
      IS_NON_DECREASING = temp(i) <= temp(j)

      if (IS_NON_DECREASING) then
        arr(k) = temp(i)
        history(k) = temp_hist(i)
        i = i + 1
      else
        arr(k) = temp(j)
        history(k) = temp_hist(j)
        j = j + 1
      end if
      k = k + 1
    end do

    do while (i <= mid)
      arr(k) = temp(i)
      history(k) = temp_hist(i)
      i = i + 1
      k = k + 1
    end do

    do while (j <= right)
      arr(k) = temp(j)
      history(k) = temp_hist(j)
      j = j + 1
      k = k + 1
    end do

    deallocate(temp)
    if (allocated(temp_hist)) deallocate(temp_hist)

  end subroutine merge_int8_hist
  subroutine merge_int16_hist(arr, left, mid, right, history)
    implicit none
    integer(int16), intent(inout) :: arr(:)
    integer, intent(in) :: left, mid, right
    integer(DEFAULT_INT), intent(inout) :: history(:)
    integer(int16), allocatable :: temp(:)
    integer(DEFAULT_INT), allocatable :: temp_hist(:)
    integer(DEFAULT_INT) :: i, j, k
    logical :: IS_NON_DECREASING

    allocate(temp(left:right))
    temp(left:right) = arr(left:right)

    allocate(temp_hist(left:right))
    temp_hist(left:right) = history(left:right)

    i = left; j = mid + 1; k = left

    do while (i <= mid .and. j <= right)
      IS_NON_DECREASING = temp(i) <= temp(j)

      if (IS_NON_DECREASING) then
        arr(k) = temp(i)
        history(k) = temp_hist(i)
        i = i + 1
      else
        arr(k) = temp(j)
        history(k) = temp_hist(j)
        j = j + 1
      end if
      k = k + 1
    end do

    do while (i <= mid)
      arr(k) = temp(i)
      history(k) = temp_hist(i)
      i = i + 1
      k = k + 1
    end do

    do while (j <= right)
      arr(k) = temp(j)
      history(k) = temp_hist(j)
      j = j + 1
      k = k + 1
    end do

    deallocate(temp)
    if (allocated(temp_hist)) deallocate(temp_hist)

  end subroutine merge_int16_hist
  subroutine merge_int32_hist(arr, left, mid, right, history)
    implicit none
    integer(int32), intent(inout) :: arr(:)
    integer, intent(in) :: left, mid, right
    integer(DEFAULT_INT), intent(inout) :: history(:)
    integer(int32), allocatable :: temp(:)
    integer(DEFAULT_INT), allocatable :: temp_hist(:)
    integer(DEFAULT_INT) :: i, j, k
    logical :: IS_NON_DECREASING

    allocate(temp(left:right))
    temp(left:right) = arr(left:right)

    allocate(temp_hist(left:right))
    temp_hist(left:right) = history(left:right)

    i = left; j = mid + 1; k = left

    do while (i <= mid .and. j <= right)
      IS_NON_DECREASING = temp(i) <= temp(j)

      if (IS_NON_DECREASING) then
        arr(k) = temp(i)
        history(k) = temp_hist(i)
        i = i + 1
      else
        arr(k) = temp(j)
        history(k) = temp_hist(j)
        j = j + 1
      end if
      k = k + 1
    end do

    do while (i <= mid)
      arr(k) = temp(i)
      history(k) = temp_hist(i)
      i = i + 1
      k = k + 1
    end do

    do while (j <= right)
      arr(k) = temp(j)
      history(k) = temp_hist(j)
      j = j + 1
      k = k + 1
    end do

    deallocate(temp)
    if (allocated(temp_hist)) deallocate(temp_hist)

  end subroutine merge_int32_hist
  subroutine merge_int64_hist(arr, left, mid, right, history)
    implicit none
    integer(int64), intent(inout) :: arr(:)
    integer, intent(in) :: left, mid, right
    integer(DEFAULT_INT), intent(inout) :: history(:)
    integer(int64), allocatable :: temp(:)
    integer(DEFAULT_INT), allocatable :: temp_hist(:)
    integer(DEFAULT_INT) :: i, j, k
    logical :: IS_NON_DECREASING

    allocate(temp(left:right))
    temp(left:right) = arr(left:right)

    allocate(temp_hist(left:right))
    temp_hist(left:right) = history(left:right)

    i = left; j = mid + 1; k = left

    do while (i <= mid .and. j <= right)
      IS_NON_DECREASING = temp(i) <= temp(j)

      if (IS_NON_DECREASING) then
        arr(k) = temp(i)
        history(k) = temp_hist(i)
        i = i + 1
      else
        arr(k) = temp(j)
        history(k) = temp_hist(j)
        j = j + 1
      end if
      k = k + 1
    end do

    do while (i <= mid)
      arr(k) = temp(i)
      history(k) = temp_hist(i)
      i = i + 1
      k = k + 1
    end do

    do while (j <= right)
      arr(k) = temp(j)
      history(k) = temp_hist(j)
      j = j + 1
      k = k + 1
    end do

    deallocate(temp)
    if (allocated(temp_hist)) deallocate(temp_hist)

  end subroutine merge_int64_hist
  subroutine merge_real32_hist(arr, left, mid, right, history)
    implicit none
    real(real32), intent(inout) :: arr(:)
    integer, intent(in) :: left, mid, right
    integer(DEFAULT_INT), intent(inout) :: history(:)
    real(real32), allocatable :: temp(:)
    integer(DEFAULT_INT), allocatable :: temp_hist(:)
    integer(DEFAULT_INT) :: i, j, k
    logical :: IS_NON_DECREASING

    allocate(temp(left:right))
    temp(left:right) = arr(left:right)

    allocate(temp_hist(left:right))
    temp_hist(left:right) = history(left:right)

    i = left; j = mid + 1; k = left

    do while (i <= mid .and. j <= right)
      IS_NON_DECREASING = temp(i) <= temp(j)

      if (IS_NON_DECREASING) then
        arr(k) = temp(i)
        history(k) = temp_hist(i)
        i = i + 1
      else
        arr(k) = temp(j)
        history(k) = temp_hist(j)
        j = j + 1
      end if
      k = k + 1
    end do

    do while (i <= mid)
      arr(k) = temp(i)
      history(k) = temp_hist(i)
      i = i + 1
      k = k + 1
    end do

    do while (j <= right)
      arr(k) = temp(j)
      history(k) = temp_hist(j)
      j = j + 1
      k = k + 1
    end do

    deallocate(temp)
    if (allocated(temp_hist)) deallocate(temp_hist)

  end subroutine merge_real32_hist
  subroutine merge_real64_hist(arr, left, mid, right, history)
    implicit none
    real(real64), intent(inout) :: arr(:)
    integer, intent(in) :: left, mid, right
    integer(DEFAULT_INT), intent(inout) :: history(:)
    real(real64), allocatable :: temp(:)
    integer(DEFAULT_INT), allocatable :: temp_hist(:)
    integer(DEFAULT_INT) :: i, j, k
    logical :: IS_NON_DECREASING

    allocate(temp(left:right))
    temp(left:right) = arr(left:right)

    allocate(temp_hist(left:right))
    temp_hist(left:right) = history(left:right)

    i = left; j = mid + 1; k = left

    do while (i <= mid .and. j <= right)
      IS_NON_DECREASING = temp(i) <= temp(j)

      if (IS_NON_DECREASING) then
        arr(k) = temp(i)
        history(k) = temp_hist(i)
        i = i + 1
      else
        arr(k) = temp(j)
        history(k) = temp_hist(j)
        j = j + 1
      end if
      k = k + 1
    end do

    do while (i <= mid)
      arr(k) = temp(i)
      history(k) = temp_hist(i)
      i = i + 1
      k = k + 1
    end do

    do while (j <= right)
      arr(k) = temp(j)
      history(k) = temp_hist(j)
      j = j + 1
      k = k + 1
    end do

    deallocate(temp)
    if (allocated(temp_hist)) deallocate(temp_hist)

  end subroutine merge_real64_hist
  subroutine merge_real128_hist(arr, left, mid, right, history)
    implicit none
    real(real128), intent(inout) :: arr(:)
    integer, intent(in) :: left, mid, right
    integer(DEFAULT_INT), intent(inout) :: history(:)
    real(real128), allocatable :: temp(:)
    integer(DEFAULT_INT), allocatable :: temp_hist(:)
    integer(DEFAULT_INT) :: i, j, k
    logical :: IS_NON_DECREASING

    allocate(temp(left:right))
    temp(left:right) = arr(left:right)

    allocate(temp_hist(left:right))
    temp_hist(left:right) = history(left:right)

    i = left; j = mid + 1; k = left

    do while (i <= mid .and. j <= right)
      IS_NON_DECREASING = temp(i) <= temp(j)

      if (IS_NON_DECREASING) then
        arr(k) = temp(i)
        history(k) = temp_hist(i)
        i = i + 1
      else
        arr(k) = temp(j)
        history(k) = temp_hist(j)
        j = j + 1
      end if
      k = k + 1
    end do

    do while (i <= mid)
      arr(k) = temp(i)
      history(k) = temp_hist(i)
      i = i + 1
      k = k + 1
    end do

    do while (j <= right)
      arr(k) = temp(j)
      history(k) = temp_hist(j)
      j = j + 1
      k = k + 1
    end do

    deallocate(temp)
    if (allocated(temp_hist)) deallocate(temp_hist)

  end subroutine merge_real128_hist

  subroutine reverse_int8(arr)
    implicit none
    integer(int8), intent(inout) :: arr(:)

    integer(DEFAULT_INT) :: l, r
    integer(int8) :: temp

    integer(DEFAULT_INT) :: i
    l = lbound(arr, 1); r = ubound(arr, 1)
    do i = l, (r + l) / 2
      temp = arr(i)
      arr(i) = arr(r + l - i)
      arr(r + l - i) = temp
    end do
  end subroutine reverse_int8
  subroutine reverse_int16(arr)
    implicit none
    integer(int16), intent(inout) :: arr(:)

    integer(DEFAULT_INT) :: l, r
    integer(int16) :: temp

    integer(DEFAULT_INT) :: i
    l = lbound(arr, 1); r = ubound(arr, 1)
    do i = l, (r + l) / 2
      temp = arr(i)
      arr(i) = arr(r + l - i)
      arr(r + l - i) = temp
    end do
  end subroutine reverse_int16
  subroutine reverse_int32(arr)
    implicit none
    integer(int32), intent(inout) :: arr(:)

    integer(DEFAULT_INT) :: l, r
    integer(int32) :: temp

    integer(DEFAULT_INT) :: i
    l = lbound(arr, 1); r = ubound(arr, 1)
    do i = l, (r + l) / 2
      temp = arr(i)
      arr(i) = arr(r + l - i)
      arr(r + l - i) = temp
    end do
  end subroutine reverse_int32
  subroutine reverse_int64(arr)
    implicit none
    integer(int64), intent(inout) :: arr(:)

    integer(DEFAULT_INT) :: l, r
    integer(int64) :: temp

    integer(DEFAULT_INT) :: i
    l = lbound(arr, 1); r = ubound(arr, 1)
    do i = l, (r + l) / 2
      temp = arr(i)
      arr(i) = arr(r + l - i)
      arr(r + l - i) = temp
    end do
  end subroutine reverse_int64
  subroutine reverse_real32(arr)
    implicit none
    real(real32), intent(inout) :: arr(:)

    integer(DEFAULT_INT) :: l, r
    real(real32) :: temp

    integer(DEFAULT_INT) :: i
    l = lbound(arr, 1); r = ubound(arr, 1)
    do i = l, (r + l) / 2
      temp = arr(i)
      arr(i) = arr(r + l - i)
      arr(r + l - i) = temp
    end do
  end subroutine reverse_real32
  subroutine reverse_real64(arr)
    implicit none
    real(real64), intent(inout) :: arr(:)

    integer(DEFAULT_INT) :: l, r
    real(real64) :: temp

    integer(DEFAULT_INT) :: i
    l = lbound(arr, 1); r = ubound(arr, 1)
    do i = l, (r + l) / 2
      temp = arr(i)
      arr(i) = arr(r + l - i)
      arr(r + l - i) = temp
    end do
  end subroutine reverse_real64
  subroutine reverse_real128(arr)
    implicit none
    real(real128), intent(inout) :: arr(:)

    integer(DEFAULT_INT) :: l, r
    real(real128) :: temp

    integer(DEFAULT_INT) :: i
    l = lbound(arr, 1); r = ubound(arr, 1)
    do i = l, (r + l) / 2
      temp = arr(i)
      arr(i) = arr(r + l - i)
      arr(r + l - i) = temp
    end do
  end subroutine reverse_real128
  subroutine reverse_int8_hist(arr, history)
    implicit none
    integer(int8), intent(inout) :: arr(:)
    integer(DEFAULT_INT), intent(inout) :: history(:)
    integer(DEFAULT_INT) :: l, r
    integer(int8) :: temp
    integer(DEFAULT_INT) :: temp_hist
    integer(DEFAULT_INT) :: i
    l = lbound(arr, 1); r = ubound(arr, 1)
    do i = l, (r + l) / 2
      temp = arr(i)
      arr(i) = arr(r + l - i)
      arr(r + l - i) = temp
      temp_hist = history(i)
      history(i) = history(r + l - i)
      history(r + l - i) = temp_hist
    end do
  end subroutine reverse_int8_hist
  subroutine reverse_int16_hist(arr, history)
    implicit none
    integer(int16), intent(inout) :: arr(:)
    integer(DEFAULT_INT), intent(inout) :: history(:)
    integer(DEFAULT_INT) :: l, r
    integer(int16) :: temp
    integer(DEFAULT_INT) :: temp_hist
    integer(DEFAULT_INT) :: i
    l = lbound(arr, 1); r = ubound(arr, 1)
    do i = l, (r + l) / 2
      temp = arr(i)
      arr(i) = arr(r + l - i)
      arr(r + l - i) = temp
      temp_hist = history(i)
      history(i) = history(r + l - i)
      history(r + l - i) = temp_hist
    end do
  end subroutine reverse_int16_hist
  subroutine reverse_int32_hist(arr, history)
    implicit none
    integer(int32), intent(inout) :: arr(:)
    integer(DEFAULT_INT), intent(inout) :: history(:)
    integer(DEFAULT_INT) :: l, r
    integer(int32) :: temp
    integer(DEFAULT_INT) :: temp_hist
    integer(DEFAULT_INT) :: i
    l = lbound(arr, 1); r = ubound(arr, 1)
    do i = l, (r + l) / 2
      temp = arr(i)
      arr(i) = arr(r + l - i)
      arr(r + l - i) = temp
      temp_hist = history(i)
      history(i) = history(r + l - i)
      history(r + l - i) = temp_hist
    end do
  end subroutine reverse_int32_hist
  subroutine reverse_int64_hist(arr, history)
    implicit none
    integer(int64), intent(inout) :: arr(:)
    integer(DEFAULT_INT), intent(inout) :: history(:)
    integer(DEFAULT_INT) :: l, r
    integer(int64) :: temp
    integer(DEFAULT_INT) :: temp_hist
    integer(DEFAULT_INT) :: i
    l = lbound(arr, 1); r = ubound(arr, 1)
    do i = l, (r + l) / 2
      temp = arr(i)
      arr(i) = arr(r + l - i)
      arr(r + l - i) = temp
      temp_hist = history(i)
      history(i) = history(r + l - i)
      history(r + l - i) = temp_hist
    end do
  end subroutine reverse_int64_hist
  subroutine reverse_real32_hist(arr, history)
    implicit none
    real(real32), intent(inout) :: arr(:)
    integer(DEFAULT_INT), intent(inout) :: history(:)
    integer(DEFAULT_INT) :: l, r
    real(real32) :: temp
    integer(DEFAULT_INT) :: temp_hist
    integer(DEFAULT_INT) :: i
    l = lbound(arr, 1); r = ubound(arr, 1)
    do i = l, (r + l) / 2
      temp = arr(i)
      arr(i) = arr(r + l - i)
      arr(r + l - i) = temp
      temp_hist = history(i)
      history(i) = history(r + l - i)
      history(r + l - i) = temp_hist
    end do
  end subroutine reverse_real32_hist
  subroutine reverse_real64_hist(arr, history)
    implicit none
    real(real64), intent(inout) :: arr(:)
    integer(DEFAULT_INT), intent(inout) :: history(:)
    integer(DEFAULT_INT) :: l, r
    real(real64) :: temp
    integer(DEFAULT_INT) :: temp_hist
    integer(DEFAULT_INT) :: i
    l = lbound(arr, 1); r = ubound(arr, 1)
    do i = l, (r + l) / 2
      temp = arr(i)
      arr(i) = arr(r + l - i)
      arr(r + l - i) = temp
      temp_hist = history(i)
      history(i) = history(r + l - i)
      history(r + l - i) = temp_hist
    end do
  end subroutine reverse_real64_hist
  subroutine reverse_real128_hist(arr, history)
    implicit none
    real(real128), intent(inout) :: arr(:)
    integer(DEFAULT_INT), intent(inout) :: history(:)
    integer(DEFAULT_INT) :: l, r
    real(real128) :: temp
    integer(DEFAULT_INT) :: temp_hist
    integer(DEFAULT_INT) :: i
    l = lbound(arr, 1); r = ubound(arr, 1)
    do i = l, (r + l) / 2
      temp = arr(i)
      arr(i) = arr(r + l - i)
      arr(r + l - i) = temp
      temp_hist = history(i)
      history(i) = history(r + l - i)
      history(r + l - i) = temp_hist
    end do
  end subroutine reverse_real128_hist

end module merge_sort_mod

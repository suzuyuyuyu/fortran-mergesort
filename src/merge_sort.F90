module merge_sort_mod
  use, intrinsic :: iso_fortran_env
  implicit none
  integer, parameter :: short = int16, long = int32, llong = int64, sp = real32, dp = real64, qp = real128

  character(len=*), parameter :: SORTING_METHOD = 'Merge Sort'
  private
  public :: SORTING_METHOD

  ! ranges shorter than INSERTION_CUTOFF are sorted by insertion sort.
  integer, parameter :: INSERTION_CUTOFF = 32

  interface sort
    module procedure msort_1i_init, msort_1s_init, msort_1d_init, msort_1q_init
    module procedure msort_2i_init, msort_2s_init, msort_2d_init, msort_2q_init
  end interface sort
  public :: sort

  interface reverse
    module procedure reverse_1i, reverse_1s, reverse_1d, reverse_1q
    module procedure reverse_2i, reverse_2s, reverse_2d, reverse_2q
  end interface reverse
  public :: reverse

  interface rearrange
    module procedure rearrange_1i, rearrange_1s, rearrange_1d, rearrange_1q
    module procedure rearrange_2i, rearrange_2s, rearrange_2d, rearrange_2q
  end interface rearrange
  public :: rearrange

  ! internal generic names, so that one include body serves every kind
  interface flip
    module procedure reverse_1i, reverse_1s, reverse_1d, reverse_1q
  end interface flip
  interface msort_rec
    module procedure msort_1i, msort_1s, msort_1d, msort_1q
    module procedure msort_1ih, msort_1sh, msort_1dh, msort_1qh
  end interface msort_rec
  interface merge_halves
    module procedure merge_1i, merge_1s, merge_1d, merge_1q
    module procedure merge_1ih, merge_1sh, merge_1dh, merge_1qh
  end interface merge_halves

contains
  ! 1ih <-- 1 dimensional integer array with history
  ! _/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/
  ! initial subroutines
  subroutine msort_1i_init(arr, history, reverse)
    implicit none
    integer, intent(inout) :: arr(:)
    logical, intent(in), optional :: reverse
    integer, intent(inout), optional :: history(:)
    integer :: left, right, i
    logical :: do_rev, do_hist
    integer, allocatable :: buf(:)
    integer, allocatable :: hbuf(:)

    include "sort-1.inc"
  end subroutine msort_1i_init
  ! --------------------------------------------------------------------------------
  subroutine msort_1s_init(arr, history, reverse)
    implicit none
    real(sp), intent(inout) :: arr(:)
    logical, intent(in), optional :: reverse
    integer, intent(inout), optional :: history(:)
    integer :: left, right, i
    logical :: do_rev, do_hist
    real(sp), allocatable :: buf(:)
    integer, allocatable :: hbuf(:)

    include "sort-1.inc"
  end subroutine msort_1s_init
  ! --------------------------------------------------------------------------------
  subroutine msort_1d_init(arr, history, reverse)
    implicit none
    real(dp), intent(inout) :: arr(:)
    logical, intent(in), optional :: reverse
    integer, intent(inout), optional :: history(:)
    integer :: left, right, i
    logical :: do_rev, do_hist
    real(dp), allocatable :: buf(:)
    integer, allocatable :: hbuf(:)

    include "sort-1.inc"
  end subroutine msort_1d_init
  ! --------------------------------------------------------------------------------
  subroutine msort_1q_init(arr, history, reverse)
    implicit none
    real(qp), intent(inout) :: arr(:)
    logical, intent(in), optional :: reverse
    integer, intent(inout), optional :: history(:)
    integer :: left, right, i
    logical :: do_rev, do_hist
    real(qp), allocatable :: buf(:)
    integer, allocatable :: hbuf(:)

    include "sort-1.inc"
  end subroutine msort_1q_init
  ! --------------------------------------------------------------------------------
  ! ================================================================================
  ! 2d init
  subroutine msort_2i_init(arr, history, aref, reverse)
    implicit none
    integer, intent(inout) :: arr(:, :)
    integer, intent(in), optional :: aref
    logical, intent(in), optional :: reverse
    integer, intent(inout), optional :: history(:)
    integer :: left, right, ref, i
    logical :: do_rev, do_hist
    integer, allocatable :: key(:)
    integer, allocatable :: idx(:)

    include "sort-2.inc"
  end subroutine msort_2i_init
  ! --------------------------------------------------------------------------------
  subroutine msort_2s_init(arr, history, aref, reverse)
    implicit none
    real(sp), intent(inout) :: arr(:, :)
    integer, intent(in), optional :: aref
    logical, intent(in), optional :: reverse
    integer, intent(inout), optional :: history(:)
    integer :: left, right, ref, i
    logical :: do_rev, do_hist
    real(sp), allocatable :: key(:)
    integer, allocatable :: idx(:)

    include "sort-2.inc"
  end subroutine msort_2s_init
  ! --------------------------------------------------------------------------------
  subroutine msort_2d_init(arr, history, aref, reverse)
    implicit none
    real(dp), intent(inout) :: arr(:, :)
    integer, intent(in), optional :: aref
    logical, intent(in), optional :: reverse
    integer, intent(inout), optional :: history(:)
    integer :: left, right, ref, i
    logical :: do_rev, do_hist
    real(dp), allocatable :: key(:)
    integer, allocatable :: idx(:)

    include "sort-2.inc"
  end subroutine msort_2d_init
  ! --------------------------------------------------------------------------------
  subroutine msort_2q_init(arr, history, aref, reverse)
    implicit none
    real(qp), intent(inout) :: arr(:, :)
    integer, intent(in), optional :: aref
    logical, intent(in), optional :: reverse
    integer, intent(inout), optional :: history(:)
    integer :: left, right, ref, i
    logical :: do_rev, do_hist
    real(qp), allocatable :: key(:)
    integer, allocatable :: idx(:)

    include "sort-2.inc"
  end subroutine msort_2q_init
  ! --------------------------------------------------------------------------------
  ! _/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/
  ! merge sort
  recursive subroutine msort_1i(arr, left, right, buf)
    implicit none
    integer, intent(inout) :: arr(:), buf(:)
    integer, intent(in) :: left, right
    integer :: mid, i, j
    integer :: key

    include "msort-1.inc"
  end subroutine msort_1i
  recursive subroutine msort_1ih(arr, left, right, history, buf, hbuf)
    implicit none
    integer, intent(inout) :: arr(:), buf(:)
    integer, intent(in) :: left, right
    integer, intent(inout) :: history(:), hbuf(:)
    integer :: mid, i, j, key_hist
    integer :: key

    include "msort-1h.inc"
  end subroutine msort_1ih
  ! --------------------------------------------------------------------------------
  recursive subroutine msort_1s(arr, left, right, buf)
    implicit none
    real(sp), intent(inout) :: arr(:), buf(:)
    integer, intent(in) :: left, right
    integer :: mid, i, j
    real(sp) :: key

    include "msort-1.inc"
  end subroutine msort_1s
  recursive subroutine msort_1sh(arr, left, right, history, buf, hbuf)
    implicit none
    real(sp), intent(inout) :: arr(:), buf(:)
    integer, intent(in) :: left, right
    integer, intent(inout) :: history(:), hbuf(:)
    integer :: mid, i, j, key_hist
    real(sp) :: key

    include "msort-1h.inc"
  end subroutine msort_1sh
  ! --------------------------------------------------------------------------------
  recursive subroutine msort_1d(arr, left, right, buf)
    implicit none
    real(dp), intent(inout) :: arr(:), buf(:)
    integer, intent(in) :: left, right
    integer :: mid, i, j
    real(dp) :: key

    include "msort-1.inc"
  end subroutine msort_1d
  recursive subroutine msort_1dh(arr, left, right, history, buf, hbuf)
    implicit none
    real(dp), intent(inout) :: arr(:), buf(:)
    integer, intent(in) :: left, right
    integer, intent(inout) :: history(:), hbuf(:)
    integer :: mid, i, j, key_hist
    real(dp) :: key

    include "msort-1h.inc"
  end subroutine msort_1dh
  ! --------------------------------------------------------------------------------
  recursive subroutine msort_1q(arr, left, right, buf)
    implicit none
    real(qp), intent(inout) :: arr(:), buf(:)
    integer, intent(in) :: left, right
    integer :: mid, i, j
    real(qp) :: key

    include "msort-1.inc"
  end subroutine msort_1q
  recursive subroutine msort_1qh(arr, left, right, history, buf, hbuf)
    implicit none
    real(qp), intent(inout) :: arr(:), buf(:)
    integer, intent(in) :: left, right
    integer, intent(inout) :: history(:), hbuf(:)
    integer :: mid, i, j, key_hist
    real(qp) :: key

    include "msort-1h.inc"
  end subroutine msort_1qh
  ! --------------------------------------------------------------------------------
  ! _/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/
  ! merge subroutines
  subroutine merge_1i(arr, left, mid, right, buf)
    implicit none
    integer, intent(inout) :: arr(:), buf(:)
    integer, intent(in) :: left, mid, right
    integer :: n_left, i, j, k

    include "merge-1.inc"
  end subroutine merge_1i
  subroutine merge_1ih(arr, left, mid, right, history, buf, hbuf)
    implicit none
    integer, intent(inout) :: arr(:), buf(:)
    integer, intent(in) :: left, mid, right
    integer, intent(inout) :: history(:), hbuf(:)
    integer :: n_left, i, j, k

    include "merge-1h.inc"
  end subroutine merge_1ih
  ! --------------------------------------------------------------------------------
  subroutine merge_1s(arr, left, mid, right, buf)
    implicit none
    real(sp), intent(inout) :: arr(:), buf(:)
    integer, intent(in) :: left, mid, right
    integer :: n_left, i, j, k

    include "merge-1.inc"
  end subroutine merge_1s
  subroutine merge_1sh(arr, left, mid, right, history, buf, hbuf)
    implicit none
    real(sp), intent(inout) :: arr(:), buf(:)
    integer, intent(in) :: left, mid, right
    integer, intent(inout) :: history(:), hbuf(:)
    integer :: n_left, i, j, k

    include "merge-1h.inc"
  end subroutine merge_1sh
  ! --------------------------------------------------------------------------------
  subroutine merge_1d(arr, left, mid, right, buf)
    implicit none
    real(dp), intent(inout) :: arr(:), buf(:)
    integer, intent(in) :: left, mid, right
    integer :: n_left, i, j, k

    include "merge-1.inc"
  end subroutine merge_1d
  subroutine merge_1dh(arr, left, mid, right, history, buf, hbuf)
    implicit none
    real(dp), intent(inout) :: arr(:), buf(:)
    integer, intent(in) :: left, mid, right
    integer, intent(inout) :: history(:), hbuf(:)
    integer :: n_left, i, j, k

    include "merge-1h.inc"
  end subroutine merge_1dh
  ! --------------------------------------------------------------------------------
  subroutine merge_1q(arr, left, mid, right, buf)
    implicit none
    real(qp), intent(inout) :: arr(:), buf(:)
    integer, intent(in) :: left, mid, right
    integer :: n_left, i, j, k

    include "merge-1.inc"
  end subroutine merge_1q
  subroutine merge_1qh(arr, left, mid, right, history, buf, hbuf)
    implicit none
    real(qp), intent(inout) :: arr(:), buf(:)
    integer, intent(in) :: left, mid, right
    integer, intent(inout) :: history(:), hbuf(:)
    integer :: n_left, i, j, k

    include "merge-1h.inc"
  end subroutine merge_1qh
  ! --------------------------------------------------------------------------------
  ! _/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/
  ! reverse
  subroutine reverse_1i(arr, n)
    implicit none
    integer, intent(inout) :: arr(:)
    integer, intent(in) :: n
    integer :: i
    integer :: temp

    include "reverse-1.inc"

  end subroutine reverse_1i
  subroutine reverse_1s(arr, n)
    implicit none
    real(sp), intent(inout) :: arr(:)
    integer, intent(in) :: n
    integer :: i
    real(sp) :: temp

    include "reverse-1.inc"

  end subroutine reverse_1s
  subroutine reverse_1d(arr, n)
    implicit none
    real(dp), intent(inout) :: arr(:)
    integer, intent(in) :: n
    integer :: i
    real(dp) :: temp

    include "reverse-1.inc"

  end subroutine reverse_1d
  subroutine reverse_1q(arr, n)
    implicit none
    real(qp), intent(inout) :: arr(:)
    integer, intent(in) :: n
    integer :: i
    real(qp) :: temp

    include "reverse-1.inc"

  end subroutine reverse_1q
  subroutine reverse_2i(arr, n)
    implicit none
    integer, intent(inout) :: arr(:, :)
    integer, intent(in) :: n
    integer :: i
    integer, allocatable :: temp(:)
    integer :: iarr

    include "reverse-2.inc"

  end subroutine reverse_2i
  subroutine reverse_2s(arr, n)
    implicit none
    real(sp), intent(inout) :: arr(:, :)
    integer, intent(in) :: n
    integer :: i
    real(sp), allocatable :: temp(:)
    integer :: iarr

    include "reverse-2.inc"

  end subroutine reverse_2s
  subroutine reverse_2d(arr, n)
    implicit none
    real(dp), intent(inout) :: arr(:, :)
    integer, intent(in) :: n
    integer :: i
    real(dp), allocatable :: temp(:)
    integer :: iarr

    include "reverse-2.inc"

  end subroutine reverse_2d
  subroutine reverse_2q(arr, n)
    implicit none
    real(qp), intent(inout) :: arr(:, :)
    integer, intent(in) :: n
    integer :: i
    real(qp), allocatable :: temp(:)
    integer :: iarr

    include "reverse-2.inc"

  end subroutine reverse_2q
  ! _/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/_/
  ! rearrange
  subroutine rearrange_1i(arr, reference_history)
    implicit none
    integer, intent(inout) :: arr(:)
    integer, intent(in) :: reference_history(:)
    integer :: n, i
    integer, allocatable :: temp(:)

    include "rearrange-1.inc"

  end subroutine rearrange_1i
  subroutine rearrange_1s(arr, reference_history)
    implicit none
    real(sp), intent(inout) :: arr(:)
    integer, intent(in) :: reference_history(:)
    integer :: n, i
    real(sp), allocatable :: temp(:)

    include "rearrange-1.inc"

  end subroutine rearrange_1s
  subroutine rearrange_1d(arr, reference_history)
    implicit none
    real(dp), intent(inout) :: arr(:)
    integer, intent(in) :: reference_history(:)
    integer :: n, i
    real(dp), allocatable :: temp(:)

    include "rearrange-1.inc"

  end subroutine rearrange_1d
  subroutine rearrange_1q(arr, reference_history)
    implicit none
    real(qp), intent(inout) :: arr(:)
    integer, intent(in) :: reference_history(:)
    integer :: n, i
    real(qp), allocatable :: temp(:)

    include "rearrange-1.inc"

  end subroutine rearrange_1q
  subroutine rearrange_2i(arr, reference_history)
    implicit none
    integer, intent(inout) :: arr(:, :)
    integer, intent(in) :: reference_history(:)
    integer :: m, n, i
    integer, allocatable :: temp(:, :)

    include "rearrange-2.inc"

  end subroutine rearrange_2i
  subroutine rearrange_2s(arr, reference_history)
    implicit none
    real(sp), intent(inout) :: arr(:, :)
    integer, intent(in) :: reference_history(:)
    integer :: m, n, i
    real(sp), allocatable :: temp(:, :)

    include "rearrange-2.inc"

  end subroutine rearrange_2s
  subroutine rearrange_2d(arr, reference_history)
    implicit none
    real(dp), intent(inout) :: arr(:, :)
    integer, intent(in) :: reference_history(:)
    integer :: m, n, i
    real(dp), allocatable :: temp(:, :)

    include "rearrange-2.inc"

  end subroutine rearrange_2d
  subroutine rearrange_2q(arr, reference_history)
    implicit none
    real(qp), intent(inout) :: arr(:, :)
    integer, intent(in) :: reference_history(:)
    integer :: m, n, i
    real(qp), allocatable :: temp(:, :)

    include "rearrange-2.inc"

  end subroutine rearrange_2q
end module merge_sort_mod

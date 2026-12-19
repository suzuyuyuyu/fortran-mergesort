! Correctness test: sorted, permutation of the input, stable, history consistent, reverse.
! Exit status 1 on failure. Run with several OMP_NUM_THREADS when built with OpenMP.
program test_sort
  use, intrinsic :: iso_fortran_env
  use merge_sort_mod, only: sort
  implicit none
  character(len=*), parameter :: pats(*) = [character(len=10) :: 'random', 'dups', 'sorted', 'reversed', &
    'equal', 'fewuniq', 'nearly', 'runs', 'desc-dups', 'sorted+min']
  !> around INSERTION_CUTOFF (32) and PARALLEL_CUTOFF (16384); large odd size for uneven chunks
  integer, parameter :: sizes(*) = [0, 1, 2, 3, 31, 32, 33, 63, 64, 65, 127, 128, 129, 1000, 16383, 16384, 65536, 1000003]
  integer :: nfail, ip, is
  integer(int32), allocatable :: k(:)
  real(real64), allocatable :: d(:)

  nfail = 0
  do is = 1, size(sizes)
    do ip = 1, size(pats)
      call gen(ip, sizes(is), k)
      call check_i32(k, trim(pats(ip)))
      d = real(k, real64)
      call check_r64(d, trim(pats(ip)))
    end do
  end do

  call check_other_kinds()
  call check_2d()
  call check_strided()

  if (nfail > 0) then
    write(error_unit, '(i0," checks failed")') nfail
    error stop 1
  end if
  write(output_unit, '("all checks passed")')

contains

  subroutine gen(ip, n, k)
    integer, intent(in) :: ip, n
    integer(int32), allocatable, intent(out) :: k(:)
    real(real64), allocatable :: r(:)
    integer :: i, j, m, seed(64)

    seed = 20261220 + n
    call random_seed(put=seed)
    allocate (k(n), r(n))
    call random_number(r)
    select case (pats(ip))
    case ('random');   k = int(r * 2.0d9 - 1.0d9)
    case ('dups');     k = int(r * max(1, n / 8))
    case ('sorted');   k = [(i, i = 1, n)]
    case ('reversed'); k = [(n - i, i = 1, n)]
    case ('equal');    k = 7
    case ('fewuniq');  k = int(r * 4)
    case ('nearly')
      k = [(i, i = 1, n)]
      do i = 1, max(1, n / 100)
        if (n < 2) exit
        j = 1 + int(r(i) * n); m = 1 + int(r(n + 1 - i) * n)
        k([j, m]) = k([m, j])
      end do
    case ('runs')
      i = 1
      do while (i <= n)
        m = min(n, i + int(r(i) * 300))
        if (mod(i, 3) == 0) then
          k(i:m) = [(m - j, j = i, m)] / 2
        else
          k(i:m) = [(j, j = i, m)] / 2
        end if
        i = m + 1
      end do
    case ('desc-dups'); k = [((n - i) / 2, i = 1, n)]
    case ('sorted+min')
      k = [(i, i = 1, n)]
      if (n > 0) k(n) = -1
    end select
  end subroutine gen

  subroutine report(ok, what, label, n)
    logical, intent(in) :: ok
    character(len=*), intent(in) :: what, label
    integer, intent(in) :: n
    if (ok) return
    nfail = nfail + 1
    write(error_unit, '("FAIL ",a," ",a," n=",i0)') what, label, n
  end subroutine report

  logical function is_perm(h) result(ok)
    integer, intent(in) :: h(:)
    logical, allocatable :: seen(:)
    integer :: i
    ok = all(h >= 1 .and. h <= size(h))
    if (.not. ok) return
    allocate(seen(size(h)), source=.false.)
    do i = 1, size(h)
      if (seen(h(i))) then
        ok = .false.
        return
      end if
      seen(h(i)) = .true.
    end do
  end function is_perm

  subroutine check_i32(x, label)
    integer(int32), intent(in) :: x(:)
    character(len=*), intent(in) :: label
    integer(int32), allocatable :: a(:), b(:)
    integer, allocatable :: h(:)
    integer :: n, i
    logical :: stable

    n = size(x)
    allocate(a(n), b(n), h(n))
    a = x; h = [(i, i = 1, n)]
    call sort(a, h)
    call report(all(a(1:n-1) <= a(2:n)), 'sorted(hist) i32', label, n)
    call report(is_perm(h), 'history is a permutation i32', label, n)
    if (.not. is_perm(h)) return
    call report(all(a == x(h)), 'arr == x(history) i32', label, n)
    stable = .true.
    do i = 1, n - 1
      if (a(i) == a(i + 1) .and. h(i) > h(i + 1)) stable = .false.
    end do
    call report(stable, 'stable i32', label, n)

    b = x
    call sort(b)
    call report(all(b == a), 'no-history result equals history result i32', label, n)

    b = x; h = [(i, i = 1, n)]
    call sort(b, h, reverse=.true.)
    call report(all(b(1:n-1) >= b(2:n)), 'reverse sorted i32', label, n)
    call report(is_perm(h), 'reverse history is a permutation i32', label, n)
    if (.not. is_perm(h)) return
    call report(all(b == x(h)), 'reverse arr == x(history) i32', label, n)
    stable = .true.
    do i = 1, n - 1
      if (b(i) == b(i + 1) .and. h(i) > h(i + 1)) stable = .false.
    end do
    call report(stable, 'reverse stable i32', label, n)
    a = x
    call sort(a, reverse=.true.)
    call report(all(a == b), 'reverse no-history result equals history result i32', label, n)
  end subroutine check_i32
  subroutine check_r64(x, label)
    real(real64), intent(in) :: x(:)
    character(len=*), intent(in) :: label
    real(real64), allocatable :: a(:), b(:)
    integer, allocatable :: h(:)
    integer :: n, i
    logical :: stable

    n = size(x)
    allocate(a(n), b(n), h(n))
    a = x; h = [(i, i = 1, n)]
    call sort(a, h)
    call report(all(a(1:n-1) <= a(2:n)), 'sorted(hist) r64', label, n)
    call report(is_perm(h), 'history is a permutation r64', label, n)
    if (.not. is_perm(h)) return
    call report(all(a == x(h)), 'arr == x(history) r64', label, n)
    stable = .true.
    do i = 1, n - 1
      if (a(i) == a(i + 1) .and. h(i) > h(i + 1)) stable = .false.
    end do
    call report(stable, 'stable r64', label, n)

    b = x
    call sort(b)
    call report(all(b == a), 'no-history result equals history result r64', label, n)

    b = x; h = [(i, i = 1, n)]
    call sort(b, h, reverse=.true.)
    call report(all(b(1:n-1) >= b(2:n)), 'reverse sorted r64', label, n)
    call report(is_perm(h), 'reverse history is a permutation r64', label, n)
    if (.not. is_perm(h)) return
    call report(all(b == x(h)), 'reverse arr == x(history) r64', label, n)
    stable = .true.
    do i = 1, n - 1
      if (b(i) == b(i + 1) .and. h(i) > h(i + 1)) stable = .false.
    end do
    call report(stable, 'reverse stable r64', label, n)
    a = x
    call sort(a, reverse=.true.)
    call report(all(a == b), 'reverse no-history result equals history result r64', label, n)
  end subroutine check_r64

  subroutine check_other_kinds()
    integer, parameter :: n = 5000
    real(real64) :: r(n)
    integer :: h(n), i
    block
      real(real32) :: x(n), a(n)
      call random_number(r)
      x = real((r - 0.5d0) * 200, real32)
      a = x; h = [(i, i = 1, n)]
      call sort(a, h)
      call report(all(a(1:n-1) <= a(2:n)) .and. is_perm(h), 'real32 sorted', 'random', n)
      if (is_perm(h)) call report(all(a == x(h)), 'real32 arr == x(history)', 'random', n)
      x = aint(x / 20)
      a = x; h = [(i, i = 1, n)]
      call sort(a, h, reverse=.true.)
      call report(all(a(1:n-1) >= a(2:n)) .and. is_perm(h) .and. stable_hist(a == eoshift(a, 1), h), &
        'real32 reverse sorted, stable', 'dups', n)
    end block
    block
      real(real128) :: x(n), a(n)
      call random_number(r)
      x = real((r - 0.5d0) * 200, real128)
      a = x; h = [(i, i = 1, n)]
      call sort(a, h)
      call report(all(a(1:n-1) <= a(2:n)) .and. is_perm(h), 'real128 sorted', 'random', n)
      if (is_perm(h)) call report(all(a == x(h)), 'real128 arr == x(history)', 'random', n)
      x = aint(x / 20)
      a = x; h = [(i, i = 1, n)]
      call sort(a, h, reverse=.true.)
      call report(all(a(1:n-1) >= a(2:n)) .and. is_perm(h) .and. stable_hist(a == eoshift(a, 1), h), &
        'real128 reverse sorted, stable', 'dups', n)
    end block
    block
      ! the integer map not(x) must not overflow at the extremes
      integer :: x(n), a(n)
      call random_number(r)
      x = int(r * 50)
      x(1) = -huge(x) - 1; x(2) = huge(x); x(3) = x(2); x(4) = x(1)
      a = x; h = [(i, i = 1, n)]
      call sort(a, h, reverse=.true.)
      call report(all(a(1:n-1) >= a(2:n)) .and. is_perm(h) .and. stable_hist(a == eoshift(a, 1), h), &
        'integer extremes reverse sorted, stable', 'dups', n)
      if (is_perm(h)) call report(all(a == x(h)), 'integer extremes reverse arr == x(history)', 'dups', n)
    end block
  end subroutine check_other_kinds

  ! equal neighbours (eq(i): element i equals element i+1) keep increasing history
  pure logical function stable_hist(eq, h)
    logical, intent(in) :: eq(:)
    integer, intent(in) :: h(:)
    integer :: i
    stable_hist = .true.
    do i = 1, size(h) - 1
      if (eq(i) .and. h(i) > h(i + 1)) stable_hist = .false.
    end do
  end function stable_hist

  ! 2-D: columns sorted by the reference row, stable, history, reverse
  subroutine check_2d()
    integer, parameter :: m = 3
    integer, parameter :: ns(*) = [0, 1, 2, 33, 1000, 100001]
    integer, allocatable :: x(:, :), a(:, :), h(:)
    real(real64), allocatable :: r(:)
    integer :: is, n, i, ref
    logical :: stable

    do is = 1, size(ns)
      n = ns(is)
      allocate(x(m, n), r(n), h(n))
      do i = 1, m
        call random_number(r)
        x(i, :) = int(r * max(1, n / 8))
      end do
      do ref = 1, m
        a = x; h = [(i, i = 1, n)]
        call sort(a, h, aref=ref)
        call report(all(a(ref, 1:n-1) <= a(ref, 2:n)), '2d sorted', 'dups', n)
        call report(is_perm(h), '2d history is a permutation', 'dups', n)
        if (.not. is_perm(h)) cycle
        call report(all(a == x(:, h)), '2d columns == x(:, history)', 'dups', n)
        stable = .true.
        do i = 1, n - 1
          if (a(ref, i) == a(ref, i + 1) .and. h(i) > h(i + 1)) stable = .false.
        end do
        call report(stable, '2d stable', 'dups', n)
        a = x; h = [(i, i = 1, n)]
        call sort(a, h, aref=ref, reverse=.true.)
        call report(all(a(ref, 1:n-1) >= a(ref, 2:n)), '2d reverse sorted', 'dups', n)
        if (is_perm(h)) call report(all(a == x(:, h)), '2d reverse columns == x(:, history)', 'dups', n)
        call report(stable_hist(a(ref, :) == eoshift(a(ref, :), 1), h), '2d reverse stable', 'dups', n)
      end do
      deallocate(x, r, h)
    end do
  end subroutine check_2d

  !> a strided section: the compiler passes a contiguous copy and writes it back
  subroutine check_strided()
    integer, parameter :: n = 40000
    real(real64) :: r(2 * n)
    integer(int32) :: x(2 * n), a(2 * n)
    integer :: h(n), i
    call random_number(r)
    x = int(r * 1000)
    a = x; h = [(i, i = 1, n)]
    call sort(a(1:2*n:2), h)
    call report(all(a(1:2*n-2:2) <= a(3:2*n:2)) .and. is_perm(h) .and. all(a(2:2*n:2) == x(2:2*n:2)), &
                'strided section sorted, rest untouched', 'random', n)
    if (is_perm(h)) call report(all(a(1:2*n:2) == x(2 * h - 1)), 'strided arr == x(history)', 'random', n)
  end subroutine check_strided
end program test_sort

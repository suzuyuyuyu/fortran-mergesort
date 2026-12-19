    if (right - left < INSERTION_CUTOFF) then
      ! insertion sort; stops at the first element not greater than key (stable)
      do i = left + 1, right
        key = arr(i)
        j = i - 1
        do while (j >= left)
          if (arr(j) <= key) exit
          arr(j + 1) = arr(j)
          j = j - 1
        end do
        arr(j + 1) = key
      end do
      return
    end if

    mid = left + (right - left) / 2
    call msort_rec(arr, left, mid, buf)
    call msort_rec(arr, mid + 1, right, buf)
    ! already in order: nothing to merge
    if (arr(mid + 1) < arr(mid)) call merge_halves(arr, left, mid, right, buf)

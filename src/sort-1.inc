    include "optional-args-1.inc"

    nthreads = 1
    !$ if (.not. omp_in_parallel()) nthreads = omp_get_max_threads()

    ! one run: sorted, or strictly descending (reversing it keeps the sort stable)
    i = 1
    do while (i < right)
      if (arr(i + 1) < arr(i)) exit
      i = i + 1
    end do
    if (i == 1) then
      do while (i < right)
        if (arr(i + 1) >= arr(i)) exit
        i = i + 1
      end do
      if (i == right) then
        call flip(arr, right)
        if (do_hist) call flip(history, right)
      end if
    end if

    if (i >= right) then
      if (do_rev) then
        call flip(arr, right)
        if (do_hist) call flip(history, right)
      end if
      return
    end if

    if (do_hist) then
      if (nthreads > 1 .and. right >= PARALLEL_CUTOFF) then
        call msort_parallel(arr, nthreads, history)
      else if (left < right) then
        allocate(buf((right + 1) / 2), hbuf((right + 1) / 2))
        call msort_rec(arr, left, right, history, buf, hbuf)
      end if
    else
      if (nthreads > 1 .and. right >= PARALLEL_CUTOFF) then
        call msort_parallel(arr, nthreads)
      else if (left < right) then
        allocate(buf((right + 1) / 2))
        call msort_rec(arr, left, right, buf)
      end if
    end if

    if (do_rev) then
      call flip(arr(left:right), right - left + 1)
      if (do_hist) call flip(history(left:right), right - left + 1)
    end if

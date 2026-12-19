    ! only the left half is copied out; the right half is merged in place
    n_left = mid - left + 1
    buf(1:n_left) = arr(left:mid)
    hbuf(1:n_left) = history(left:mid)

    i = 1
    j = mid + 1
    k = left

    do while (i <= n_left .and. j <= right)
      if (arr(j) < buf(i)) then
        arr(k) = arr(j)
        history(k) = history(j)
        j = j + 1
      else
        arr(k) = buf(i)
        history(k) = hbuf(i)
        i = i + 1
      end if
      k = k + 1
    end do

    ! the rest of the right half is already in place
    if (i <= n_left) then
      arr(k:right) = buf(i:n_left)
      history(k:right) = hbuf(i:n_left)
    end if

    ! merge of a(lo:mid) and a(mid+1:hi): elements outside tlo:thi are already in place
    ! (tlo > thi when the pair is already in order)
    tlo = hi + 1
    thi = hi
    if (mid >= hi) return
    if (.not. a(mid + 1) < a(mid)) return
    ! tlo: first element of a(lo:mid) greater than a(mid+1)
    l = lo
    h = mid
    do while (l < h)
      m = l + (h - l) / 2
      if (a(m) <= a(mid + 1)) then
        l = m + 1
      else
        h = m
      end if
    end do
    tlo = l
    ! thi: last element of a(mid+1:hi) less than a(mid)
    l = mid + 1
    h = hi
    do while (l < h)
      m = l + (h - l + 1) / 2
      if (a(m) < a(mid)) then
        l = m
      else
        h = m - 1
      end if
    end do
    thi = l

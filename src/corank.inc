    ! number of elements taken from a among the first k outputs of the stable merge of a and b
    lo = max(0, k - size(b))
    hi = min(k, size(a))
    do while (lo < hi)
      i = lo + (hi - lo) / 2
      if (a(i + 1) <= b(k - i)) then
        lo = i + 1
      else
        hi = i
      end if
    end do
    i = lo

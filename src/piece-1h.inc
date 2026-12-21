    ! piece iq (of npiece) of the output of merging src(lo:mid) and src(mid+1:hi) into dst(lo:hi).
    ! Outside tlo:thi the elements are already in place (trim_pair) and are copied as blocks;
    ! only src(tlo:mid) and src(mid+1:thi) are merged.
    ka = lo + int(int(hi - lo + 1, int64) * (iq - 1) / npiece)
    kb = lo - 1 + int(int(hi - lo + 1, int64) * iq / npiece)
    k = min(kb, tlo - 1)
    dst(ka:k) = src(ka:k)
    hdst(ka:k) = hsrc(ka:k)
    k = max(ka, thi + 1)
    dst(k:kb) = src(k:kb)
    hdst(k:kb) = hsrc(k:kb)
    ! merged part: outputs k0 + 1 .. k1 of the merge of src(tlo:mid) and src(mid+1:thi)
    k0 = max(ka, tlo) - tlo
    k1 = min(kb, thi) + 1 - tlo
    if (k0 >= k1) return
    i0 = corank(k0, src(tlo:mid), src(mid + 1:thi))
    i1 = corank(k1, src(tlo:mid), src(mid + 1:thi))
    ! absolute indices: A from tlo + i0 to i_end, B from mid + 1 + k0 - i0 to j_end
    i = tlo + i0
    j = mid + 1 + k0 - i0
    i_end = tlo + i1 - 1
    j_end = mid + k1 - i1
    k = tlo + k0
    do while (i <= i_end .and. j <= j_end)
      if (src(j) < src(i)) then
        dst(k) = src(j)
        hdst(k) = hsrc(j)
        j = j + 1
      else
        dst(k) = src(i)
        hdst(k) = hsrc(i)
        i = i + 1
      end if
      k = k + 1
    end do
    ! one side is exhausted; the other one is copied as a block
    if (i <= i_end) then
      dst(k:tlo + k1 - 1) = src(i:i_end)
      hdst(k:tlo + k1 - 1) = hsrc(i:i_end)
    else
      dst(k:tlo + k1 - 1) = src(j:j_end)
      hdst(k:tlo + k1 - 1) = hsrc(j:j_end)
    end if

    ! piece iq (of npiece) of the output of merging src(lo:mid) and src(mid+1:hi) into dst(lo:hi);
    ! a pair that is already in order (do_merge false) is copied
    k0 = int(int(hi - lo + 1, int64) * (iq - 1) / npiece)
    k1 = int(int(hi - lo + 1, int64) * iq / npiece)
    if (.not. do_merge) then
      dst(lo + k0:lo + k1 - 1) = src(lo + k0:lo + k1 - 1)
      hdst(lo + k0:lo + k1 - 1) = hsrc(lo + k0:lo + k1 - 1)
      return
    end if
    i0 = corank(k0, src(lo:mid), src(mid + 1:hi))
    i1 = corank(k1, src(lo:mid), src(mid + 1:hi))
    ! absolute indices: A from lo + i0 to i_end, B from mid + 1 + k0 - i0 to j_end
    i = lo + i0
    j = mid + 1 + k0 - i0
    i_end = lo + i1 - 1
    j_end = mid + k1 - i1
    k = lo + k0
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
      dst(k:lo + k1 - 1) = src(i:i_end)
      hdst(k:lo + k1 - 1) = hsrc(i:i_end)
    else
      dst(k:lo + k1 - 1) = src(j:j_end)
      hdst(k:lo + k1 - 1) = hsrc(j:j_end)
    end if

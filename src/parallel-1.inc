    ! chunks are sorted in parallel, then pairs of chunks are merged level by level.
    ! Each merge is split into pieces of the output; corank gives the matching split
    ! of the inputs, so pieces are independent and the merge stays stable.
    n = size(arr)
    nchunk = min(nthreads * CHUNKS_PER_THREAD, n / INSERTION_CUTOFF)
    allocate(bnd(0:nchunk), lo(nchunk), mid(nchunk), hi(nchunk), tlo(nchunk), thi(nchunk))
    do c = 0, nchunk
      bnd(c) = int(int(n, int64) * c / nchunk)
    end do
    allocate(buf(n))
    if (present(history)) allocate(hbuf(n))

    ! each chunk uses its own part of buf
    !$omp parallel do schedule(dynamic, 1)
    do c = 1, nchunk
      if (present(history)) then
        call msort_rec(arr, bnd(c - 1) + 1, bnd(c), history, buf(bnd(c - 1) + 1:bnd(c)), hbuf(bnd(c - 1) + 1:bnd(c)))
      else
        call msort_rec(arr, bnd(c - 1) + 1, bnd(c), buf(bnd(c - 1) + 1:bnd(c)))
      end if
    end do
    !$omp end parallel do

    in_buf = .false.
    width = 1
    do while (width < nchunk)
      npair = (nchunk + 2 * width - 1) / (2 * width)
      npiece = max(1, (2 * nthreads + npair - 1) / npair)
      do ip = 1, npair
        c = (ip - 1) * 2 * width
        lo(ip) = bnd(c) + 1
        mid(ip) = bnd(min(c + width, nchunk))
        hi(ip) = bnd(min(c + 2 * width, nchunk))
        if (in_buf) then
          call trim_pair(buf, lo(ip), mid(ip), hi(ip), tlo(ip), thi(ip))
        else
          call trim_pair(arr, lo(ip), mid(ip), hi(ip), tlo(ip), thi(ip))
        end if
      end do

      nmove = 0
      do ip = 1, npair
        nmove = nmove + max(0, thi(ip) - tlo(ip) + 1)
      end do
      if (2 * nmove < n) then
        ! few elements out of place: copy only tlo:thi of each pair to the other array and
        ! merge it back; the rest stays where it is (two passes over tlo:thi instead of one over n)
        !$omp parallel do collapse(2) schedule(dynamic, 1)
        do ip = 1, npair
          do iq = 1, npiece
            if (in_buf) then
              if (present(history)) then
                call merge_piece(buf, arr, tlo(ip), mid(ip), thi(ip), iq, npiece, thi(ip) + 1, thi(ip), hbuf, history)
              else
                call merge_piece(buf, arr, tlo(ip), mid(ip), thi(ip), iq, npiece, thi(ip) + 1, thi(ip))
              end if
            else
              if (present(history)) then
                call merge_piece(arr, buf, tlo(ip), mid(ip), thi(ip), iq, npiece, thi(ip) + 1, thi(ip), history, hbuf)
              else
                call merge_piece(arr, buf, tlo(ip), mid(ip), thi(ip), iq, npiece, thi(ip) + 1, thi(ip))
              end if
            end if
          end do
        end do
        !$omp end parallel do
        !$omp parallel do collapse(2) schedule(dynamic, 1)
        do ip = 1, npair
          do iq = 1, npiece
            if (in_buf) then
              if (present(history)) then
                call merge_piece(arr, buf, tlo(ip), mid(ip), thi(ip), iq, npiece, tlo(ip), thi(ip), history, hbuf)
              else
                call merge_piece(arr, buf, tlo(ip), mid(ip), thi(ip), iq, npiece, tlo(ip), thi(ip))
              end if
            else
              if (present(history)) then
                call merge_piece(buf, arr, tlo(ip), mid(ip), thi(ip), iq, npiece, tlo(ip), thi(ip), hbuf, history)
              else
                call merge_piece(buf, arr, tlo(ip), mid(ip), thi(ip), iq, npiece, tlo(ip), thi(ip))
              end if
            end if
          end do
        end do
        !$omp end parallel do
      else
        ! levels alternate between arr and buf, so each level reads and writes the data once
        !$omp parallel do collapse(2) schedule(dynamic, 1)
        do ip = 1, npair
          do iq = 1, npiece
            if (in_buf) then
              if (present(history)) then
                call merge_piece(buf, arr, lo(ip), mid(ip), hi(ip), iq, npiece, tlo(ip), thi(ip), hbuf, history)
              else
                call merge_piece(buf, arr, lo(ip), mid(ip), hi(ip), iq, npiece, tlo(ip), thi(ip))
              end if
            else
              if (present(history)) then
                call merge_piece(arr, buf, lo(ip), mid(ip), hi(ip), iq, npiece, tlo(ip), thi(ip), history, hbuf)
              else
                call merge_piece(arr, buf, lo(ip), mid(ip), hi(ip), iq, npiece, tlo(ip), thi(ip))
              end if
            end if
          end do
        end do
        !$omp end parallel do
        in_buf = .not. in_buf
      end if
      width = width * 2
    end do

    if (in_buf) then
      !$omp parallel do schedule(static)
      do c = 1, nchunk
        arr(bnd(c - 1) + 1:bnd(c)) = buf(bnd(c - 1) + 1:bnd(c))
        if (present(history)) history(bnd(c - 1) + 1:bnd(c)) = hbuf(bnd(c - 1) + 1:bnd(c))
      end do
      !$omp end parallel do
    end if

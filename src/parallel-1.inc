    ! chunks are sorted in parallel, then pairs of chunks are merged level by level.
    ! Each merge is split into pieces of the output; corank gives the matching split
    ! of the inputs, so pieces are independent and the merge stays stable.
    n = size(arr)
    nchunk = min(nthreads * CHUNKS_PER_THREAD, n / INSERTION_CUTOFF)
    allocate(bnd(0:nchunk), lo(nchunk), mid(nchunk), hi(nchunk), todo(nchunk))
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
        todo(ip) = mid(ip) < hi(ip)
        if (todo(ip)) then
          if (in_buf) then
            todo(ip) = buf(mid(ip) + 1) < buf(mid(ip))
          else
            todo(ip) = arr(mid(ip) + 1) < arr(mid(ip))
          end if
        end if
      end do

      ! levels alternate between arr and buf, so each level reads and writes the data once
      !$omp parallel do collapse(2) schedule(dynamic, 1)
      do ip = 1, npair
        do iq = 1, npiece
          if (present(history)) then
            if (in_buf) then
              call merge_piece(buf, arr, lo(ip), mid(ip), hi(ip), iq, npiece, todo(ip), hbuf, history)
            else
              call merge_piece(arr, buf, lo(ip), mid(ip), hi(ip), iq, npiece, todo(ip), history, hbuf)
            end if
          else
            if (in_buf) then
              call merge_piece(buf, arr, lo(ip), mid(ip), hi(ip), iq, npiece, todo(ip))
            else
              call merge_piece(arr, buf, lo(ip), mid(ip), hi(ip), iq, npiece, todo(ip))
            end if
          end if
        end do
      end do
      !$omp end parallel do
      in_buf = .not. in_buf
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

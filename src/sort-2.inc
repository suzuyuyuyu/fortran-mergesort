    ! sort the reference row with an index, then move whole columns once
    include "optional-args-2.inc"

    allocate(key(right), idx(right))
    key(:) = arr(ref, :)
    idx(:) = [(i, i = 1, right)]
    call sort(key, idx, reverse=do_rev)
    call rearrange(arr, idx)
    if (do_hist) call rearrange(history, idx)

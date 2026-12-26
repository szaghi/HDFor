call file%write('/material', material, nbit=12)              ! integers of 12 bits (they must fit), in their 2 or 4 bytes
call file%write('/temperature', t, scale_offset=3)           ! reals rounded to 3 decimal digits, each less the least
call file%write('/ids', ids, scale_offset=0, compression=6)  ! integers in the bits their spread needs; then deflate
call file%declare('/field', 0._R8P, dims, scale_offset=4)    ! declared, written by boxes or whole

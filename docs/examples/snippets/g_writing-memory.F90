call f%create('', error, store=memory_store())         ! the name is not used
call f%write('/field', field, error)
call f%close(error, image=bytes)                       ! the file, byte for byte as it would be on disk

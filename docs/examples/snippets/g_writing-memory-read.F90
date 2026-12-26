call f%open('', error, store=memory_store(bytes))
call f%read_allocatable('/field', back, error)
call f%close(error)

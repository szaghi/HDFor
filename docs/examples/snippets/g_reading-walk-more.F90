call f%info('/b/plain', about, error, attribute='units')  ! of an attribute: its kind, its bytes
call f%info('/', about, error)                   ! of the file too: about%file_size, about%superblock

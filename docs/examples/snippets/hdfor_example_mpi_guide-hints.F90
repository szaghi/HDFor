type(MPI_Info) :: info
call MPI_Info_create(info)
call MPI_Info_set(info, 'cb_buffer_size', '16777216')   ! hints, for the MPI-IO of the machine
call f%create('run.h5', error, store=mpi_store(comm, info=info%MPI_VAL, align=1048576, threshold=65536))

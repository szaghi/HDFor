   ! HDFor, the reads and writes of the MPI-IO store, for one kind (VARTYPE, MPI_KIND)
   subroutine STORE_READ(self, position, x, n, error)
   !< Read numbers at a position, by this rank alone.
   class(mpi_store), intent(inout) :: self   !< The store.
   integer(I8P),     intent(in)    :: position !< Byte of the first number, from 0.
   integer(I8P),     intent(in)    :: n      !< Numbers.
   VARTYPE,          intent(inout) :: x(n)   !< The numbers.
   type(hdf5_error), intent(inout) :: error  !< The error.
   type(MPI_Status)                :: status !< Status of the read.
   integer(I8P)                    :: step   !< Most numbers of one read.
   integer(I8P)                    :: i      !< Numbers done.
   integer                         :: ierror !< Status of an MPI call.

   step = max(1_I8P, PIECE / (storage_size(x, kind=I8P) / 8_I8P))
   i = 0_I8P
   do while (i < n)
      call MPI_File_read_at(self%handle, int(position + i * (storage_size(x, kind=I8P) / 8_I8P), MPI_OFFSET_KIND), &
                            x(i+1:min(n, i+step)), int(min(step, n - i)), MPI_KIND, status, ierror)
      if (ierror /= MPI_SUCCESS) then
         call error%set(HDF5_ERROR_IO, 'cannot read '//self%filename)
         return
      endif
      i = i + step
   enddo
   endsubroutine STORE_READ

   subroutine STORE_WRITE(self, position, x, n, error)
   !< Write numbers at a position, by this rank alone: if it is not the rank chosen to write (`select_writer`), nothing is written.
   class(mpi_store), intent(inout) :: self   !< The store.
   integer(I8P),     intent(in)    :: position !< Byte of the first number, from 0.
   integer(I8P),     intent(in)    :: n      !< Numbers.
   VARTYPE,          intent(in)    :: x(n)   !< The numbers.
   type(hdf5_error), intent(inout) :: error  !< The error.
   type(MPI_Status)                :: status !< Status of the write.
   integer(I8P)                    :: step   !< Most numbers of one write.
   integer(I8P)                    :: i      !< Numbers done.
   integer                         :: ierror !< Status of an MPI call.

   if (self%me /= self%writer) return
   step = max(1_I8P, PIECE / (storage_size(x, kind=I8P) / 8_I8P))
   i = 0_I8P
   do while (i < n)
      call MPI_File_write_at(self%handle, int(position + i * (storage_size(x, kind=I8P) / 8_I8P), MPI_OFFSET_KIND), &
                             x(i+1:min(n, i+step)), int(min(step, n - i)), MPI_KIND, status, ierror)
      if (ierror /= MPI_SUCCESS) then
         call error%set(HDF5_ERROR_IO, 'cannot write '//self%filename)
         return
      endif
      i = i + step
   enddo
   self%n = max(self%n, position + n * (storage_size(x, kind=I8P) / 8_I8P))
   endsubroutine STORE_WRITE
#undef VARTYPE
#undef MPI_KIND
#undef STORE_READ
#undef STORE_WRITE

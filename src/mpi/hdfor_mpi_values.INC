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
   integer(I8P)                    :: bytes  !< Bytes of the numbers.
   integer(I8P)                    :: k      !< A run kept that holds them.

   call self%wait(error) ! what this rank started to write is read too
   call put_out(self, error) ! what this rank holds is read too
   if (error%failed()) return
   bytes = n * (storage_size(x, kind=I8P) / 8_I8P)
   if (self%is_noting) call note(self, position, bytes)
   if (self%kept_runs > 0_I8P .and. bytes > 0_I8P) then ! shared by rank 0 (`share_reads`): from memory
      k = kept_run(self, position, bytes)
      if (k > 0_I8P) then
         x = transfer(self%kept(self%kept_from(k)+position-self%kept_at(k)+1:self%kept_from(k)+position-self%kept_at(k)+bytes), &
                      x, n)
         return
      endif
   endif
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
   !< With `gather`, numbers fewer bytes than it are held: after those held, if they follow them and there is room; else what is
   !< held is written first.
   class(mpi_store), intent(inout) :: self   !< The store.
   integer(I8P),     intent(in)    :: position !< Byte of the first number, from 0.
   integer(I8P),     intent(in)    :: n      !< Numbers.
   VARTYPE,          intent(in)    :: x(n)   !< The numbers.
   type(hdf5_error), intent(inout) :: error  !< The error.
   type(MPI_Status)                :: status !< Status of the write.
   integer(I8P)                    :: step   !< Most numbers of one write.
   integer(I8P)                    :: i      !< Numbers done.
   integer                         :: ierror !< Status of an MPI call.
   integer(I8P)                    :: bytes  !< Bytes of the numbers.

   if (self%me /= self%writer) return
   bytes = n * (storage_size(x, kind=I8P) / 8_I8P)
   if (self%gather > 0_I8P .and. bytes < self%gather) then
      if (self%held_n > 0_I8P .and. (position /= self%held_at + self%held_n .or. self%held_n + bytes > self%gather)) &
         call put_out(self, error)
      if (error%failed()) return
      if (.not.allocated(self%held)) allocate(self%held(self%gather))
      if (self%held_n == 0_I8P) self%held_at = position
      if (bytes > 0_I8P) self%held(self%held_n+1:self%held_n+bytes) = transfer(x(1:n), 0_I1P, bytes)
      self%held_n = self%held_n + bytes
      self%n = max(self%n, position + bytes)
      return
   endif
   call put_out(self, error) ! what is held goes first: the writes keep their order
   if (error%failed()) return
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


   ! HDFor, the reads and writes of a stream store, for one kind (VARTYPE)
   subroutine STREAM_READ(self, position, x, n, error)
   !< Read `n` numbers from a position.
   class(stream_store), intent(inout) :: self     !< The store.
   integer(I8P),        intent(in)    :: position !< Byte of the first one, from 0.
   integer(I8P),        intent(in)    :: n        !< How many.
   VARTYPE,             intent(inout) :: x(n)     !< The numbers.
   type(hdf5_error),    intent(inout) :: error    !< The error.
   integer(I8P)                       :: width    !< Bytes of a number.
   integer(I8P)                       :: i        !< First number of a piece.
   integer(I8P)                       :: last     !< Last number of a piece.
   integer(I4P)                       :: iostat   !< Status of the statement.

   if (n <= 0_I8P .or. error%failed()) return
   width = storage_size(x, kind=I8P) / 8_I8P
   if (position < 0_I8P .or. position > self%n .or. n > (self%n - position) / width) then
      call error%set(HDF5_ERROR_IO, 'a read past the end of '//trim(self%filename), position)
      return
   endif
   do i = 1_I8P, n, PIECE / width
      last = min(n, i - 1_I8P + PIECE / width)
      read(self%unit, pos=position + (i - 1_I8P) * width + 1_I8P, iostat=iostat) x(i:last)
      if (iostat /= 0_I4P) then
         call error%set(HDF5_ERROR_IO, 'cannot read '//trim(self%filename), position)
         return
      endif
   enddo
   endsubroutine STREAM_READ

   subroutine STREAM_WRITE(self, position, x, n, error)
   !< Write `n` numbers at a position.
   class(stream_store), intent(inout) :: self     !< The store.
   integer(I8P),        intent(in)    :: position !< Byte of the first one, from 0.
   integer(I8P),        intent(in)    :: n        !< How many.
   VARTYPE,             intent(in)    :: x(n)     !< The numbers.
   type(hdf5_error),    intent(inout) :: error    !< The error.
   integer(I8P)                       :: width    !< Bytes of a number.
   integer(I8P)                       :: i        !< First number of a piece.
   integer(I8P)                       :: last     !< Last number of a piece.
   integer(I4P)                       :: iostat   !< Status of the statement.

   if (n <= 0_I8P .or. error%failed()) return
   width = storage_size(x, kind=I8P) / 8_I8P
   do i = 1_I8P, n, PIECE / width
      last = min(n, i - 1_I8P + PIECE / width)
      write(self%unit, pos=position + (i - 1_I8P) * width + 1_I8P, iostat=iostat) x(i:last)
      if (iostat /= 0_I4P) then
         call error%set(HDF5_ERROR_IO, 'cannot write '//trim(self%filename), position)
         return
      endif
   enddo
   self%n = max(self%n, position + n * width)
   endsubroutine STREAM_WRITE
#undef VARTYPE
#undef STREAM_READ
#undef STREAM_WRITE

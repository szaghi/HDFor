   ! HDFor, the reads and writes of a memory store, for one kind (VARTYPE): through their bytes, converted in pieces of PIECE
   ! numbers at most (transfer() of the whole may be a temporary on the stack, which ifx keeps at 8 MB)
   subroutine MEMORY_READ(self, position, x, n, error)
   !< Read `n` numbers from a position.
   class(memory_store), intent(inout) :: self     !< The store.
   integer(I8P),       intent(in)    :: position !< Byte of the first one, from 0.
   integer(I8P),       intent(in)    :: n        !< How many.
   VARTYPE,            intent(inout) :: x(n)     !< The numbers.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   integer(I1P), allocatable         :: b(:)     !< Their bytes.
   integer(I8P)                      :: w        !< Bytes of a number.
   integer(I8P)                      :: i, m     !< The first number of a piece, from 0, and its numbers.

   if (n <= 0_I8P .or. error%failed()) return
   w = storage_size(x, kind=I8P) / 8_I8P
   allocate(b(n * w))
   call self%read_I1P(position, b, size(b, kind=I8P), error)
   if (error%failed()) return
   do i = 0_I8P, n - 1_I8P, PIECE
      m = min(PIECE, n - i)
      x(i+1:i+m) = transfer(b(i*w+1:(i+m)*w), x, m)
   enddo
   endsubroutine MEMORY_READ

   subroutine MEMORY_WRITE(self, position, x, n, error)
   !< Write `n` numbers at a position.
   class(memory_store), intent(inout) :: self     !< The store.
   integer(I8P),       intent(in)    :: position !< Byte of the first one, from 0.
   integer(I8P),       intent(in)    :: n        !< How many.
   VARTYPE,            intent(in)    :: x(n)     !< The numbers.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   integer(I1P), allocatable         :: b(:)     !< Their bytes.
   integer(I8P)                      :: w        !< Bytes of a number.
   integer(I8P)                      :: i, m     !< The first number of a piece, from 0, and its numbers.

   if (n <= 0_I8P .or. error%failed()) return
   w = storage_size(x, kind=I8P) / 8_I8P
   allocate(b(n * w))
   do i = 0_I8P, n - 1_I8P, PIECE
      m = min(PIECE, n - i)
      b(i*w+1:(i+m)*w) = transfer(x(i+1:i+m), b, m * w)
   enddo
   call self%write_I1P(position, b, size(b, kind=I8P), error)
   endsubroutine MEMORY_WRITE
#undef VARTYPE
#undef MEMORY_READ
#undef MEMORY_WRITE

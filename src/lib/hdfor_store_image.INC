   ! HDFor, the reads and writes of an image store, for one kind (VARTYPE): through its bytes
   subroutine IMAGE_READ(self, position, x, n, error)
   !< Read `n` numbers from a position.
   class(image_store), intent(inout) :: self     !< The image.
   integer(I8P),       intent(in)    :: position !< Byte of the first one, from 0.
   integer(I8P),       intent(in)    :: n        !< How many.
   VARTYPE,            intent(inout) :: x(n)     !< The numbers.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   integer(I1P), allocatable         :: b(:)     !< Their bytes.

   if (n <= 0_I8P .or. error%failed()) return
   allocate(b(n * storage_size(x, kind=I8P) / 8_I8P))
   call self%read_I1P(position, b, size(b, kind=I8P), error)
   if (.not.error%failed()) x = transfer(b, x, n)
   endsubroutine IMAGE_READ

   subroutine IMAGE_WRITE(self, position, x, n, error)
   !< Write `n` numbers at a position.
   class(image_store), intent(inout) :: self     !< The image.
   integer(I8P),       intent(in)    :: position !< Byte of the first one, from 0.
   integer(I8P),       intent(in)    :: n        !< How many.
   VARTYPE,            intent(in)    :: x(n)     !< The numbers.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   integer(I1P), allocatable         :: b(:)     !< Their bytes.

   if (n <= 0_I8P .or. error%failed()) return
   b = transfer(x, [0_I1P])
   call self%write_I1P(position, b, size(b, kind=I8P), error)
   endsubroutine IMAGE_WRITE
#undef VARTYPE
#undef IMAGE_READ
#undef IMAGE_WRITE

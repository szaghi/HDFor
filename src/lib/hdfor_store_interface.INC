   ! HDFor, the interfaces of a store's reads and writes, for one kind (VARTYPE)
   subroutine READ_INTERFACE(self, position, x, n, error)
   !< Read `n` numbers from a position.
   import
   class(byte_store), intent(inout) :: self     !< The store.
   integer(I8P),      intent(in)    :: position !< Byte of the first one, from 0.
   integer(I8P),      intent(in)    :: n        !< How many.
   VARTYPE,           intent(inout) :: x(n)     !< The numbers.
   type(hdf5_error),  intent(inout) :: error    !< The error.
   endsubroutine READ_INTERFACE

   subroutine WRITE_INTERFACE(self, position, x, n, error)
   !< Write `n` numbers at a position.
   import
   class(byte_store), intent(inout) :: self     !< The store.
   integer(I8P),      intent(in)    :: position !< Byte of the first one, from 0.
   integer(I8P),      intent(in)    :: n        !< How many.
   VARTYPE,           intent(in)    :: x(n)     !< The numbers.
   type(hdf5_error),  intent(inout) :: error    !< The error.
   endsubroutine WRITE_INTERFACE
#undef VARTYPE
#undef READ_INTERFACE
#undef WRITE_INTERFACE

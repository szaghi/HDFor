
   ! HDFor, the writes of a file, for one kind (VARTYPE, WRITER_WRITE) and each rank
   !
   ! The arrays are not declared contiguous: nvfortran 26.9 does not pack a section that a caller hands on to a contiguous
   ! argument (src/tests/hdfor_test_sections.F90). It does for the explicit-shape arguments of the kernels called below; a
   ! section that is not contiguous is packed here on the heap, since ifx packs it on the stack, which a large one overflows.
   subroutine WRITE_0D(self, path, x, error, attribute, compression, unsigned, nonblocking)
   !< Write a dataset, or an attribute, rank 0.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   VARTYPE,          intent(in)            :: x         !< Its value.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   logical,          intent(in),  optional :: unsigned  !< An integer written unsigned, its bits as they are (VTKHDF).
   logical,          intent(in),  optional :: nonblocking !< Start the write, and return: `wait`, `flush` or `close` completes it.
   type(hdf5_error)                        :: failure   !< The error, local var.

   call check_writing(self, failure, path, attribute)
   call self%writer%WRITER_WRITE(path, shape_of([integer(I8P) ::]), [x], 1_I8P, failure, &
                                 attribute, compression, unsigned, nonblocking)
   call conclude(failure, error)
   endsubroutine WRITE_0D

   subroutine WRITE_1D(self, path, x, error, attribute, compression, unsigned, nonblocking)
   !< Write a dataset, or an attribute, rank 1.
   class(hdf5_file),    intent(inout)         :: self      !< The file.
   character(*),        intent(in)            :: path      !< Path of the object.
   VARTYPE,          intent(in)              :: x(:) !< Its values.
   type(hdf5_error),    intent(out), optional :: error     !< The error.
   character(*),        intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   integer(I4P),        intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   logical,          intent(in),  optional :: unsigned  !< An integer written unsigned, its bits as they are (VTKHDF).
   logical,          intent(in),  optional :: nonblocking !< Start the write, and return: `wait`, `flush` or `close` completes it.
   type(hdf5_error)                           :: failure   !< The error, local var.
   VARTYPE, allocatable                       :: packed(:) !< x packed, if it is not contiguous.

   call check_writing(self, failure, path, attribute)
   if (is_contiguous(x)) then
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), x, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking)
   else ! packed here, on the heap: packed by the compiler for the kernel, it may be a temporary on the stack (ifx)
      allocate(packed, source=x)
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), packed, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking)
   endif
   call conclude(failure, error)
   endsubroutine WRITE_1D

   subroutine WRITE_2D(self, path, x, error, attribute, compression, unsigned, nonblocking)
   !< Write a dataset, or an attribute, rank 2.
   class(hdf5_file),    intent(inout)         :: self      !< The file.
   character(*),        intent(in)            :: path      !< Path of the object.
   VARTYPE,          intent(in)              :: x(:,:) !< Its values.
   type(hdf5_error),    intent(out), optional :: error     !< The error.
   character(*),        intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   integer(I4P),        intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   logical,          intent(in),  optional :: unsigned  !< An integer written unsigned, its bits as they are (VTKHDF).
   logical,          intent(in),  optional :: nonblocking !< Start the write, and return: `wait`, `flush` or `close` completes it.
   type(hdf5_error)                           :: failure   !< The error, local var.
   VARTYPE, allocatable                       :: packed(:,:) !< x packed, if it is not contiguous.

   call check_writing(self, failure, path, attribute)
   if (is_contiguous(x)) then
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), x, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking)
   else ! packed here, on the heap: packed by the compiler for the kernel, it may be a temporary on the stack (ifx)
      allocate(packed, source=x)
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), packed, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking)
   endif
   call conclude(failure, error)
   endsubroutine WRITE_2D

   subroutine WRITE_3D(self, path, x, error, attribute, compression, unsigned, nonblocking)
   !< Write a dataset, or an attribute, rank 3.
   class(hdf5_file),    intent(inout)         :: self      !< The file.
   character(*),        intent(in)            :: path      !< Path of the object.
   VARTYPE,          intent(in)              :: x(:,:,:) !< Its values.
   type(hdf5_error),    intent(out), optional :: error     !< The error.
   character(*),        intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   integer(I4P),        intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   logical,          intent(in),  optional :: unsigned  !< An integer written unsigned, its bits as they are (VTKHDF).
   logical,          intent(in),  optional :: nonblocking !< Start the write, and return: `wait`, `flush` or `close` completes it.
   type(hdf5_error)                           :: failure   !< The error, local var.
   VARTYPE, allocatable                       :: packed(:,:,:) !< x packed, if it is not contiguous.

   call check_writing(self, failure, path, attribute)
   if (is_contiguous(x)) then
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), x, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking)
   else ! packed here, on the heap: packed by the compiler for the kernel, it may be a temporary on the stack (ifx)
      allocate(packed, source=x)
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), packed, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking)
   endif
   call conclude(failure, error)
   endsubroutine WRITE_3D

   subroutine WRITE_4D(self, path, x, error, attribute, compression, unsigned, nonblocking)
   !< Write a dataset, or an attribute, rank 4.
   class(hdf5_file),    intent(inout)         :: self      !< The file.
   character(*),        intent(in)            :: path      !< Path of the object.
   VARTYPE,          intent(in)              :: x(:,:,:,:) !< Its values.
   type(hdf5_error),    intent(out), optional :: error     !< The error.
   character(*),        intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   integer(I4P),        intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   logical,          intent(in),  optional :: unsigned  !< An integer written unsigned, its bits as they are (VTKHDF).
   logical,          intent(in),  optional :: nonblocking !< Start the write, and return: `wait`, `flush` or `close` completes it.
   type(hdf5_error)                           :: failure   !< The error, local var.
   VARTYPE, allocatable                       :: packed(:,:,:,:) !< x packed, if it is not contiguous.

   call check_writing(self, failure, path, attribute)
   if (is_contiguous(x)) then
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), x, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking)
   else ! packed here, on the heap: packed by the compiler for the kernel, it may be a temporary on the stack (ifx)
      allocate(packed, source=x)
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), packed, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking)
   endif
   call conclude(failure, error)
   endsubroutine WRITE_4D

   subroutine WRITE_5D(self, path, x, error, attribute, compression, unsigned, nonblocking)
   !< Write a dataset, or an attribute, rank 5.
   class(hdf5_file),    intent(inout)         :: self      !< The file.
   character(*),        intent(in)            :: path      !< Path of the object.
   VARTYPE,          intent(in)              :: x(:,:,:,:,:) !< Its values.
   type(hdf5_error),    intent(out), optional :: error     !< The error.
   character(*),        intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   integer(I4P),        intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   logical,          intent(in),  optional :: unsigned  !< An integer written unsigned, its bits as they are (VTKHDF).
   logical,          intent(in),  optional :: nonblocking !< Start the write, and return: `wait`, `flush` or `close` completes it.
   type(hdf5_error)                           :: failure   !< The error, local var.
   VARTYPE, allocatable                       :: packed(:,:,:,:,:) !< x packed, if it is not contiguous.

   call check_writing(self, failure, path, attribute)
   if (is_contiguous(x)) then
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), x, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking)
   else ! packed here, on the heap: packed by the compiler for the kernel, it may be a temporary on the stack (ifx)
      allocate(packed, source=x)
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), packed, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking)
   endif
   call conclude(failure, error)
   endsubroutine WRITE_5D

   subroutine WRITE_6D(self, path, x, error, attribute, compression, unsigned, nonblocking)
   !< Write a dataset, or an attribute, rank 6.
   class(hdf5_file),    intent(inout)         :: self      !< The file.
   character(*),        intent(in)            :: path      !< Path of the object.
   VARTYPE,          intent(in)              :: x(:,:,:,:,:,:) !< Its values.
   type(hdf5_error),    intent(out), optional :: error     !< The error.
   character(*),        intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   integer(I4P),        intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   logical,          intent(in),  optional :: unsigned  !< An integer written unsigned, its bits as they are (VTKHDF).
   logical,          intent(in),  optional :: nonblocking !< Start the write, and return: `wait`, `flush` or `close` completes it.
   type(hdf5_error)                           :: failure   !< The error, local var.
   VARTYPE, allocatable                       :: packed(:,:,:,:,:,:) !< x packed, if it is not contiguous.

   call check_writing(self, failure, path, attribute)
   if (is_contiguous(x)) then
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), x, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking)
   else ! packed here, on the heap: packed by the compiler for the kernel, it may be a temporary on the stack (ifx)
      allocate(packed, source=x)
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), packed, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking)
   endif
   call conclude(failure, error)
   endsubroutine WRITE_6D

   subroutine WRITE_7D(self, path, x, error, attribute, compression, unsigned, nonblocking)
   !< Write a dataset, or an attribute, rank 7.
   class(hdf5_file),    intent(inout)         :: self      !< The file.
   character(*),        intent(in)            :: path      !< Path of the object.
   VARTYPE,          intent(in)              :: x(:,:,:,:,:,:,:) !< Its values.
   type(hdf5_error),    intent(out), optional :: error     !< The error.
   character(*),        intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   integer(I4P),        intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   logical,          intent(in),  optional :: unsigned  !< An integer written unsigned, its bits as they are (VTKHDF).
   logical,          intent(in),  optional :: nonblocking !< Start the write, and return: `wait`, `flush` or `close` completes it.
   type(hdf5_error)                           :: failure   !< The error, local var.
   VARTYPE, allocatable                       :: packed(:,:,:,:,:,:,:) !< x packed, if it is not contiguous.

   call check_writing(self, failure, path, attribute)
   if (is_contiguous(x)) then
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), x, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking)
   else ! packed here, on the heap: packed by the compiler for the kernel, it may be a temporary on the stack (ifx)
      allocate(packed, source=x)
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), packed, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking)
   endif
   call conclude(failure, error)
   endsubroutine WRITE_7D
#undef VARTYPE
#undef WRITER_WRITE
#undef WRITE_0D
#undef WRITE_1D
#undef WRITE_2D
#undef WRITE_3D
#undef WRITE_4D
#undef WRITE_5D
#undef WRITE_6D
#undef WRITE_7D

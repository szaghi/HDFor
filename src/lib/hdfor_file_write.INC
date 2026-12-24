
   ! HDFor, the writes of a file, for one kind (VARTYPE, WRITER_WRITE) and each rank
   !
   ! The arrays are not declared contiguous: nvfortran 26.9 does not pack a section that a caller hands on to a contiguous
   ! argument (src/tests/hdfor_test_sections.F90). It does for the explicit-shape arguments of the kernels called below; a
   ! section that is not contiguous is packed here on the heap, since ifx packs it on the stack, which a large one overflows.
   ! A write started (`nonblocking`, D18) reads a contiguous array in place, at its address here (c_loc: x is a target), which
   ! gfortran and ifx give as the caller's array. Not with nvfortran 26.9 (is_in_place): it copies a section that is not
   ! contiguous into a temporary, which then looks contiguous and is gone at the return (szaghi/HDFor#3, B15); declared
   ! asynchronous too, x is the section, but a function result given for it is then a fatal error (B16).
   subroutine WRITE_0D(self, path, x, error, attribute, compression, unsigned, nonblocking, copy)
   !< Write a dataset, or an attribute, rank 0.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   VARTYPE,          intent(in)            :: x         !< Its value.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   logical,          intent(in),  optional :: unsigned  !< An integer written unsigned, its bits as they are (VTKHDF).
   logical,          intent(in),  optional :: nonblocking !< Start the write, and return: `wait`, `flush` or `close` completes it.
   logical,          intent(in),  optional :: copy      !< Ignored: a value is copied (D18 A).
   type(hdf5_error)                        :: failure   !< The error, local var.

   if (present(copy)) continue ! a value is copied, asked or not: [x] is a temporary, gone at the return
   call check_writing(self, failure, path, attribute)
   call self%writer%WRITER_WRITE(path, shape_of([integer(I8P) ::]), [x], 1_I8P, failure, &
                                 attribute, compression, unsigned, nonblocking)
   call conclude(failure, error)
   endsubroutine WRITE_0D

   subroutine WRITE_1D(self, path, x, error, attribute, compression, unsigned, nonblocking, copy, nbit, scale_offset, external)
   !< Write a dataset, or an attribute, rank 1.
   class(hdf5_file),    intent(inout)         :: self      !< The file.
   character(*),        intent(in)            :: path      !< Path of the object.
   VARTYPE, target,  intent(in)              :: x(:) !< Its values.
   type(hdf5_error),    intent(out), optional :: error     !< The error.
   character(*),        intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   integer(I4P),        intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   logical,          intent(in),  optional :: unsigned  !< An integer written unsigned, its bits as they are (VTKHDF).
   logical,          intent(in),  optional :: nonblocking !< Start the write, and return: `wait`, `flush` or `close` completes it.
   logical,          intent(in),  optional :: copy      !< With `nonblocking`: x is copied, free to change at once (D18 A).
   integer(I4P),     intent(in),  optional :: nbit      !< Integers kept in as many bits (n-bit): in chunks; the values fit.
   integer(I4P),     intent(in),  optional :: scale_offset !< Scale-offset: reals rounded to as many decimal digits, integers
                                                        !< in as many bits (0, as their spread needs); in chunks.
   character(*),     intent(in),  optional :: external  !< Its data written raw into this other file (`H5Pset_external`).
   type(hdf5_dataset)                         :: d         !< The dataset, declared, if n-bit or scale-offset.
   VARTYPE                                    :: mold      !< Of its kind.
   type(hdf5_error)                           :: failure   !< The error, local var.
   type(c_ptr)                                :: origin    !< Where x is, if it is written in place.
   VARTYPE, allocatable                       :: packed(:) !< x packed, if it is not contiguous.

   call check_writing(self, failure, path, attribute)
   if (present(external)) then ! its data raw in another file
      mold = 0
      if (present(attribute) .or. present(compression) .or. present(nbit) .or. present(scale_offset) .or. present(nonblocking)) &
         call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': data in another file are of a dataset, raw, written at once')
      if (.not.failure%failed()) call external_data(self, path, mold, shape(x, kind=I8P), transfer(x, [0_I1P]), external, &
                                                    failure)
      call conclude(failure, error)
      return
   endif
   if (present(nbit) .or. present(scale_offset)) then ! in chunks through n-bit or scale-offset: declared, then written whole
      mold = 0
      if (present(attribute)) call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': n-bit and scale-offset are of datasets, '// &
                                               'not of attributes')
      if (present(nbit) .and. .not.failure%failed() .and. size(x) > 0) then
         if (any(as_bits(x, unsigned) < lowest(nbit, unsigned)) .or. any(as_bits(x, unsigned) > highest(nbit, unsigned))) &
            call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': values that do not fit in '//text_of(int(nbit, I8P))//' bits')
      endif
      if (.not.failure%failed()) call self%declare(path, mold, shape(x, kind=I8P), failure, compression=compression, &
                                                   unsigned=unsigned, nbit=nbit, scale_offset=scale_offset)
      if (.not.failure%failed()) d = self%dataset(path, failure)
      if (.not.failure%failed()) call self%write(d, x, failure)
      call conclude(failure, error)
      return
   endif
   origin = c_null_ptr
   if (is_in_place(nonblocking, copy) .and. is_contiguous(x) .and. size(x) > 0) origin = c_loc(x)
   if (is_contiguous(x)) then
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), x, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking, origin)
   else ! packed here, on the heap: packed by the compiler for the kernel, it may be a temporary on the stack (ifx)
      allocate(packed, source=x)
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), packed, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking, origin)
   endif
   call conclude(failure, error)
   endsubroutine WRITE_1D

   subroutine WRITE_2D(self, path, x, error, attribute, compression, unsigned, nonblocking, copy, nbit, scale_offset, external)
   !< Write a dataset, or an attribute, rank 2.
   class(hdf5_file),    intent(inout)         :: self      !< The file.
   character(*),        intent(in)            :: path      !< Path of the object.
   VARTYPE, target,  intent(in)              :: x(:,:) !< Its values.
   type(hdf5_error),    intent(out), optional :: error     !< The error.
   character(*),        intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   integer(I4P),        intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   logical,          intent(in),  optional :: unsigned  !< An integer written unsigned, its bits as they are (VTKHDF).
   logical,          intent(in),  optional :: nonblocking !< Start the write, and return: `wait`, `flush` or `close` completes it.
   logical,          intent(in),  optional :: copy      !< With `nonblocking`: x is copied, free to change at once (D18 A).
   integer(I4P),     intent(in),  optional :: nbit      !< Integers kept in as many bits (n-bit): in chunks; the values fit.
   integer(I4P),     intent(in),  optional :: scale_offset !< Scale-offset: reals rounded to as many decimal digits, integers
                                                        !< in as many bits (0, as their spread needs); in chunks.
   character(*),     intent(in),  optional :: external  !< Its data written raw into this other file (`H5Pset_external`).
   type(hdf5_dataset)                         :: d         !< The dataset, declared, if n-bit or scale-offset.
   VARTYPE                                    :: mold      !< Of its kind.
   type(hdf5_error)                           :: failure   !< The error, local var.
   type(c_ptr)                                :: origin    !< Where x is, if it is written in place.
   VARTYPE, allocatable                       :: packed(:,:) !< x packed, if it is not contiguous.

   call check_writing(self, failure, path, attribute)
   if (present(external)) then ! its data raw in another file
      mold = 0
      if (present(attribute) .or. present(compression) .or. present(nbit) .or. present(scale_offset) .or. present(nonblocking)) &
         call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': data in another file are of a dataset, raw, written at once')
      if (.not.failure%failed()) call external_data(self, path, mold, shape(x, kind=I8P), transfer(x, [0_I1P]), external, &
                                                    failure)
      call conclude(failure, error)
      return
   endif
   if (present(nbit) .or. present(scale_offset)) then ! in chunks through n-bit or scale-offset: declared, then written whole
      mold = 0
      if (present(attribute)) call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': n-bit and scale-offset are of datasets, '// &
                                               'not of attributes')
      if (present(nbit) .and. .not.failure%failed() .and. size(x) > 0) then
         if (any(as_bits(x, unsigned) < lowest(nbit, unsigned)) .or. any(as_bits(x, unsigned) > highest(nbit, unsigned))) &
            call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': values that do not fit in '//text_of(int(nbit, I8P))//' bits')
      endif
      if (.not.failure%failed()) call self%declare(path, mold, shape(x, kind=I8P), failure, compression=compression, &
                                                   unsigned=unsigned, nbit=nbit, scale_offset=scale_offset)
      if (.not.failure%failed()) d = self%dataset(path, failure)
      if (.not.failure%failed()) call self%write(d, x, failure)
      call conclude(failure, error)
      return
   endif
   origin = c_null_ptr
   if (is_in_place(nonblocking, copy) .and. is_contiguous(x) .and. size(x) > 0) origin = c_loc(x)
   if (is_contiguous(x)) then
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), x, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking, origin)
   else ! packed here, on the heap: packed by the compiler for the kernel, it may be a temporary on the stack (ifx)
      allocate(packed, source=x)
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), packed, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking, origin)
   endif
   call conclude(failure, error)
   endsubroutine WRITE_2D

   subroutine WRITE_3D(self, path, x, error, attribute, compression, unsigned, nonblocking, copy, nbit, scale_offset, external)
   !< Write a dataset, or an attribute, rank 3.
   class(hdf5_file),    intent(inout)         :: self      !< The file.
   character(*),        intent(in)            :: path      !< Path of the object.
   VARTYPE, target,  intent(in)              :: x(:,:,:) !< Its values.
   type(hdf5_error),    intent(out), optional :: error     !< The error.
   character(*),        intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   integer(I4P),        intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   logical,          intent(in),  optional :: unsigned  !< An integer written unsigned, its bits as they are (VTKHDF).
   logical,          intent(in),  optional :: nonblocking !< Start the write, and return: `wait`, `flush` or `close` completes it.
   logical,          intent(in),  optional :: copy      !< With `nonblocking`: x is copied, free to change at once (D18 A).
   integer(I4P),     intent(in),  optional :: nbit      !< Integers kept in as many bits (n-bit): in chunks; the values fit.
   integer(I4P),     intent(in),  optional :: scale_offset !< Scale-offset: reals rounded to as many decimal digits, integers
                                                        !< in as many bits (0, as their spread needs); in chunks.
   character(*),     intent(in),  optional :: external  !< Its data written raw into this other file (`H5Pset_external`).
   type(hdf5_dataset)                         :: d         !< The dataset, declared, if n-bit or scale-offset.
   VARTYPE                                    :: mold      !< Of its kind.
   type(hdf5_error)                           :: failure   !< The error, local var.
   type(c_ptr)                                :: origin    !< Where x is, if it is written in place.
   VARTYPE, allocatable                       :: packed(:,:,:) !< x packed, if it is not contiguous.

   call check_writing(self, failure, path, attribute)
   if (present(external)) then ! its data raw in another file
      mold = 0
      if (present(attribute) .or. present(compression) .or. present(nbit) .or. present(scale_offset) .or. present(nonblocking)) &
         call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': data in another file are of a dataset, raw, written at once')
      if (.not.failure%failed()) call external_data(self, path, mold, shape(x, kind=I8P), transfer(x, [0_I1P]), external, &
                                                    failure)
      call conclude(failure, error)
      return
   endif
   if (present(nbit) .or. present(scale_offset)) then ! in chunks through n-bit or scale-offset: declared, then written whole
      mold = 0
      if (present(attribute)) call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': n-bit and scale-offset are of datasets, '// &
                                               'not of attributes')
      if (present(nbit) .and. .not.failure%failed() .and. size(x) > 0) then
         if (any(as_bits(x, unsigned) < lowest(nbit, unsigned)) .or. any(as_bits(x, unsigned) > highest(nbit, unsigned))) &
            call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': values that do not fit in '//text_of(int(nbit, I8P))//' bits')
      endif
      if (.not.failure%failed()) call self%declare(path, mold, shape(x, kind=I8P), failure, compression=compression, &
                                                   unsigned=unsigned, nbit=nbit, scale_offset=scale_offset)
      if (.not.failure%failed()) d = self%dataset(path, failure)
      if (.not.failure%failed()) call self%write(d, x, failure)
      call conclude(failure, error)
      return
   endif
   origin = c_null_ptr
   if (is_in_place(nonblocking, copy) .and. is_contiguous(x) .and. size(x) > 0) origin = c_loc(x)
   if (is_contiguous(x)) then
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), x, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking, origin)
   else ! packed here, on the heap: packed by the compiler for the kernel, it may be a temporary on the stack (ifx)
      allocate(packed, source=x)
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), packed, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking, origin)
   endif
   call conclude(failure, error)
   endsubroutine WRITE_3D

   subroutine WRITE_4D(self, path, x, error, attribute, compression, unsigned, nonblocking, copy, nbit, scale_offset, external)
   !< Write a dataset, or an attribute, rank 4.
   class(hdf5_file),    intent(inout)         :: self      !< The file.
   character(*),        intent(in)            :: path      !< Path of the object.
   VARTYPE, target,  intent(in)              :: x(:,:,:,:) !< Its values.
   type(hdf5_error),    intent(out), optional :: error     !< The error.
   character(*),        intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   integer(I4P),        intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   logical,          intent(in),  optional :: unsigned  !< An integer written unsigned, its bits as they are (VTKHDF).
   logical,          intent(in),  optional :: nonblocking !< Start the write, and return: `wait`, `flush` or `close` completes it.
   logical,          intent(in),  optional :: copy      !< With `nonblocking`: x is copied, free to change at once (D18 A).
   integer(I4P),     intent(in),  optional :: nbit      !< Integers kept in as many bits (n-bit): in chunks; the values fit.
   integer(I4P),     intent(in),  optional :: scale_offset !< Scale-offset: reals rounded to as many decimal digits, integers
                                                        !< in as many bits (0, as their spread needs); in chunks.
   character(*),     intent(in),  optional :: external  !< Its data written raw into this other file (`H5Pset_external`).
   type(hdf5_dataset)                         :: d         !< The dataset, declared, if n-bit or scale-offset.
   VARTYPE                                    :: mold      !< Of its kind.
   type(hdf5_error)                           :: failure   !< The error, local var.
   type(c_ptr)                                :: origin    !< Where x is, if it is written in place.
   VARTYPE, allocatable                       :: packed(:,:,:,:) !< x packed, if it is not contiguous.

   call check_writing(self, failure, path, attribute)
   if (present(external)) then ! its data raw in another file
      mold = 0
      if (present(attribute) .or. present(compression) .or. present(nbit) .or. present(scale_offset) .or. present(nonblocking)) &
         call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': data in another file are of a dataset, raw, written at once')
      if (.not.failure%failed()) call external_data(self, path, mold, shape(x, kind=I8P), transfer(x, [0_I1P]), external, &
                                                    failure)
      call conclude(failure, error)
      return
   endif
   if (present(nbit) .or. present(scale_offset)) then ! in chunks through n-bit or scale-offset: declared, then written whole
      mold = 0
      if (present(attribute)) call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': n-bit and scale-offset are of datasets, '// &
                                               'not of attributes')
      if (present(nbit) .and. .not.failure%failed() .and. size(x) > 0) then
         if (any(as_bits(x, unsigned) < lowest(nbit, unsigned)) .or. any(as_bits(x, unsigned) > highest(nbit, unsigned))) &
            call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': values that do not fit in '//text_of(int(nbit, I8P))//' bits')
      endif
      if (.not.failure%failed()) call self%declare(path, mold, shape(x, kind=I8P), failure, compression=compression, &
                                                   unsigned=unsigned, nbit=nbit, scale_offset=scale_offset)
      if (.not.failure%failed()) d = self%dataset(path, failure)
      if (.not.failure%failed()) call self%write(d, x, failure)
      call conclude(failure, error)
      return
   endif
   origin = c_null_ptr
   if (is_in_place(nonblocking, copy) .and. is_contiguous(x) .and. size(x) > 0) origin = c_loc(x)
   if (is_contiguous(x)) then
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), x, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking, origin)
   else ! packed here, on the heap: packed by the compiler for the kernel, it may be a temporary on the stack (ifx)
      allocate(packed, source=x)
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), packed, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking, origin)
   endif
   call conclude(failure, error)
   endsubroutine WRITE_4D

   subroutine WRITE_5D(self, path, x, error, attribute, compression, unsigned, nonblocking, copy, nbit, scale_offset, external)
   !< Write a dataset, or an attribute, rank 5.
   class(hdf5_file),    intent(inout)         :: self      !< The file.
   character(*),        intent(in)            :: path      !< Path of the object.
   VARTYPE, target,  intent(in)              :: x(:,:,:,:,:) !< Its values.
   type(hdf5_error),    intent(out), optional :: error     !< The error.
   character(*),        intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   integer(I4P),        intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   logical,          intent(in),  optional :: unsigned  !< An integer written unsigned, its bits as they are (VTKHDF).
   logical,          intent(in),  optional :: nonblocking !< Start the write, and return: `wait`, `flush` or `close` completes it.
   logical,          intent(in),  optional :: copy      !< With `nonblocking`: x is copied, free to change at once (D18 A).
   integer(I4P),     intent(in),  optional :: nbit      !< Integers kept in as many bits (n-bit): in chunks; the values fit.
   integer(I4P),     intent(in),  optional :: scale_offset !< Scale-offset: reals rounded to as many decimal digits, integers
                                                        !< in as many bits (0, as their spread needs); in chunks.
   character(*),     intent(in),  optional :: external  !< Its data written raw into this other file (`H5Pset_external`).
   type(hdf5_dataset)                         :: d         !< The dataset, declared, if n-bit or scale-offset.
   VARTYPE                                    :: mold      !< Of its kind.
   type(hdf5_error)                           :: failure   !< The error, local var.
   type(c_ptr)                                :: origin    !< Where x is, if it is written in place.
   VARTYPE, allocatable                       :: packed(:,:,:,:,:) !< x packed, if it is not contiguous.

   call check_writing(self, failure, path, attribute)
   if (present(external)) then ! its data raw in another file
      mold = 0
      if (present(attribute) .or. present(compression) .or. present(nbit) .or. present(scale_offset) .or. present(nonblocking)) &
         call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': data in another file are of a dataset, raw, written at once')
      if (.not.failure%failed()) call external_data(self, path, mold, shape(x, kind=I8P), transfer(x, [0_I1P]), external, &
                                                    failure)
      call conclude(failure, error)
      return
   endif
   if (present(nbit) .or. present(scale_offset)) then ! in chunks through n-bit or scale-offset: declared, then written whole
      mold = 0
      if (present(attribute)) call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': n-bit and scale-offset are of datasets, '// &
                                               'not of attributes')
      if (present(nbit) .and. .not.failure%failed() .and. size(x) > 0) then
         if (any(as_bits(x, unsigned) < lowest(nbit, unsigned)) .or. any(as_bits(x, unsigned) > highest(nbit, unsigned))) &
            call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': values that do not fit in '//text_of(int(nbit, I8P))//' bits')
      endif
      if (.not.failure%failed()) call self%declare(path, mold, shape(x, kind=I8P), failure, compression=compression, &
                                                   unsigned=unsigned, nbit=nbit, scale_offset=scale_offset)
      if (.not.failure%failed()) d = self%dataset(path, failure)
      if (.not.failure%failed()) call self%write(d, x, failure)
      call conclude(failure, error)
      return
   endif
   origin = c_null_ptr
   if (is_in_place(nonblocking, copy) .and. is_contiguous(x) .and. size(x) > 0) origin = c_loc(x)
   if (is_contiguous(x)) then
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), x, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking, origin)
   else ! packed here, on the heap: packed by the compiler for the kernel, it may be a temporary on the stack (ifx)
      allocate(packed, source=x)
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), packed, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking, origin)
   endif
   call conclude(failure, error)
   endsubroutine WRITE_5D

   subroutine WRITE_6D(self, path, x, error, attribute, compression, unsigned, nonblocking, copy, nbit, scale_offset, external)
   !< Write a dataset, or an attribute, rank 6.
   class(hdf5_file),    intent(inout)         :: self      !< The file.
   character(*),        intent(in)            :: path      !< Path of the object.
   VARTYPE, target,  intent(in)              :: x(:,:,:,:,:,:) !< Its values.
   type(hdf5_error),    intent(out), optional :: error     !< The error.
   character(*),        intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   integer(I4P),        intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   logical,          intent(in),  optional :: unsigned  !< An integer written unsigned, its bits as they are (VTKHDF).
   logical,          intent(in),  optional :: nonblocking !< Start the write, and return: `wait`, `flush` or `close` completes it.
   logical,          intent(in),  optional :: copy      !< With `nonblocking`: x is copied, free to change at once (D18 A).
   integer(I4P),     intent(in),  optional :: nbit      !< Integers kept in as many bits (n-bit): in chunks; the values fit.
   integer(I4P),     intent(in),  optional :: scale_offset !< Scale-offset: reals rounded to as many decimal digits, integers
                                                        !< in as many bits (0, as their spread needs); in chunks.
   character(*),     intent(in),  optional :: external  !< Its data written raw into this other file (`H5Pset_external`).
   type(hdf5_dataset)                         :: d         !< The dataset, declared, if n-bit or scale-offset.
   VARTYPE                                    :: mold      !< Of its kind.
   type(hdf5_error)                           :: failure   !< The error, local var.
   type(c_ptr)                                :: origin    !< Where x is, if it is written in place.
   VARTYPE, allocatable                       :: packed(:,:,:,:,:,:) !< x packed, if it is not contiguous.

   call check_writing(self, failure, path, attribute)
   if (present(external)) then ! its data raw in another file
      mold = 0
      if (present(attribute) .or. present(compression) .or. present(nbit) .or. present(scale_offset) .or. present(nonblocking)) &
         call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': data in another file are of a dataset, raw, written at once')
      if (.not.failure%failed()) call external_data(self, path, mold, shape(x, kind=I8P), transfer(x, [0_I1P]), external, &
                                                    failure)
      call conclude(failure, error)
      return
   endif
   if (present(nbit) .or. present(scale_offset)) then ! in chunks through n-bit or scale-offset: declared, then written whole
      mold = 0
      if (present(attribute)) call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': n-bit and scale-offset are of datasets, '// &
                                               'not of attributes')
      if (present(nbit) .and. .not.failure%failed() .and. size(x) > 0) then
         if (any(as_bits(x, unsigned) < lowest(nbit, unsigned)) .or. any(as_bits(x, unsigned) > highest(nbit, unsigned))) &
            call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': values that do not fit in '//text_of(int(nbit, I8P))//' bits')
      endif
      if (.not.failure%failed()) call self%declare(path, mold, shape(x, kind=I8P), failure, compression=compression, &
                                                   unsigned=unsigned, nbit=nbit, scale_offset=scale_offset)
      if (.not.failure%failed()) d = self%dataset(path, failure)
      if (.not.failure%failed()) call self%write(d, x, failure)
      call conclude(failure, error)
      return
   endif
   origin = c_null_ptr
   if (is_in_place(nonblocking, copy) .and. is_contiguous(x) .and. size(x) > 0) origin = c_loc(x)
   if (is_contiguous(x)) then
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), x, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking, origin)
   else ! packed here, on the heap: packed by the compiler for the kernel, it may be a temporary on the stack (ifx)
      allocate(packed, source=x)
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), packed, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking, origin)
   endif
   call conclude(failure, error)
   endsubroutine WRITE_6D

   subroutine WRITE_7D(self, path, x, error, attribute, compression, unsigned, nonblocking, copy, nbit, scale_offset, external)
   !< Write a dataset, or an attribute, rank 7.
   class(hdf5_file),    intent(inout)         :: self      !< The file.
   character(*),        intent(in)            :: path      !< Path of the object.
   VARTYPE, target,  intent(in)              :: x(:,:,:,:,:,:,:) !< Its values.
   type(hdf5_error),    intent(out), optional :: error     !< The error.
   character(*),        intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   integer(I4P),        intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   logical,          intent(in),  optional :: unsigned  !< An integer written unsigned, its bits as they are (VTKHDF).
   logical,          intent(in),  optional :: nonblocking !< Start the write, and return: `wait`, `flush` or `close` completes it.
   logical,          intent(in),  optional :: copy      !< With `nonblocking`: x is copied, free to change at once (D18 A).
   integer(I4P),     intent(in),  optional :: nbit      !< Integers kept in as many bits (n-bit): in chunks; the values fit.
   integer(I4P),     intent(in),  optional :: scale_offset !< Scale-offset: reals rounded to as many decimal digits, integers
                                                        !< in as many bits (0, as their spread needs); in chunks.
   character(*),     intent(in),  optional :: external  !< Its data written raw into this other file (`H5Pset_external`).
   type(hdf5_dataset)                         :: d         !< The dataset, declared, if n-bit or scale-offset.
   VARTYPE                                    :: mold      !< Of its kind.
   type(hdf5_error)                           :: failure   !< The error, local var.
   type(c_ptr)                                :: origin    !< Where x is, if it is written in place.
   VARTYPE, allocatable                       :: packed(:,:,:,:,:,:,:) !< x packed, if it is not contiguous.

   call check_writing(self, failure, path, attribute)
   if (present(external)) then ! its data raw in another file
      mold = 0
      if (present(attribute) .or. present(compression) .or. present(nbit) .or. present(scale_offset) .or. present(nonblocking)) &
         call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': data in another file are of a dataset, raw, written at once')
      if (.not.failure%failed()) call external_data(self, path, mold, shape(x, kind=I8P), transfer(x, [0_I1P]), external, &
                                                    failure)
      call conclude(failure, error)
      return
   endif
   if (present(nbit) .or. present(scale_offset)) then ! in chunks through n-bit or scale-offset: declared, then written whole
      mold = 0
      if (present(attribute)) call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': n-bit and scale-offset are of datasets, '// &
                                               'not of attributes')
      if (present(nbit) .and. .not.failure%failed() .and. size(x) > 0) then
         if (any(as_bits(x, unsigned) < lowest(nbit, unsigned)) .or. any(as_bits(x, unsigned) > highest(nbit, unsigned))) &
            call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': values that do not fit in '//text_of(int(nbit, I8P))//' bits')
      endif
      if (.not.failure%failed()) call self%declare(path, mold, shape(x, kind=I8P), failure, compression=compression, &
                                                   unsigned=unsigned, nbit=nbit, scale_offset=scale_offset)
      if (.not.failure%failed()) d = self%dataset(path, failure)
      if (.not.failure%failed()) call self%write(d, x, failure)
      call conclude(failure, error)
      return
   endif
   origin = c_null_ptr
   if (is_in_place(nonblocking, copy) .and. is_contiguous(x) .and. size(x) > 0) origin = c_loc(x)
   if (is_contiguous(x)) then
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), x, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking, origin)
   else ! packed here, on the heap: packed by the compiler for the kernel, it may be a temporary on the stack (ifx)
      allocate(packed, source=x)
      call self%writer%WRITER_WRITE(path, shape_of(shape(x, kind=I8P)), packed, size(x, kind=I8P), failure, &
                                    attribute, compression, unsigned, nonblocking, origin)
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

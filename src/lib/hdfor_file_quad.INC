   ! HDFor, reals of 16 bytes (`R16P`, IEEE binary128), where the compiler has them and the library is built with -DPENF_R16P (as
   ! PENF is): read from the file's reals of 16 bytes as they are, from any other number widened (or converted with
   ! `convert`); written as IEEE binary128, little-endian. Whole datasets and attributes, not parts through a handle.
   subroutine read_R16P_0D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, into a real of 16 bytes, rank 0.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   real(R16P),       intent(inout)         :: x         !< Its value.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is another class (integers).
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R16P)                              :: one(1)    !< The value, as an array.

   call self%prepare(path, 'R16P', 0_I4P, source, failure, attribute, convert=convert)
   call quad_read(self%context, source, one, 1_I8P, failure)
   if (.not.failure%failed()) x = one(1)
   call conclude(failure, error)
   endsubroutine read_R16P_0D

   subroutine read_R16P_1D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, into reals of 16 bytes, rank 1.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   real(R16P),       intent(inout)         :: x(:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is another class (integers).
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R16P), allocatable                 :: y(:)      !< The values, in a row.

   call self%prepare(path, 'R16P', 1_I4P, source, failure, attribute, shape(x, kind=I8P), convert=convert)
   if (.not.failure%failed()) then
      allocate(y(source%shape%n))
      call quad_read(self%context, source, y, source%shape%n, failure)
      if (.not.failure%failed()) x = reshape(y, shape(x))
   endif
   call conclude(failure, error)
   endsubroutine read_R16P_1D

   subroutine read_allocatable_R16P_1D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, into reals of 16 bytes, rank 1, into an array that takes its shape.
   class(hdf5_file),        intent(inout)         :: self      !< The file.
   character(*),            intent(in)            :: path      !< Path of the object.
   real(R16P), allocatable, intent(inout)         :: x(:) !< Its values; untouched if there is an error.
   type(hdf5_error),        intent(out), optional :: error     !< The error.
   character(*),            intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                 intent(in),  optional :: convert   !< Read it also if it is another class (integers).
   type(data_source)                              :: source    !< The data.
   type(hdf5_error)                               :: failure   !< The error, local var.
   real(R16P), allocatable                        :: y(:)      !< The values, in a row.
   integer(I4P)                                   :: stat      !< Status of the allocation.

   call self%prepare(path, 'R16P', 1_I4P, source, failure, attribute, convert=convert)
   if (.not.failure%failed()) then
      allocate(y(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call quad_read(self%context, source, y, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(y, source%shape%dims(1:1))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_R16P_1D

   subroutine read_R16P_2D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, into reals of 16 bytes, rank 2.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   real(R16P),       intent(inout)         :: x(:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is another class (integers).
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R16P), allocatable                 :: y(:)      !< The values, in a row.

   call self%prepare(path, 'R16P', 2_I4P, source, failure, attribute, shape(x, kind=I8P), convert=convert)
   if (.not.failure%failed()) then
      allocate(y(source%shape%n))
      call quad_read(self%context, source, y, source%shape%n, failure)
      if (.not.failure%failed()) x = reshape(y, shape(x))
   endif
   call conclude(failure, error)
   endsubroutine read_R16P_2D

   subroutine read_allocatable_R16P_2D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, into reals of 16 bytes, rank 2, into an array that takes its shape.
   class(hdf5_file),        intent(inout)         :: self      !< The file.
   character(*),            intent(in)            :: path      !< Path of the object.
   real(R16P), allocatable, intent(inout)         :: x(:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),        intent(out), optional :: error     !< The error.
   character(*),            intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                 intent(in),  optional :: convert   !< Read it also if it is another class (integers).
   type(data_source)                              :: source    !< The data.
   type(hdf5_error)                               :: failure   !< The error, local var.
   real(R16P), allocatable                        :: y(:)      !< The values, in a row.
   integer(I4P)                                   :: stat      !< Status of the allocation.

   call self%prepare(path, 'R16P', 2_I4P, source, failure, attribute, convert=convert)
   if (.not.failure%failed()) then
      allocate(y(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call quad_read(self%context, source, y, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(y, source%shape%dims(1:2))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_R16P_2D

   subroutine read_R16P_3D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, into reals of 16 bytes, rank 3.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   real(R16P),       intent(inout)         :: x(:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is another class (integers).
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R16P), allocatable                 :: y(:)      !< The values, in a row.

   call self%prepare(path, 'R16P', 3_I4P, source, failure, attribute, shape(x, kind=I8P), convert=convert)
   if (.not.failure%failed()) then
      allocate(y(source%shape%n))
      call quad_read(self%context, source, y, source%shape%n, failure)
      if (.not.failure%failed()) x = reshape(y, shape(x))
   endif
   call conclude(failure, error)
   endsubroutine read_R16P_3D

   subroutine read_allocatable_R16P_3D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, into reals of 16 bytes, rank 3, into an array that takes its shape.
   class(hdf5_file),        intent(inout)         :: self      !< The file.
   character(*),            intent(in)            :: path      !< Path of the object.
   real(R16P), allocatable, intent(inout)         :: x(:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),        intent(out), optional :: error     !< The error.
   character(*),            intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                 intent(in),  optional :: convert   !< Read it also if it is another class (integers).
   type(data_source)                              :: source    !< The data.
   type(hdf5_error)                               :: failure   !< The error, local var.
   real(R16P), allocatable                        :: y(:)      !< The values, in a row.
   integer(I4P)                                   :: stat      !< Status of the allocation.

   call self%prepare(path, 'R16P', 3_I4P, source, failure, attribute, convert=convert)
   if (.not.failure%failed()) then
      allocate(y(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call quad_read(self%context, source, y, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(y, source%shape%dims(1:3))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_R16P_3D

   subroutine read_R16P_4D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, into reals of 16 bytes, rank 4.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   real(R16P),       intent(inout)         :: x(:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is another class (integers).
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R16P), allocatable                 :: y(:)      !< The values, in a row.

   call self%prepare(path, 'R16P', 4_I4P, source, failure, attribute, shape(x, kind=I8P), convert=convert)
   if (.not.failure%failed()) then
      allocate(y(source%shape%n))
      call quad_read(self%context, source, y, source%shape%n, failure)
      if (.not.failure%failed()) x = reshape(y, shape(x))
   endif
   call conclude(failure, error)
   endsubroutine read_R16P_4D

   subroutine read_allocatable_R16P_4D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, into reals of 16 bytes, rank 4, into an array that takes its shape.
   class(hdf5_file),        intent(inout)         :: self      !< The file.
   character(*),            intent(in)            :: path      !< Path of the object.
   real(R16P), allocatable, intent(inout)         :: x(:,:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),        intent(out), optional :: error     !< The error.
   character(*),            intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                 intent(in),  optional :: convert   !< Read it also if it is another class (integers).
   type(data_source)                              :: source    !< The data.
   type(hdf5_error)                               :: failure   !< The error, local var.
   real(R16P), allocatable                        :: y(:)      !< The values, in a row.
   integer(I4P)                                   :: stat      !< Status of the allocation.

   call self%prepare(path, 'R16P', 4_I4P, source, failure, attribute, convert=convert)
   if (.not.failure%failed()) then
      allocate(y(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call quad_read(self%context, source, y, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(y, source%shape%dims(1:4))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_R16P_4D

   subroutine read_R16P_5D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, into reals of 16 bytes, rank 5.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   real(R16P),       intent(inout)         :: x(:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is another class (integers).
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R16P), allocatable                 :: y(:)      !< The values, in a row.

   call self%prepare(path, 'R16P', 5_I4P, source, failure, attribute, shape(x, kind=I8P), convert=convert)
   if (.not.failure%failed()) then
      allocate(y(source%shape%n))
      call quad_read(self%context, source, y, source%shape%n, failure)
      if (.not.failure%failed()) x = reshape(y, shape(x))
   endif
   call conclude(failure, error)
   endsubroutine read_R16P_5D

   subroutine read_allocatable_R16P_5D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, into reals of 16 bytes, rank 5, into an array that takes its shape.
   class(hdf5_file),        intent(inout)         :: self      !< The file.
   character(*),            intent(in)            :: path      !< Path of the object.
   real(R16P), allocatable, intent(inout)         :: x(:,:,:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),        intent(out), optional :: error     !< The error.
   character(*),            intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                 intent(in),  optional :: convert   !< Read it also if it is another class (integers).
   type(data_source)                              :: source    !< The data.
   type(hdf5_error)                               :: failure   !< The error, local var.
   real(R16P), allocatable                        :: y(:)      !< The values, in a row.
   integer(I4P)                                   :: stat      !< Status of the allocation.

   call self%prepare(path, 'R16P', 5_I4P, source, failure, attribute, convert=convert)
   if (.not.failure%failed()) then
      allocate(y(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call quad_read(self%context, source, y, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(y, source%shape%dims(1:5))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_R16P_5D

   subroutine read_R16P_6D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, into reals of 16 bytes, rank 6.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   real(R16P),       intent(inout)         :: x(:,:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is another class (integers).
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R16P), allocatable                 :: y(:)      !< The values, in a row.

   call self%prepare(path, 'R16P', 6_I4P, source, failure, attribute, shape(x, kind=I8P), convert=convert)
   if (.not.failure%failed()) then
      allocate(y(source%shape%n))
      call quad_read(self%context, source, y, source%shape%n, failure)
      if (.not.failure%failed()) x = reshape(y, shape(x))
   endif
   call conclude(failure, error)
   endsubroutine read_R16P_6D

   subroutine read_allocatable_R16P_6D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, into reals of 16 bytes, rank 6, into an array that takes its shape.
   class(hdf5_file),        intent(inout)         :: self      !< The file.
   character(*),            intent(in)            :: path      !< Path of the object.
   real(R16P), allocatable, intent(inout)         :: x(:,:,:,:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),        intent(out), optional :: error     !< The error.
   character(*),            intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                 intent(in),  optional :: convert   !< Read it also if it is another class (integers).
   type(data_source)                              :: source    !< The data.
   type(hdf5_error)                               :: failure   !< The error, local var.
   real(R16P), allocatable                        :: y(:)      !< The values, in a row.
   integer(I4P)                                   :: stat      !< Status of the allocation.

   call self%prepare(path, 'R16P', 6_I4P, source, failure, attribute, convert=convert)
   if (.not.failure%failed()) then
      allocate(y(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call quad_read(self%context, source, y, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(y, source%shape%dims(1:6))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_R16P_6D

   subroutine read_R16P_7D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, into reals of 16 bytes, rank 7.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   real(R16P),       intent(inout)         :: x(:,:,:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is another class (integers).
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R16P), allocatable                 :: y(:)      !< The values, in a row.

   call self%prepare(path, 'R16P', 7_I4P, source, failure, attribute, shape(x, kind=I8P), convert=convert)
   if (.not.failure%failed()) then
      allocate(y(source%shape%n))
      call quad_read(self%context, source, y, source%shape%n, failure)
      if (.not.failure%failed()) x = reshape(y, shape(x))
   endif
   call conclude(failure, error)
   endsubroutine read_R16P_7D

   subroutine read_allocatable_R16P_7D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, into reals of 16 bytes, rank 7, into an array that takes its shape.
   class(hdf5_file),        intent(inout)         :: self      !< The file.
   character(*),            intent(in)            :: path      !< Path of the object.
   real(R16P), allocatable, intent(inout)         :: x(:,:,:,:,:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),        intent(out), optional :: error     !< The error.
   character(*),            intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                 intent(in),  optional :: convert   !< Read it also if it is another class (integers).
   type(data_source)                              :: source    !< The data.
   type(hdf5_error)                               :: failure   !< The error, local var.
   real(R16P), allocatable                        :: y(:)      !< The values, in a row.
   integer(I4P)                                   :: stat      !< Status of the allocation.

   call self%prepare(path, 'R16P', 7_I4P, source, failure, attribute, convert=convert)
   if (.not.failure%failed()) then
      allocate(y(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call quad_read(self%context, source, y, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(y, source%shape%dims(1:7))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_R16P_7D

   subroutine write_R16P_0D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of reals of 16 bytes, rank 0: IEEE binary128.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   real(R16P),       intent(in)            :: x !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, quad_element(), shape_of([integer(I8P) ::]), &
                                                              quad_bytes([x]), failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_R16P_0D

   subroutine write_R16P_1D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of reals of 16 bytes, rank 1: IEEE binary128.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   real(R16P),       intent(in)            :: x(:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, quad_element(), shape_of(shape(x, kind=I8P)), &
                                                              quad_bytes(reshape(x, [size(x)])), failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_R16P_1D

   subroutine write_R16P_2D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of reals of 16 bytes, rank 2: IEEE binary128.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   real(R16P),       intent(in)            :: x(:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, quad_element(), shape_of(shape(x, kind=I8P)), &
                                                              quad_bytes(reshape(x, [size(x)])), failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_R16P_2D

   subroutine write_R16P_3D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of reals of 16 bytes, rank 3: IEEE binary128.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   real(R16P),       intent(in)            :: x(:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, quad_element(), shape_of(shape(x, kind=I8P)), &
                                                              quad_bytes(reshape(x, [size(x)])), failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_R16P_3D

   subroutine write_R16P_4D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of reals of 16 bytes, rank 4: IEEE binary128.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   real(R16P),       intent(in)            :: x(:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, quad_element(), shape_of(shape(x, kind=I8P)), &
                                                              quad_bytes(reshape(x, [size(x)])), failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_R16P_4D

   subroutine write_R16P_5D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of reals of 16 bytes, rank 5: IEEE binary128.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   real(R16P),       intent(in)            :: x(:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, quad_element(), shape_of(shape(x, kind=I8P)), &
                                                              quad_bytes(reshape(x, [size(x)])), failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_R16P_5D

   subroutine write_R16P_6D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of reals of 16 bytes, rank 6: IEEE binary128.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   real(R16P),       intent(in)            :: x(:,:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, quad_element(), shape_of(shape(x, kind=I8P)), &
                                                              quad_bytes(reshape(x, [size(x)])), failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_R16P_6D

   subroutine write_R16P_7D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of reals of 16 bytes, rank 7: IEEE binary128.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   real(R16P),       intent(in)            :: x(:,:,:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, quad_element(), shape_of(shape(x, kind=I8P)), &
                                                              quad_bytes(reshape(x, [size(x)])), failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_R16P_7D

   subroutine quad_read(context, source, x, n, error)
   !< Read the data of a source into reals of 16 bytes: those of the file as they are; any other number widened.
   type(hdf5_context), intent(inout) :: context  !< The file.
   type(data_source),  intent(in)    :: source   !< The data.
   integer(I8P),       intent(in)    :: n        !< Elements.
   real(R16P),         intent(out)   :: x(n)     !< The values.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   integer(I1P), allocatable         :: bytes(:) !< The data, as they are.
   integer(I1P)                      :: b(16)    !< The bytes of one value, in the order of the host.
   integer(I8P), allocatable         :: i8(:)    !< The values, as integers.
   real(R8P), allocatable            :: r8(:)    !< The values, as reals of 8 bytes.
   integer(I8P)                      :: i        !< Counter.

   if (error%failed() .or. n == 0_I8P) return
   select case(trim(source%element%name))
   case('R16P')
      call source_bytes(context, source, bytes, error)
      if (error%failed()) return
      do i = 1_I8P, n
         b = bytes((i-1)*16+1:i*16)
         if (source%element%is_big .eqv. is_host_little()) b = b(16:1:-1)
         x(i) = transfer(b, x(i))
      enddo
   case('I1P', 'I2P', 'I4P', 'I8P', 'U1P', 'U2P', 'U4P', 'U8P')
      allocate(i8(n))
      call converted_values_I8P(context, source, i8, n, error)
      if (.not.error%failed()) x = real(i8, R16P)
   case default
      allocate(r8(n))
      call converted_values_R8P(context, source, r8, n, error)
      if (.not.error%failed()) x = real(r8, R16P)
   endselect
   endsubroutine quad_read

   pure function quad_bytes(x) result(bytes)
   !< Return the bytes of reals of 16 bytes, little-endian.
   real(R16P),   intent(in) :: x(:)                !< The values.
   integer(I1P)             :: bytes(16 * size(x)) !< Their bytes.
   integer(I1P)             :: b(16)               !< The bytes of one value.
   integer(I8P)             :: i                   !< Counter.

   do i = 1_I8P, size(x, kind=I8P)
      b = transfer(x(i), b)
      if (.not.is_host_little()) b = b(16:1:-1)
      bytes((i-1)*16+1:i*16) = b
   enddo
   endfunction quad_bytes

   pure function quad_element() result(element)
   !< Return what an element of reals of 16 bytes is: IEEE binary128.
   type(element_type) :: element !< What an element is.

   element%name = 'R16P'
   element%n = 16_I8P
   element%is_known = .true.
   endfunction quad_element

   ! HDFor, logicals: read from integers (h5py's booleans are an enumeration of 1-byte integers), any value but 0 true;
   ! written as h5py writes `bool`, an enumeration of 1-byte integers, FALSE 0 and TRUE 1.
   subroutine read_logical_0D(self, path, x, error, attribute)
   !< Read a dataset, or an attribute, of integers or booleans into a logical, rank 0.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   logical,          intent(inout)         :: x         !< Its value.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   integer(I8P)                            :: v(1)      !< The integer.

   call self%prepare(path, 'I8P', 0_I4P, source, failure, attribute)
   call converted_values_I8P(self%context, source, v, 1_I8P, failure)
   if (.not.failure%failed()) x = v(1) /= 0_I8P
   call conclude(failure, error)
   endsubroutine read_logical_0D

   subroutine read_logical_1D(self, path, x, error, attribute)
   !< Read a dataset, or an attribute, of integers or booleans into logicals, rank 1.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   logical,          intent(inout)         :: x(:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   integer(I8P), allocatable               :: v(:)      !< The integers.

   call self%prepare(path, 'I8P', 1_I4P, source, failure, attribute, shape(x, kind=I8P))
   if (.not.failure%failed()) then
      allocate(v(source%shape%n))
      call converted_values_I8P(self%context, source, v, source%shape%n, failure)
      if (.not.failure%failed()) x = reshape(v /= 0_I8P, shape(x))
   endif
   call conclude(failure, error)
   endsubroutine read_logical_1D

   subroutine read_allocatable_logical_1D(self, path, x, error, attribute)
   !< Read a dataset, or an attribute, of integers or booleans into logicals, rank 1, into an array that takes its shape.
   class(hdf5_file),     intent(inout)         :: self      !< The file.
   character(*),         intent(in)            :: path      !< Path of the object.
   logical, allocatable, intent(inout)         :: x(:) !< Its values; untouched if there is an error.
   type(hdf5_error),     intent(out), optional :: error     !< The error.
   character(*),         intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   type(data_source)                           :: source    !< The data.
   type(hdf5_error)                            :: failure   !< The error, local var.
   integer(I8P), allocatable                   :: v(:)      !< The integers.
   integer(I4P)                                :: stat      !< Status of the allocation.

   call self%prepare(path, 'I8P', 1_I4P, source, failure, attribute)
   if (.not.failure%failed()) then
      allocate(v(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call converted_values_I8P(self%context, source, v, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(v /= 0_I8P, source%shape%dims(1:1))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_logical_1D

   subroutine read_logical_2D(self, path, x, error, attribute)
   !< Read a dataset, or an attribute, of integers or booleans into logicals, rank 2.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   logical,          intent(inout)         :: x(:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   integer(I8P), allocatable               :: v(:)      !< The integers.

   call self%prepare(path, 'I8P', 2_I4P, source, failure, attribute, shape(x, kind=I8P))
   if (.not.failure%failed()) then
      allocate(v(source%shape%n))
      call converted_values_I8P(self%context, source, v, source%shape%n, failure)
      if (.not.failure%failed()) x = reshape(v /= 0_I8P, shape(x))
   endif
   call conclude(failure, error)
   endsubroutine read_logical_2D

   subroutine read_allocatable_logical_2D(self, path, x, error, attribute)
   !< Read a dataset, or an attribute, of integers or booleans into logicals, rank 2, into an array that takes its shape.
   class(hdf5_file),     intent(inout)         :: self      !< The file.
   character(*),         intent(in)            :: path      !< Path of the object.
   logical, allocatable, intent(inout)         :: x(:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),     intent(out), optional :: error     !< The error.
   character(*),         intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   type(data_source)                           :: source    !< The data.
   type(hdf5_error)                            :: failure   !< The error, local var.
   integer(I8P), allocatable                   :: v(:)      !< The integers.
   integer(I4P)                                :: stat      !< Status of the allocation.

   call self%prepare(path, 'I8P', 2_I4P, source, failure, attribute)
   if (.not.failure%failed()) then
      allocate(v(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call converted_values_I8P(self%context, source, v, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(v /= 0_I8P, source%shape%dims(1:2))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_logical_2D

   subroutine read_logical_3D(self, path, x, error, attribute)
   !< Read a dataset, or an attribute, of integers or booleans into logicals, rank 3.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   logical,          intent(inout)         :: x(:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   integer(I8P), allocatable               :: v(:)      !< The integers.

   call self%prepare(path, 'I8P', 3_I4P, source, failure, attribute, shape(x, kind=I8P))
   if (.not.failure%failed()) then
      allocate(v(source%shape%n))
      call converted_values_I8P(self%context, source, v, source%shape%n, failure)
      if (.not.failure%failed()) x = reshape(v /= 0_I8P, shape(x))
   endif
   call conclude(failure, error)
   endsubroutine read_logical_3D

   subroutine read_allocatable_logical_3D(self, path, x, error, attribute)
   !< Read a dataset, or an attribute, of integers or booleans into logicals, rank 3, into an array that takes its shape.
   class(hdf5_file),     intent(inout)         :: self      !< The file.
   character(*),         intent(in)            :: path      !< Path of the object.
   logical, allocatable, intent(inout)         :: x(:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),     intent(out), optional :: error     !< The error.
   character(*),         intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   type(data_source)                           :: source    !< The data.
   type(hdf5_error)                            :: failure   !< The error, local var.
   integer(I8P), allocatable                   :: v(:)      !< The integers.
   integer(I4P)                                :: stat      !< Status of the allocation.

   call self%prepare(path, 'I8P', 3_I4P, source, failure, attribute)
   if (.not.failure%failed()) then
      allocate(v(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call converted_values_I8P(self%context, source, v, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(v /= 0_I8P, source%shape%dims(1:3))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_logical_3D

   subroutine read_logical_4D(self, path, x, error, attribute)
   !< Read a dataset, or an attribute, of integers or booleans into logicals, rank 4.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   logical,          intent(inout)         :: x(:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   integer(I8P), allocatable               :: v(:)      !< The integers.

   call self%prepare(path, 'I8P', 4_I4P, source, failure, attribute, shape(x, kind=I8P))
   if (.not.failure%failed()) then
      allocate(v(source%shape%n))
      call converted_values_I8P(self%context, source, v, source%shape%n, failure)
      if (.not.failure%failed()) x = reshape(v /= 0_I8P, shape(x))
   endif
   call conclude(failure, error)
   endsubroutine read_logical_4D

   subroutine read_allocatable_logical_4D(self, path, x, error, attribute)
   !< Read a dataset, or an attribute, of integers or booleans into logicals, rank 4, into an array that takes its shape.
   class(hdf5_file),     intent(inout)         :: self      !< The file.
   character(*),         intent(in)            :: path      !< Path of the object.
   logical, allocatable, intent(inout)         :: x(:,:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),     intent(out), optional :: error     !< The error.
   character(*),         intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   type(data_source)                           :: source    !< The data.
   type(hdf5_error)                            :: failure   !< The error, local var.
   integer(I8P), allocatable                   :: v(:)      !< The integers.
   integer(I4P)                                :: stat      !< Status of the allocation.

   call self%prepare(path, 'I8P', 4_I4P, source, failure, attribute)
   if (.not.failure%failed()) then
      allocate(v(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call converted_values_I8P(self%context, source, v, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(v /= 0_I8P, source%shape%dims(1:4))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_logical_4D

   subroutine read_logical_5D(self, path, x, error, attribute)
   !< Read a dataset, or an attribute, of integers or booleans into logicals, rank 5.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   logical,          intent(inout)         :: x(:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   integer(I8P), allocatable               :: v(:)      !< The integers.

   call self%prepare(path, 'I8P', 5_I4P, source, failure, attribute, shape(x, kind=I8P))
   if (.not.failure%failed()) then
      allocate(v(source%shape%n))
      call converted_values_I8P(self%context, source, v, source%shape%n, failure)
      if (.not.failure%failed()) x = reshape(v /= 0_I8P, shape(x))
   endif
   call conclude(failure, error)
   endsubroutine read_logical_5D

   subroutine read_allocatable_logical_5D(self, path, x, error, attribute)
   !< Read a dataset, or an attribute, of integers or booleans into logicals, rank 5, into an array that takes its shape.
   class(hdf5_file),     intent(inout)         :: self      !< The file.
   character(*),         intent(in)            :: path      !< Path of the object.
   logical, allocatable, intent(inout)         :: x(:,:,:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),     intent(out), optional :: error     !< The error.
   character(*),         intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   type(data_source)                           :: source    !< The data.
   type(hdf5_error)                            :: failure   !< The error, local var.
   integer(I8P), allocatable                   :: v(:)      !< The integers.
   integer(I4P)                                :: stat      !< Status of the allocation.

   call self%prepare(path, 'I8P', 5_I4P, source, failure, attribute)
   if (.not.failure%failed()) then
      allocate(v(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call converted_values_I8P(self%context, source, v, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(v /= 0_I8P, source%shape%dims(1:5))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_logical_5D

   subroutine read_logical_6D(self, path, x, error, attribute)
   !< Read a dataset, or an attribute, of integers or booleans into logicals, rank 6.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   logical,          intent(inout)         :: x(:,:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   integer(I8P), allocatable               :: v(:)      !< The integers.

   call self%prepare(path, 'I8P', 6_I4P, source, failure, attribute, shape(x, kind=I8P))
   if (.not.failure%failed()) then
      allocate(v(source%shape%n))
      call converted_values_I8P(self%context, source, v, source%shape%n, failure)
      if (.not.failure%failed()) x = reshape(v /= 0_I8P, shape(x))
   endif
   call conclude(failure, error)
   endsubroutine read_logical_6D

   subroutine read_allocatable_logical_6D(self, path, x, error, attribute)
   !< Read a dataset, or an attribute, of integers or booleans into logicals, rank 6, into an array that takes its shape.
   class(hdf5_file),     intent(inout)         :: self      !< The file.
   character(*),         intent(in)            :: path      !< Path of the object.
   logical, allocatable, intent(inout)         :: x(:,:,:,:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),     intent(out), optional :: error     !< The error.
   character(*),         intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   type(data_source)                           :: source    !< The data.
   type(hdf5_error)                            :: failure   !< The error, local var.
   integer(I8P), allocatable                   :: v(:)      !< The integers.
   integer(I4P)                                :: stat      !< Status of the allocation.

   call self%prepare(path, 'I8P', 6_I4P, source, failure, attribute)
   if (.not.failure%failed()) then
      allocate(v(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call converted_values_I8P(self%context, source, v, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(v /= 0_I8P, source%shape%dims(1:6))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_logical_6D

   subroutine read_logical_7D(self, path, x, error, attribute)
   !< Read a dataset, or an attribute, of integers or booleans into logicals, rank 7.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   logical,          intent(inout)         :: x(:,:,:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   integer(I8P), allocatable               :: v(:)      !< The integers.

   call self%prepare(path, 'I8P', 7_I4P, source, failure, attribute, shape(x, kind=I8P))
   if (.not.failure%failed()) then
      allocate(v(source%shape%n))
      call converted_values_I8P(self%context, source, v, source%shape%n, failure)
      if (.not.failure%failed()) x = reshape(v /= 0_I8P, shape(x))
   endif
   call conclude(failure, error)
   endsubroutine read_logical_7D

   subroutine read_allocatable_logical_7D(self, path, x, error, attribute)
   !< Read a dataset, or an attribute, of integers or booleans into logicals, rank 7, into an array that takes its shape.
   class(hdf5_file),     intent(inout)         :: self      !< The file.
   character(*),         intent(in)            :: path      !< Path of the object.
   logical, allocatable, intent(inout)         :: x(:,:,:,:,:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),     intent(out), optional :: error     !< The error.
   character(*),         intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   type(data_source)                           :: source    !< The data.
   type(hdf5_error)                            :: failure   !< The error, local var.
   integer(I8P), allocatable                   :: v(:)      !< The integers.
   integer(I4P)                                :: stat      !< Status of the allocation.

   call self%prepare(path, 'I8P', 7_I4P, source, failure, attribute)
   if (.not.failure%failed()) then
      allocate(v(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call converted_values_I8P(self%context, source, v, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(v /= 0_I8P, source%shape%dims(1:7))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_logical_7D

   subroutine write_logical_0D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of logicals, rank 0: h5py's booleans.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   logical,          intent(in)            :: x !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, boolean_element(), shape_of([integer(I8P) ::]), &
                                                              merge(1_I1P, 0_I1P, [x]), failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_logical_0D

   subroutine write_logical_1D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of logicals, rank 1: h5py's booleans.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   logical,          intent(in)            :: x(:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, boolean_element(), shape_of(shape(x, kind=I8P)), &
                                                              merge(1_I1P, 0_I1P, reshape(x, [size(x)])), failure, &
                                                              attribute, compression)
   call conclude(failure, error)
   endsubroutine write_logical_1D

   subroutine write_logical_2D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of logicals, rank 2: h5py's booleans.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   logical,          intent(in)            :: x(:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, boolean_element(), shape_of(shape(x, kind=I8P)), &
                                                              merge(1_I1P, 0_I1P, reshape(x, [size(x)])), failure, &
                                                              attribute, compression)
   call conclude(failure, error)
   endsubroutine write_logical_2D

   subroutine write_logical_3D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of logicals, rank 3: h5py's booleans.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   logical,          intent(in)            :: x(:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, boolean_element(), shape_of(shape(x, kind=I8P)), &
                                                              merge(1_I1P, 0_I1P, reshape(x, [size(x)])), failure, &
                                                              attribute, compression)
   call conclude(failure, error)
   endsubroutine write_logical_3D

   subroutine write_logical_4D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of logicals, rank 4: h5py's booleans.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   logical,          intent(in)            :: x(:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, boolean_element(), shape_of(shape(x, kind=I8P)), &
                                                              merge(1_I1P, 0_I1P, reshape(x, [size(x)])), failure, &
                                                              attribute, compression)
   call conclude(failure, error)
   endsubroutine write_logical_4D

   subroutine write_logical_5D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of logicals, rank 5: h5py's booleans.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   logical,          intent(in)            :: x(:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, boolean_element(), shape_of(shape(x, kind=I8P)), &
                                                              merge(1_I1P, 0_I1P, reshape(x, [size(x)])), failure, &
                                                              attribute, compression)
   call conclude(failure, error)
   endsubroutine write_logical_5D

   subroutine write_logical_6D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of logicals, rank 6: h5py's booleans.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   logical,          intent(in)            :: x(:,:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, boolean_element(), shape_of(shape(x, kind=I8P)), &
                                                              merge(1_I1P, 0_I1P, reshape(x, [size(x)])), failure, &
                                                              attribute, compression)
   call conclude(failure, error)
   endsubroutine write_logical_6D

   subroutine write_logical_7D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of logicals, rank 7: h5py's booleans.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   logical,          intent(in)            :: x(:,:,:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, boolean_element(), shape_of(shape(x, kind=I8P)), &
                                                              merge(1_I1P, 0_I1P, reshape(x, [size(x)])), failure, &
                                                              attribute, compression)
   call conclude(failure, error)
   endsubroutine write_logical_7D


   ! HDFor, the reads of a file, for one kind (VARTYPE, KIND_NAME, SOURCE_VALUES) and each rank
   !
   ! The arrays are not declared contiguous: nvfortran 26.9 does not pack a section that a caller hands on to a contiguous
   ! argument (src/tests/hdfor_test_sections.F90). It does for the explicit-shape arguments of the kernels called below.
   subroutine READ_0D(self, path, x, error, attribute, convert, member)
   !< Read a dataset, or an attribute, rank 0.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   VARTYPE,          intent(inout)         :: x         !< Its value.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is narrower, or another class (reals, integers).
   character(*),     intent(in),  optional :: member    !< Path of a member, in a compound (`a/b` in a compound in it).
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   VARTYPE                                 :: one(1)    !< The value, as an array.

   call self%prepare(path, KIND_NAME, 0_I4P, source, failure, attribute, convert=convert, member=member)
   call CONVERTED_VALUES(self%context, source, one, 1_I8P, failure)
   if (.not.failure%failed()) x = one(1)
   call conclude(failure, error)
   endsubroutine READ_0D

   subroutine READ_1D(self, path, x, error, attribute, convert, member)
   !< Read a dataset, or an attribute, rank 1.
   class(hdf5_file),    intent(inout)         :: self      !< The file.
   character(*),        intent(in)            :: path      !< Path of the object.
   VARTYPE,          intent(inout)           :: x(:) !< Its values.
   type(hdf5_error),    intent(out), optional :: error     !< The error.
   character(*),        intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is narrower, or another class (reals, integers).
   character(*),     intent(in),  optional :: member    !< Path of a member, in a compound (`a/b` in a compound in it).
   type(data_source)                          :: source    !< The data.
   type(hdf5_error)                           :: failure   !< The error, local var.

   call self%prepare(path, KIND_NAME, 1_I4P, source, failure, attribute, shape(x, kind=I8P), convert=convert, member=member)
   call CONVERTED_VALUES(self%context, source, x, size(x, kind=I8P), failure)
   call conclude(failure, error)
   endsubroutine READ_1D

   subroutine READ_2D(self, path, x, error, attribute, convert, member)
   !< Read a dataset, or an attribute, rank 2.
   class(hdf5_file),    intent(inout)         :: self      !< The file.
   character(*),        intent(in)            :: path      !< Path of the object.
   VARTYPE,          intent(inout)           :: x(:,:) !< Its values.
   type(hdf5_error),    intent(out), optional :: error     !< The error.
   character(*),        intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is narrower, or another class (reals, integers).
   character(*),     intent(in),  optional :: member    !< Path of a member, in a compound (`a/b` in a compound in it).
   type(data_source)                          :: source    !< The data.
   type(hdf5_error)                           :: failure   !< The error, local var.

   call self%prepare(path, KIND_NAME, 2_I4P, source, failure, attribute, shape(x, kind=I8P), convert=convert, member=member)
   call CONVERTED_VALUES(self%context, source, x, size(x, kind=I8P), failure)
   call conclude(failure, error)
   endsubroutine READ_2D

   subroutine READ_3D(self, path, x, error, attribute, convert, member)
   !< Read a dataset, or an attribute, rank 3.
   class(hdf5_file),    intent(inout)         :: self      !< The file.
   character(*),        intent(in)            :: path      !< Path of the object.
   VARTYPE,          intent(inout)           :: x(:,:,:) !< Its values.
   type(hdf5_error),    intent(out), optional :: error     !< The error.
   character(*),        intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is narrower, or another class (reals, integers).
   character(*),     intent(in),  optional :: member    !< Path of a member, in a compound (`a/b` in a compound in it).
   type(data_source)                          :: source    !< The data.
   type(hdf5_error)                           :: failure   !< The error, local var.

   call self%prepare(path, KIND_NAME, 3_I4P, source, failure, attribute, shape(x, kind=I8P), convert=convert, member=member)
   call CONVERTED_VALUES(self%context, source, x, size(x, kind=I8P), failure)
   call conclude(failure, error)
   endsubroutine READ_3D

   subroutine READ_4D(self, path, x, error, attribute, convert, member)
   !< Read a dataset, or an attribute, rank 4.
   class(hdf5_file),    intent(inout)         :: self      !< The file.
   character(*),        intent(in)            :: path      !< Path of the object.
   VARTYPE,          intent(inout)           :: x(:,:,:,:) !< Its values.
   type(hdf5_error),    intent(out), optional :: error     !< The error.
   character(*),        intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is narrower, or another class (reals, integers).
   character(*),     intent(in),  optional :: member    !< Path of a member, in a compound (`a/b` in a compound in it).
   type(data_source)                          :: source    !< The data.
   type(hdf5_error)                           :: failure   !< The error, local var.

   call self%prepare(path, KIND_NAME, 4_I4P, source, failure, attribute, shape(x, kind=I8P), convert=convert, member=member)
   call CONVERTED_VALUES(self%context, source, x, size(x, kind=I8P), failure)
   call conclude(failure, error)
   endsubroutine READ_4D

   subroutine READ_5D(self, path, x, error, attribute, convert, member)
   !< Read a dataset, or an attribute, rank 5.
   class(hdf5_file),    intent(inout)         :: self      !< The file.
   character(*),        intent(in)            :: path      !< Path of the object.
   VARTYPE,          intent(inout)           :: x(:,:,:,:,:) !< Its values.
   type(hdf5_error),    intent(out), optional :: error     !< The error.
   character(*),        intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is narrower, or another class (reals, integers).
   character(*),     intent(in),  optional :: member    !< Path of a member, in a compound (`a/b` in a compound in it).
   type(data_source)                          :: source    !< The data.
   type(hdf5_error)                           :: failure   !< The error, local var.

   call self%prepare(path, KIND_NAME, 5_I4P, source, failure, attribute, shape(x, kind=I8P), convert=convert, member=member)
   call CONVERTED_VALUES(self%context, source, x, size(x, kind=I8P), failure)
   call conclude(failure, error)
   endsubroutine READ_5D

   subroutine READ_6D(self, path, x, error, attribute, convert, member)
   !< Read a dataset, or an attribute, rank 6.
   class(hdf5_file),    intent(inout)         :: self      !< The file.
   character(*),        intent(in)            :: path      !< Path of the object.
   VARTYPE,          intent(inout)           :: x(:,:,:,:,:,:) !< Its values.
   type(hdf5_error),    intent(out), optional :: error     !< The error.
   character(*),        intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is narrower, or another class (reals, integers).
   character(*),     intent(in),  optional :: member    !< Path of a member, in a compound (`a/b` in a compound in it).
   type(data_source)                          :: source    !< The data.
   type(hdf5_error)                           :: failure   !< The error, local var.

   call self%prepare(path, KIND_NAME, 6_I4P, source, failure, attribute, shape(x, kind=I8P), convert=convert, member=member)
   call CONVERTED_VALUES(self%context, source, x, size(x, kind=I8P), failure)
   call conclude(failure, error)
   endsubroutine READ_6D

   subroutine READ_7D(self, path, x, error, attribute, convert, member)
   !< Read a dataset, or an attribute, rank 7.
   class(hdf5_file),    intent(inout)         :: self      !< The file.
   character(*),        intent(in)            :: path      !< Path of the object.
   VARTYPE,          intent(inout)           :: x(:,:,:,:,:,:,:) !< Its values.
   type(hdf5_error),    intent(out), optional :: error     !< The error.
   character(*),        intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is narrower, or another class (reals, integers).
   character(*),     intent(in),  optional :: member    !< Path of a member, in a compound (`a/b` in a compound in it).
   type(data_source)                          :: source    !< The data.
   type(hdf5_error)                           :: failure   !< The error, local var.

   call self%prepare(path, KIND_NAME, 7_I4P, source, failure, attribute, shape(x, kind=I8P), convert=convert, member=member)
   call CONVERTED_VALUES(self%context, source, x, size(x, kind=I8P), failure)
   call conclude(failure, error)
   endsubroutine READ_7D

   subroutine READ_ALLOCATABLE_1D(self, path, x, error, attribute, convert, member)
   !< Read a dataset, or an attribute, rank 1, into an array that takes its shape.
   class(hdf5_file),     intent(inout)         :: self      !< The file.
   character(*),         intent(in)            :: path      !< Path of the object.
   VARTYPE, allocatable, intent(inout)         :: x(:) !< Its values; untouched if there is an error.
   type(hdf5_error),     intent(out), optional :: error     !< The error.
   character(*),         intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is narrower, or another class (reals, integers).
   character(*),     intent(in),  optional :: member    !< Path of a member, in a compound (`a/b` in a compound in it).
   VARTYPE, allocatable                        :: y(:) !< The values, local var.
   type(data_source)                           :: source    !< The data.
   type(hdf5_error)                            :: failure   !< The error, local var.
   integer(I4P)                                :: stat      !< Status of the allocation.

   call self%prepare(path, KIND_NAME, 1_I4P, source, failure, attribute, convert=convert, member=member)
   if (.not.failure%failed()) then
      associate(d => source%shape%dims)
         allocate(y(d(1)), stat=stat)
      endassociate
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call CONVERTED_VALUES(self%context, source, y, source%shape%n, failure)
   if (.not.failure%failed()) call move_alloc(from=y, to=x)
   call conclude(failure, error)
   endsubroutine READ_ALLOCATABLE_1D

   subroutine READ_ALLOCATABLE_2D(self, path, x, error, attribute, convert, member)
   !< Read a dataset, or an attribute, rank 2, into an array that takes its shape.
   class(hdf5_file),     intent(inout)         :: self      !< The file.
   character(*),         intent(in)            :: path      !< Path of the object.
   VARTYPE, allocatable, intent(inout)         :: x(:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),     intent(out), optional :: error     !< The error.
   character(*),         intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is narrower, or another class (reals, integers).
   character(*),     intent(in),  optional :: member    !< Path of a member, in a compound (`a/b` in a compound in it).
   VARTYPE, allocatable                        :: y(:,:) !< The values, local var.
   type(data_source)                           :: source    !< The data.
   type(hdf5_error)                            :: failure   !< The error, local var.
   integer(I4P)                                :: stat      !< Status of the allocation.

   call self%prepare(path, KIND_NAME, 2_I4P, source, failure, attribute, convert=convert, member=member)
   if (.not.failure%failed()) then
      associate(d => source%shape%dims)
         allocate(y(d(1),d(2)), stat=stat)
      endassociate
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call CONVERTED_VALUES(self%context, source, y, source%shape%n, failure)
   if (.not.failure%failed()) call move_alloc(from=y, to=x)
   call conclude(failure, error)
   endsubroutine READ_ALLOCATABLE_2D

   subroutine READ_ALLOCATABLE_3D(self, path, x, error, attribute, convert, member)
   !< Read a dataset, or an attribute, rank 3, into an array that takes its shape.
   class(hdf5_file),     intent(inout)         :: self      !< The file.
   character(*),         intent(in)            :: path      !< Path of the object.
   VARTYPE, allocatable, intent(inout)         :: x(:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),     intent(out), optional :: error     !< The error.
   character(*),         intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is narrower, or another class (reals, integers).
   character(*),     intent(in),  optional :: member    !< Path of a member, in a compound (`a/b` in a compound in it).
   VARTYPE, allocatable                        :: y(:,:,:) !< The values, local var.
   type(data_source)                           :: source    !< The data.
   type(hdf5_error)                            :: failure   !< The error, local var.
   integer(I4P)                                :: stat      !< Status of the allocation.

   call self%prepare(path, KIND_NAME, 3_I4P, source, failure, attribute, convert=convert, member=member)
   if (.not.failure%failed()) then
      associate(d => source%shape%dims)
         allocate(y(d(1),d(2),d(3)), stat=stat)
      endassociate
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call CONVERTED_VALUES(self%context, source, y, source%shape%n, failure)
   if (.not.failure%failed()) call move_alloc(from=y, to=x)
   call conclude(failure, error)
   endsubroutine READ_ALLOCATABLE_3D

   subroutine READ_ALLOCATABLE_4D(self, path, x, error, attribute, convert, member)
   !< Read a dataset, or an attribute, rank 4, into an array that takes its shape.
   class(hdf5_file),     intent(inout)         :: self      !< The file.
   character(*),         intent(in)            :: path      !< Path of the object.
   VARTYPE, allocatable, intent(inout)         :: x(:,:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),     intent(out), optional :: error     !< The error.
   character(*),         intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is narrower, or another class (reals, integers).
   character(*),     intent(in),  optional :: member    !< Path of a member, in a compound (`a/b` in a compound in it).
   VARTYPE, allocatable                        :: y(:,:,:,:) !< The values, local var.
   type(data_source)                           :: source    !< The data.
   type(hdf5_error)                            :: failure   !< The error, local var.
   integer(I4P)                                :: stat      !< Status of the allocation.

   call self%prepare(path, KIND_NAME, 4_I4P, source, failure, attribute, convert=convert, member=member)
   if (.not.failure%failed()) then
      associate(d => source%shape%dims)
         allocate(y(d(1),d(2),d(3),d(4)), stat=stat)
      endassociate
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call CONVERTED_VALUES(self%context, source, y, source%shape%n, failure)
   if (.not.failure%failed()) call move_alloc(from=y, to=x)
   call conclude(failure, error)
   endsubroutine READ_ALLOCATABLE_4D

   subroutine READ_ALLOCATABLE_5D(self, path, x, error, attribute, convert, member)
   !< Read a dataset, or an attribute, rank 5, into an array that takes its shape.
   class(hdf5_file),     intent(inout)         :: self      !< The file.
   character(*),         intent(in)            :: path      !< Path of the object.
   VARTYPE, allocatable, intent(inout)         :: x(:,:,:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),     intent(out), optional :: error     !< The error.
   character(*),         intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is narrower, or another class (reals, integers).
   character(*),     intent(in),  optional :: member    !< Path of a member, in a compound (`a/b` in a compound in it).
   VARTYPE, allocatable                        :: y(:,:,:,:,:) !< The values, local var.
   type(data_source)                           :: source    !< The data.
   type(hdf5_error)                            :: failure   !< The error, local var.
   integer(I4P)                                :: stat      !< Status of the allocation.

   call self%prepare(path, KIND_NAME, 5_I4P, source, failure, attribute, convert=convert, member=member)
   if (.not.failure%failed()) then
      associate(d => source%shape%dims)
         allocate(y(d(1),d(2),d(3),d(4),d(5)), stat=stat)
      endassociate
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call CONVERTED_VALUES(self%context, source, y, source%shape%n, failure)
   if (.not.failure%failed()) call move_alloc(from=y, to=x)
   call conclude(failure, error)
   endsubroutine READ_ALLOCATABLE_5D

   subroutine READ_ALLOCATABLE_6D(self, path, x, error, attribute, convert, member)
   !< Read a dataset, or an attribute, rank 6, into an array that takes its shape.
   class(hdf5_file),     intent(inout)         :: self      !< The file.
   character(*),         intent(in)            :: path      !< Path of the object.
   VARTYPE, allocatable, intent(inout)         :: x(:,:,:,:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),     intent(out), optional :: error     !< The error.
   character(*),         intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is narrower, or another class (reals, integers).
   character(*),     intent(in),  optional :: member    !< Path of a member, in a compound (`a/b` in a compound in it).
   VARTYPE, allocatable                        :: y(:,:,:,:,:,:) !< The values, local var.
   type(data_source)                           :: source    !< The data.
   type(hdf5_error)                            :: failure   !< The error, local var.
   integer(I4P)                                :: stat      !< Status of the allocation.

   call self%prepare(path, KIND_NAME, 6_I4P, source, failure, attribute, convert=convert, member=member)
   if (.not.failure%failed()) then
      associate(d => source%shape%dims)
         allocate(y(d(1),d(2),d(3),d(4),d(5),d(6)), stat=stat)
      endassociate
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call CONVERTED_VALUES(self%context, source, y, source%shape%n, failure)
   if (.not.failure%failed()) call move_alloc(from=y, to=x)
   call conclude(failure, error)
   endsubroutine READ_ALLOCATABLE_6D

   subroutine READ_ALLOCATABLE_7D(self, path, x, error, attribute, convert, member)
   !< Read a dataset, or an attribute, rank 7, into an array that takes its shape.
   class(hdf5_file),     intent(inout)         :: self      !< The file.
   character(*),         intent(in)            :: path      !< Path of the object.
   VARTYPE, allocatable, intent(inout)         :: x(:,:,:,:,:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),     intent(out), optional :: error     !< The error.
   character(*),         intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if it is narrower, or another class (reals, integers).
   character(*),     intent(in),  optional :: member    !< Path of a member, in a compound (`a/b` in a compound in it).
   VARTYPE, allocatable                        :: y(:,:,:,:,:,:,:) !< The values, local var.
   type(data_source)                           :: source    !< The data.
   type(hdf5_error)                            :: failure   !< The error, local var.
   integer(I4P)                                :: stat      !< Status of the allocation.

   call self%prepare(path, KIND_NAME, 7_I4P, source, failure, attribute, convert=convert, member=member)
   if (.not.failure%failed()) then
      associate(d => source%shape%dims)
         allocate(y(d(1),d(2),d(3),d(4),d(5),d(6),d(7)), stat=stat)
      endassociate
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call CONVERTED_VALUES(self%context, source, y, source%shape%n, failure)
   if (.not.failure%failed()) call move_alloc(from=y, to=x)
   call conclude(failure, error)
   endsubroutine READ_ALLOCATABLE_7D
#undef KIND_NAME
#undef VARTYPE
#undef SOURCE_VALUES
#undef CONVERTED_VALUES
#undef READ_0D
#undef READ_1D
#undef READ_2D
#undef READ_3D
#undef READ_4D
#undef READ_5D
#undef READ_6D
#undef READ_7D
#undef READ_ALLOCATABLE_1D
#undef READ_ALLOCATABLE_2D
#undef READ_ALLOCATABLE_3D
#undef READ_ALLOCATABLE_4D
#undef READ_ALLOCATABLE_5D
#undef READ_ALLOCATABLE_6D
#undef READ_ALLOCATABLE_7D

   ! HDFor, complex numbers: read from HDF5 2.0's complex class and from a compound of two reals `r` and `i` (h5py, NumPy),
   ! their parts as a first dimension of 2 (hdfor_types); written as that compound, which every reader knows. Ranks 0 to 6
   ! (the parts take the seventh). Whole datasets and attributes, not parts through a handle.
   subroutine read_C4P_0D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 0.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   complex(R4P),     intent(inout)         :: x !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R4P), allocatable                  :: t(:)      !< The parts, real then imaginary.

   call complex_source(self, path, 'R4P', 0_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      if (.false.) then ! a single number: its shape is told by its rank alone
      else
         allocate(t(source%shape%n))
         call converted_values_R4P(self%context, source, t, source%shape%n, failure)
         if (.not.failure%failed()) x = cmplx(t(1), t(2), kind=R4P)
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_C4P_0D

   subroutine read_C4P_1D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 1.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   complex(R4P),     intent(inout)         :: x(:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R4P), allocatable                  :: t(:)      !< The parts, real then imaginary.

   call complex_source(self, path, 'R4P', 1_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      if (.false.) then
      elseif (any(source%shape%dims(2:2) /= shape(x, kind=I8P))) then
         call failure%set(HDF5_ERROR_SHAPE, trim(path)//' has another shape')
      else
         allocate(t(source%shape%n))
         call converted_values_R4P(self%context, source, t, source%shape%n, failure)
         if (.not.failure%failed()) x = reshape(cmplx(t(1::2), t(2::2), kind=R4P), shape(x))
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_C4P_1D

   subroutine read_allocatable_C4P_1D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 1, into an array that takes its shape.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   complex(R4P), allocatable, intent(inout)         :: x(:) !< Its values; untouched if there is an error.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                                :: source    !< The data.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   real(R4P), allocatable                           :: t(:)      !< The parts, real then imaginary.
   integer(I4P)                                     :: stat      !< Status of the allocation.

   call complex_source(self, path, 'R4P', 1_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(t(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call converted_values_R4P(self%context, source, t, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(cmplx(t(1::2), t(2::2), kind=R4P), source%shape%dims(2:2))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_C4P_1D

   subroutine read_C4P_2D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 2.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   complex(R4P),     intent(inout)         :: x(:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R4P), allocatable                  :: t(:)      !< The parts, real then imaginary.

   call complex_source(self, path, 'R4P', 2_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      if (.false.) then
      elseif (any(source%shape%dims(2:3) /= shape(x, kind=I8P))) then
         call failure%set(HDF5_ERROR_SHAPE, trim(path)//' has another shape')
      else
         allocate(t(source%shape%n))
         call converted_values_R4P(self%context, source, t, source%shape%n, failure)
         if (.not.failure%failed()) x = reshape(cmplx(t(1::2), t(2::2), kind=R4P), shape(x))
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_C4P_2D

   subroutine read_allocatable_C4P_2D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 2, into an array that takes its shape.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   complex(R4P), allocatable, intent(inout)         :: x(:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                                :: source    !< The data.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   real(R4P), allocatable                           :: t(:)      !< The parts, real then imaginary.
   integer(I4P)                                     :: stat      !< Status of the allocation.

   call complex_source(self, path, 'R4P', 2_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(t(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call converted_values_R4P(self%context, source, t, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(cmplx(t(1::2), t(2::2), kind=R4P), source%shape%dims(2:3))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_C4P_2D

   subroutine read_C4P_3D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 3.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   complex(R4P),     intent(inout)         :: x(:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R4P), allocatable                  :: t(:)      !< The parts, real then imaginary.

   call complex_source(self, path, 'R4P', 3_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      if (.false.) then
      elseif (any(source%shape%dims(2:4) /= shape(x, kind=I8P))) then
         call failure%set(HDF5_ERROR_SHAPE, trim(path)//' has another shape')
      else
         allocate(t(source%shape%n))
         call converted_values_R4P(self%context, source, t, source%shape%n, failure)
         if (.not.failure%failed()) x = reshape(cmplx(t(1::2), t(2::2), kind=R4P), shape(x))
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_C4P_3D

   subroutine read_allocatable_C4P_3D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 3, into an array that takes its shape.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   complex(R4P), allocatable, intent(inout)         :: x(:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                                :: source    !< The data.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   real(R4P), allocatable                           :: t(:)      !< The parts, real then imaginary.
   integer(I4P)                                     :: stat      !< Status of the allocation.

   call complex_source(self, path, 'R4P', 3_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(t(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call converted_values_R4P(self%context, source, t, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(cmplx(t(1::2), t(2::2), kind=R4P), source%shape%dims(2:4))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_C4P_3D

   subroutine read_C4P_4D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 4.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   complex(R4P),     intent(inout)         :: x(:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R4P), allocatable                  :: t(:)      !< The parts, real then imaginary.

   call complex_source(self, path, 'R4P', 4_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      if (.false.) then
      elseif (any(source%shape%dims(2:5) /= shape(x, kind=I8P))) then
         call failure%set(HDF5_ERROR_SHAPE, trim(path)//' has another shape')
      else
         allocate(t(source%shape%n))
         call converted_values_R4P(self%context, source, t, source%shape%n, failure)
         if (.not.failure%failed()) x = reshape(cmplx(t(1::2), t(2::2), kind=R4P), shape(x))
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_C4P_4D

   subroutine read_allocatable_C4P_4D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 4, into an array that takes its shape.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   complex(R4P), allocatable, intent(inout)         :: x(:,:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                                :: source    !< The data.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   real(R4P), allocatable                           :: t(:)      !< The parts, real then imaginary.
   integer(I4P)                                     :: stat      !< Status of the allocation.

   call complex_source(self, path, 'R4P', 4_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(t(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call converted_values_R4P(self%context, source, t, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(cmplx(t(1::2), t(2::2), kind=R4P), source%shape%dims(2:5))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_C4P_4D

   subroutine read_C4P_5D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 5.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   complex(R4P),     intent(inout)         :: x(:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R4P), allocatable                  :: t(:)      !< The parts, real then imaginary.

   call complex_source(self, path, 'R4P', 5_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      if (.false.) then
      elseif (any(source%shape%dims(2:6) /= shape(x, kind=I8P))) then
         call failure%set(HDF5_ERROR_SHAPE, trim(path)//' has another shape')
      else
         allocate(t(source%shape%n))
         call converted_values_R4P(self%context, source, t, source%shape%n, failure)
         if (.not.failure%failed()) x = reshape(cmplx(t(1::2), t(2::2), kind=R4P), shape(x))
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_C4P_5D

   subroutine read_allocatable_C4P_5D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 5, into an array that takes its shape.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   complex(R4P), allocatable, intent(inout)         :: x(:,:,:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                                :: source    !< The data.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   real(R4P), allocatable                           :: t(:)      !< The parts, real then imaginary.
   integer(I4P)                                     :: stat      !< Status of the allocation.

   call complex_source(self, path, 'R4P', 5_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(t(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call converted_values_R4P(self%context, source, t, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(cmplx(t(1::2), t(2::2), kind=R4P), source%shape%dims(2:6))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_C4P_5D

   subroutine read_C4P_6D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 6.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   complex(R4P),     intent(inout)         :: x(:,:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R4P), allocatable                  :: t(:)      !< The parts, real then imaginary.

   call complex_source(self, path, 'R4P', 6_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      if (.false.) then
      elseif (any(source%shape%dims(2:7) /= shape(x, kind=I8P))) then
         call failure%set(HDF5_ERROR_SHAPE, trim(path)//' has another shape')
      else
         allocate(t(source%shape%n))
         call converted_values_R4P(self%context, source, t, source%shape%n, failure)
         if (.not.failure%failed()) x = reshape(cmplx(t(1::2), t(2::2), kind=R4P), shape(x))
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_C4P_6D

   subroutine read_allocatable_C4P_6D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 6, into an array that takes its shape.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   complex(R4P), allocatable, intent(inout)         :: x(:,:,:,:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                                :: source    !< The data.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   real(R4P), allocatable                           :: t(:)      !< The parts, real then imaginary.
   integer(I4P)                                     :: stat      !< Status of the allocation.

   call complex_source(self, path, 'R4P', 6_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(t(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call converted_values_R4P(self%context, source, t, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(cmplx(t(1::2), t(2::2), kind=R4P), source%shape%dims(2:7))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_C4P_6D

   subroutine write_C4P_0D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of complex numbers, rank 0: a compound of two reals, `r` and `i`, as h5py writes them.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   complex(R4P),     intent(in)            :: x !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, complex_element(storage_size(1._R4P) / 8), &
                                                              shape_of([integer(I8P) ::]), complex_bytes_R4P([x]), &
                                                              failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_C4P_0D

   subroutine write_C4P_1D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of complex numbers, rank 1: a compound of two reals, `r` and `i`, as h5py writes them.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   complex(R4P),     intent(in)            :: x(:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, complex_element(storage_size(1._R4P) / 8), &
                                                              shape_of(shape(x, kind=I8P)), &
                                                              complex_bytes_R4P(reshape(x, [size(x)])), &
                                                              failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_C4P_1D

   subroutine write_C4P_2D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of complex numbers, rank 2: a compound of two reals, `r` and `i`, as h5py writes them.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   complex(R4P),     intent(in)            :: x(:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, complex_element(storage_size(1._R4P) / 8), &
                                                              shape_of(shape(x, kind=I8P)), &
                                                              complex_bytes_R4P(reshape(x, [size(x)])), &
                                                              failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_C4P_2D

   subroutine write_C4P_3D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of complex numbers, rank 3: a compound of two reals, `r` and `i`, as h5py writes them.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   complex(R4P),     intent(in)            :: x(:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, complex_element(storage_size(1._R4P) / 8), &
                                                              shape_of(shape(x, kind=I8P)), &
                                                              complex_bytes_R4P(reshape(x, [size(x)])), &
                                                              failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_C4P_3D

   subroutine write_C4P_4D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of complex numbers, rank 4: a compound of two reals, `r` and `i`, as h5py writes them.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   complex(R4P),     intent(in)            :: x(:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, complex_element(storage_size(1._R4P) / 8), &
                                                              shape_of(shape(x, kind=I8P)), &
                                                              complex_bytes_R4P(reshape(x, [size(x)])), &
                                                              failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_C4P_4D

   subroutine write_C4P_5D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of complex numbers, rank 5: a compound of two reals, `r` and `i`, as h5py writes them.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   complex(R4P),     intent(in)            :: x(:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, complex_element(storage_size(1._R4P) / 8), &
                                                              shape_of(shape(x, kind=I8P)), &
                                                              complex_bytes_R4P(reshape(x, [size(x)])), &
                                                              failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_C4P_5D

   subroutine write_C4P_6D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of complex numbers, rank 6: a compound of two reals, `r` and `i`, as h5py writes them.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   complex(R4P),     intent(in)            :: x(:,:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, complex_element(storage_size(1._R4P) / 8), &
                                                              shape_of(shape(x, kind=I8P)), &
                                                              complex_bytes_R4P(reshape(x, [size(x)])), &
                                                              failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_C4P_6D

   subroutine read_C8P_0D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 0.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   complex(R8P),     intent(inout)         :: x !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R8P), allocatable                  :: t(:)      !< The parts, real then imaginary.

   call complex_source(self, path, 'R8P', 0_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      if (.false.) then ! a single number: its shape is told by its rank alone
      else
         allocate(t(source%shape%n))
         call converted_values_R8P(self%context, source, t, source%shape%n, failure)
         if (.not.failure%failed()) x = cmplx(t(1), t(2), kind=R8P)
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_C8P_0D

   subroutine read_C8P_1D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 1.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   complex(R8P),     intent(inout)         :: x(:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R8P), allocatable                  :: t(:)      !< The parts, real then imaginary.

   call complex_source(self, path, 'R8P', 1_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      if (.false.) then
      elseif (any(source%shape%dims(2:2) /= shape(x, kind=I8P))) then
         call failure%set(HDF5_ERROR_SHAPE, trim(path)//' has another shape')
      else
         allocate(t(source%shape%n))
         call converted_values_R8P(self%context, source, t, source%shape%n, failure)
         if (.not.failure%failed()) x = reshape(cmplx(t(1::2), t(2::2), kind=R8P), shape(x))
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_C8P_1D

   subroutine read_allocatable_C8P_1D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 1, into an array that takes its shape.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   complex(R8P), allocatable, intent(inout)         :: x(:) !< Its values; untouched if there is an error.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                                :: source    !< The data.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   real(R8P), allocatable                           :: t(:)      !< The parts, real then imaginary.
   integer(I4P)                                     :: stat      !< Status of the allocation.

   call complex_source(self, path, 'R8P', 1_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(t(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call converted_values_R8P(self%context, source, t, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(cmplx(t(1::2), t(2::2), kind=R8P), source%shape%dims(2:2))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_C8P_1D

   subroutine read_C8P_2D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 2.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   complex(R8P),     intent(inout)         :: x(:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R8P), allocatable                  :: t(:)      !< The parts, real then imaginary.

   call complex_source(self, path, 'R8P', 2_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      if (.false.) then
      elseif (any(source%shape%dims(2:3) /= shape(x, kind=I8P))) then
         call failure%set(HDF5_ERROR_SHAPE, trim(path)//' has another shape')
      else
         allocate(t(source%shape%n))
         call converted_values_R8P(self%context, source, t, source%shape%n, failure)
         if (.not.failure%failed()) x = reshape(cmplx(t(1::2), t(2::2), kind=R8P), shape(x))
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_C8P_2D

   subroutine read_allocatable_C8P_2D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 2, into an array that takes its shape.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   complex(R8P), allocatable, intent(inout)         :: x(:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                                :: source    !< The data.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   real(R8P), allocatable                           :: t(:)      !< The parts, real then imaginary.
   integer(I4P)                                     :: stat      !< Status of the allocation.

   call complex_source(self, path, 'R8P', 2_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(t(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call converted_values_R8P(self%context, source, t, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(cmplx(t(1::2), t(2::2), kind=R8P), source%shape%dims(2:3))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_C8P_2D

   subroutine read_C8P_3D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 3.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   complex(R8P),     intent(inout)         :: x(:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R8P), allocatable                  :: t(:)      !< The parts, real then imaginary.

   call complex_source(self, path, 'R8P', 3_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      if (.false.) then
      elseif (any(source%shape%dims(2:4) /= shape(x, kind=I8P))) then
         call failure%set(HDF5_ERROR_SHAPE, trim(path)//' has another shape')
      else
         allocate(t(source%shape%n))
         call converted_values_R8P(self%context, source, t, source%shape%n, failure)
         if (.not.failure%failed()) x = reshape(cmplx(t(1::2), t(2::2), kind=R8P), shape(x))
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_C8P_3D

   subroutine read_allocatable_C8P_3D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 3, into an array that takes its shape.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   complex(R8P), allocatable, intent(inout)         :: x(:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                                :: source    !< The data.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   real(R8P), allocatable                           :: t(:)      !< The parts, real then imaginary.
   integer(I4P)                                     :: stat      !< Status of the allocation.

   call complex_source(self, path, 'R8P', 3_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(t(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call converted_values_R8P(self%context, source, t, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(cmplx(t(1::2), t(2::2), kind=R8P), source%shape%dims(2:4))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_C8P_3D

   subroutine read_C8P_4D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 4.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   complex(R8P),     intent(inout)         :: x(:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R8P), allocatable                  :: t(:)      !< The parts, real then imaginary.

   call complex_source(self, path, 'R8P', 4_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      if (.false.) then
      elseif (any(source%shape%dims(2:5) /= shape(x, kind=I8P))) then
         call failure%set(HDF5_ERROR_SHAPE, trim(path)//' has another shape')
      else
         allocate(t(source%shape%n))
         call converted_values_R8P(self%context, source, t, source%shape%n, failure)
         if (.not.failure%failed()) x = reshape(cmplx(t(1::2), t(2::2), kind=R8P), shape(x))
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_C8P_4D

   subroutine read_allocatable_C8P_4D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 4, into an array that takes its shape.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   complex(R8P), allocatable, intent(inout)         :: x(:,:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                                :: source    !< The data.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   real(R8P), allocatable                           :: t(:)      !< The parts, real then imaginary.
   integer(I4P)                                     :: stat      !< Status of the allocation.

   call complex_source(self, path, 'R8P', 4_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(t(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call converted_values_R8P(self%context, source, t, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(cmplx(t(1::2), t(2::2), kind=R8P), source%shape%dims(2:5))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_C8P_4D

   subroutine read_C8P_5D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 5.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   complex(R8P),     intent(inout)         :: x(:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R8P), allocatable                  :: t(:)      !< The parts, real then imaginary.

   call complex_source(self, path, 'R8P', 5_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      if (.false.) then
      elseif (any(source%shape%dims(2:6) /= shape(x, kind=I8P))) then
         call failure%set(HDF5_ERROR_SHAPE, trim(path)//' has another shape')
      else
         allocate(t(source%shape%n))
         call converted_values_R8P(self%context, source, t, source%shape%n, failure)
         if (.not.failure%failed()) x = reshape(cmplx(t(1::2), t(2::2), kind=R8P), shape(x))
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_C8P_5D

   subroutine read_allocatable_C8P_5D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 5, into an array that takes its shape.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   complex(R8P), allocatable, intent(inout)         :: x(:,:,:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                                :: source    !< The data.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   real(R8P), allocatable                           :: t(:)      !< The parts, real then imaginary.
   integer(I4P)                                     :: stat      !< Status of the allocation.

   call complex_source(self, path, 'R8P', 5_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(t(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call converted_values_R8P(self%context, source, t, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(cmplx(t(1::2), t(2::2), kind=R8P), source%shape%dims(2:6))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_C8P_5D

   subroutine read_C8P_6D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 6.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   complex(R8P),     intent(inout)         :: x(:,:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R8P), allocatable                  :: t(:)      !< The parts, real then imaginary.

   call complex_source(self, path, 'R8P', 6_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      if (.false.) then
      elseif (any(source%shape%dims(2:7) /= shape(x, kind=I8P))) then
         call failure%set(HDF5_ERROR_SHAPE, trim(path)//' has another shape')
      else
         allocate(t(source%shape%n))
         call converted_values_R8P(self%context, source, t, source%shape%n, failure)
         if (.not.failure%failed()) x = reshape(cmplx(t(1::2), t(2::2), kind=R8P), shape(x))
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_C8P_6D

   subroutine read_allocatable_C8P_6D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 6, into an array that takes its shape.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   complex(R8P), allocatable, intent(inout)         :: x(:,:,:,:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                                :: source    !< The data.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   real(R8P), allocatable                           :: t(:)      !< The parts, real then imaginary.
   integer(I4P)                                     :: stat      !< Status of the allocation.

   call complex_source(self, path, 'R8P', 6_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(t(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call converted_values_R8P(self%context, source, t, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(cmplx(t(1::2), t(2::2), kind=R8P), source%shape%dims(2:7))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_C8P_6D

   subroutine write_C8P_0D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of complex numbers, rank 0: a compound of two reals, `r` and `i`, as h5py writes them.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   complex(R8P),     intent(in)            :: x !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, complex_element(storage_size(1._R8P) / 8), &
                                                              shape_of([integer(I8P) ::]), complex_bytes_R8P([x]), &
                                                              failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_C8P_0D

   subroutine write_C8P_1D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of complex numbers, rank 1: a compound of two reals, `r` and `i`, as h5py writes them.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   complex(R8P),     intent(in)            :: x(:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, complex_element(storage_size(1._R8P) / 8), &
                                                              shape_of(shape(x, kind=I8P)), &
                                                              complex_bytes_R8P(reshape(x, [size(x)])), &
                                                              failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_C8P_1D

   subroutine write_C8P_2D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of complex numbers, rank 2: a compound of two reals, `r` and `i`, as h5py writes them.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   complex(R8P),     intent(in)            :: x(:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, complex_element(storage_size(1._R8P) / 8), &
                                                              shape_of(shape(x, kind=I8P)), &
                                                              complex_bytes_R8P(reshape(x, [size(x)])), &
                                                              failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_C8P_2D

   subroutine write_C8P_3D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of complex numbers, rank 3: a compound of two reals, `r` and `i`, as h5py writes them.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   complex(R8P),     intent(in)            :: x(:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, complex_element(storage_size(1._R8P) / 8), &
                                                              shape_of(shape(x, kind=I8P)), &
                                                              complex_bytes_R8P(reshape(x, [size(x)])), &
                                                              failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_C8P_3D

   subroutine write_C8P_4D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of complex numbers, rank 4: a compound of two reals, `r` and `i`, as h5py writes them.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   complex(R8P),     intent(in)            :: x(:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, complex_element(storage_size(1._R8P) / 8), &
                                                              shape_of(shape(x, kind=I8P)), &
                                                              complex_bytes_R8P(reshape(x, [size(x)])), &
                                                              failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_C8P_4D

   subroutine write_C8P_5D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of complex numbers, rank 5: a compound of two reals, `r` and `i`, as h5py writes them.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   complex(R8P),     intent(in)            :: x(:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, complex_element(storage_size(1._R8P) / 8), &
                                                              shape_of(shape(x, kind=I8P)), &
                                                              complex_bytes_R8P(reshape(x, [size(x)])), &
                                                              failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_C8P_5D

   subroutine write_C8P_6D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of complex numbers, rank 6: a compound of two reals, `r` and `i`, as h5py writes them.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   complex(R8P),     intent(in)            :: x(:,:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, complex_element(storage_size(1._R8P) / 8), &
                                                              shape_of(shape(x, kind=I8P)), &
                                                              complex_bytes_R8P(reshape(x, [size(x)])), &
                                                              failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_C8P_6D

#ifdef PENF_R16P
   subroutine read_C16P_0D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 0.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   complex(R16P),     intent(inout)         :: x !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R16P), allocatable                  :: t(:)      !< The parts, real then imaginary.

   call complex_source(self, path, 'R16P', 0_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      if (.false.) then ! a single number: its shape is told by its rank alone
      else
         allocate(t(source%shape%n))
         call quad_read(self%context, source, t, source%shape%n, failure)
         if (.not.failure%failed()) x = cmplx(t(1), t(2), kind=R16P)
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_C16P_0D

   subroutine read_C16P_1D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 1.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   complex(R16P),     intent(inout)         :: x(:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R16P), allocatable                  :: t(:)      !< The parts, real then imaginary.

   call complex_source(self, path, 'R16P', 1_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      if (.false.) then
      elseif (any(source%shape%dims(2:2) /= shape(x, kind=I8P))) then
         call failure%set(HDF5_ERROR_SHAPE, trim(path)//' has another shape')
      else
         allocate(t(source%shape%n))
         call quad_read(self%context, source, t, source%shape%n, failure)
         if (.not.failure%failed()) x = reshape(cmplx(t(1::2), t(2::2), kind=R16P), shape(x))
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_C16P_1D

   subroutine read_allocatable_C16P_1D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 1, into an array that takes its shape.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   complex(R16P), allocatable, intent(inout)         :: x(:) !< Its values; untouched if there is an error.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                                :: source    !< The data.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   real(R16P), allocatable                           :: t(:)      !< The parts, real then imaginary.
   integer(I4P)                                     :: stat      !< Status of the allocation.

   call complex_source(self, path, 'R16P', 1_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(t(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call quad_read(self%context, source, t, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(cmplx(t(1::2), t(2::2), kind=R16P), source%shape%dims(2:2))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_C16P_1D

   subroutine read_C16P_2D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 2.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   complex(R16P),     intent(inout)         :: x(:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R16P), allocatable                  :: t(:)      !< The parts, real then imaginary.

   call complex_source(self, path, 'R16P', 2_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      if (.false.) then
      elseif (any(source%shape%dims(2:3) /= shape(x, kind=I8P))) then
         call failure%set(HDF5_ERROR_SHAPE, trim(path)//' has another shape')
      else
         allocate(t(source%shape%n))
         call quad_read(self%context, source, t, source%shape%n, failure)
         if (.not.failure%failed()) x = reshape(cmplx(t(1::2), t(2::2), kind=R16P), shape(x))
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_C16P_2D

   subroutine read_allocatable_C16P_2D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 2, into an array that takes its shape.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   complex(R16P), allocatable, intent(inout)         :: x(:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                                :: source    !< The data.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   real(R16P), allocatable                           :: t(:)      !< The parts, real then imaginary.
   integer(I4P)                                     :: stat      !< Status of the allocation.

   call complex_source(self, path, 'R16P', 2_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(t(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call quad_read(self%context, source, t, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(cmplx(t(1::2), t(2::2), kind=R16P), source%shape%dims(2:3))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_C16P_2D

   subroutine read_C16P_3D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 3.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   complex(R16P),     intent(inout)         :: x(:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R16P), allocatable                  :: t(:)      !< The parts, real then imaginary.

   call complex_source(self, path, 'R16P', 3_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      if (.false.) then
      elseif (any(source%shape%dims(2:4) /= shape(x, kind=I8P))) then
         call failure%set(HDF5_ERROR_SHAPE, trim(path)//' has another shape')
      else
         allocate(t(source%shape%n))
         call quad_read(self%context, source, t, source%shape%n, failure)
         if (.not.failure%failed()) x = reshape(cmplx(t(1::2), t(2::2), kind=R16P), shape(x))
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_C16P_3D

   subroutine read_allocatable_C16P_3D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 3, into an array that takes its shape.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   complex(R16P), allocatable, intent(inout)         :: x(:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                                :: source    !< The data.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   real(R16P), allocatable                           :: t(:)      !< The parts, real then imaginary.
   integer(I4P)                                     :: stat      !< Status of the allocation.

   call complex_source(self, path, 'R16P', 3_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(t(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call quad_read(self%context, source, t, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(cmplx(t(1::2), t(2::2), kind=R16P), source%shape%dims(2:4))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_C16P_3D

   subroutine read_C16P_4D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 4.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   complex(R16P),     intent(inout)         :: x(:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R16P), allocatable                  :: t(:)      !< The parts, real then imaginary.

   call complex_source(self, path, 'R16P', 4_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      if (.false.) then
      elseif (any(source%shape%dims(2:5) /= shape(x, kind=I8P))) then
         call failure%set(HDF5_ERROR_SHAPE, trim(path)//' has another shape')
      else
         allocate(t(source%shape%n))
         call quad_read(self%context, source, t, source%shape%n, failure)
         if (.not.failure%failed()) x = reshape(cmplx(t(1::2), t(2::2), kind=R16P), shape(x))
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_C16P_4D

   subroutine read_allocatable_C16P_4D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 4, into an array that takes its shape.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   complex(R16P), allocatable, intent(inout)         :: x(:,:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                                :: source    !< The data.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   real(R16P), allocatable                           :: t(:)      !< The parts, real then imaginary.
   integer(I4P)                                     :: stat      !< Status of the allocation.

   call complex_source(self, path, 'R16P', 4_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(t(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call quad_read(self%context, source, t, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(cmplx(t(1::2), t(2::2), kind=R16P), source%shape%dims(2:5))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_C16P_4D

   subroutine read_C16P_5D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 5.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   complex(R16P),     intent(inout)         :: x(:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R16P), allocatable                  :: t(:)      !< The parts, real then imaginary.

   call complex_source(self, path, 'R16P', 5_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      if (.false.) then
      elseif (any(source%shape%dims(2:6) /= shape(x, kind=I8P))) then
         call failure%set(HDF5_ERROR_SHAPE, trim(path)//' has another shape')
      else
         allocate(t(source%shape%n))
         call quad_read(self%context, source, t, source%shape%n, failure)
         if (.not.failure%failed()) x = reshape(cmplx(t(1::2), t(2::2), kind=R16P), shape(x))
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_C16P_5D

   subroutine read_allocatable_C16P_5D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 5, into an array that takes its shape.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   complex(R16P), allocatable, intent(inout)         :: x(:,:,:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                                :: source    !< The data.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   real(R16P), allocatable                           :: t(:)      !< The parts, real then imaginary.
   integer(I4P)                                     :: stat      !< Status of the allocation.

   call complex_source(self, path, 'R16P', 5_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(t(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call quad_read(self%context, source, t, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(cmplx(t(1::2), t(2::2), kind=R16P), source%shape%dims(2:6))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_C16P_5D

   subroutine read_C16P_6D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 6.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   complex(R16P),     intent(inout)         :: x(:,:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,          intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   real(R16P), allocatable                  :: t(:)      !< The parts, real then imaginary.

   call complex_source(self, path, 'R16P', 6_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      if (.false.) then
      elseif (any(source%shape%dims(2:7) /= shape(x, kind=I8P))) then
         call failure%set(HDF5_ERROR_SHAPE, trim(path)//' has another shape')
      else
         allocate(t(source%shape%n))
         call quad_read(self%context, source, t, source%shape%n, failure)
         if (.not.failure%failed()) x = reshape(cmplx(t(1::2), t(2::2), kind=R16P), shape(x))
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_C16P_6D

   subroutine read_allocatable_C16P_6D(self, path, x, error, attribute, convert)
   !< Read a dataset, or an attribute, of complex numbers, rank 6, into an array that takes its shape.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   complex(R16P), allocatable, intent(inout)         :: x(:,:,:,:,:,:) !< Its values; untouched if there is an error.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read it also if its parts are narrower.
   type(data_source)                                :: source    !< The data.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   real(R16P), allocatable                           :: t(:)      !< The parts, real then imaginary.
   integer(I4P)                                     :: stat      !< Status of the allocation.

   call complex_source(self, path, 'R16P', 6_I4P, source, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(t(source%shape%n), stat=stat)
      if (stat /= 0_I4P) call failure%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
   endif
   if (.not.failure%failed()) call quad_read(self%context, source, t, source%shape%n, failure)
   if (.not.failure%failed()) then
      if (allocated(x)) deallocate(x)
      x = reshape(cmplx(t(1::2), t(2::2), kind=R16P), source%shape%dims(2:7))
   endif
   call conclude(failure, error)
   endsubroutine read_allocatable_C16P_6D

   subroutine write_C16P_0D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of complex numbers, rank 0: a compound of two reals, `r` and `i`, as h5py writes them.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   complex(R16P),     intent(in)            :: x !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, complex_element(storage_size(1._R16P) / 8), &
                                                              shape_of([integer(I8P) ::]), complex_bytes_R16P([x]), &
                                                              failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_C16P_0D

   subroutine write_C16P_1D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of complex numbers, rank 1: a compound of two reals, `r` and `i`, as h5py writes them.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   complex(R16P),     intent(in)            :: x(:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, complex_element(storage_size(1._R16P) / 8), &
                                                              shape_of(shape(x, kind=I8P)), &
                                                              complex_bytes_R16P(reshape(x, [size(x)])), &
                                                              failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_C16P_1D

   subroutine write_C16P_2D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of complex numbers, rank 2: a compound of two reals, `r` and `i`, as h5py writes them.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   complex(R16P),     intent(in)            :: x(:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, complex_element(storage_size(1._R16P) / 8), &
                                                              shape_of(shape(x, kind=I8P)), &
                                                              complex_bytes_R16P(reshape(x, [size(x)])), &
                                                              failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_C16P_2D

   subroutine write_C16P_3D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of complex numbers, rank 3: a compound of two reals, `r` and `i`, as h5py writes them.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   complex(R16P),     intent(in)            :: x(:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, complex_element(storage_size(1._R16P) / 8), &
                                                              shape_of(shape(x, kind=I8P)), &
                                                              complex_bytes_R16P(reshape(x, [size(x)])), &
                                                              failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_C16P_3D

   subroutine write_C16P_4D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of complex numbers, rank 4: a compound of two reals, `r` and `i`, as h5py writes them.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   complex(R16P),     intent(in)            :: x(:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, complex_element(storage_size(1._R16P) / 8), &
                                                              shape_of(shape(x, kind=I8P)), &
                                                              complex_bytes_R16P(reshape(x, [size(x)])), &
                                                              failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_C16P_4D

   subroutine write_C16P_5D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of complex numbers, rank 5: a compound of two reals, `r` and `i`, as h5py writes them.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   complex(R16P),     intent(in)            :: x(:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, complex_element(storage_size(1._R16P) / 8), &
                                                              shape_of(shape(x, kind=I8P)), &
                                                              complex_bytes_R16P(reshape(x, [size(x)])), &
                                                              failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_C16P_5D

   subroutine write_C16P_6D(self, path, x, error, attribute, compression)
   !< Write a dataset, or an attribute, of complex numbers, rank 6: a compound of two reals, `r` and `i`, as h5py writes them.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   complex(R16P),     intent(in)            :: x(:,:,:,:,:,:) !< Its values.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call self%writer%write_elements(path, complex_element(storage_size(1._R16P) / 8), &
                                                              shape_of(shape(x, kind=I8P)), &
                                                              complex_bytes_R16P(reshape(x, [size(x)])), &
                                                              failure, attribute, compression)
   call conclude(failure, error)
   endsubroutine write_C16P_6D

#endif

   subroutine complex_source(self, path, real_kind, rank, source, error, attribute, convert)
   !< Find complex numbers, and make their parts the reals of a first dimension of 2: their kind and rank checked.
   class(hdf5_file),  intent(inout)        :: self      !< The file.
   character(*),      intent(in)           :: path      !< Path of the object.
   character(*),      intent(in)           :: real_kind !< Kind of the parts asked.
   integer(I4P),      intent(in)           :: rank      !< Rank asked.
   type(data_source), intent(out)          :: source    !< The data.
   type(hdf5_error),  intent(inout)        :: error     !< The error.
   character(*),      intent(in), optional :: attribute !< Name of the attribute.
   logical,           intent(in), optional :: convert   !< Parts narrower are read too.

   call self%prepare(path, '', -1_I4P, source, error, attribute)
   if (error%failed()) return
   if (source%element%name(1:1) /= 'C') then
      call error%set(HDF5_ERROR_KIND, trim(path)//' is '//trim(source%element%name)//', not complex')
      return
   endif
   call flatten_source(self%context, source, error, parts=.true.)
   if (error%failed()) return
   if (.not.is_readable_as(source%element%name, real_kind, convert)) then
      call error%set(HDF5_ERROR_KIND, trim(path)//' is complex of '//trim(source%element%name)//', not of '//real_kind// &
                     kind_hint(source%element%name, real_kind))
   elseif (source%shape%rank /= rank + 1_I4P) then
      call error%set(HDF5_ERROR_RANK, trim(path)//' has rank '//text_of(int(source%shape%rank - 1_I4P, I8P))//', not '// &
                     text_of(int(rank, I8P)))
   endif
   endsubroutine complex_source

   pure function complex_element(width) result(element)
   !< Return what an element of complex numbers is: a compound of two IEEE reals of a width, `r` and `i`, as h5py writes them
   !< (version 3).
   integer(I4P), intent(in) :: width   !< Bytes of a part.
   type(element_type)       :: element !< What an element is.
   type(element_type)       :: part    !< What a part is.
   type(byte_writer)        :: w       !< The message.

   part%name = 'R'//merge('4P ', '8P ', width == 4)
   if (width == 16) part%name = 'R16P'
   part%n = int(width, I8P)
   call w%put(54_I8P, 1)                   ! version 3, class 6: compound
   call w%put(2_I8P, 3)                    ! two members
   call w%put(2_I8P * width, 4)
   call w%put_text('r'//achar(0))
   call w%put(0_I8P, merge(1, 2, 2 * width < 256)) ! its place: the bytes that hold the size of the compound
   call encode_type(w, part)
   call w%put_text('i'//achar(0))
   call w%put(int(width, I8P), merge(1, 2, 2 * width < 256))
   call encode_type(w, part)
   element%name = 'C'//part%name(2:)
   element%n = 2_I8P * width
   element%is_known = .true.
   element%is_derived = .true.
   allocate(element%message(w%n)) ! allocated first: nvfortran 26.9 does not allocate a component of a result on assignment
   element%message = w%b(1:w%n)
   endfunction complex_element

   pure function complex_bytes_R4P(x) result(bytes)
   !< Return the bytes of complex numbers, little-endian: each the real part, then the imaginary one.
   complex(R4P), intent(in) :: x(:) !< The numbers.
   integer(I1P)             :: bytes(storage_size(x) / 8 * size(x)) !< Their bytes.
   real(R4P)                      :: parts(2 * size(x)) !< The parts.
   integer(I8P)             :: i, w !< Counter, bytes of a part.
   integer(I1P)             :: b(storage_size(x) / 16) !< The bytes of a part.

   w = storage_size(x) / 16
   do i = 1_I8P, size(x, kind=I8P)
      parts(2*i-1) = real(x(i), R4P)
      parts(2*i) = aimag(x(i))
   enddo
   do i = 1_I8P, 2_I8P * size(x, kind=I8P)
      b = transfer(parts(i), b)
      if (.not.is_host_little()) b = b(w:1:-1)
      bytes((i-1)*w+1:i*w) = b
   enddo
   endfunction complex_bytes_R4P

   pure function complex_bytes_R8P(x) result(bytes)
   !< Return the bytes of complex numbers, little-endian: each the real part, then the imaginary one.
   complex(R8P), intent(in) :: x(:) !< The numbers.
   integer(I1P)             :: bytes(storage_size(x) / 8 * size(x)) !< Their bytes.
   real(R8P)                      :: parts(2 * size(x)) !< The parts.
   integer(I8P)             :: i, w !< Counter, bytes of a part.
   integer(I1P)             :: b(storage_size(x) / 16) !< The bytes of a part.

   w = storage_size(x) / 16
   do i = 1_I8P, size(x, kind=I8P)
      parts(2*i-1) = real(x(i), R8P)
      parts(2*i) = aimag(x(i))
   enddo
   do i = 1_I8P, 2_I8P * size(x, kind=I8P)
      b = transfer(parts(i), b)
      if (.not.is_host_little()) b = b(w:1:-1)
      bytes((i-1)*w+1:i*w) = b
   enddo
   endfunction complex_bytes_R8P
#ifdef PENF_R16P

   pure function complex_bytes_R16P(x) result(bytes)
   !< Return the bytes of complex numbers, little-endian: each the real part, then the imaginary one.
   complex(R16P), intent(in) :: x(:) !< The numbers.
   integer(I1P)             :: bytes(storage_size(x) / 8 * size(x)) !< Their bytes.
   real(R16P)                      :: parts(2 * size(x)) !< The parts.
   integer(I8P)             :: i, w !< Counter, bytes of a part.
   integer(I1P)             :: b(storage_size(x) / 16) !< The bytes of a part.

   w = storage_size(x) / 16
   do i = 1_I8P, size(x, kind=I8P)
      parts(2*i-1) = real(x(i), R16P)
      parts(2*i) = aimag(x(i))
   enddo
   do i = 1_I8P, 2_I8P * size(x, kind=I8P)
      b = transfer(parts(i), b)
      if (.not.is_host_little()) b = b(w:1:-1)
      bytes((i-1)*w+1:i*w) = b
   enddo
   endfunction complex_bytes_R16P
#endif

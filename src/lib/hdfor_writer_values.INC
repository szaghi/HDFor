
   ! HDFor, the writes of a file, for one kind (VARTYPE, KIND_NAME)
   subroutine WRITER_WRITE(self, path, shape_, x, n, error, attribute)
   !< Write a dataset, or an attribute, little-endian.
   class(hdf5_writer), intent(inout)        :: self      !< The file.
   character(*),       intent(in)           :: path      !< Path of the object.
   type(data_shape),   intent(in)           :: shape_    !< Shape of the array.
   integer(I8P),       intent(in)           :: n         !< Its elements.
   VARTYPE,            intent(in)           :: x(n)      !< The array.
   type(hdf5_error),   intent(inout)        :: error     !< The error.
   character(*),       intent(in), optional :: attribute !< Name of the attribute.
   type(element_type)                       :: element   !< What an element is.
   integer(I1P), allocatable                :: bytes(:)  !< The bytes of an attribute.
   VARTYPE, allocatable                     :: y(:)      !< The elements, little-endian.
   integer(I8P)                             :: address   !< Address of the data.
   integer(I8P)                             :: i         !< Counter.

   if (error%failed()) return
   element%name = KIND_NAME
   element%n = storage_size(x, kind=I8P) / 8_I8P
   if (present(attribute)) then
      if (n > MESSAGE_MAX) then ! refused before its bytes are copied
         call error%set(HDF5_ERROR_ARGUMENT, 'the attribute '//trim(attribute)//' takes more than '// &
                        text_of(MESSAGE_MAX)//' bytes')
         return
      endif
      allocate(y(n), bytes(n*element%n))
      y = x
      if (.not.is_host_little()) call swap_bytes(y, n)
      do i = 1_I8P, n
         bytes((i-1)*element%n+1:i*element%n) = transfer(y(i:i), bytes(1:0), int(element%n, I4P))
      enddo
      call self%add_attribute(path, attribute, element, shape_, bytes, error)
      return
   endif
   call self%add_dataset(path, element, shape_, address, error)
   if (error%failed() .or. n == 0_I8P) return
   if (is_host_little()) then
      call self%store%STORE_WRITE(address, x, n, error)
   else
      allocate(y(n))
      y = x
      call swap_bytes(y, n)
      call self%store%STORE_WRITE(address, y, n, error)
   endif
   endsubroutine WRITER_WRITE
#undef KIND_NAME
#undef VARTYPE
#undef WRITER_WRITE
#undef STORE_WRITE

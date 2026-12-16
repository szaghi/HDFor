
   ! HDFor, the data of a source into an array, for one kind (VARTYPE)
   subroutine SOURCE_VALUES(context, source, x, n, error)
   !< Read the data of a source into an array of the same kind and as many elements.
   type(hdf5_context), intent(inout) :: context !< The file.
   type(data_source),  intent(in)    :: source  !< The data.
   integer(I8P),       intent(in)    :: n       !< Elements.
   VARTYPE,            intent(inout) :: x(n)    !< The array.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   integer(I8P)                      :: width   !< Bytes of an element.
   VARTYPE                           :: one(1)  !< An element: an array, for LFortran (lfortran/lfortran#16259).
   integer(I8P)                      :: i       !< Counter.

   if (n == 0_I8P .or. error%failed()) return
   width = source%element%n
   if (source%layout == IN_MEMORY) then
      if (size(source%bytes, kind=I8P) / width < n) then
         call error%set(HDF5_ERROR_FORMAT, 'damaged file: fewer data than the shape tells')
         return
      endif
      do i = 1_I8P, n
         one = transfer(source%bytes((i-1)*width+1:i*width), one)
         x(i) = one(1)
      enddo
   elseif (source%address == UNDEFINED_ADDRESS) then
      if (allocated(source%fill)) then
         one = transfer(source%fill, one)
         x(1) = one(1)
      else
         x(1) = 0
      endif
      do i = 2_I8P, n
         x(i) = x(1)
      enddo
   else
      call context%store%STORE_READ(context%base + source%address, x, n, error)
      if (error%failed()) return
   endif
   if (source%element%is_big .eqv. is_host_little()) call swap_bytes(x, n)
   endsubroutine SOURCE_VALUES
#undef VARTYPE
#undef SOURCE_VALUES
#undef STORE_READ

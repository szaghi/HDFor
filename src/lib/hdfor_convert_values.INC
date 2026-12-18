   ! HDFor, the data of a source into an array of one kind (VARTYPE, KIND_NAME; IS_INTEGER 1 or 0), converted from the
   ! file's kind if it is another (szaghi/HDFor#4, D5): the values are read in their own kind, then converted one by one;
   ! a value that does not fit, or a NaN into an integer, is an error, and the array is then left in part converted.
   ! Unsigned integers (D6) are read as the signed integers of their width, then taken as the unsigned values of their bits;
   ! one of 8 bytes above huge(I8P) is an error. Reals of 2 bytes are read exactly into R8P, then converted; those of 16
   ! bytes are rounded into R8P (one above its range an error), then converted: they are read whole, not by boxes.
   subroutine CONVERTED_VALUES(context, source, x, n, error)
   !< Read the data of a source into an array of this kind and as many elements, converted from the file's kind.
   type(hdf5_context), intent(inout) :: context !< The file.
   type(data_source),  intent(in)    :: source  !< The data.
   integer(I8P),       intent(in)    :: n       !< Elements.
   VARTYPE,            intent(inout) :: x(n)    !< The array.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   integer(I1P), allocatable         :: i1(:)   !< The values, kind I1P.
   integer(I2P), allocatable         :: i2(:)   !< The values, kind I2P.
   integer(I4P), allocatable         :: i4(:)   !< The values, kind I4P.
   integer(I8P), allocatable         :: i8(:)   !< The values, kind I8P.
   real(R4P),    allocatable         :: r4(:)   !< The values, kind R4P.
   real(R8P),    allocatable         :: r8(:)   !< The values, kind R8P.

   if (error%failed()) return
   if (trim(source%element%name) == KIND_NAME) then ! its own kind: read as it is
      call SOURCE_VALUES(context, source, x, n, error)
      return
   endif
   select case(trim(source%element%name))
   case('I1P')
      allocate(i1(n))
      call source_values_I1P(context, source, i1, n, error)
      if (.not.error%failed()) call CONVERT_INTEGERS(int(i1, I8P), x, n, error)
   case('I2P')
      allocate(i2(n))
      call source_values_I2P(context, source, i2, n, error)
      if (.not.error%failed()) call CONVERT_INTEGERS(int(i2, I8P), x, n, error)
   case('I4P')
      allocate(i4(n))
      call source_values_I4P(context, source, i4, n, error)
      if (.not.error%failed()) call CONVERT_INTEGERS(int(i4, I8P), x, n, error)
   case('I8P')
      allocate(i8(n))
      call source_values_I8P(context, source, i8, n, error)
      if (.not.error%failed()) call CONVERT_INTEGERS(i8, x, n, error)
   case('U1P')
      allocate(i1(n))
      call source_values_I1P(context, source, i1, n, error)
      if (.not.error%failed()) call CONVERT_INTEGERS(iand(int(i1, I8P), 255_I8P), x, n, error)
   case('U2P')
      allocate(i2(n))
      call source_values_I2P(context, source, i2, n, error)
      if (.not.error%failed()) call CONVERT_INTEGERS(iand(int(i2, I8P), 65535_I8P), x, n, error)
   case('U4P')
      allocate(i4(n))
      call source_values_I4P(context, source, i4, n, error)
      if (.not.error%failed()) call CONVERT_INTEGERS(iand(int(i4, I8P), 4294967295_I8P), x, n, error)
   case('U8P')
      allocate(i8(n))
      call source_values_I8P(context, source, i8, n, error)
      if (.not.error%failed()) call check_unsigned(i8, n, KIND_NAME, error)
      if (.not.error%failed()) call CONVERT_INTEGERS(i8, x, n, error)
   case('R2P')
      allocate(i2(n))
      call source_values_I2P(context, source, i2, n, error)
      if (.not.error%failed()) call CONVERT_REALS(half_value(i2), x, n, error)
   case('R16P')
      allocate(r8(n))
      call quad_values(context, source, r8, n, KIND_NAME, error)
      if (.not.error%failed()) call CONVERT_REALS(r8, x, n, error)
   case('R4P')
      allocate(r4(n))
      call source_values_R4P(context, source, r4, n, error)
      if (.not.error%failed()) call CONVERT_REALS(real(r4, R8P), x, n, error)
   case('R8P')
      allocate(r8(n))
      call source_values_R8P(context, source, r8, n, error)
      if (.not.error%failed()) call CONVERT_REALS(r8, x, n, error)
   case default
      call error%set(HDF5_ERROR_KIND, trim(source%element%name)//' is not read as '//KIND_NAME)
   endselect
   endsubroutine CONVERTED_VALUES

   subroutine CONVERTED_BOX(context, source, box, x, error)
   !< Read a box of the data of a source into an array of this kind, converted from the file's kind.
   type(hdf5_context), intent(inout) :: context  !< The file.
   type(data_source),  intent(in)    :: source   !< The data.
   type(data_box),     intent(in)    :: box      !< The box.
   VARTYPE,            intent(inout) :: x(box%n) !< The array.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   integer(I1P), allocatable         :: i1(:)    !< The values, kind I1P.
   integer(I2P), allocatable         :: i2(:)    !< The values, kind I2P.
   integer(I4P), allocatable         :: i4(:)    !< The values, kind I4P.
   integer(I8P), allocatable         :: i8(:)    !< The values, kind I8P.
   real(R4P),    allocatable         :: r4(:)    !< The values, kind R4P.
   real(R8P),    allocatable         :: r8(:)    !< The values, kind R8P.

   if (error%failed()) return
   if (trim(source%element%name) == KIND_NAME) then ! its own kind: read as it is
      call BOX_VALUES(context, source, box, x, error)
      return
   endif
   select case(trim(source%element%name))
   case('I1P')
      allocate(i1(box%n))
      call box_values_I1P(context, source, box, i1, error)
      if (.not.error%failed()) call CONVERT_INTEGERS(int(i1, I8P), x, box%n, error)
   case('I2P')
      allocate(i2(box%n))
      call box_values_I2P(context, source, box, i2, error)
      if (.not.error%failed()) call CONVERT_INTEGERS(int(i2, I8P), x, box%n, error)
   case('I4P')
      allocate(i4(box%n))
      call box_values_I4P(context, source, box, i4, error)
      if (.not.error%failed()) call CONVERT_INTEGERS(int(i4, I8P), x, box%n, error)
   case('I8P')
      allocate(i8(box%n))
      call box_values_I8P(context, source, box, i8, error)
      if (.not.error%failed()) call CONVERT_INTEGERS(i8, x, box%n, error)
   case('U1P')
      allocate(i1(box%n))
      call box_values_I1P(context, source, box, i1, error)
      if (.not.error%failed()) call CONVERT_INTEGERS(iand(int(i1, I8P), 255_I8P), x, box%n, error)
   case('U2P')
      allocate(i2(box%n))
      call box_values_I2P(context, source, box, i2, error)
      if (.not.error%failed()) call CONVERT_INTEGERS(iand(int(i2, I8P), 65535_I8P), x, box%n, error)
   case('U4P')
      allocate(i4(box%n))
      call box_values_I4P(context, source, box, i4, error)
      if (.not.error%failed()) call CONVERT_INTEGERS(iand(int(i4, I8P), 4294967295_I8P), x, box%n, error)
   case('U8P')
      allocate(i8(box%n))
      call box_values_I8P(context, source, box, i8, error)
      if (.not.error%failed()) call check_unsigned(i8, box%n, KIND_NAME, error)
      if (.not.error%failed()) call CONVERT_INTEGERS(i8, x, box%n, error)
   case('R2P')
      allocate(i2(box%n))
      call box_values_I2P(context, source, box, i2, error)
      if (.not.error%failed()) call CONVERT_REALS(half_value(i2), x, box%n, error)
   case('R4P')
      allocate(r4(box%n))
      call box_values_R4P(context, source, box, r4, error)
      if (.not.error%failed()) call CONVERT_REALS(real(r4, R8P), x, box%n, error)
   case('R8P')
      allocate(r8(box%n))
      call box_values_R8P(context, source, box, r8, error)
      if (.not.error%failed()) call CONVERT_REALS(r8, x, box%n, error)
   case default
      call error%set(HDF5_ERROR_KIND, trim(source%element%name)//' is not read as '//KIND_NAME)
   endselect
   endsubroutine CONVERTED_BOX

   subroutine CONVERT_INTEGERS(v, x, n, error)
   !< Convert integers into this kind; one that does not fit is an error.
   integer(I8P),     intent(in)    :: n     !< Elements.
   integer(I8P),     intent(in)    :: v(n)  !< The values.
   VARTYPE,          intent(inout) :: x(n)  !< The array.
   type(hdf5_error), intent(inout) :: error !< The error.
   integer(I8P)                    :: i     !< Counter.

#if IS_INTEGER
   do i = 1_I8P, n
      if (v(i) > int(huge(x), I8P) .or. v(i) < -int(huge(x), I8P) - 1_I8P) then
         call error%set(HDF5_ERROR_KIND, 'the value '//text_of(v(i))//' does not fit in '//KIND_NAME)
         return
      endif
      x(i) = int(v(i), kind(x))
   enddo
#else
   do i = 1_I8P, n
      x(i) = real(v(i), kind(x))
   enddo
#endif
   endsubroutine CONVERT_INTEGERS

   subroutine CONVERT_REALS(v, x, n, error)
   !< Convert reals into this kind: into an integer toward zero; one that does not fit, or a NaN into an integer, is an error.
   integer(I8P),     intent(in)    :: n     !< Elements.
   real(R8P),        intent(in)    :: v(n)  !< The values.
   VARTYPE,          intent(inout) :: x(n)  !< The array.
   type(hdf5_error), intent(inout) :: error !< The error.
   real(R8P)                       :: t     !< A value toward zero.
   character(32)                   :: text  !< A value, written.
   integer(I8P)                    :: i     !< Counter.

   do i = 1_I8P, n
#if IS_INTEGER
      if (ieee_is_nan(v(i))) then
         call error%set(HDF5_ERROR_KIND, 'a NaN does not fit in '//KIND_NAME)
         return
      endif
      t = aint(v(i))
      if (t >= 2._R8P**(bit_size(x) - 1) .or. t < -2._R8P**(bit_size(x) - 1)) then ! powers of 2: exact
         write(text, '(ES25.16E3)') v(i)
         call error%set(HDF5_ERROR_KIND, 'the value '//trim(adjustl(text))//' does not fit in '//KIND_NAME)
         return
      endif
      x(i) = int(t, kind(x))
#else
      if (ieee_is_finite(v(i))) then ! a NaN is not compared: the comparison would raise the invalid flag
         if (abs(v(i)) > real(huge(x), R8P)) then
            write(text, '(ES25.16E3)') v(i)
            call error%set(HDF5_ERROR_KIND, 'the value '//trim(adjustl(text))//' does not fit in '//KIND_NAME)
            return
         endif
      endif
      t = v(i)
      x(i) = real(t, kind(x))
#endif
   enddo
   endsubroutine CONVERT_REALS
#undef VARTYPE
#undef KIND_NAME
#undef IS_INTEGER
#undef SOURCE_VALUES
#undef BOX_VALUES
#undef CONVERTED_VALUES
#undef CONVERTED_BOX
#undef CONVERT_INTEGERS
#undef CONVERT_REALS

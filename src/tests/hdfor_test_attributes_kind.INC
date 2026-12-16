
   ! HDFor test, the attributes of a kind (VARTYPE, KIND_NAME)
   subroutine TEST_ATTRIBUTE(f)
   !< Read the attributes of a kind: a value, little-endian, and an array of rank 2, big-endian.
   type(hdf5_file), intent(inout) :: f      !< The file.
   type(hdf5_error)               :: error  !< The error.
   VARTYPE                        :: x      !< A value.
   VARTYPE                        :: y(3,2) !< Values.
   VARTYPE                        :: z(3,2) !< The values expected.
   integer(I4P)                   :: j      !< Counter.

   do j = 0, 5
      z(1+mod(j, 3),1+j/3) = VALUE_OF(j)
   enddo
   call f%read('/attributes', x, error, attribute=KIND_NAME//'_0')
   call check(.not.error%failed() .and. all([x] == z(1:1,1)), KIND_NAME//'_0 '//trim(error%message))
   call f%read('/attributes', y, error, attribute=KIND_NAME//'_2')
   call check(.not.error%failed() .and. all(y == z), KIND_NAME//'_2 '//trim(error%message))
   endsubroutine TEST_ATTRIBUTE
#undef KIND_NAME
#undef VARTYPE
#undef TEST_ATTRIBUTE
#undef VALUE_OF

   ! HDFor test, a dataset of a kind (VARTYPE, KIND_NAME, VALUES_OF) that grows, read whole and by boxes
   subroutine READ_KIND(f, path)
   !< Read a dataset of shape (7,10) whole, and two boxes of it, and compare them with the values of the reference files.
   type(hdf5_file), intent(inout) :: f       !< The file.
   character(*),    intent(in)    :: path    !< Path of the dataset.
   type(hdf5_dataset)             :: d       !< The dataset.
   type(hdf5_error)               :: error   !< The error.
   VARTYPE, allocatable           :: x(:,:)  !< The dataset.
   VARTYPE                        :: y(3,4)  !< A box.
   integer(I8P)                   :: i, j    !< Counters.
   logical                        :: is_right !< The values are right.

   call f%read_allocatable(path, x, error)
   is_right = .not.error%failed()
   if (is_right) is_right = all(shape(x) == [7, 10]) .and. all(reshape(x, [70]) == VALUES_OF([(i, i=0_I8P, 69_I8P)]))
   d = f%dataset(path, error)
   call f%read(d, y, error, start=[3_I8P, 5_I8P])
   is_right = is_right .and. .not.error%failed()
   do i = 1_I8P, 4_I8P
      do j = 1_I8P, 3_I8P
         is_right = is_right .and. all(y(j:j,i) == VALUES_OF([(i + 3_I8P) * 7_I8P + j + 1_I8P]))
      enddo
   enddo
   call check(is_right, path//' '//trim(error%message))
   endsubroutine READ_KIND
#undef KIND_NAME
#undef VARTYPE
#undef READ_KIND
#undef VALUES_OF

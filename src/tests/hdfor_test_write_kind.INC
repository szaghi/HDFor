
   ! HDFor test, the writes of a kind (VARTYPE, KIND_NAME), every rank
   subroutine WRITE_KIND(f, group)
   !< Write datasets of a kind, of rank 0 to 7, and attributes of the first.
   type(hdf5_file), intent(inout) :: f     !< The file.
   character(*),    intent(in)    :: group !< Group of the datasets.
   type(hdf5_error)               :: error !< The error.
   logical                        :: is_right !< Every write succeeded.

   call f%write(group//KIND_NAME//'_0', VALUE_OF(0), error)
   is_right = .not.error%failed()
   call f%write(group//KIND_NAME//'_1', reshape(EXPECTED(2), [2]), error)
   is_right = is_right .and. .not.error%failed()
   call f%write(group//KIND_NAME//'_2', reshape(EXPECTED(6), [3,2]), error)
   is_right = is_right .and. .not.error%failed()
   call f%write(group//KIND_NAME//'_3', reshape(EXPECTED(24), [4,3,2]), error)
   is_right = is_right .and. .not.error%failed()
   call f%write(group//KIND_NAME//'_4', reshape(EXPECTED(48), [2,4,3,2]), error)
   is_right = is_right .and. .not.error%failed()
   call f%write(group//KIND_NAME//'_5', reshape(EXPECTED(48), [1,2,4,3,2]), error)
   is_right = is_right .and. .not.error%failed()
   call f%write(group//KIND_NAME//'_6', reshape(EXPECTED(144), [3,1,2,4,3,2]), error)
   is_right = is_right .and. .not.error%failed()
   call f%write(group//KIND_NAME//'_7', reshape(EXPECTED(288), [2,3,1,2,4,3,2]), error)
   is_right = is_right .and. .not.error%failed()
   call f%write(group//KIND_NAME//'_0', VALUE_OF(0), error, attribute='scalar')
   is_right = is_right .and. .not.error%failed()
   call f%write(group//KIND_NAME//'_0', EXPECTED(7), error, attribute='vector')
   is_right = is_right .and. .not.error%failed()
   call f%write(group//KIND_NAME//'_0', reshape(EXPECTED(6), [3,2]), error, attribute='matrix')
   is_right = is_right .and. .not.error%failed()
   call check(is_right, group//KIND_NAME//' written '//trim(error%message))
   endsubroutine WRITE_KIND

   subroutine READ_KIND(f, group)
   !< Read them back.
   type(hdf5_file), intent(inout) :: f        !< The file.
   character(*),    intent(in)    :: group    !< Group of the datasets.
   type(hdf5_error)               :: error    !< The error.
   logical                        :: is_right !< Every value is right.
   VARTYPE                        :: x0       !< A value.
   VARTYPE, allocatable           :: x1(:) !< Values.
   VARTYPE, allocatable           :: x2(:,:) !< Values.
   VARTYPE, allocatable           :: x3(:,:,:) !< Values.
   VARTYPE, allocatable           :: x4(:,:,:,:) !< Values.
   VARTYPE, allocatable           :: x5(:,:,:,:,:) !< Values.
   VARTYPE, allocatable           :: x6(:,:,:,:,:,:) !< Values.
   VARTYPE, allocatable           :: x7(:,:,:,:,:,:,:) !< Values.

   call f%read(group//KIND_NAME//'_0', x0, error)
   is_right = .not.error%failed() .and. all([x0] == EXPECTED(1))
   call f%read_allocatable(group//KIND_NAME//'_1', x1, error)
   is_right = is_right .and. .not.error%failed()
   if (allocated(x1)) is_right = is_right .and. all(shape(x1) == [2]) .and. &
                         all(reshape(x1, [size(x1)]) == EXPECTED(size(x1)))
   call f%read_allocatable(group//KIND_NAME//'_2', x2, error)
   is_right = is_right .and. .not.error%failed()
   if (allocated(x2)) is_right = is_right .and. all(shape(x2) == [3,2]) .and. &
                         all(reshape(x2, [size(x2)]) == EXPECTED(size(x2)))
   call f%read_allocatable(group//KIND_NAME//'_3', x3, error)
   is_right = is_right .and. .not.error%failed()
   if (allocated(x3)) is_right = is_right .and. all(shape(x3) == [4,3,2]) .and. &
                         all(reshape(x3, [size(x3)]) == EXPECTED(size(x3)))
   call f%read_allocatable(group//KIND_NAME//'_4', x4, error)
   is_right = is_right .and. .not.error%failed()
   if (allocated(x4)) is_right = is_right .and. all(shape(x4) == [2,4,3,2]) .and. &
                         all(reshape(x4, [size(x4)]) == EXPECTED(size(x4)))
   call f%read_allocatable(group//KIND_NAME//'_5', x5, error)
   is_right = is_right .and. .not.error%failed()
   if (allocated(x5)) is_right = is_right .and. all(shape(x5) == [1,2,4,3,2]) .and. &
                         all(reshape(x5, [size(x5)]) == EXPECTED(size(x5)))
   call f%read_allocatable(group//KIND_NAME//'_6', x6, error)
   is_right = is_right .and. .not.error%failed()
   if (allocated(x6)) is_right = is_right .and. all(shape(x6) == [3,1,2,4,3,2]) .and. &
                         all(reshape(x6, [size(x6)]) == EXPECTED(size(x6)))
   call f%read_allocatable(group//KIND_NAME//'_7', x7, error)
   is_right = is_right .and. .not.error%failed()
   if (allocated(x7)) is_right = is_right .and. all(shape(x7) == [2,3,1,2,4,3,2]) .and. &
                         all(reshape(x7, [size(x7)]) == EXPECTED(size(x7)))
   call f%read(group//KIND_NAME//'_0', x0, error, attribute='scalar')
   is_right = is_right .and. .not.error%failed() .and. all([x0] == EXPECTED(1))
   call f%read_allocatable(group//KIND_NAME//'_0', x1, error, attribute='vector')
   is_right = is_right .and. .not.error%failed() .and. size(x1) == 7 .and. all(x1 == EXPECTED(size(x1)))
   call f%read_allocatable(group//KIND_NAME//'_0', x2, error, attribute='matrix')
   is_right = is_right .and. .not.error%failed() .and. all(reshape(x2, [size(x2)]) == EXPECTED(size(x2)))
   call check(is_right, group//KIND_NAME//' read back '//trim(error%message))
   endsubroutine READ_KIND

   pure function EXPECTED(n) result(v)
   !< Return the values of scripts/make_files.py.
   integer(I4P), intent(in) :: n    !< How many.
   VARTYPE                  :: v(n) !< The values.
   integer(I4P)             :: j    !< Counter.

   do j = 1, n
      v(j) = VALUE_OF(j - 1)
   enddo
   endfunction EXPECTED
#undef KIND_NAME
#undef VARTYPE
#undef WRITE_KIND
#undef READ_KIND
#undef EXPECTED
#undef VALUE_OF


   ! HDFor test, the reads of a kind (VARTYPE, KIND_NAME), every rank
   subroutine TEST_KIND(f, group)
   !< Read the datasets of a kind, of rank 0 to 7, into variables of their shape and into allocatable ones.
   type(hdf5_file), intent(inout) :: f     !< The file.
   character(*),    intent(in)    :: group !< Group of the datasets.
   type(hdf5_error)               :: error !< The error.
   VARTYPE                        :: x0    !< A value.
   VARTYPE                        :: x1(2) !< Values.
   VARTYPE, allocatable           :: y1(:) !< Values.
   VARTYPE                        :: x2(3,2) !< Values.
   VARTYPE, allocatable           :: y2(:,:) !< Values.
   VARTYPE                        :: x3(4,3,2) !< Values.
   VARTYPE, allocatable           :: y3(:,:,:) !< Values.
   VARTYPE                        :: x4(2,4,3,2) !< Values.
   VARTYPE, allocatable           :: y4(:,:,:,:) !< Values.
   VARTYPE                        :: x5(1,2,4,3,2) !< Values.
   VARTYPE, allocatable           :: y5(:,:,:,:,:) !< Values.
   VARTYPE                        :: x6(3,1,2,4,3,2) !< Values.
   VARTYPE, allocatable           :: y6(:,:,:,:,:,:) !< Values.
   VARTYPE                        :: x7(2,3,1,2,4,3,2) !< Values.
   VARTYPE, allocatable           :: y7(:,:,:,:,:,:,:) !< Values.

   x0 = 99
   call f%read(group//KIND_NAME//'_0', x0, error)
   call check(.not.error%failed() .and. all([x0] == EXPECTED(1)), group//KIND_NAME//'_0 '//trim(error%message))
   x1 = 99
   call f%read(group//KIND_NAME//'_1', x1, error)
   call check(.not.error%failed(), group//KIND_NAME//'_1 '//trim(error%message))
   call check(all(reshape(x1, [size(x1)]) == EXPECTED(size(x1))), group//KIND_NAME//'_1 values')
   call f%read_allocatable(group//KIND_NAME//'_1', y1, error)
   call check(.not.error%failed(), group//KIND_NAME//'_1 allocatable '//trim(error%message))
   if (allocated(y1)) then
      call check(all(shape(y1) == shape(x1)), group//KIND_NAME//'_1 shape')
      call check(all(reshape(y1, [size(y1)]) == EXPECTED(size(y1))), group//KIND_NAME//'_1 allocatable values')
   endif
   x2 = 99
   call f%read(group//KIND_NAME//'_2', x2, error)
   call check(.not.error%failed(), group//KIND_NAME//'_2 '//trim(error%message))
   call check(all(reshape(x2, [size(x2)]) == EXPECTED(size(x2))), group//KIND_NAME//'_2 values')
   call f%read_allocatable(group//KIND_NAME//'_2', y2, error)
   call check(.not.error%failed(), group//KIND_NAME//'_2 allocatable '//trim(error%message))
   if (allocated(y2)) then
      call check(all(shape(y2) == shape(x2)), group//KIND_NAME//'_2 shape')
      call check(all(reshape(y2, [size(y2)]) == EXPECTED(size(y2))), group//KIND_NAME//'_2 allocatable values')
   endif
   x3 = 99
   call f%read(group//KIND_NAME//'_3', x3, error)
   call check(.not.error%failed(), group//KIND_NAME//'_3 '//trim(error%message))
   call check(all(reshape(x3, [size(x3)]) == EXPECTED(size(x3))), group//KIND_NAME//'_3 values')
   call f%read_allocatable(group//KIND_NAME//'_3', y3, error)
   call check(.not.error%failed(), group//KIND_NAME//'_3 allocatable '//trim(error%message))
   if (allocated(y3)) then
      call check(all(shape(y3) == shape(x3)), group//KIND_NAME//'_3 shape')
      call check(all(reshape(y3, [size(y3)]) == EXPECTED(size(y3))), group//KIND_NAME//'_3 allocatable values')
   endif
   x4 = 99
   call f%read(group//KIND_NAME//'_4', x4, error)
   call check(.not.error%failed(), group//KIND_NAME//'_4 '//trim(error%message))
   call check(all(reshape(x4, [size(x4)]) == EXPECTED(size(x4))), group//KIND_NAME//'_4 values')
   call f%read_allocatable(group//KIND_NAME//'_4', y4, error)
   call check(.not.error%failed(), group//KIND_NAME//'_4 allocatable '//trim(error%message))
   if (allocated(y4)) then
      call check(all(shape(y4) == shape(x4)), group//KIND_NAME//'_4 shape')
      call check(all(reshape(y4, [size(y4)]) == EXPECTED(size(y4))), group//KIND_NAME//'_4 allocatable values')
   endif
   x5 = 99
   call f%read(group//KIND_NAME//'_5', x5, error)
   call check(.not.error%failed(), group//KIND_NAME//'_5 '//trim(error%message))
   call check(all(reshape(x5, [size(x5)]) == EXPECTED(size(x5))), group//KIND_NAME//'_5 values')
   call f%read_allocatable(group//KIND_NAME//'_5', y5, error)
   call check(.not.error%failed(), group//KIND_NAME//'_5 allocatable '//trim(error%message))
   if (allocated(y5)) then
      call check(all(shape(y5) == shape(x5)), group//KIND_NAME//'_5 shape')
      call check(all(reshape(y5, [size(y5)]) == EXPECTED(size(y5))), group//KIND_NAME//'_5 allocatable values')
   endif
   x6 = 99
   call f%read(group//KIND_NAME//'_6', x6, error)
   call check(.not.error%failed(), group//KIND_NAME//'_6 '//trim(error%message))
   call check(all(reshape(x6, [size(x6)]) == EXPECTED(size(x6))), group//KIND_NAME//'_6 values')
   call f%read_allocatable(group//KIND_NAME//'_6', y6, error)
   call check(.not.error%failed(), group//KIND_NAME//'_6 allocatable '//trim(error%message))
   if (allocated(y6)) then
      call check(all(shape(y6) == shape(x6)), group//KIND_NAME//'_6 shape')
      call check(all(reshape(y6, [size(y6)]) == EXPECTED(size(y6))), group//KIND_NAME//'_6 allocatable values')
   endif
   x7 = 99
   call f%read(group//KIND_NAME//'_7', x7, error)
   call check(.not.error%failed(), group//KIND_NAME//'_7 '//trim(error%message))
   call check(all(reshape(x7, [size(x7)]) == EXPECTED(size(x7))), group//KIND_NAME//'_7 values')
   call f%read_allocatable(group//KIND_NAME//'_7', y7, error)
   call check(.not.error%failed(), group//KIND_NAME//'_7 allocatable '//trim(error%message))
   if (allocated(y7)) then
      call check(all(shape(y7) == shape(x7)), group//KIND_NAME//'_7 shape')
      call check(all(reshape(y7, [size(y7)]) == EXPECTED(size(y7))), group//KIND_NAME//'_7 allocatable values')
   endif
   endsubroutine TEST_KIND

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
#undef TEST_KIND
#undef EXPECTED
#undef VALUE_OF

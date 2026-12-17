   ! HDFor test, boxes of datasets of a kind (VARTYPE, KIND_NAME, VALUES_OF), every rank, in one piece and compressed
   subroutine WRITE_KIND(f)
   !< Declare a dataset of each rank, in one piece and compressed, and write it by boxes: the odd elements of its first dimension,
   !< then the even ones, each in two halves of its last dimension. A rank 2 and a rank 3 dataset are written from arrays of
   !< their rank too.
   type(hdf5_file), intent(inout) :: f        !< The file.
   type(hdf5_dataset)             :: d        !< A dataset.
   type(hdf5_error)               :: error    !< The error.
   VARTYPE                        :: mold     !< The kind.
   VARTYPE, allocatable           :: x2(:,:)  !< A box of rank 2.
   VARTYPE, allocatable           :: x3(:,:,:) !< A box of rank 3.
   integer(I8P)                   :: dims(7)  !< Dimensions of a dataset.
   integer(I8P)                   :: start(7), count(7), stride(7) !< A box.
   character(:), allocatable      :: path     !< Path of a dataset.
   logical                        :: is_right !< Every write succeeded.
   integer(I4P)                   :: r, level, odd, half !< Counters.

   mold = 0
   is_right = .true.
   do level = 0_I4P, 1_I4P
      do r = 1_I4P, 7_I4P
         dims(1:r) = DIMS_OF(r)
         path = '/'//KIND_NAME//'/'//trim(merge('compressed', 'whole     ', level > 0))//'_'//char(48+r)
         call f%declare(path, mold, dims(1:r), error, compression=level)
         is_right = is_right .and. .not.error%failed()
         d = f%dataset(path, error)
         is_right = is_right .and. .not.error%failed()
         do odd = 1_I4P, 2_I4P
            do half = 1_I4P, 2_I4P
               start(1:r) = 1_I8P
               count(1:r) = dims(1:r)
               stride(1:r) = 1_I8P
               start(1) = odd
               stride(1) = 2_I8P
               count(1) = (dims(1) - odd + 2_I8P) / 2_I8P
               if (r > 1_I4P) then
                  count(r) = dims(r) / 2_I8P
                  if (half == 2_I4P) then
                     start(r) = count(r) + 1_I8P
                     count(r) = dims(r) - count(r)
                  endif
               elseif (half == 2_I4P) then
                  cycle
               endif
               if (product(count(1:r)) == 0_I8P) cycle
               call f%write(d, VALUES_OF(box_index(dims(1:r), start(1:r), count(1:r), stride(1:r))), error, &
                            start=start(1:r), count=count(1:r), stride=stride(1:r))
               is_right = is_right .and. .not.error%failed()
               if (error%failed()) print *, path, ' ', trim(error%message)
            enddo
         enddo
      enddo
      ! arrays of the rank of their dataset, no count: two halves of the last dimension
      path = '/'//KIND_NAME//'/'//trim(merge('compressed', 'whole     ', level > 0))//'_2_array'
      call f%declare(path, mold, [5_I8P, 4_I8P], error, compression=level)
      d = f%dataset(path, error)
      x2 = reshape(VALUES_OF(box_index([5_I8P, 4_I8P], [1_I8P, 1_I8P], [5_I8P, 2_I8P], [1_I8P, 1_I8P])), [5, 2])
      call f%write(d, x2, error)
      is_right = is_right .and. .not.error%failed()
      x2 = reshape(VALUES_OF(box_index([5_I8P, 4_I8P], [1_I8P, 3_I8P], [5_I8P, 2_I8P], [1_I8P, 1_I8P])), [5, 2])
      call f%write(d, x2, error, start=[1_I8P, 3_I8P])
      is_right = is_right .and. .not.error%failed()
      path = '/'//KIND_NAME//'/'//trim(merge('compressed', 'whole     ', level > 0))//'_3_array'
      call f%declare(path, mold, [3_I8P, 4_I8P, 2_I8P], error, compression=level)
      d = f%dataset(path, error)
      x3 = reshape(VALUES_OF(box_index([3_I8P, 4_I8P, 2_I8P], [1_I8P, 1_I8P, 1_I8P], [3_I8P, 4_I8P, 2_I8P], &
                                       [1_I8P, 1_I8P, 1_I8P])), [3, 4, 2])
      call f%write(d, x3, error)
      is_right = is_right .and. .not.error%failed()
   enddo
   call check(is_right, KIND_NAME//' written by boxes')
   endsubroutine WRITE_KIND

   subroutine READ_KIND(f)
   !< Read every dataset whole, and 40 boxes of each, from arrays of rank 1 with a count; and the planes of a rank 3 dataset into
   !< arrays of rank 2, without one.
   type(hdf5_file), intent(inout) :: f        !< The file.
   type(hdf5_dataset)             :: d        !< A dataset.
   type(hdf5_error)               :: error    !< The error.
   VARTYPE, allocatable           :: x(:)     !< A box.
   VARTYPE, allocatable           :: x2(:,:)  !< A plane.
   VARTYPE                        :: x0       !< An element.
   integer(I8P)                   :: dims(7)  !< Dimensions of a dataset.
   integer(I8P)                   :: start(7), count(7), stride(7) !< A box.
   character(:), allocatable      :: path     !< Path of a dataset.
   logical                        :: is_right !< Every box is right.
   integer(I4P)                   :: r, level, b, k, seed !< Counters.

   is_right = .true.
   seed = 12345_I4P
   do level = 0_I4P, 1_I4P
      do r = 1_I4P, 7_I4P
         dims(1:r) = DIMS_OF(r)
         path = '/'//KIND_NAME//'/'//trim(merge('compressed', 'whole     ', level > 0))//'_'//char(48+r)
         d = f%dataset(path, error)
         is_right = is_right .and. .not.error%failed()
         allocate(x(product(dims(1:r))))
         call f%read(d, x, error, count=dims(1:r))
         is_right = is_right .and. .not.error%failed() .and. all(x == VALUES_OF(box_index(dims(1:r), [(1_I8P, k=1, r)], &
                                                                 dims(1:r), [(1_I8P, k=1, r)])))
         deallocate(x)
         do b = 1_I4P, 40_I4P
            do k = 1_I4P, r
               stride(k) = 1_I8P + mod(next(seed), 3_I4P)
               start(k) = 1_I8P + mod(next(seed), int(dims(k), I4P))
               count(k) = 1_I8P + mod(next(seed), int((dims(k) - start(k)) / stride(k) + 1_I8P, I4P))
            enddo
            allocate(x(product(count(1:r))))
            call f%read(d, x, error, start=start(1:r), count=count(1:r), stride=stride(1:r))
            is_right = is_right .and. .not.error%failed() .and. &
                       all(x == VALUES_OF(box_index(dims(1:r), start(1:r), count(1:r), stride(1:r))))
            if (error%failed()) print *, path, ' ', trim(error%message)
            deallocate(x)
         enddo
         call f%read(d, x0, error, start=dims(1:r))
         is_right = is_right .and. .not.error%failed() .and. all([x0] == VALUES_OF([product(dims(1:r)) - 1_I8P]))
      enddo
      path = '/'//KIND_NAME//'/'//trim(merge('compressed', 'whole     ', level > 0))//'_3_array'
      d = f%dataset(path, error)
      allocate(x2(3,4))
      do k = 1_I4P, 2_I4P
         call f%read(d, x2, error, start=[1_I8P, 1_I8P, int(k, I8P)])
         is_right = is_right .and. .not.error%failed() .and. &
                    all(reshape(x2, [12]) == VALUES_OF(box_index([3_I8P, 4_I8P, 2_I8P], [1_I8P, 1_I8P, int(k, I8P)], &
                                                                 [3_I8P, 4_I8P, 1_I8P], [1_I8P, 1_I8P, 1_I8P])))
      enddo
      deallocate(x2)
      path = '/'//KIND_NAME//'/'//trim(merge('compressed', 'whole     ', level > 0))//'_2_array'
      d = f%dataset(path, error)
      allocate(x2(5,4))
      call f%read(d, x2, error)
      is_right = is_right .and. .not.error%failed() .and. &
                 all(reshape(x2, [20]) == VALUES_OF([(int(k, I8P), k=0, 19)]))
      deallocate(x2)
   enddo
   call check(is_right, KIND_NAME//' read by boxes, '//trim(error%message))
   endsubroutine READ_KIND
#undef KIND_NAME
#undef VARTYPE
#undef WRITE_KIND
#undef READ_KIND
#undef VALUES_OF

!< HDFor test: shared datasets compressed, written by boxes from all the ranks.
program hdfor_test_mpi_shared_deflate
!< HDFor test: shared datasets compressed, written by boxes from all the ranks.
!<
!< Every rank writes its boxes of shared datasets declared compressed: boxes that are whole chunks, boxes that cut chunks (a chunk
!< then holds the elements of two ranks or more), one chunk for the whole dataset, chunks across the boxes along another
!< dimension, two boxes a rank, boxes of some ranks only, and a flush between the halves of every box. The same boxes go to the
!< same datasets uncompressed. The file read back, by rank 0 and by every rank its own box: each compressed dataset equal, bit by
!< bit, to its uncompressed twin, and to the values written. A shared dataset compressed that grows is refused, and a box that
!< reaches a chunk complete at a flush is refused on its rank.
!<
!< With HDFOR_TEST_OUTPUT the file goes to that directory and stays there, for scripts/judge.py.
use hdfor
use hdfor_mpi, only : mpi_store
use, intrinsic :: ieee_exceptions, only : ieee_get_halting_mode, ieee_set_halting_mode, ieee_usual
use mpi_f08
use penf, only : I4P, I8P, R8P
implicit none
integer,      parameter   :: CASES = 7      !< Datasets, each in two: compressed and not.
character(:), allocatable :: output         !< Directory of the files.
character(512)            :: argument       !< Value of an environment variable.
logical                   :: is_kept        !< The files stay.
integer                   :: me             !< This rank.
integer                   :: ranks          !< The ranks.
integer(I4P)              :: checks = 0     !< Checks done.
integer(I4P)              :: failures = 0   !< Checks failed.
integer(I4P)              :: all_failures   !< Checks failed, on every rank.
logical                   :: halting(3)     !< The floating-point exceptions that stop the program (debug modes).
integer(I8P)              :: dims(3,CASES)  !< Dimensions of each dataset.
integer(I8P)              :: chunks(3,CASES) !< Dimensions of a chunk; 0 for the default.
character(16)             :: names(CASES)   !< Names of the datasets.

call ieee_get_halting_mode(ieee_usual, halting) ! the MPI library may divide by zero while it starts (hwloc)
call ieee_set_halting_mode(ieee_usual, .false.)
call MPI_Init
call ieee_set_halting_mode(ieee_usual, halting)
call MPI_Comm_rank(MPI_COMM_WORLD, me)
call MPI_Comm_size(MPI_COMM_WORLD, ranks)
call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
is_kept = argument /= ''
output = ''
if (is_kept) output = trim(argument)//'/'
names = [character(16) :: 'aligned', 'across', 'whole', 'rows', 'two_boxes', 'some_ranks', 'flushed']
dims(:,1) = [24_I8P, 10_I8P, 3_I8P * ranks]      ; chunks(:,1) = [24_I8P, 10_I8P, 3_I8P] ! a box: whole chunks
dims(:,2) = [24_I8P, 10_I8P, 3_I8P * ranks]      ; chunks(:,2) = [24_I8P, 10_I8P, 2_I8P] ! chunks across two boxes
dims(:,3) = [24_I8P, 10_I8P, 3_I8P * ranks + 1_I8P] ; chunks(:,3) = 0_I8P                 ! one chunk, every rank in it
dims(:,4) = [24_I8P, int(3 * ranks + 2, I8P), 5_I8P] ; chunks(:,4) = [24_I8P, 4_I8P, 1_I8P] ! boxes along the rows
dims(:,5) = [16_I8P, 6_I8P, 4_I8P * ranks]       ; chunks(:,5) = [16_I8P, 6_I8P, 3_I8P] ! two boxes a rank
dims(:,6) = [16_I8P, 8_I8P, 4_I8P * ranks]       ; chunks(:,6) = [16_I8P, 8_I8P, 2_I8P] ! the first and last ranks only
dims(:,7) = [24_I8P, 10_I8P, 4_I8P * ranks]      ; chunks(:,7) = [24_I8P, 10_I8P, 3_I8P] ! a flush between the halves
call test_shared_deflate(output//'hdfor_written_mpi_shared_deflate.h5')
call test_refused(output//'hdfor_written_mpi_shared_deflate_refused.h5')
call MPI_Allreduce(failures, all_failures, 1, MPI_INTEGER, MPI_SUM, MPI_COMM_WORLD)
if (me == 0 .and. all_failures == 0) print '(A,I0,A,I0,A)', 'hdfor_test_mpi_shared_deflate: ok (', checks, ' checks, ', &
                                            ranks, ' ranks)'
call MPI_Finalize
if (all_failures > 0) error stop 'hdfor_test_mpi_shared_deflate: failed'
contains
   subroutine check(passed, what)
   !< Count a check, and tell which one failed.
   logical,      intent(in) :: passed !< The check holds.
   character(*), intent(in) :: what   !< What is checked.

   checks = checks + 1
   if (passed) return
   failures = failures + 1
   print '(A,I0,A)', 'rank ', me, ' failed: '//what
   endsubroutine check

   subroutine delete(filename)
   !< Delete a file, unless the files are to stay. Rank 0 does it.
   character(*), intent(in) :: filename !< Its name.
   integer(I4P)             :: unit     !< Logical unit.
   integer(I4P)             :: stat     !< Status of the open.

   call MPI_Barrier(MPI_COMM_WORLD)
   if (is_kept .or. me /= 0) return
   open(newunit=unit, file=filename, status='old', iostat=stat)
   if (stat == 0) close(unit, status='delete')
   endsubroutine delete

   pure function value_at(i, j, k, t) result(v)
   !< Return the value of an element of a dataset: smooth, so that it compresses.
   integer(I8P), intent(in) :: i, j, k !< Its indexes, from 1.
   integer,      intent(in) :: t       !< The dataset.
   real(R8P)                :: v       !< Its value.

   v = real(t, R8P) + real(i, R8P) + 100._R8P * real(j, R8P) + 10000._R8P * real(k, R8P)
   endfunction value_at

   subroutine cut(n, part, parts, first, count)
   !< Return the part of a dimension of `n` elements cut in `parts`: its first element, from 1, and its elements (0 if none).
   integer(I8P), intent(in)  :: n            !< Elements of the dimension.
   integer,      intent(in)  :: part, parts  !< The part, from 0, and the parts.
   integer(I8P), intent(out) :: first, count !< Its first element, and its elements.

   first = int(part, I8P) * n / int(parts, I8P) + 1_I8P
   count = int(part + 1, I8P) * n / int(parts, I8P) - first + 1_I8P
   endsubroutine cut

   subroutine boxes_of(t, r, start, count, n)
   !< Return the boxes of a rank in a dataset: their first elements and their elements, each way.
   integer,      intent(in)  :: t            !< The dataset.
   integer,      intent(in)  :: r            !< The rank.
   integer(I8P), intent(out) :: start(3,2)   !< First element of each box, from 1.
   integer(I8P), intent(out) :: count(3,2)   !< Elements of each box.
   integer,      intent(out) :: n            !< Boxes.
   integer(I8P)              :: f, c         !< Part of a dimension.

   n = 1
   start(:,1) = 1_I8P
   count(:,1) = dims(:,t)
   select case(t)
   case(4) ! along the rows
      call cut(dims(2,t), r, ranks, f, c)
      start(2,1) = f
      count(2,1) = c
   case(5) ! two boxes: planes 4r+1:4r+2 and 4r+3:4r+4
      n = 2
      start(:,2) = 1_I8P
      count(:,2) = dims(:,t)
      start(3,1) = 4_I8P * r + 1_I8P
      count(3,1) = 2_I8P
      start(3,2) = 4_I8P * r + 3_I8P
      count(3,2) = 2_I8P
   case(6) ! the first and the last ranks, each half of the planes
      if (r == 0) then
         count(3,1) = dims(3,t) / 2_I8P
      elseif (r == ranks - 1) then
         start(3,1) = dims(3,t) / 2_I8P + 1_I8P
         count(3,1) = dims(3,t) - dims(3,t) / 2_I8P
      else
         n = 0
      endif
   case default ! along the planes
      call cut(dims(3,t), r, ranks, f, c)
      start(3,1) = f
      count(3,1) = c
   endselect
   if (n > 0 .and. any(count(:,1) <= 0_I8P)) n = 0
   endsubroutine boxes_of

   subroutine fill(t, start, count, x)
   !< Return the values of a box of a dataset.
   integer,                intent(in)  :: t        !< The dataset.
   integer(I8P),           intent(in)  :: start(3) !< Its first element, from 1.
   integer(I8P),           intent(in)  :: count(3) !< Its elements.
   real(R8P), allocatable, intent(out) :: x(:,:,:) !< The values.
   integer(I8P)                        :: i, j, k  !< Counters.

   allocate(x(count(1), count(2), count(3)))
   do k = 1_I8P, count(3)
      do j = 1_I8P, count(2)
         do i = 1_I8P, count(1)
            x(i,j,k) = value_at(start(1) + i - 1_I8P, start(2) + j - 1_I8P, start(3) + k - 1_I8P, t)
         enddo
      enddo
   enddo
   endsubroutine fill

   subroutine test_shared_deflate(filename)
   !< Every rank writes its boxes of each dataset, compressed and not; the file read back by rank 0 and by every rank.
   character(*), intent(in)  :: filename   !< Name of the file.
   type(hdf5_file)           :: f          !< The file.
   type(hdf5_dataset)        :: d, e       !< The dataset compressed, and its twin.
   type(hdf5_error)          :: error      !< The error.
   real(R8P),    allocatable :: x(:,:,:)   !< A box.
   real(R8P),    allocatable :: y(:,:,:), z(:,:,:) !< A dataset read: compressed, and not.
   integer(I8P)              :: start(3,2), count(3,2) !< The boxes of a rank.
   integer(I8P)              :: half(3)    !< Half a box.
   integer(I8P)              :: i, j, k    !< Counters.
   integer                   :: t, b, n    !< Counters, boxes.
   logical                   :: is_equal   !< Values are equal.

   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call check(.not.error%failed(), filename//': created '//trim(error%message))
   do t = 1, CASES
      if (all(chunks(:,t) > 0_I8P)) then
         call f%declare('/'//trim(names(t)), 0._R8P, dims(:,t), error, shared=.true., compression=6_I4P, chunk_dims=chunks(:,t))
         call f%declare('/plain_'//trim(names(t)), 0._R8P, dims(:,t), error, shared=.true., chunk_dims=chunks(:,t))
      else
         call f%declare('/'//trim(names(t)), 0._R8P, dims(:,t), error, shared=.true., compression=6_I4P)
         call f%declare('/plain_'//trim(names(t)), 0._R8P, dims(:,t), error, shared=.true.)
      endif
      call check(.not.error%failed(), '/'//trim(names(t))//': declared shared and compressed '//trim(error%message))
   enddo
   do t = 1, CASES
      d = f%dataset('/'//trim(names(t)), error)
      e = f%dataset('/plain_'//trim(names(t)), error)
      call boxes_of(t, me, start, count, n)
      if (t == 7) then ! the first half of the planes of each box, before the flush
         half = count(:,1)
         half(3) = count(3,1) / 2_I8P
         if (n > 0 .and. half(3) > 0_I8P) then
            call fill(t, start(:,1), half, x)
            call f%write(d, x, error, start=start(:,1))
            call f%write(e, x, error, start=start(:,1))
         else
            call f%write(e, [real(R8P) ::], error, start=[1_I8P, 1_I8P, 1_I8P], count=[0_I8P, 0_I8P, 0_I8P]) ! joins them
         endif
         call check(.not.error%failed(), '/'//trim(names(t))//': the first halves written '//trim(error%message))
         cycle
      endif
      do b = 1, max(n, 2)
         if (b <= n) then
            call fill(t, start(:,b), count(:,b), x)
            call f%write(d, x, error, start=start(:,b))
            call check(.not.error%failed(), '/'//trim(names(t))//': a box written '//trim(error%message))
            call f%write(e, x, error, start=start(:,b))
         else ! the writes of the dataset not compressed are collective: a rank with fewer boxes joins them
            call f%write(e, [real(R8P) ::], error, start=[1_I8P, 1_I8P, 1_I8P], count=[0_I8P, 0_I8P, 0_I8P])
         endif
         call check(.not.error%failed(), '/plain_'//trim(names(t))//': a box written '//trim(error%message))
      enddo
   enddo
   call f%flush(error)
   call check(.not.error%failed(), filename//': flushed '//trim(error%message))
   t = 7 ! the second halves
   d = f%dataset('/'//trim(names(t)), error)
   e = f%dataset('/plain_'//trim(names(t)), error)
   call boxes_of(t, me, start, count, n)
   half = count(:,1)
   half(3) = count(3,1) - count(3,1) / 2_I8P
   start(3,1) = start(3,1) + count(3,1) / 2_I8P
   if (n > 0 .and. half(3) > 0_I8P) then
      call fill(t, start(:,1), half, x)
      call f%write(d, x, error, start=start(:,1))
      call check(.not.error%failed(), '/'//trim(names(t))//': the second half written after a flush '//trim(error%message))
      call f%write(e, x, error, start=start(:,1))
   else
      call f%write(e, [real(R8P) ::], error, start=[1_I8P, 1_I8P, 1_I8P], count=[0_I8P, 0_I8P, 0_I8P])
   endif
   call f%close(error)
   call check(.not.error%failed(), filename//': closed by every rank '//trim(error%message))
   call MPI_Barrier(MPI_COMM_WORLD)
   if (me == 0) then ! the whole file, by rank 0 alone
      call f%open(filename, error)
      do t = 1, CASES
         call f%read_allocatable('/'//trim(names(t)), y, error)
         call f%read_allocatable('/plain_'//trim(names(t)), z, error)
         is_equal = .not.error%failed() .and. allocated(y) .and. allocated(z)
         if (is_equal) is_equal = all(shape(y) == shape(z)) .and. all(shape(y, kind=I8P) == dims(:,t))
         if (is_equal) is_equal = all(transfer(y, 0_I8P, size(y)) == transfer(z, 0_I8P, size(z)))
         call check(is_equal, '/'//trim(names(t))//': read equal, bit by bit, to its uncompressed twin '//trim(error%message))
         if (is_equal) then
            do k = 1_I8P, dims(3,t)
               do j = 1_I8P, dims(2,t)
                  do i = 1_I8P, dims(1,t)
                     is_equal = is_equal .and. y(i,j,k) == expected(t, i, j, k)
                  enddo
               enddo
            enddo
            call check(is_equal, '/'//trim(names(t))//': every value as written, zeros where no rank wrote')
         endif
      enddo
      call f%close(error)
   endif
   call f%open(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL)) ! each rank its boxes, all the ranks together
   do t = 1, CASES
      d = f%dataset('/'//trim(names(t)), error)
      call boxes_of(t, me, start, count, n)
      do b = 1, n
         if (allocated(y)) deallocate(y)
         allocate(y(count(1,b), count(2,b), count(3,b)))
         call f%read(d, y, error, start=start(:,b))
         call fill(t, start(:,b), count(:,b), x)
         call check(.not.error%failed() .and. all(transfer(y, 0_I8P, size(y)) == transfer(x, 0_I8P, size(x))), &
                    '/'//trim(names(t))//': a box read back by its rank '//trim(error%message))
      enddo
   enddo
   call f%close(error)
   call delete(filename)
   endsubroutine test_shared_deflate

   function expected(t, i, j, k) result(v)
   !< Return the value an element of a dataset must have: as written, or zero where no rank wrote.
   integer,      intent(in) :: t       !< The dataset.
   integer(I8P), intent(in) :: i, j, k !< The element.
   real(R8P)                :: v       !< Its value.
   integer(I8P)             :: start(3,2), count(3,2) !< The boxes of a rank.
   integer                  :: r, b, n !< Counters, boxes.

   v = 0._R8P
   do r = 0, ranks - 1
      call boxes_of(t, r, start, count, n)
      do b = 1, n
         if (all([i, j, k] >= start(:,b)) .and. all([i, j, k] < start(:,b) + count(:,b))) v = value_at(i, j, k, t)
      enddo
   enddo
   endfunction expected

   subroutine test_refused(filename)
   !< A shared dataset compressed that grows: refused. A box that reaches a chunk complete at a flush: refused on its rank, the
   !< file sound.
   character(*), intent(in) :: filename !< Name of the file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_dataset)       :: d        !< A dataset.
   type(hdf5_error)         :: error    !< The error.
   real(R8P)                :: x(4,1)   !< A box.

   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call f%declare('/grows', 0._R8P, [4_I8P, 0_I8P], error, shared=.true., compression=6_I4P, &
                  max_dims=[4_I8P, HDF5_UNLIMITED])
   call check(error%code == HDF5_ERROR_UNSUPPORTED, 'a shared dataset compressed that grows: '//trim(error%message))
   call f%abandon
   call f%close(error)
   call delete(filename)
   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call f%declare('/once', 0._R8P, [4_I8P, int(ranks, I8P)], error, shared=.true., compression=6_I4P, chunk_dims=[4_I8P, 1_I8P])
   d = f%dataset('/once', error)
   x = real(me, R8P)
   call f%write(d, x, error, start=[1_I8P, int(me + 1, I8P)])
   call f%flush(error)
   call check(.not.error%failed(), 'flushed, every chunk complete '//trim(error%message))
   call f%write(d, x, error, start=[1_I8P, int(me + 1, I8P)])
   call check(error%code == HDF5_ERROR_EXISTS, 'a box that reaches a chunk complete at a flush: '//trim(error%message))
   call f%close(error)
   call check(.not.error%failed(), 'closed after a box refused '//trim(error%message))
   call delete(filename)
   endsubroutine test_refused
endprogram hdfor_test_mpi_shared_deflate

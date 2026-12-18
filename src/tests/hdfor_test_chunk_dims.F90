!< HDFor test: the chunks a dataset is divided in, asked and read back.
program hdfor_test_chunk_dims
!< HDFor test: the chunks a dataset is divided in, asked and read back.
!<
!< `declare(..., chunk_dims=)` divides a dataset in the chunks asked: rows of a dataset that grows (as VTKFortran's
!< `chunk_bytes` asks), a dataset compressed, one element per chunk; `chunk_dims` reads them back, while the file is written
!< and when it is closed; a dataset in one piece has none. Chunks of another layout than HDFor's are refused. With
!< HDFOR_TEST_OUTPUT the file stays in that directory (h5py reads its chunks: scripts/check_kinds.py does not, the test
!< checks them through HDFor).
use hdfor
use penf, only : I4P, I8P, R8P
implicit none
integer(I4P)              :: checks = 0   !< Checks done.
integer(I4P)              :: failures = 0 !< Checks failed.
character(512)            :: argument     !< Value of an environment variable.
character(:), allocatable :: output       !< Directory of the files written.

call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
output = ''
if (argument /= '') output = trim(argument)//'/'
call test_asked(output//'hdfor_written_chunk_dims.h5')
call test_refused(output//'hdfor_written_chunk_dims_refused.h5')
if (argument == '') then
   call delete(output//'hdfor_written_chunk_dims.h5')
   call delete(output//'hdfor_written_chunk_dims_refused.h5')
endif
if (failures > 0) error stop 'hdfor_test_chunk_dims: failed'
print '(A,I0,A)', 'hdfor_test_chunk_dims: ok (', checks, ' checks)'
contains
   subroutine check(passed, what)
   !< Count a check, and tell which one failed.
   logical,      intent(in) :: passed !< The check passed.
   character(*), intent(in) :: what   !< What was checked.

   checks = checks + 1_I4P
   if (.not.passed) then
      failures = failures + 1_I4P
      print '(A)', 'FAILED: '//what
   endif
   endsubroutine check

   subroutine test_asked(filename)
   !< Chunks asked, written, read back.
   character(*), intent(in)  :: filename !< The file.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   type(hdf5_dataset)        :: d        !< A dataset.
   integer(I8P), allocatable :: chunks(:) !< Chunks read.
   real(R8P), allocatable    :: points(:,:) !< Points read.
   integer(I4P), allocatable :: ids(:)   !< Values read.
   integer(I4P)              :: t        !< Counter.

   call f%create(filename, error)
   call f%declare('/Points', 0._R8P, [3_I8P, 0_I8P], error, max_dims=[3_I8P, HDF5_UNLIMITED], chunk_dims=[3_I8P, 2_I8P])
   call f%declare('/packed', 0_I4P, [10_I8P], error, compression=4, chunk_dims=[4_I8P])
   call f%declare('/one', 0_I4P, [0_I8P], error, max_dims=[HDF5_UNLIMITED], chunk_dims=[1_I8P])
   call f%declare('/grid', 0._R8P, [4_I8P, 3_I8P, 0_I8P], error, max_dims=[4_I8P, 3_I8P, HDF5_UNLIMITED], &
                  chunk_dims=[4_I8P, 3_I8P, 5_I8P])
   call check(.not.error%failed(), 'chunks asked '//trim(error%message))
   d = f%dataset('/Points', error)
   do t = 1, 5
      call f%append(d, [real(t, R8P), real(t, R8P) + 0.5_R8P, -real(t, R8P)], error)
   enddo
   call f%write('/packed', [(t, t=1, 10)], error)
   d = f%dataset('/one', error)
   do t = 1, 3
      call f%append(d, t, error)
   enddo
   d = f%dataset('/grid', error)
   call f%append(d, reshape([(real(t, R8P), t=1, 12)], [4, 3]), error)
   call f%write('/plain', [1_I4P, 2_I4P], error)
   call check(.not.error%failed(), 'written in the chunks asked '//trim(error%message))
   call f%chunk_dims('/Points', chunks, error)
   call check(.not.error%failed() .and. same(chunks, [3_I8P, 2_I8P]), 'the chunks of the points, read while written')
   call f%close(error)
   call check(.not.error%failed(), 'closed '//trim(error%message))
   call f%open(filename, error)
   call f%chunk_dims('/Points', chunks, error)
   call check(.not.error%failed() .and. same(chunks, [3_I8P, 2_I8P]), 'the chunks of the points')
   call f%chunk_dims('/packed', chunks, error)
   call check(.not.error%failed() .and. same(chunks, [4_I8P]), 'the chunks of a dataset compressed')
   call f%chunk_dims('/one', chunks, error)
   call check(.not.error%failed() .and. same(chunks, [1_I8P]), 'one element per chunk')
   call f%chunk_dims('/grid', chunks, error)
   call check(.not.error%failed() .and. same(chunks, [4_I8P, 3_I8P, 5_I8P]), 'the chunks of a grid that grows')
   call f%chunk_dims('/plain', chunks, error)
   call check(.not.error%failed() .and. size(chunks) == 0, 'a dataset in one piece has no chunks')
   call f%read_allocatable('/Points', points, error)
   call check(.not.error%failed() .and. all(shape(points) == [3, 5]), 'the points read')
   if (all(shape(points) == [3, 5])) call check(points(2, 5) == 5.5_R8P .and. points(3, 4) == -4._R8P, 'the points, values')
   call f%read_allocatable('/packed', ids, error)
   call check(.not.error%failed() .and. all(ids == [(t, t=1, 10)]), 'the dataset compressed read '//trim(error%message))
   call f%read_allocatable('/one', ids, error)
   call check(.not.error%failed() .and. all(ids == [1, 2, 3]), 'one element per chunk, read '//trim(error%message))
   call f%close(error)
   endsubroutine test_asked

   subroutine test_refused(filename)
   !< Chunks that cannot be: each refused.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.

   call f%create(filename, error)
   call f%declare('/rank', 0_I4P, [4_I8P, 3_I8P], error, chunk_dims=[4_I8P])
   call check(error%code == HDF5_ERROR_ARGUMENT, 'chunks of another rank: '//trim(error%message))
   call f%close(error)
   call f%create(filename, error)
   call f%declare('/zero', 0_I4P, [4_I8P, 3_I8P], error, chunk_dims=[4_I8P, 0_I8P])
   call check(error%code == HDF5_ERROR_ARGUMENT, 'a chunk of no element: '//trim(error%message))
   call f%close(error)
   call f%create(filename, error)
   call f%declare('/layout', 0_I4P, [4_I8P, 3_I8P], error, chunk_dims=[2_I8P, 2_I8P])
   call check(error%code == HDF5_ERROR_UNSUPPORTED, 'chunks of another layout than HDFor writes: '//trim(error%message))
   call f%close(error)
   call f%create(filename, error)
   call f%declare('/large', 0_I4P, [4_I8P, 3_I8P], error, chunk_dims=[4_I8P, 5_I8P])
   call check(error%code == HDF5_ERROR_ARGUMENT, 'a chunk larger than the dataset: '//trim(error%message))
   call f%close(error)
   endsubroutine test_refused

   pure function same(a, b)
   !< Return true if two lists are the same.
   integer(I8P), intent(in) :: a(:), b(:) !< The lists.
   logical                  :: same       !< They are.

   same = size(a) == size(b)
   if (same) same = all(a == b)
   endfunction same

   subroutine delete(filename)
   !< Delete a file.
   character(*), intent(in) :: filename !< The file.
   integer(I4P)             :: unit     !< Logical unit.
   integer(I4P)             :: iostat   !< Status.

   open(newunit=unit, file=filename, status='old', iostat=iostat)
   if (iostat == 0) close(unit, status='delete')
   endsubroutine delete
endprogram hdfor_test_chunk_dims

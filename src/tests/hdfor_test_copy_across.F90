!< HDFor test: copies from another file.
program hdfor_test_copy_across
!< HDFor test: copies from another file.
!<
!< `copy(path, to, error, source=)` copies the object at `path` of another file open to be read: a group with all it holds, as
!< VTKFortran copies the `/VTKHDF` group of a file into a block of a multiblock file (H5Ocopy). A file of HDFor (groups that
!< keep the order of creation, attributes of text and numbers, a dataset in one piece, compressed, growing, a soft link) and the
!< datasets of every kind of a file of the library are copied, read back equal to their sources (scripts/judge.py and h5diff
!< compare them too). Text of variable length is not copied yet. With HDFOR_TEST_OUTPUT the files stay in that directory.
use hdfor
use penf, only : I4P, I8P, R8P
implicit none
character(*), parameter   :: LIBRARY = 'src/tests/files/superblock3.h5' !< A file of the library.
integer(I4P)              :: checks = 0   !< Checks done.
integer(I4P)              :: failures = 0 !< Checks failed.
character(512)            :: argument     !< Value of an environment variable.
character(:), allocatable :: output       !< Directory of the files written.

call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
output = ''
if (argument /= '') output = trim(argument)//'/'
call write_source(output//'hdfor_written_copy_source.h5')
call test_copy(output//'hdfor_written_copy_source.h5', output//'hdfor_written_copy_across.h5')
if (argument == '') then
   call delete(output//'hdfor_written_copy_source.h5')
   call delete(output//'hdfor_written_copy_across.h5')
endif
if (failures > 0) error stop 'hdfor_test_copy_across: failed'
print '(A,I0,A)', 'hdfor_test_copy_across: ok (', checks, ' checks)'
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

   subroutine write_source(filename)
   !< A file as VTKFortran writes one.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   type(hdf5_dataset)       :: d        !< A dataset.
   integer(I4P)             :: t        !< Counter.

   call f%create(filename, error)
   call f%create_group('/VTKHDF', error, track_order=.true.)
   call f%write('/VTKHDF', 'UnstructuredGrid', error, attribute='Type')
   call f%write('/VTKHDF', [2_I8P, 4_I8P], error, attribute='Version')
   call f%write('/VTKHDF/Points', reshape([(real(t, R8P) / 3._R8P, t=1, 30)], [3, 10]), error)
   call f%write('/VTKHDF/Points', 'xyz', error, attribute='Names')
   call f%write('/VTKHDF/CellData/ids', [(t, t=1, 2000)], error, compression=5)
   call f%declare('/VTKHDF/Steps/Values', 0._R8P, [0_I8P], error, max_dims=[HDF5_UNLIMITED], chunk_dims=[3_I8P])
   d = f%dataset('/VTKHDF/Steps/Values', error)
   do t = 1, 7
      call f%append(d, real(t, R8P) * 0.25_R8P, error)
   enddo
   call f%write('/VTKHDF/Steps', 7_I8P, error, attribute='NSteps')
   call f%create_group('/VTKHDF/Assembly/zz', error)
   call f%create_group('/VTKHDF/Assembly/aa', error)
   call f%link('/VTKHDF/Assembly/zz/points', '/VTKHDF/Points', error)
   call f%close(error)
   call check(.not.error%failed(), 'the source written '//trim(error%message))
   endsubroutine write_source

   subroutine test_copy(source, filename)
   !< Copy the source and a file of the library, read the copies.
   character(*), intent(in)  :: source   !< The source.
   character(*), intent(in)  :: filename !< The file of the copies.
   type(hdf5_file)           :: f, g     !< The files.
   type(hdf5_error)          :: error    !< The error.
   real(R8P), allocatable    :: x(:,:), y(:,:), v(:) !< Values read.
   integer(I4P), allocatable :: ids(:)   !< Values read.
   integer(I8P), allocatable :: version(:), chunks(:) !< Values read.
   character(:), allocatable :: list(:), text, target !< Names, texts read.
   integer(I4P)              :: t        !< Counter.

   call g%open(source, error)
   call f%create(filename, error)
   call f%create_group('/VTKHDF', error, track_order=.true.)
   call f%copy('/VTKHDF', '/VTKHDF/Block_1', error, source=g)
   call check(.not.error%failed(), 'a group copied from another file '//trim(error%message))
   call f%copy('/VTKHDF/Points', '/single', error, source=g)
   call check(.not.error%failed(), 'a dataset copied from another file '//trim(error%message))
   call f%copy('/VTKHDF/Points', '/single', error, source=g)
   call check(error%code == HDF5_ERROR_EXISTS, 'a copy where there is one: '//trim(error%message))
   call f%copy('/VTKHDF/nothing', '/none', error, source=g)
   call check(error%code == HDF5_ERROR_NOT_FOUND, 'a copy of nothing: '//trim(error%message))
   call g%close(error)
   call g%open(LIBRARY, error)
   call f%copy('/kinds', '/library', error, source=g)
   call check(.not.error%failed(), 'the kinds of a file of the library copied '//trim(error%message))
   call f%copy('/outside/text_variable', '/text', error, source=g)
   call check(error%code == HDF5_ERROR_UNSUPPORTED, 'text of variable length, not copied yet: '//trim(error%message))
   call g%close(error)
   call f%copy('/VTKHDF/Points', '/closed', error, source=g)
   call check(error%code == HDF5_ERROR_STATE, 'a copy from a file closed: '//trim(error%message))
   call f%names('/VTKHDF/Block_1/Assembly', list, error, order='creation')
   call check(.not.error%failed() .and. size(list) == 2, 'read while written: the assembly copied '//trim(error%message))
   call f%close(error)
   call check(.not.error%failed(), 'closed '//trim(error%message))
   call f%open(filename, error)
   call g%open(source, error)
   call f%read_allocatable('/VTKHDF/Block_1/Points', x, error)
   call g%read_allocatable('/VTKHDF/Points', y, error)
   call check(.not.error%failed() .and. all(shape(x) == shape(y)), 'the points copied '//trim(error%message))
   if (all(shape(x) == shape(y))) call check(all(x == y), 'the points copied, their values')
   call f%read_allocatable('/single', x, error)
   if (all(shape(x) == shape(y))) call check(all(x == y), 'a dataset copied alone, its values')
   call f%read_allocatable('/VTKHDF/Block_1/CellData/ids', ids, error)
   call check(.not.error%failed() .and. all(ids == [(t, t=1, 2000)]), 'a dataset compressed copied '//trim(error%message))
   call f%read_allocatable('/VTKHDF/Block_1/Steps/Values', v, error)
   call check(.not.error%failed() .and. size(v) == 7, 'a dataset that grows copied '//trim(error%message))
   if (size(v) == 7) call check(v(7) == 1.75_R8P, 'a dataset that grows copied, its values')
   call f%chunk_dims('/VTKHDF/Block_1/Steps/Values', chunks, error)
   call check(.not.error%failed() .and. size(chunks) == 1, 'its chunks copied')
   if (size(chunks) == 1) call check(chunks(1) == 3_I8P, 'its chunks copied, as they are')
   call f%read_allocatable('/VTKHDF/Block_1', text, error, attribute='Type')
   call check(.not.error%failed() .and. text == 'UnstructuredGrid', 'an attribute of text of a group copied')
   call f%read_allocatable('/VTKHDF/Block_1', version, error, attribute='Version')
   call check(.not.error%failed() .and. all(version == [2_I8P, 4_I8P]), 'an attribute of numbers of a group copied')
   call f%read_allocatable('/VTKHDF/Block_1/Points', text, error, attribute='Names')
   call check(.not.error%failed() .and. text == 'xyz', 'an attribute of a dataset copied')
   call f%names('/VTKHDF/Block_1/Assembly', list, error, order='creation')
   call check(.not.error%failed() .and. size(list) == 2, 'the order of creation of a group copied '//trim(error%message))
   if (size(list) == 2) call check(list(1) == 'zz' .and. list(2) == 'aa', 'the order of creation copied')
   call f%link_target('/VTKHDF/Block_1/Assembly/zz/points', target, error)
   call check(.not.error%failed() .and. target == '/VTKHDF/Points', 'a soft link copied as it is '//trim(error%message))
   call f%names('/VTKHDF', list, error, order='creation')
   call check(.not.error%failed() .and. size(list) == 1, 'the group the copy went in '//trim(error%message))
   call f%names('/library', list, error)
   call check(.not.error%failed() .and. size(list) == 2, 'the kinds of the library copied, both orders '//trim(error%message))
   call g%close(error)
   call f%close(error)
   endsubroutine test_copy

   subroutine delete(filename)
   !< Delete a file.
   character(*), intent(in) :: filename !< The file.
   integer(I4P)             :: unit     !< Logical unit.
   integer(I4P)             :: iostat   !< Status.

   open(newunit=unit, file=filename, status='old', iostat=iostat)
   if (iostat == 0) close(unit, status='delete')
   endsubroutine delete
endprogram hdfor_test_copy_across

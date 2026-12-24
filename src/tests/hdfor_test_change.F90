!< HDFor test: files that exist, opened to be changed.
program hdfor_test_change
!< HDFor test: files that exist, opened to be changed.
!<
!< Ten files, five written by the HDF5 library (the reference files of scripts/make_files.py: superblocks 0, 2 and 3, groups as
!< symbol tables, compact and dense, soft links, chunks) and five written by HDFor (a tree, a dense group, compressed data, a
!< dataset that grows, text and attributes), each copied, then opened with `action='readwrite'` and changed: a group and a dataset
!< with an attribute added at the root, a dataset added in a group there before, a flush, one more dataset; then read back. The
!< copies before the change stay beside them (`hdfor_original_*.h5`), for scripts/check_change.py, which checks with h5py that
!< every object there before is unchanged. With HDFOR_TEST_OUTPUT the files go to that directory and stay there.
use hdfor
use penf, only : I1P, I4P, I8P, R8P
implicit none
character(*), parameter   :: REFERENCE = 'src/tests/files/' !< The reference files of the library.
character(512)            :: argument     !< Value of an environment variable.
character(:), allocatable :: output       !< Directory of the files.
logical                   :: is_kept      !< The files stay.
integer(I4P)              :: checks = 0   !< Checks done.
integer(I4P)              :: failures = 0 !< Checks failed.

call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
output = './'
is_kept = argument /= ''
if (is_kept) output = trim(argument)//'/'
call from_library('superblock0', '/links', '/kinds/le/R8P_1')
call from_library('superblock2', '/groups/n1000', '/many_attributes')
call from_library('superblock3', '/links', '/many_attributes')
call from_library('chunks_superblock0', '/plain', '/plain/R8P_2')
call from_library('chunks_limits', '/', '/array')
call from_hdfor('tree', '/tree/a', '/tree/a/x')
call from_hdfor('dense', '/many', '/many/d001')
call from_hdfor('compressed', '/', '/packed')
call from_hdfor('grows', '/', '/series')
call from_hdfor('text', '/', '/words')
call follow_scales('scales')
call test_errors
call test_unsigned(output//'hdfor_changed_unsigned.h5')
if (.not.is_kept) call clean
if (failures > 0) error stop 'hdfor_test_change: failed'
print '(A,I0,A)', 'hdfor_test_change: ok (', checks, ' checks)'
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

   subroutine copy(from, to)
   !< Copy a file.
   character(*), intent(in) :: from   !< The file.
   character(*), intent(in) :: to     !< The copy.
   integer(I4P)             :: status !< Exit status of the copy.

   call execute_command_line('cp '//from//' '//to, exitstat=status)
   call check(status == 0_I4P, 'copied: '//from)
   endsubroutine copy

   subroutine from_library(label, group, object)
   !< A reference file of the library, copied twice, one copy changed.
   character(*), intent(in) :: label  !< Its name, without .h5.
   character(*), intent(in) :: group  !< A group there before, where a dataset is added.
   character(*), intent(in) :: object !< An object there before, that gets an attribute.

   call copy(REFERENCE//label//'.h5', output//'hdfor_original_'//label//'.h5')
   call copy(REFERENCE//label//'.h5', output//'hdfor_changed_'//label//'.h5')
   call change(output//'hdfor_changed_'//label//'.h5', group, object)
   endsubroutine from_library

   subroutine from_hdfor(label, group, object)
   !< A file written by HDFor, copied, one copy changed.
   character(*), intent(in) :: label  !< What it holds.
   character(*), intent(in) :: group  !< A group there before, where a dataset is added.
   character(*), intent(in) :: object !< An object there before, that gets an attribute.
   type(hdf5_file)          :: f     !< The file.
   type(hdf5_dataset)       :: d     !< A dataset.
   type(hdf5_error)         :: error !< The error.
   character(16)            :: name  !< A name.
   integer(I4P)             :: i     !< Counter.

   call f%create(output//'hdfor_original_'//label//'.h5', error)
   select case(label)
   case('tree')
      call f%write('/tree/a/x', [(real(i, R8P), i=1, 20)], error)
      call f%create_group('/tree/b', error)
      call f%write('/top', 7_I4P, error)
   case('dense')
      do i = 1_I4P, 100_I4P
         write(name, '(A,I3.3)') '/many/d', i
         call f%write(trim(name), i, error)
      enddo
   case('compressed')
      call f%write('/packed', [(real(i, R8P) * 0.5_R8P, i=1, 5000)], error, compression=6_I4P)
   case('grows')
      call f%declare('/series', 0._R8P, [3_I8P, 0_I8P], error, max_dims=[3_I8P, HDF5_UNLIMITED])
      d = f%dataset('/series', error)
      do i = 1_I4P, 10_I4P
         call f%append(d, [1._R8P, 2._R8P, 3._R8P] * real(i, R8P), error)
      enddo
   case('text')
      call f%write('/words', [character(8) :: 'one', 'two', 'three'], error)
      call f%write('/words', 'a note', error, attribute='note')
      call f%write('/words', [1._R8P, 2._R8P], error, attribute='range')
   endselect
   call f%close(error)
   call check(.not.error%failed(), 'written: '//label//' '//trim(error%message))
   call copy(output//'hdfor_original_'//label//'.h5', output//'hdfor_changed_'//label//'.h5')
   call change(output//'hdfor_changed_'//label//'.h5', group, object)
   endsubroutine from_hdfor

   subroutine change(filename, group, object)
   !< Change a file: a group and a dataset with an attribute at the root, a dataset in a group there before, a flush, one more
   !< dataset; attributes added to the group and to an object there before (replaced, in the text file); then read it back.
   character(*), intent(in)  :: filename  !< The file.
   character(*), intent(in)  :: group     !< A group there before.
   character(*), intent(in)  :: object    !< An object there before.
   type(hdf5_file)           :: f         !< The file.
   type(hdf5_error)          :: error     !< The error.
   character(:), allocatable :: names(:), names_after(:) !< What the group holds, before and after.
   character(:), allocatable :: in_group  !< Path of the dataset added in the group.
   real(R8P)                 :: x(10)     !< A dataset read back.
   integer(I4P)              :: k(3)      !< Another.
   integer(I4P)              :: one       !< Another.
   character(8)              :: unit      !< An attribute read back.
   character(16)             :: note      !< Another.
   real(R8P)                 :: series(3,15) !< The dataset grown.
   type(hdf5_dataset)        :: d         !< A dataset there before.
   logical                   :: is_right  !< Every change is done.
   integer(I4P)              :: i         !< Counter.

   in_group = trim(group)//'/added'
   if (group == '/') in_group = '/added_here'
   call f%open(filename, error)
   call f%names(group, names, error)
   call f%close(error)
   call f%open(filename, error, action='readwrite')
   is_right = .not.error%failed()
   call f%create_group('/added/deep', error)
   is_right = is_right .and. .not.error%failed()
   call f%write('/added/deep/x', [(1.5_R8P * real(i, R8P), i=1, 10)], error)
   is_right = is_right .and. .not.error%failed()
   call f%write('/added/deep/x', 'm', error, attribute='unit')
   is_right = is_right .and. .not.error%failed()
   call f%write(in_group, [1_I4P, 2_I4P, 3_I4P], error)
   is_right = is_right .and. .not.error%failed()
   call f%flush(error)
   is_right = is_right .and. .not.error%failed()
   call f%write('/added/after_flush', 42_I4P, error)
   is_right = is_right .and. .not.error%failed()
   call f%write(group, 'a group changed', error, attribute='added_note')
   is_right = is_right .and. .not.error%failed()
   call f%write(object, [7_I4P, 8_I4P], error, attribute='added_numbers')
   is_right = is_right .and. .not.error%failed()
   if (object == '/series') then ! a dataset there before grows: 5 more steps, its last chunk filled in part opened again
      d = f%dataset(object, error)
      is_right = is_right .and. .not.error%failed()
      do i = 11_I4P, 15_I4P
         call f%append(d, [1._R8P, 2._R8P, 3._R8P] * real(i, R8P), error)
         is_right = is_right .and. .not.error%failed()
      enddo
   endif
   if (object == '/words') then ! replaced: deleted, written again
      call f%delete(object, error, attribute='note')
      is_right = is_right .and. .not.error%failed()
      call f%write(object, 'changed', error, attribute='note')
      is_right = is_right .and. .not.error%failed()
   endif
   call f%close(error)
   call check(is_right .and. .not.error%failed(), filename//': changed '//trim(error%message))
   call f%open(filename, error)
   call f%read('/added/deep/x', x, error)
   is_right = .not.error%failed() .and. all(x == [(1.5_R8P * real(i, R8P), i=1, 10)])
   call f%read('/added/deep/x', unit, error, attribute='unit')
   is_right = is_right .and. .not.error%failed() .and. unit == 'm'
   call f%read(in_group, k, error)
   is_right = is_right .and. .not.error%failed() .and. all(k == [1_I4P, 2_I4P, 3_I4P])
   call f%read('/added/after_flush', one, error)
   is_right = is_right .and. .not.error%failed() .and. one == 42_I4P
   call f%read(object, k(1:2), error, attribute='added_numbers')
   is_right = is_right .and. .not.error%failed() .and. all(k(1:2) == [7_I4P, 8_I4P])
   call f%read(group, note, error, attribute='added_note')
   is_right = is_right .and. .not.error%failed() .and. note == 'a group changed'
   if (object == '/series') then
      call f%read(object, series, error)
      is_right = is_right .and. .not.error%failed() .and. &
                 all(series == reshape([([1._R8P, 2._R8P, 3._R8P] * real(i, R8P), i=1, 15)], [3, 15]))
   endif
   if (object == '/words') then
      call f%read(object, note, error, attribute='note')
      is_right = is_right .and. .not.error%failed() .and. note == 'changed'
   endif
   call f%names(group, names_after, error)
   is_right = is_right .and. .not.error%failed() .and. size(names_after) == size(names) + merge(2, 1, group == '/')
   call f%close(error)
   call check(is_right, filename//': read back '//trim(error%message))
   endsubroutine change

   subroutine clean
   !< Delete the files, as nobody asked to keep them.
   character(*), parameter :: LABELS(11) = [character(18) :: 'superblock0', 'superblock2', 'superblock3', &
                                            'chunks_superblock0', 'chunks_limits', 'tree', 'dense', 'compressed', 'grows', &
                                            'text', 'scales']           !< The files.
   integer(I4P)            :: i, unit, ios                              !< Counter, unit, status.

   do i = 1_I4P, size(LABELS)
      open(newunit=unit, file=output//'hdfor_original_'//trim(LABELS(i))//'.h5', status='old', iostat=ios)
      if (ios == 0_I4P) close(unit, status='delete')
      open(newunit=unit, file=output//'hdfor_changed_'//trim(LABELS(i))//'.h5', status='old', iostat=ios)
      if (ios == 0_I4P) close(unit, status='delete')
   enddo
   open(newunit=unit, file=output//'hdfor_changed_unsigned.h5', status='old', iostat=ios)
   if (ios == 0_I4P) close(unit, status='delete')
   endsubroutine clean

   subroutine follow_scales(label)
   !< The file of the library with dimension scales: scales and datasets get an attribute, a dataset is attached to a scale whose
   !< REFERENCE_LIST the library wrote; the scales of every dataset stay.
   character(*), intent(in)  :: label   !< Its name, without .h5.
   type(hdf5_file)           :: f, g    !< The file, changed, then read again by another object.
   type(hdf5_error)          :: error   !< The error.
   character(:), allocatable :: list(:) !< Scales of a dataset.

   call copy(REFERENCE//label//'.h5', output//'hdfor_changed_'//label//'.h5')
   call f%open(output//'hdfor_changed_'//label//'.h5', error, action='readwrite')
   call f%write('/x', 'changed', error, attribute='note')
   call f%write('/group/z', 'changed', error, attribute='note')
   call f%write('/field', 'changed', error, attribute='note')
   call f%write('/extra', [1._R8P, 2._R8P, 3._R8P, 4._R8P], error)
   call f%attach_scales('/extra', ['/x'], error)
   call f%move('/y', '/coords/y', error) ! a scale moved: it keeps its address, DIMENSION_LIST of /field still leads to it
   call check(.not.error%failed(), label//': a scale moved '//trim(error%message))
   call f%close(error)
   call check(.not.error%failed(), label//': scales and datasets changed '//trim(error%message))
   call g%open(output//'hdfor_changed_'//label//'.h5', error)
   call g%scales('/field', list, error)
   call check(.not.error%failed() .and. size(list) == 2, label//': /field, 2 scales '//trim(error%message))
   if (size(list) == 2) call check(list(1) == '/x' .and. list(2) == '/coords/y', label//': /field, x and the scale moved')
   call g%scales('/partly', list, error)
   if (size(list) == 3) call check(list(1) == '/x' .and. len_trim(list(2)) == 0 .and. list(3) == '/group/z', &
                                   label//': /partly, x, none, group/z')
   call g%scales('/two_on_one', list, error)
   if (size(list) == 1) call check(list(1) == '/x', label//': /two_on_one, x first')
   call g%scales('/extra', list, error)
   call check(size(list) == 1, label//': /extra, 1 scale')
   if (size(list) == 1) call check(list(1) == '/x', label//': /extra, x')
   call g%close
   endsubroutine follow_scales

   subroutine test_unsigned(filename)
   !< A dataset of unsigned integers that grows, there before, grown again (VTKHDF's Types, when a series is continued): its
   !< values are not read by HDFor (#4 D6), h5py reads them (the file stays with HDFOR_TEST_OUTPUT: uint8 200, 201, 202, 203).
   character(*), intent(in)  :: filename !< The file.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   type(hdf5_dataset)        :: d        !< The dataset.
   integer(I8P), allocatable :: dims(:)  !< Its dimensions.

   call f%create(filename, error)
   call f%declare('/Types', 0_I1P, [0_I8P], error, max_dims=[HDF5_UNLIMITED], unsigned=.true.)
   d = f%dataset('/Types', error)
   call f%append(d, [-56_I1P, -55_I1P], error) ! the bits of 200 and 201
   call f%close(error)
   call check(.not.error%failed(), 'unsigned integers that grow, written '//trim(error%message))
   call f%open(filename, error, action='readwrite')
   d = f%dataset('/Types', error)
   call check(.not.error%failed(), 'unsigned integers there before, made to grow '//trim(error%message))
   call f%append(d, [-54_I1P, -53_I1P], error)
   call check(.not.error%failed(), 'unsigned integers there before, grown '//trim(error%message))
   call f%close(error)
   call f%open(filename, error)
   call f%dims('/Types', dims, error)
   call check(.not.error%failed() .and. size(dims) == 1, 'unsigned integers grown: rank 1 '//trim(error%message))
   if (size(dims) == 1) call check(dims(1) == 4_I8P, 'unsigned integers grown: 4 of them')
   call check(f%kind_of('/Types', error) == 'U1P', 'unsigned integers grown: still unsigned')
   call f%close(error)
   endsubroutine test_unsigned

   subroutine test_errors
   !< What is refused.
   type(hdf5_file)    :: f     !< The file.
   type(hdf5_error)   :: error !< The error.
   type(hdf5_dataset) :: d     !< A dataset.

   call f%open(output//'hdfor_not_here.h5', error, action='readwrite')
   call check(error%code == HDF5_ERROR_OPEN, 'a file that is not there: '//trim(error%message))
   call f%open(output//'hdfor_changed_tree.h5', error, action='change')
   call check(error%code == HDF5_ERROR_ARGUMENT, 'an action unknown: '//trim(error%message))
   call f%open(output//'hdfor_changed_tree.h5', error, action='readwrite')
   call f%write('/top', 1_I4P, error)
   call check(error%code == HDF5_ERROR_EXISTS, 'a dataset there before, written again: '//trim(error%message))
   call f%delete('/tree/a/x', error, attribute='nothing')
   call check(error%code == HDF5_ERROR_NOT_FOUND, 'an attribute that is not there, deleted: '//trim(error%message))
   call f%delete('/', error) ! objects are deleted (6.1), not the root
   call check(error%code == HDF5_ERROR_ARGUMENT, 'the root deleted: refused: '//trim(error%message))
   d = f%dataset('/top', error)
   call check(error%code == HDF5_ERROR_UNSUPPORTED, 'a dataset there before, in one piece, does not grow: '// &
              trim(error%message))
   call f%write('/tree/a/x', [1_I4P], error, attribute='added_numbers')
   call check(error%code == HDF5_ERROR_EXISTS, 'an attribute there before, written again: '//trim(error%message))
   call f%close(error)
   call check(.not.error%failed(), 'closed after refusals: '//trim(error%message))
   endsubroutine test_errors
endprogram hdfor_test_change

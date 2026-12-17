!< HDFor test: soft links, copies, creation order.
program hdfor_test_links
!< HDFor test: soft links, copies, creation order.
!<
!< Soft links written: absolute, relative, to a group, dangling, with the groups above them made; read back through them, and
!< their paths read as they are written; added to a file changed. Groups that keep the order of creation of their links,
!< compact and dense, written by HDFor and by the library (src/tests/files/ordered.h5), listed in it, changed. With
!< HDFOR_TEST_OUTPUT the files go to that directory and stay there, for scripts/check_links.py, which resolves the links and
!< lists the groups in the order of creation with every judge.
use hdfor
use penf, only : I4P, R8P
implicit none
character(*), parameter  :: REFERENCE = 'src/tests/files/' !< The reference files of the library.
character(4), parameter  :: MADE(6) = ['zeta', 'alph', 'mu  ', 'beta', 'omeg', 'delt'] !< Names made in this order.
character(512)            :: argument     !< Value of an environment variable.
character(:), allocatable :: output       !< Directory of the files.
logical                   :: is_kept      !< The files stay.
integer(I4P)              :: checks = 0   !< Checks done.
integer(I4P)              :: failures = 0 !< Checks failed.

call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
is_kept = argument /= ''
output = ''
if (is_kept) output = trim(argument)//'/'
call test_soft(output//'hdfor_written_links.h5')
call test_order(output//'hdfor_written_ordered.h5')
call test_library_order(output//'hdfor_changed_ordered.h5')
if (failures > 0) error stop 'hdfor_test_links: failed'
print '(A,I0,A)', 'hdfor_test_links: ok (', checks, ' checks)'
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

   subroutine test_soft(filename)
   !< Soft links written, read back, added to a file changed.
   character(*), intent(in)  :: filename !< The file.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   character(:), allocatable :: target   !< The path of a link.
   real(R8P)                 :: x(3)     !< A dataset.
   integer(I4P)              :: i        !< Counter.
   logical                   :: is_right !< Every link is made.

   call f%create(filename, error)
   call f%write('/data/x', [1._R8P, 2._R8P, 3._R8P], error)
   is_right = .not.error%failed()
   call f%link('/links/absolute', '/data/x', error)
   is_right = is_right .and. .not.error%failed()
   call f%link('/links/relative', 'absolute', error)
   is_right = is_right .and. .not.error%failed()
   call f%link('/links/group', '/data', error)
   is_right = is_right .and. .not.error%failed()
   call f%link('/links/dangling', '/not/here', error)
   is_right = is_right .and. .not.error%failed()
   call f%link('/deep/made/link', '/data/x', error)
   is_right = is_right .and. .not.error%failed()
   call check(is_right, 'soft links made '//trim(error%message))
   call f%link('/links/absolute', '/data', error)
   call check(error%code == HDF5_ERROR_EXISTS, 'a link made twice: '//trim(error%message))
   call f%link('/links/empty', '', error)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'a link to no path: '//trim(error%message))
   call f%close(error)
   call check(.not.error%failed(), 'closed '//trim(error%message))
   call f%open(filename, error)
   do i = 1, 4
      x = 0._R8P
      select case(i)
      case(1)
         call f%read('/links/absolute', x, error)
      case(2)
         call f%read('/links/relative', x, error)
      case(3)
         call f%read('/links/group/x', x, error)
      case(4)
         call f%read('/deep/made/link', x, error)
      endselect
      call check(.not.error%failed() .and. all(x == [1._R8P, 2._R8P, 3._R8P]), 'read through a link '//trim(error%message))
   enddo
   call check(.not.f%has('/links/dangling'), 'a dangling link leads nowhere')
   call f%link_target('/links/relative', target, error)
   call check(.not.error%failed() .and. target == 'absolute', 'the path of a relative link: '//target)
   call f%link_target('/links/dangling', target, error)
   call check(.not.error%failed() .and. target == '/not/here', 'the path of a dangling link: '//target)
   call f%link_target('/data/x', target, error)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'not a soft link: '//trim(error%message))
   call f%link_target('/links/none', target, error)
   call check(error%code == HDF5_ERROR_NOT_FOUND, 'no link: '//trim(error%message))
   call f%close(error)
   call f%open(filename, error, action='readwrite')
   call f%link('/links/later', '/data/x', error)
   call check(.not.error%failed(), 'a link added to a file changed '//trim(error%message))
   call f%close(error)
   call f%open(filename, error)
   call f%read('/links/later', x, error)
   call check(.not.error%failed() .and. all(x == [1._R8P, 2._R8P, 3._R8P]), 'read through the link added '// &
              trim(error%message))
   call f%link_target('/links/absolute', target, error)
   call check(.not.error%failed() .and. target == '/data/x', 'the links there before kept: '//target)
   call f%close(error)
   if (.not.is_kept) call delete(filename)
   endsubroutine test_soft

   function scrambled(i) result(name)
   !< The name of the i-th dataset of a dense group: made in an order that is not that of the names.
   integer(I4P), intent(in) :: i    !< Its order of creation, from 0.
   character(3)             :: name !< Its name.

   write(name, '(A,I2.2)') 'n', mod(37_I4P * i, 40_I4P)
   endfunction scrambled

   function is_list(list, expected) result(is_equal)
   !< Return true if a list of names is the one expected.
   character(*), intent(in) :: list(:)     !< The names.
   character(*), intent(in) :: expected(:) !< Those expected.
   logical                  :: is_equal    !< They are.
   integer(I4P)             :: i           !< Counter.

   is_equal = size(list) == size(expected)
   if (.not.is_equal) return
   do i = 1_I4P, size(list, kind=I4P)
      is_equal = is_equal .and. trim(list(i)) == trim(expected(i))
   enddo
   endfunction is_list

   subroutine test_order(filename)
   !< Groups of a file of HDFor that keep the order their links are made in: compact and dense, written, listed, changed.
   character(*), intent(in)  :: filename !< The file.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   character(:), allocatable :: list(:)  !< Names of a group.
   character(5)              :: dense(42) !< Names of the dense group, in the order they are made, then those added.
   integer(I4P)              :: i        !< Counter.

   call f%create(filename, error, track_order=.true.)
   do i = 1, size(MADE)
      call f%write('/compact/'//trim(MADE(i)), i, error)
   enddo
   call f%link('/compact/soft', '/compact/alph', error)
   do i = 0, 39
      dense(i+1) = scrambled(i)
      call f%write('/dense/'//trim(dense(i+1)), i, error)
   enddo
   call f%create_group('/dense/sub/inner', error)
   call check(.not.error%failed(), 'written with the order of creation kept '//trim(error%message))
   call f%close(error)
   call f%open(filename, error)
   call f%names('/compact', list, error, order='creation')
   call check(.not.error%failed() .and. is_list(list, [character(5) :: MADE, 'soft']), 'compact, by creation')
   call f%names('/compact', list, error)
   call check(.not.error%failed() .and. is_list(list, ['alph', 'beta', 'delt', 'mu  ', 'omeg', 'soft', 'zeta']), &
              'a compact group, by name')
   call f%names('/dense', list, error, order='creation')
   dense(41) = 'sub'
   dense(42) = 'added'
   call check(.not.error%failed() .and. is_list(list, dense(1:41)), 'dense, by creation')
   call f%names('/', list, error, order='creation')
   call check(.not.error%failed() .and. is_list(list, ['compact', 'dense  ']), 'the root, in the order of creation')
   call f%names('/dense/sub', list, error, order='creation')
   call check(.not.error%failed() .and. is_list(list, ['inner']), 'a group made inside keeps the order too')
   call f%names('/compact', list, error, order='age')
   call check(error%code == HDF5_ERROR_ARGUMENT, 'an order that is not one: '//trim(error%message))
   call f%close(error)
   call f%open(filename, error, action='readwrite')
   call f%write('/compact/added', 7, error)
   call f%write('/dense/added', 7, error)
   call check(.not.error%failed(), 'added to the groups that keep the order '//trim(error%message))
   call f%close(error)
   call f%open(filename, error)
   call f%names('/compact', list, error, order='creation')
   call check(.not.error%failed() .and. is_list(list, [character(5) :: MADE, 'soft', 'added']), 'compact changed, by creation')
   call f%names('/dense', list, error, order='creation')
   call check(.not.error%failed() .and. is_list(list, dense), 'dense changed, by creation')
   call f%close(error)
   call f%create(filename//'.plain.h5', error)
   call f%write('/x', 1, error)
   call f%close(error)
   call f%open(filename//'.plain.h5', error)
   call f%names('/', list, error, order='creation')
   call check(error%code == HDF5_ERROR_UNSUPPORTED, 'a group that does not keep the order: '//trim(error%message))
   call f%close(error)
   call delete(filename//'.plain.h5')
   if (.not.is_kept) call delete(filename)
   endsubroutine test_order

   subroutine test_library_order(filename)
   !< The groups of the library that keep the order of creation (src/tests/files/ordered.h5): listed in it, then changed.
   character(*), intent(in)  :: filename !< The copy changed.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   character(:), allocatable :: list(:)  !< Names of a group.
   character(5), parameter   :: LIBRARY(7) = ['zeta ', 'alpha', 'mu   ', 'beta ', 'omega', 'delta', 'soft '] !< Its order.
   character(5)              :: dense(41) !< Names of its dense group, in the order they were made, then the one added.
   integer(I4P)              :: status   !< Exit status of the copy.
   integer(I4P)              :: i        !< Counter.

   do i = 0, 39
      dense(i+1) = scrambled(i)
   enddo
   call f%open(REFERENCE//'ordered.h5', error)
   call f%names('/compact', list, error, order='creation')
   call check(.not.error%failed() .and. is_list(list, LIBRARY), 'a compact group of the library, in the order')
   call f%names('/dense', list, error, order='creation')
   call check(.not.error%failed() .and. is_list(list, dense(1:40)), 'a dense group of the library, in the order')
   call f%names('/plain', list, error, order='creation')
   call check(error%code == HDF5_ERROR_UNSUPPORTED, 'a group of the library that does not keep it')
   call f%close(error)
   call execute_command_line('cp '//REFERENCE//'ordered.h5 '//filename, exitstat=status)
   call f%open(filename, error, action='readwrite')
   call f%write('/compact/added', 7, error)
   call f%write('/dense/added', 7, error)
   call f%write('/plain/added', 7, error)
   call check(status == 0_I4P .and. .not.error%failed(), 'added to the groups of the library '//trim(error%message))
   call f%close(error)
   call f%open(filename, error)
   call f%names('/compact', list, error, order='creation')
   call check(.not.error%failed() .and. is_list(list, [character(5) :: LIBRARY, 'added']), 'library compact changed')
   call f%names('/dense', list, error, order='creation')
   dense(41) = 'added'
   call check(.not.error%failed() .and. is_list(list, dense), 'library dense changed')
   call f%names('/plain', list, error)
   call check(.not.error%failed() .and. is_list(list, ['added', 'x    ']), 'a group of the library changed, by name')
   call f%close(error)
   if (.not.is_kept) call delete(filename)
   endsubroutine test_library_order

   subroutine delete(filename)
   !< Delete a file.
   character(*), intent(in) :: filename !< The file.
   integer(I4P)             :: unit, ios !< Its unit, status.

   open(newunit=unit, file=filename, status='old', iostat=ios)
   if (ios == 0_I4P) close(unit, status='delete')
   endsubroutine delete
endprogram hdfor_test_links

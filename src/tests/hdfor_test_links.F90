!< HDFor test: soft links, copies, creation order.
program hdfor_test_links
!< HDFor test: soft links, copies, creation order.
!<
!< Soft links written: absolute, relative, to a group, dangling, with the groups above them made; read back through them, and
!< their paths read as they are written; added to a file changed. With HDFOR_TEST_OUTPUT the files go to that directory and stay
!< there, for scripts/check_links.py, which resolves the links with every judge.
use hdfor
use penf, only : I4P, R8P
implicit none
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

   subroutine delete(filename)
   !< Delete a file.
   character(*), intent(in) :: filename !< The file.
   integer(I4P)             :: unit, ios !< Its unit, status.

   open(newunit=unit, file=filename, status='old', iostat=ios)
   if (ios == 0_I4P) close(unit, status='delete')
   endsubroutine delete
endprogram hdfor_test_links

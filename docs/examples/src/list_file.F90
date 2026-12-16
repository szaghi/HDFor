!< HDFor example: list what a file holds.
program list_file
use hdfor, only : hdf5_file
implicit none
type(hdf5_file) :: file !< The file.

call file%open('flow.h5')
call list('', '')
call file%close
contains
   !region list
   recursive subroutine list(path, indent)
   !< List a group, and the groups below it.
   character(*), intent(in)  :: path     !< Path of the group.
   character(*), intent(in)  :: indent   !< Blanks before each line.
   character(:), allocatable :: names(:) !< What it holds.
   integer                   :: i        !< Counter.

   call file%names(path//'/', names)
   do i=1, size(names)
      print '(A)', indent//trim(names(i))//'  ('//trim(file%kind_of(path//'/'//names(i)))//')'
      if (file%kind_of(path//'/'//names(i)) == 'group') call list(path//'/'//trim(names(i)), indent//'   ')
   enddo
   endsubroutine list
   !endregion list
endprogram list_file
!run list_file list_file

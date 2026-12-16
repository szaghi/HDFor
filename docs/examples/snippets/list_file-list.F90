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

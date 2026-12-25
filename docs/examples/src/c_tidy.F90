!< HDFor cookbook: tidy a file: delete what is not needed, move what is in the wrong place, give the space back.
program c_tidy
use hdfor, only : compact, hdf5_error, hdf5_file
use penf, only : I4P, I8P, R8P
implicit none
type(hdf5_file)           :: file      !< The file.
type(hdf5_error)          :: error     !< The error.
real(R8P)                 :: field(100,100) !< A field.
character(:), allocatable :: list(:)   !< What the file holds.
integer(I8P)              :: bytes     !< Bytes of a file.
integer(I4P)              :: n         !< Counter.

field = 1._R8P
call file%create('results.h5')                       ! a run that kept everything
do n = 1, 5
   call file%write('/step_'//achar(48 + n)//'/u', field)
   call file%write('/step_'//achar(48 + n)//'/scratch', field)
enddo
call file%close
!region tidy
call file%open('results.h5', error, action='readwrite')
do n = 1, 5
   call file%delete('/step_'//achar(48 + n)//'/scratch', error)  ! not needed any more
enddo
call file%move('/step_5', '/final', error)                       ! the one to keep, under a name that says so
call file%write('/final', 5_I4P, error, attribute='step')
call file%close(error)
if (error%failed()) error stop error%message
!endregion tidy
inquire(file='results.h5', size=bytes)
print '(A,I0,A)', 'results.h5:         ', bytes, ' bytes'
!region compact
call compact('results.h5', 'results-compact.h5', error)          ! written again, without what nothing uses
!endregion compact
inquire(file='results-compact.h5', size=bytes)
print '(A,I0,A)', 'results-compact.h5: ', bytes, ' bytes'
call file%open('results-compact.h5')
call file%visit('/', list)
print '(*(A,:,1X))', (trim(list(n)), n=1, size(list))
call file%close
endprogram c_tidy
!run tidy c_tidy

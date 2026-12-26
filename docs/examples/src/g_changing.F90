!< HDFor guide, Changing a file: open it to change it, delete, move, compact, copy.
program g_changing
use hdfor, only : compact, hdf5_error, hdf5_file
use penf, only : I4P, R8P
implicit none
type(hdf5_file)           :: f, g          !< The files.
type(hdf5_error)          :: error         !< The error.
real(R8P)                 :: p(8,8) = 1._R8P !< A field.
character(:), allocatable :: list(:)       !< Names.
integer(I4P)              :: last          !< An attribute.
integer                   :: i             !< Counter.

call f%create('run.h5', error)
call f%write('/results/step_100/pressure', p, error)
call f%write('/results', 100_I4P, error, attribute='last_step')
call f%close(error)
call g%create('part_1.vtkhdf', error)
call g%write('/VTKHDF/Points', p, error)
call g%write('/VTKHDF', 'UnstructuredGrid', error, attribute='Type')
call g%close(error)

!region change
call f%open('run.h5', error, action='readwrite')
call f%write('/results/step_200/pressure', p, error)
call f%delete('/results', error, attribute='last_step')      ! replaced: deleted, written again
call f%write('/results', 200_I4P, error, attribute='last_step')
call f%close(error)
!endregion change
call f%open('run.h5', error, action='readwrite')
!region delete
call f%delete('/results/step_100', error)                    ! a group, with all it holds
call f%move('/results/step_200', '/archive/step_200', error)  ! the groups above it made
call f%move('/results', 'final', error, attribute='last_step') ! an attribute renamed
!endregion delete
!region copy
call f%copy('/archive/step_200/pressure', '/initial/pressure', error)

call g%open('part_1.vtkhdf', error)
call f%copy('/VTKHDF', '/VTKHDF/Block_1', error, source=g)
call g%close(error)
!endregion copy
call f%close(error)
!region compact
call compact('run.h5', 'run_compact.h5', error)              ! the file written again without the space nothing uses
!endregion compact
call f%open('run_compact.h5', error)
call f%visit('/', list, error)
print '(A)', 'run_compact.h5:'
print '(3X,A)', (trim(list(i)), i=1, size(list))
call f%read('/results', last, error, attribute='final')
print '(A,I0)', 'the attribute final of /results: ', last
call f%close(error)
if (error%failed()) error stop error%message
endprogram g_changing
!run g_changing g_changing

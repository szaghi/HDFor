!< HDFor guide, Reading a file: open and look, walk a file, an error instead of a stop.
program g_reading
use hdfor, only : hdf5_error, hdf5_file, hdf5_info
use penf, only : R8P
implicit none
integer :: i !< Counter.

block
type(hdf5_file)  :: w     !< The file to walk, written first.
type(hdf5_error) :: error !< The error.
call w%create('walk.h5', error)
call w%create_group('/a/empty', error)
call w%write('/a/packed', [(real(i, R8P), i=1, 1000)], error, compression=6)
call w%write('/b/plain', [1._R8P, 2._R8P], error)
call w%write('/b/plain', 'K', error, attribute='units')
call w%write('/top', 1._R8P, error)
call w%close(error)
endblock

block
!region open
use hdfor, only : hdf5_file
type(hdf5_file) :: file

call file%open('flow.h5')
if (file%has('/fields/pressure')) print *, file%kind_of('/fields/pressure')
call file%close
!endregion open
endblock

block
type(hdf5_file)  :: f     !< The file.
type(hdf5_error) :: error !< The error.
call f%open('walk.h5', error)
block
!region walk
type(hdf5_info)           :: about
character(:), allocatable :: list(:)
call f%visit('/', list, error)                   ! every object once, depth first, by name
call f%info('/a/packed', about, error)           ! its kind, layout, filters, storage...
!endregion walk
print '(A,6(A,1X))', 'visit: ', (trim(list(i)), i=1, size(list))
print '(A,A,1X,A,A,3(A,1X),A,I0,A)', '/a/packed: ', trim(about%kind), trim(about%layout), ', filters ', &
                                     (trim(about%filters(i)), i=1, size(about%filters)), '; ', about%storage, ' bytes'
!region walk-more
call f%info('/b/plain', about, error, attribute='units')  ! of an attribute: its kind, its bytes
call f%info('/', about, error)                   ! of the file too: about%file_size, about%superblock
!endregion walk-more
print '(A,I0,A,I0)', 'walk.h5: ', about%file_size, ' bytes, superblock ', about%superblock
endblock
call f%close(error)
endblock

block
type(hdf5_file) :: file !< The file.
block
!region error
use hdfor, only : hdf5_error, hdf5_file
type(hdf5_error) :: error

call file%open('flow.h5.missing', error)
if (error%failed()) print '(A)', trim(error%message)
!endregion error
endblock
endblock
endprogram g_reading
!run g_reading g_reading

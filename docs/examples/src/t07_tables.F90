!< HDFor tutorial, chapter 7: the sensors of the plate, a table.
program t07_tables
use hdfor, only : hdf5_file, hdf5_table
use penf, only : I4P, R8P
implicit none
type(hdf5_file)           :: file        !< The file.
type(hdf5_table)          :: sensors     !< The table of the sensors.
integer(I4P)              :: id(4)       !< Their numbers.
character(8)              :: place(4)    !< Where they are.
real(R8P)                 :: xy(2,4)     !< Their position on the plate, m.
real(R8P)                 :: reading(4)  !< What they read, K.
character(:), allocatable :: members(:)  !< The members of the table.
real(R8P), allocatable    :: kelvin(:)   !< A column, read back.
integer(I4P)              :: i           !< Counter.

id = [101, 102, 103, 104]
place = ['edge    ', 'centre  ', 'corner  ', 'centre  ']
xy = reshape([0.0_R8P, 0.1_R8P, 0.2_R8P, 0.1_R8P, 0.4_R8P, 0.0_R8P, 0.2_R8P, 0.15_R8P], [2, 4])
reading = [398.6_R8P, 331.2_R8P, 307.9_R8P, 329.4_R8P]
!region write
call sensors%add('id', id)
call sensors%add('place', place)
call sensors%add('xy', xy)          ! two numbers a row: an array member
call sensors%add('reading', reading)
call file%create('sensors.h5')
call file%write('/sensors', sensors)
call file%close
!endregion write
!region read
call file%open('sensors.h5')
call file%members('/sensors', members)
call file%read_allocatable('/sensors', kelvin, member='reading')
call file%close
!endregion read
print '(A,*(1X,A))', 'members:', (trim(members(i)), i=1, size(members))
print '(A,*(F7.1))', 'reading:', kelvin
endprogram t07_tables
!run t07 t07_tables

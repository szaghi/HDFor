!< HDFor guide, Writing kinds: text, unsigned integers, a table, sequences, references, complex numbers, logicals.
program g_writing_kinds
use hdfor, only : hdf5_dataset, hdf5_error, hdf5_file, hdf5_region, hdf5_table, HDF5_UNLIMITED
use penf, only : I1P, I4P, I8P, R8P
implicit none
type(hdf5_file)          :: f                                      !< The file.
type(hdf5_dataset)       :: d                                      !< A dataset, by its handle.
type(hdf5_error)         :: error                                  !< The error.
character(6)             :: names(2) = ['café ', 'mesh  ']         !< Texts (café is 5 bytes in UTF-8).
integer(I1P)             :: types(4) = [10_I1P, 12_I1P, 12_I1P, -1_I1P] !< VTK cell types; -1 is 255, unsigned.
integer(I4P)             :: ids(3) = [1, 2, 3]                     !< A column of a table.
character(8)             :: places(3) = ['inlet   ', 'throat  ', 'outlet  '] !< Another.
real(R8P)                :: xy(2,3) = reshape([0._R8P, 0._R8P, 1._R8P, 0.5_R8P, 2._R8P, 0._R8P], [2, 3]) !< Another.
integer(I4P)             :: nodes(7) = [1, 2, 3, 2, 3, 4, 5]       !< The nodes of two cells, one after the other.
integer(I8P)             :: starts(3) = [1_I8P, 4_I8P, 8_I8P]      !< Where each cell starts, and the end.
complex(R8P)             :: modes(2) = [(1._R8P, -1._R8P), (0.5_R8P, 2._R8P)] !< Complex numbers.
logical                  :: is_wet(3) = [.true., .false., .true.]  !< Logicals.
real(R8P)                :: pressure(30,30) = 1._R8P               !< A field.

call f%create('kinds.h5', error)
call f%write('/fields/pressure', pressure, error)
call f%write('/fields/density', pressure, error)
!region text
call f%write('/names', names, error, variable=.true., encoding='utf-8')   ! h5py: f['names'].asstr()[()] or str values
call f%write('/', 'a run of the solver', error, attribute='title', variable=.true.)

call f%declare('/FieldData/labels', ' ', [0_I8P], error, max_dims=[HDF5_UNLIMITED], variable=.true.)
d = f%dataset('/FieldData/labels', error)
call f%append(d, ['step one', 'step two'], error)
!endregion text
!region unsigned
call f%write('/cells/types', types, error, unsigned=.true.)   ! integer(I1P) :: types(:), uint8 in the file
!endregion unsigned
block
!region table
type(hdf5_table) :: t
call t%add('id', ids)                  ! integer(I4P) :: ids(n): a number a row
call t%add('place', places)            ! character(8) :: places(n): a text a row
call t%add('xy', xy)                   ! real(R8P) :: xy(2,n): an array of 2 a row
call t%add('types', types(1:3), unsigned=.true.)
call f%write('/sensors', t, error)     ! compression= as for any dataset
!endregion table
endblock
!region sequences
call f%write_sequences('/cells/nodes', nodes, starts, error)    ! starts(1) = 1, starts(n+1) = size(nodes) + 1
!endregion sequences
block
!region references
type(hdf5_region) :: probe(1)
probe(1)%path = '/fields/pressure'
probe(1)%start = reshape([10_I8P, 20_I8P], [2, 1])
probe(1)%count = reshape([5_I8P, 5_I8P], [2, 1])
call f%write_references('/selected', ['/fields/pressure', '/fields/density '], error)
call f%write_regions('/probes', probe, error)
!endregion references
endblock
!region complex
call f%write('/spectrum/modes', modes, error)                 ! complex(R8P) :: modes(:), complex128 for h5py
!endregion complex
!region logicals
call f%write('/cells/is_wet', is_wet, error)                 ! logical :: is_wet(:), bool for h5py
!endregion logicals
call f%close(error)
if (error%failed()) error stop error%message
print '(A)', 'kinds.h5: text, unsigned, a table, sequences, references, complex numbers, logicals'
endprogram g_writing_kinds
!run g_writing_kinds g_writing_kinds

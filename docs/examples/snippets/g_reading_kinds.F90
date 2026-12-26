!< HDFor guide, Reading kinds: the kinds of a mesh file that Python wrote (cells.h5), into Fortran variables.
program g_reading_kinds
use hdfor, only : hdf5_error, hdf5_file, hdf5_region
use penf, only : I2P, I4P, I8P, R8P
implicit none
type(hdf5_file)  :: f     !< The file.
type(hdf5_error) :: error !< The error.
integer(I4P)     :: i     !< Counter.

call f%open('cells.h5', error)
block
integer(I2P) :: types(1000)
call f%read('/cells/types', types, error)                  ! uint8 in the file (VTKHDF): widened, nothing asked
print '(A,2(I0,1X))', 'cell types: ', types(1:2)
endblock
block
complex(R8P) :: modes(64)
call f%read('/spectrum/modes', modes, error)                ! NumPy's complex128, or complex64 widened
print '(A,2F7.3)', 'mode 17: ', modes(17)
endblock
block
character(:), allocatable :: names(:)
integer(I8P), allocatable :: values(:)
logical :: is_wet(500)
call f%enumeration('/cells/material', names, values, error)  ! its names and their values
call f%read('/cells/is_wet', is_wet, error)                  ! numpy bool in the file
print '(A,3(A,1X),A,3(I0,1X))', 'materials: ', (trim(names(i)), i=1, size(names)), '= ', values
print '(A,I0,A)', 'wet: ', count(is_wet), ' cells of 500'
endblock
block
real(R8P) :: p(100)
integer(I2P) :: n(3)
call f%read('/pressure_single', p, error)                   ! R4P in the file: widened, nothing asked
call f%read('/counts', n, error, convert=.true.)           ! I8P in the file: each value must fit in I2P
print '(A,F9.1,A,3(I0,1X))', 'pressure ', p(100), ', counts ', n
endblock
block
character(:), allocatable :: names(:)
real(R8P), allocatable :: energy(:), v(:,:)
call f%members('/particles', names, error)                          ! its members, those inside as paths
call f%read_allocatable('/particles', energy, error, member='energy')
call f%read_allocatable('/particles', v, error, member='v')         ! an array of 3 a row: v(3, rows)
print '(A,6(A,1X))', 'members: ', (trim(names(i)), i=1, size(names))
print '(A,4F5.1,A,2(I0,1X))', 'energy: ', energy, '; v: ', shape(v)
endblock
block
integer(I4P), allocatable :: nodes(:)
integer(I8P), allocatable :: starts(:)
call f%read_sequences('/cells/nodes', nodes, starts, error)     ! cell i: nodes(starts(i):starts(i+1)-1)
print '(A,4(I0,1X))', 'the nodes of cell 2: ', nodes(starts(2):starts(3)-1)
endblock
block
character(:), allocatable :: targets(:)
type(hdf5_region), allocatable :: regions(:)
call f%read_references('/selected', targets, error)              ! the paths of the datasets
call f%read_regions('/probes', regions, error)                   ! regions(1)%path, regions(1)%start(:,1), ...
print '(A,2(A,1X))', 'selected: ', (trim(targets(i)), i=1, size(targets))
print '(A,A,A,2(I0,1X),A,2(I0,1X))', 'probe: ', trim(regions(1)%path), ' from ', regions(1)%start(:,1), &
                                     'by ', regions(1)%count(:,1)
endblock
call f%close(error)
if (error%failed()) error stop error%message
endprogram g_reading_kinds

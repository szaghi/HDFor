!< HDFor test: data kept elsewhere: in other files (external storage) and virtual datasets, read (szaghi/HDFor#4 4.4).
program hdfor_test_virtual
!< HDFor test: data kept elsewhere: in other files (external storage) and virtual datasets, read (szaghi/HDFor#4 4.4).
!<
!< src/tests/files/virtual.h5 (scripts/make_files.py virtual, h5py): /external in two raw files of its directory; virtual
!< datasets of 4 rows mapped from datasets of the same file (/same), of another file (/other), mapped in part (/partly, the
!< rest its fill value), from every other element of a source (/strided). Each is read, whole and by a box, as the values h5py
!< read of it (/expected). Then a copy of the file alone, in a directory without its other files: an error each, no crash.
use hdfor
use penf, only : I4P, I8P, R8P
implicit none
character(*), parameter   :: FILE_NAME = 'src/tests/files/virtual.h5' !< The file.
character(*), parameter   :: ALONE = 'hdfor_test_virtual_alone.h5'   !< A copy, without its other files.
type(hdf5_file)           :: f            !< The file.
type(hdf5_error)          :: error, e2    !< The errors.
type(hdf5_dataset)        :: d            !< A handle.
real(R8P), allocatable    :: x(:,:), y(:,:), a(:), b(:) !< Reals read.
integer(I4P), allocatable :: k(:,:), l(:,:) !< Integers read.
character(:), allocatable :: text         !< Text read.
character(:), allocatable :: listed(:)    !< Names read.
logical                   :: is_there     !< An object is there.
character(16)             :: what         !< What it is.
real(R8P)                 :: part(3,2)    !< A box.
character(6), parameter   :: NAMES(3) = ['same  ', 'other ', 'partly'] !< The virtual datasets of 4 rows.
integer(I4P)              :: checks = 0   !< Checks done.
integer(I4P)              :: failures = 0 !< Checks failed.
integer(I4P)              :: i            !< Counter.
character(512)            :: output       !< HDFOR_TEST_OUTPUT: the file written stays there.

call get_environment_variable('HDFOR_TEST_OUTPUT', output)
call f%open(FILE_NAME, error)
call check(.not.error%failed(), 'opened '//trim(error%message))
do i = 1, size(NAMES)
   call f%read_allocatable('/'//trim(NAMES(i)), x, error)
   call f%read_allocatable('/expected/'//trim(NAMES(i)), y, e2)
   call check(.not.error%failed() .and. .not.e2%failed(), trim(NAMES(i))//' read '//trim(error%message))
   if (allocated(x) .and. allocated(y)) call check(all(shape(x) == shape(y)) .and. all(x == y), trim(NAMES(i))//&
                                                   ' as h5py reads it')
enddo
call f%read_allocatable('/strided', a, error)
call f%read_allocatable('/expected/strided', b, e2)
call check(.not.error%failed(), 'strided read '//trim(error%message))
if (allocated(a) .and. allocated(b)) call check(all(a == b), 'strided as h5py reads it')
call f%read_allocatable('/external', k, error)
call f%read_allocatable('/expected/external', l, e2)
call check(.not.error%failed(), 'external read '//trim(error%message))
if (allocated(k) .and. allocated(l)) call check(all(k == l), 'external as h5py reads it')
call f%read_allocatable('/expected/partly', y, e2)
d = f%dataset('/partly', error)
call f%read(d, part, error, start=[3_I8P, 3_I8P]) ! a box: elements 3 to 5 of rows 3 and 4
call check(.not.error%failed(), 'a box of partly '//trim(error%message))
if (allocated(y)) call check(all(part == y(3:5,3:4)), 'a box of partly as h5py reads it')
call check(f%kind_of('/same') == 'R8P', 'a virtual dataset is of its kind: '//f%kind_of('/same'))
call f%read_allocatable('/linked', a, error) ! external links: to a dataset, to a group, then a dataset in it
call check(.not.error%failed(), 'an external link to a dataset, read '//trim(error%message))
if (allocated(a)) call check(all(a == [(100._R8P + 0.5_R8P * i, i=0, 9)]), 'an external link to a dataset, its values')
call f%read_allocatable('/linked_group/b', a, error)
call check(.not.error%failed(), 'a dataset in a group an external link leads to '//trim(error%message))
if (allocated(a)) call check(all(a == [(105._R8P + 0.5_R8P * i, i=0, 9)]), 'that dataset, its values')
call f%read_allocatable('/linked', text, error, attribute='units')
call check(.not.error%failed() .and. text == 'm', 'an attribute through an external link '//trim(error%message))
d = f%dataset('/linked', error)
call f%read(d, a(1:3), error, start=[4_I8P])
call check(.not.error%failed() .and. all(a(1:3) == [101.5_R8P, 102._R8P, 102.5_R8P]), 'a box through an external link '// &
           trim(error%message))
call f%read_allocatable('/nowhere', a, error)
call check(error%code == HDF5_ERROR_OPEN, 'an external link to a file not found: '//trim(error%message))
! what is asked of a path through an external link is answered in the other file, as read answers it
is_there = f%has('/linked', error) ! apart: a function that sets error, then error read (not in one expression)
call check(is_there .and. .not.error%failed(), 'has: an external link to a dataset '//trim(error%message))
what = f%kind_of('/linked', error)
call check(what == 'R8P' .and. .not.error%failed(), 'kind_of: an external link to a dataset: '//what)
call check(f%kind_of('/linked_group') == 'group', 'kind_of: an external link to a group: '//f%kind_of('/linked_group'))
call check(f%has('/linked_group/b') .and. f%kind_of('/linked_group/b') == 'R8P', 'a dataset in a group an external link leads to')
call f%names('/linked_group', listed, error)
call check(.not.error%failed() .and. size(listed) > 0, 'names: of a group an external link leads to '//trim(error%message))
call f%attribute_names('/linked', listed, error)
call check(.not.error%failed() .and. any(listed == 'units'), 'attribute_names: through an external link '//trim(error%message))
call check(f%has('/linked', attribute='units'), 'has: an attribute through an external link')
is_there = f%has('/nowhere', error)
call check(.not.is_there .and. .not.error%failed(), 'has: an external link to a file not found, not an error')
what = f%kind_of('/nowhere', error)
call check(len_trim(what) == 0 .and. .not.error%failed(), 'kind_of: that link, blank')
call f%close

call test_written_link
call test_written_elsewhere
call copy_alone
call f%open(ALONE, error)
call f%read_allocatable('/external', k, error)
call check(error%code == HDF5_ERROR_OPEN, 'other files not found: '//trim(error%message))
call f%read_allocatable('/other', x, error)
call check(error%code == HDF5_ERROR_OPEN, 'a source in a file not found: '//trim(error%message))
call f%read_allocatable('/same', x, error) ! its sources are in the file itself
call check(.not.error%failed(), 'a source in the file itself, read alone '//trim(error%message))
call f%close
open(newunit=i, file=ALONE, status='old')
close(i, status='delete')
if (failures > 0) error stop 'hdfor_test_virtual: failed'
print '(A,I0,A)', 'hdfor_test_virtual: ok (', checks, ' checks)'
contains
   subroutine check(passed, what)
   !< Count a check, and tell which one failed.
   logical,      intent(in) :: passed !< The check holds.
   character(*), intent(in) :: what   !< What is checked.

   checks = checks + 1
   if (passed) return
   failures = failures + 1
   print '(A)', 'failed: '//what
   endsubroutine check

   subroutine test_written_elsewhere()
   !< Write data kept elsewhere (6.5): a dataset whose data are raw in another file; virtual datasets of parts of datasets of
   !< this file and of another, one covering only part of it. Read back as their sources; the file stays with HDFOR_TEST_OUTPUT
   !< (hdfor_written_elsewhere.h5, with hdfor_written_elsewhere_source.h5 and hdfor_written_elsewhere.bin) for h5py
   !< (scripts/compare_h5py.py). Refused: as many places as sources, a place beyond the dataset, parts of other sizes.
   type(hdf5_file)           :: g, h      !< The files.
   type(hdf5_error)          :: e         !< The error.
   type(hdf5_region)         :: src(2), dst(2) !< Sources and places.
   real(R8P)                 :: p(4, 3), q(4, 3) !< Two datasets.
   real(R8P), allocatable    :: v(:,:)    !< A virtual one read.
   integer(I4P), allocatable :: n(:)      !< Integers read.
   character(:), allocatable :: dir       !< Where the files go.
   integer                   :: j         !< Counter.

   dir = ''
   if (len_trim(output) > 0) dir = trim(output)//'/'
   p = reshape([(real(j, R8P), j=1, 12)], [4, 3])
   q = -p
   call h%create(dir//'hdfor_written_elsewhere_source.h5', e)
   call h%write('/q', q, e)
   call h%close(e)
   call g%create(dir//'hdfor_written_elsewhere.h5', e)
   call g%write('/p', p, e)
   call g%write('/raw', [(int(j, I4P) * 3_I4P, j=1, 10)], e, external='hdfor_written_elsewhere.bin')
   call check(.not.e%failed(), 'data written in another file '//trim(e%message))
   src(1)%path = '/p'
   src(1)%start = reshape([1_I8P, 1_I8P], [2, 1])
   src(1)%count = reshape([4_I8P, 3_I8P], [2, 1])
   dst(1)%start = reshape([1_I8P, 1_I8P], [2, 1])
   dst(1)%count = reshape([4_I8P, 3_I8P], [2, 1])
   src(2)%path = '/q'
   src(2)%start = reshape([1_I8P, 1_I8P], [2, 1])
   src(2)%count = reshape([4_I8P, 3_I8P], [2, 1])
   dst(2)%start = reshape([1_I8P, 4_I8P], [2, 1])
   dst(2)%count = reshape([4_I8P, 3_I8P], [2, 1])
   call g%virtual('/joined', 0._R8P, [4_I8P, 6_I8P], src, dst, e, files=[character(64) :: '', &
                  'hdfor_written_elsewhere_source.h5'])
   call check(.not.e%failed(), 'a virtual dataset of this file and of another written '//trim(e%message))
   src(1)%start = reshape([1_I8P, 2_I8P], [2, 1])
   src(1)%count = reshape([2_I8P, 2_I8P], [2, 1])
   dst(1)%start = reshape([2_I8P, 1_I8P], [2, 1])
   dst(1)%count = reshape([2_I8P, 2_I8P], [2, 1])
   call g%virtual('/partial', 0._R8P, [4_I8P, 4_I8P], src(1:1), dst(1:1), e)
   call check(.not.e%failed(), 'a virtual dataset in part written '//trim(e%message))
   call g%virtual('/refused', 0._R8P, [4_I8P, 4_I8P], src, dst(1:1), e)
   call check(e%code == HDF5_ERROR_ARGUMENT, 'as many places as sources: '//trim(e%message))
   dst(1)%start = reshape([4_I8P, 4_I8P], [2, 1])
   call g%virtual('/refused', 0._R8P, [4_I8P, 4_I8P], src(1:1), dst(1:1), e)
   call check(e%code == HDF5_ERROR_SHAPE, 'a place beyond the dataset: '//trim(e%message))
   dst(1)%start = reshape([1_I8P, 1_I8P], [2, 1])
   dst(1)%count = reshape([3_I8P, 2_I8P], [2, 1])
   call g%virtual('/refused', 0._R8P, [4_I8P, 4_I8P], src(1:1), dst(1:1), e)
   call check(e%code == HDF5_ERROR_SHAPE, 'parts of other sizes: '//trim(e%message))
   call g%write('/refused', [1_I4P], e, external='x.bin', compression=6_I4P)
   call check(e%code == HDF5_ERROR_ARGUMENT, 'data in another file compressed: '//trim(e%message))
   call g%close(e)
   call check(.not.e%failed(), 'closed '//trim(e%message))
   call g%open(dir//'hdfor_written_elsewhere.h5', e)
   call g%read_allocatable('/raw', n, e)
   call check(.not.e%failed() .and. allocated(n), 'data in another file read back '//trim(e%message))
   if (allocated(n)) call check(all(n == [(int(j, I4P) * 3_I4P, j=1, 10)]), 'their values')
   call g%read_allocatable('/joined', v, e)
   call check(.not.e%failed() .and. allocated(v), 'the virtual dataset read back '//trim(e%message))
   if (allocated(v)) call check(all(v(:, 1:3) == p) .and. all(v(:, 4:6) == q), 'its values, of both files')
   call g%read_allocatable('/partial', v, e)
   if (allocated(v)) call check(all(v(2:3, 1:2) == p(1:2, 2:3)) .and. all(v(1, :) == 0._R8P) .and. all(v(4, :) == 0._R8P) &
                                .and. all(v(:, 3:4) == 0._R8P), 'the virtual dataset in part: the rest the fill value')
   call g%close
   if (len_trim(output) == 0) then
      open(newunit=j, file='hdfor_written_elsewhere.h5', status='old')
      close(j, status='delete')
      open(newunit=j, file='hdfor_written_elsewhere_source.h5', status='old')
      close(j, status='delete')
      open(newunit=j, file='hdfor_written_elsewhere.bin', status='old')
      close(j, status='delete')
   endif
   endsubroutine test_written_elsewhere

   subroutine test_written_link()
   !< Write external links (to a dataset, to a group of another file), then read through them.
   type(hdf5_file)           :: g     !< A file.
   type(hdf5_error)          :: e     !< The error.
   real(R8P), allocatable    :: v(:)  !< Values read.
   character(:), allocatable :: where !< A link.
   character(:), allocatable :: file  !< Its file.
   character(:), allocatable :: name  !< The file written: where HDFOR_TEST_OUTPUT says, or here.

   name = 'hdfor_written_external.h5'
   if (len_trim(output) > 0) name = trim(output)//'/'//name
   call g%create(name, e)
   call g%link('/to_a', '/a', e, file='src/tests/files/virtual_sources.h5')
   call g%link('/group/to_root', '/', e, file='src/tests/files/virtual_sources.h5')
   call g%write('/here', [1._R8P, 2._R8P], e)
   call check(.not.e%failed(), 'external links written '//trim(e%message))
   call g%close(e)
   call g%open(name, e)
   call g%read_allocatable('/to_a', v, e)
   call check(.not.e%failed(), 'read through an external link written '//trim(e%message))
   if (allocated(v)) call check(all(v == [(100._R8P + 0.5_R8P * i, i=0, 9)]), 'its values')
   call g%read_allocatable('/group/to_root/c', v, e)
   if (allocated(v)) call check(.not.e%failed() .and. all(v == [(110._R8P + 0.5_R8P * i, i=0, 9)]), &
                                'through an external link to a root '//trim(e%message))
   call g%link_target('/to_a', where, e, file=file)
   call check(.not.e%failed() .and. where == '/a' .and. file == 'src/tests/files/virtual_sources.h5', &
              'the target of an external link: ['//where//'] '//trim(e%message))
   call g%close
   if (len_trim(output) == 0) then
      open(newunit=i, file=name, status='old')
      close(i, status='delete')
   endif
   endsubroutine test_written_link

   subroutine copy_alone()
   !< Copy the file into the current directory, without its other files.
   integer(I8P)              :: n     !< Its bytes.
   integer(I4P)              :: u     !< Logical unit.
   character(1), allocatable :: b(:)  !< Its bytes.

   inquire(file=FILE_NAME, size=n)
   allocate(b(n))
   open(newunit=u, file=FILE_NAME, access='stream', form='unformatted', status='old', action='read')
   read(u) b
   close(u)
   open(newunit=u, file=ALONE, access='stream', form='unformatted', status='replace', action='write')
   write(u) b
   close(u)
   endsubroutine copy_alone
endprogram hdfor_test_virtual

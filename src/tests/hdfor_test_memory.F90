!< HDFor test: a file built and read in memory, as HDF5's file images (szaghi/HDFor#4 4.6).
program hdfor_test_memory
!< HDFor test: a file built and read in memory, as HDF5's file images (szaghi/HDFor#4 4.6).
!<
!< The same objects (groups, numbers of each kind, text, a compressed dataset, attributes, a dataset that grows) are written to
!< a file on disk and to a file in memory (`memory_store()`); the bytes that `close(error, image=...)` gives must be those of the
!< file on disk. Then the bytes are read as a file (`memory_store(bytes)`), every value checked, and written to disk, where
!< the HDF5 tools would open them. Errors: a store in memory without bytes, bytes that are not a file.
use hdfor
use penf, only : I1P, I4P, I8P, R4P, R8P
implicit none
character(*), parameter   :: DISK = 'hdfor_test_memory.h5'   !< The file on disk.
character(*), parameter   :: COPY = 'hdfor_test_memory_copy.h5' !< The image written to disk.
integer(I1P), allocatable :: image(:)     !< The file in memory.
integer(I1P), allocatable :: disk_bytes(:) !< The file on disk.
type(hdf5_file)           :: f            !< A file.
type(hdf5_error)          :: error        !< The error.
real(R8P), allocatable    :: x(:,:)       !< Reals read.
integer(I4P), allocatable :: k(:)         !< Integers read.
character(:), allocatable :: text         !< Text read.
integer(I4P)              :: checks = 0   !< Checks done.
integer(I4P)              :: failures = 0 !< Checks failed.
integer(I4P)              :: unit, i      !< Logical unit, counter.

call f%create(DISK, error)
call fill(f)
call f%close(error)
call check(.not.error%failed(), 'the file on disk written '//trim(error%message))
call f%create('', error, store=memory_store())
call fill(f)
call f%close(error, image=image)
call check(.not.error%failed() .and. allocated(image), 'the file in memory written '//trim(error%message))
disk_bytes = file_bytes(DISK)
call check(size(image) == size(disk_bytes), 'the image is as large as the file on disk')
if (size(image) == size(disk_bytes)) call check(all(image == disk_bytes), 'the image is the file on disk, byte for byte')
call check(is_hdf5(DISK), 'the file on disk is a file of HDF5')

call f%open('', error, store=memory_store(image))
call check(.not.error%failed(), 'the image opened '//trim(error%message))
call f%read_allocatable('/fields/pressure', x, error)
call check(.not.error%failed(), 'reals read from memory '//trim(error%message))
if (allocated(x)) call check(all(x == pressure()), 'reals read from memory, their values')
call f%read_allocatable('/fields/compressed', x, error)
call check(.not.error%failed(), 'a compressed dataset read from memory '//trim(error%message))
if (allocated(x)) call check(all(x == pressure()), 'a compressed dataset read from memory, its values')
call f%read_allocatable('/fields/ids', k, error)
call check(.not.error%failed(), 'integers read from memory '//trim(error%message))
if (allocated(k)) call check(all(k == [(i, i=1, 10)]), 'integers read from memory, their values')
call f%read_allocatable('/', text, error, attribute='title')
call check(.not.error%failed(), 'an attribute read from memory '//trim(error%message))
if (allocated(text)) call check(text == 'in memory', 'an attribute read from memory, its value')
call f%close(error, image=disk_bytes) ! a file read gives its bytes too
call check(.not.error%failed() .and. size(disk_bytes) == size(image), 'the image of a file read')

open(newunit=unit, file=COPY, access='stream', form='unformatted', status='replace', action='write')
write(unit) image
close(unit)
call f%open(COPY, error)
call f%read_allocatable('/fields/pressure', x, error)
call check(.not.error%failed(), 'the image written to disk, read '//trim(error%message))
if (allocated(x)) call check(all(x == pressure()), 'the image written to disk, its values')
call f%close

call f%open('', error, store=memory_store())
call check(error%code == HDF5_ERROR_OPEN, 'a store in memory without bytes refused: '//trim(error%message))
call f%close
call f%open('', error, store=memory_store(int([(i, i=1, 100)], I1P)))
call check(error%failed(), 'bytes that are not a file refused: '//trim(error%message))
call f%close

call delete(DISK)
call delete(COPY)
if (failures > 0) error stop 'hdfor_test_memory: failed'
print '(A,I0,A)', 'hdfor_test_memory: ok (', checks, ' checks)'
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

   pure function pressure() result(p)
   !< Return a field.
   real(R8P)    :: p(30,20) !< The field.
   integer(I4P) :: a, b     !< Counters.

   do b = 1, 20
      do a = 1, 30
         p(a,b) = real(a, R8P) * 0.5_R8P + real(b, R8P) * 10._R8P
      enddo
   enddo
   endfunction pressure

   subroutine fill(g)
   !< Write the objects of the file.
   type(hdf5_file), intent(inout) :: g     !< The file.
   type(hdf5_error)               :: e     !< The error.
   type(hdf5_dataset)             :: d     !< A dataset that grows.

   call g%write('/fields/pressure', pressure(), e)
   call g%write('/fields/compressed', pressure(), e, compression=6)
   call g%write('/fields/ids', [(i, i=1, 10)], e)
   call g%write('/fields/single', real(pressure(), R4P), e)
   call g%write('/notes/text', 'a file in memory', e)
   call g%write('/', 'in memory', e, attribute='title')
   call g%declare('/series', 0._R8P, [3_I8P, 0_I8P], e, max_dims=[3_I8P, HDF5_UNLIMITED])
   d = g%dataset('/series', e)
   call g%append(d, [1._R8P, 2._R8P, 3._R8P], e)
   call g%append(d, [4._R8P, 5._R8P, 6._R8P], e)
   call check(.not.e%failed(), 'objects written '//trim(e%message))
   endsubroutine fill

   function file_bytes(name) result(b)
   !< Return the bytes of a file.
   character(*), intent(in)  :: name !< Its name.
   integer(I1P), allocatable :: b(:) !< Its bytes.
   integer(I4P)              :: u    !< Logical unit.
   integer(I8P)              :: n    !< Its size.

   inquire(file=name, size=n)
   allocate(b(n))
   open(newunit=u, file=name, access='stream', form='unformatted', status='old', action='read')
   read(u) b
   close(u)
   endfunction file_bytes

   subroutine delete(name)
   !< Delete a file.
   character(*), intent(in) :: name !< Its name.
   integer(I4P)             :: u    !< Logical unit.

   open(newunit=u, file=name, status='old')
   close(u, status='delete')
   endsubroutine delete
endprogram hdfor_test_memory

!< HDFor test: compressed datasets written and read back.
program hdfor_test_write_compression
!< HDFor test: compressed datasets written and read back.
!<
!< With the environment variable HDFOR_TEST_OUTPUT the files go to that directory and stay there, for scripts/judge.py.
use hdfor
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
character(:), allocatable :: output       !< Directory of the files.
character(512)            :: argument     !< Value of the environment variable.
logical                   :: is_kept      !< The files stay.
integer(I4P)              :: checks = 0   !< Checks done.
integer(I4P)              :: failures = 0 !< Checks failed.

call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
is_kept = argument /= ''
output = ''
if (is_kept) output = trim(argument)//'/'
call test_kinds(output//'hdfor_written_compression.h5')
call test_many_chunks(output//'hdfor_written_chunks.h5')
call test_errors
if (failures > 0) error stop 'hdfor_test_write_compression: failed'
print '(A,I0,A)', 'hdfor_test_write_compression: ok (', checks, ' checks)'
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

   subroutine delete(filename)
   !< Delete a file, unless the files are to stay.
   character(*), intent(in) :: filename !< Its name.
   integer(I4P)             :: unit     !< Logical unit.

   if (is_kept) return
   open(newunit=unit, file=filename, status='old')
   close(unit, status='delete')
   endsubroutine delete

   elemental function wave(i) result(v)
   !< Return the value of a smooth field.
   integer(I4P), intent(in) :: i !< An element.
   real(R8P)                :: v !< Its value.

   v = sin(real(i, R8P) / 5000._R8P) * (1._R8P + real(i / 100000, R8P))
   endfunction wave

   subroutine test_kinds(filename)
   !< Every kind, every way to divide an array, data that do not shrink.
   character(*), intent(in)  :: filename     !< Name of the file.
   type(hdf5_file)           :: f            !< The file.
   type(hdf5_error)          :: error        !< The error.
   integer(I1P), allocatable :: i1(:,:)      !< Integers.
   integer(I2P), allocatable :: i2(:,:)      !< Integers.
   integer(I4P), allocatable :: i4(:,:)      !< Integers.
   integer(I8P), allocatable :: i8(:,:)      !< Integers.
   real(R4P), allocatable    :: r4(:,:)      !< Reals.
   real(R8P), allocatable    :: r8(:,:)      !< Reals.
   real(R8P), allocatable    :: large(:,:,:) !< Reals in several chunks, the last one not full.
   real(R8P), allocatable    :: back(:,:,:)  !< The same, read back.
   real(R8P), allocatable    :: wide(:,:,:)  !< Reals with the first dimension divided.
   integer(I8P), allocatable :: noise(:)     !< Integers that do not shrink.
   integer(I8P), allocatable :: noise_back(:) !< The same, read back.
   character(6)              :: t(500)       !< Texts.
   character(:), allocatable :: u(:)         !< Texts.
   integer(I8P)              :: seed         !< State of the noise.
   integer(I4P)              :: i            !< Counter.
   integer(I4P)              :: v            !< A value.

   allocate(large(400,301,7), wide(150001,2,3), noise(5000))
   do i = 1, size(large) ! loops: ifx builds the arrays of constructors on the stack
      large(1+mod(i-1, 400),1+mod((i-1)/400, 301),1+(i-1)/(400*301)) = wave(i)
   enddo
   do i = 1, size(wide)
      wide(1+mod(i-1, 150001),1+mod((i-1)/150001, 2),1+(i-1)/(2*150001)) = wave(i)
   enddo
   seed = 20261215_I8P
   do i = 1, size(noise)
      seed = mod(seed * 48271_I8P, 2147483647_I8P)
      noise(i) = seed * 4294967296_I8P
      seed = mod(seed * 48271_I8P, 2147483647_I8P)
      noise(i) = noise(i) + seed * 2_I8P
   enddo
   do i = 1, size(t)
      write(t(i), '(A,I4.4)') 't', i
   enddo
   call f%create(filename, error)
   call f%write('/I1P', reshape(int(mod([(i, i=0, 1199)], 50), I1P), [40,30]), error, compression=6)
   call f%write('/I2P', reshape(int([(i, i=0, 1199)], I2P), [40,30]), error, compression=6)
   call f%write('/I4P', reshape([(i, i=0, 1199)], [40,30]), error, compression=1)
   call f%write('/I8P', reshape(int([(i, i=0, 1199)], I8P), [40,30]), error, compression=9)
   call f%write('/R4P', reshape(real(wave([(i, i=0, 1199)]), R4P), [40,30]), error, compression=6)
   call f%write('/R8P', reshape(wave([(i, i=0, 1199)]), [40,30]), error, compression=6)
   call check(.not.error%failed(), 'every kind written '//trim(error%message))
   call f%write('/group/large', large, error, compression=6)
   call check(.not.error%failed(), 'several chunks written '//trim(error%message))
   call f%write('/group/wide', wide, error, compression=1)
   call check(.not.error%failed(), 'the first dimension divided '//trim(error%message))
   call f%write('/noise', noise, error, compression=9)
   call check(.not.error%failed(), 'data that do not shrink '//trim(error%message))
   call f%write('/text', t, error, compression=6)
   call check(.not.error%failed(), 'text written '//trim(error%message))
   call f%write('/scalar', 5, error, compression=6)
   call f%write('/empty', noise(1:0), error, compression=6)
   call f%write('/one', noise(1:1), error, compression=6)
   call f%write('/none', noise(1:10), error, compression=0)
   call check(.not.error%failed(), 'what has nothing to compress '//trim(error%message))
   call f%write('/group/large', 'K', error, attribute='unit')
   call f%close(error)
   call check(.not.error%failed(), 'closed '//trim(error%message))
   call f%open(filename, error)
   call f%read_allocatable('/I1P', i1, error)
   call check(.not.error%failed() .and. all(i1 == reshape(int(mod([(i, i=0, 1199)], 50), I1P), [40,30])), 'I1P')
   call f%read_allocatable('/I2P', i2, error)
   call check(.not.error%failed() .and. all(i2 == reshape(int([(i, i=0, 1199)], I2P), [40,30])), 'I2P')
   call f%read_allocatable('/I4P', i4, error)
   call check(.not.error%failed() .and. all(i4 == reshape([(i, i=0, 1199)], [40,30])), 'I4P')
   call f%read_allocatable('/I8P', i8, error)
   call check(.not.error%failed() .and. all(i8 == reshape(int([(i, i=0, 1199)], I8P), [40,30])), 'I8P')
   call f%read_allocatable('/R4P', r4, error)
   call check(.not.error%failed() .and. all(r4 == reshape(real(wave([(i, i=0, 1199)]), R4P), [40,30])), 'R4P')
   call f%read_allocatable('/R8P', r8, error)
   call check(.not.error%failed() .and. all(r8 == reshape(wave([(i, i=0, 1199)]), [40,30])), 'R8P')
   call f%read_allocatable('/group/large', back, error)
   call check(.not.error%failed(), 'several chunks '//trim(error%message))
   call check(all(back == large), 'and their values')
   call f%read_allocatable('/group/wide', back, error)
   call check(.not.error%failed(), 'the first dimension divided '//trim(error%message))
   call check(all(back == wide), 'and its values')
   call f%read_allocatable('/noise', noise_back, error)
   call check(.not.error%failed() .and. all(noise_back == noise), 'data that do not shrink '//trim(error%message))
   call f%read_allocatable('/text', u, error)
   call check(.not.error%failed() .and. size(u) == size(t), 'text '//trim(error%message))
   if (size(u) == size(t)) call check(all(u == t), 'and its values')
   call f%read('/scalar', v, error)
   call check(.not.error%failed() .and. v == 5, 'a single value')
   call f%read_allocatable('/empty', noise_back, error)
   call check(.not.error%failed() .and. size(noise_back) == 0, 'no values')
   call f%read_allocatable('/one', noise_back, error)
   call check(.not.error%failed() .and. noise_back(1) == noise(1), 'an array of one')
   call f%close
   call delete(filename)
   endsubroutine test_kinds

   subroutine test_many_chunks(filename)
   !< More chunks than a node of the B-tree holds.
   character(*), intent(in)  :: filename !< Name of the file.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   integer(I1P), allocatable :: x(:,:)   !< Integers, 70 chunks.
   integer(I1P), allocatable :: y(:,:)   !< The same, read back.
   integer(I4P)              :: i, j     !< Counters.

   allocate(x(1000000,70))
   do j = 1, size(x, dim=2)
      do i = 1, size(x, dim=1)
         x(i,j) = int(mod(i / 1000 + j, 100), I1P)
      enddo
   enddo
   call f%create(filename, error)
   call f%write('/x', x, error, compression=1)
   call f%close(error)
   call check(.not.error%failed(), '70 chunks written '//trim(error%message))
   call f%open(filename, error)
   call f%read_allocatable('/x', y, error)
   call check(.not.error%failed(), '70 chunks read back '//trim(error%message))
   call check(all(x == y), 'and their values')
   call f%close
   call delete(filename)
   endsubroutine test_many_chunks

   subroutine test_errors()
   !< What cannot be compressed.
   character(*), parameter :: FILENAME = 'hdfor_test_write_compression.tmp' !< Scratch file.
   type(hdf5_file)  :: f     !< The file.
   type(hdf5_error) :: error !< The error.
   integer(I4P)     :: unit  !< Logical unit.

   call f%create(FILENAME, error)
   call f%write('/a', [1, 2], error, compression=10)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'a level too high: '//trim(error%message))
   call f%write('/a', [1, 2], error, compression=-1)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'a level too low')
   call f%write('/', [1, 2], error, attribute='a', compression=1)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'an attribute: '//trim(error%message))
   call check(.not.f%has('/a'), 'what was refused is not there')
   call f%write('/a', [1, 2], error, compression=1)
   call f%write('/a', [1, 2], error, compression=1)
   call check(error%code == HDF5_ERROR_EXISTS, 'a dataset written twice')
   call f%close(error)
   call check(.not.error%failed(), 'the file is sound after the errors')
   open(newunit=unit, file=FILENAME, status='old')
   close(unit, status='delete')
   endsubroutine test_errors
endprogram hdfor_test_write_compression

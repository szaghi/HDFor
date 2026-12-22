!< HDFor test: datasets declared first, their data written later.
program hdfor_test_declare
!< HDFor test: datasets declared first, their data written later.
!<
!< A dataset can be added before its data exist (`declare`), and written later (`write`): in one piece, its place is kept;
!< compressed, its chunks wait until `flush` or `close`. It is how the ranks of an MPI program write one file; here, one
!< process. With the environment variable HDFOR_TEST_OUTPUT the files go to that directory and stay there, for
!< scripts/judge.py.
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
call test_kinds(output//'hdfor_written_declared.h5', 0_I4P)
call test_kinds(output//'hdfor_written_declared_compressed.h5', 6_I4P)
call test_flush(output//'hdfor_written_declared_flush.h5')
call test_errors(output//'hdfor_written_declared_errors.h5')
call test_text(output//'hdfor_written_declared_text.h5')
call test_nonblocking(output//'hdfor_written_declared_nonblocking.h5')
if (failures > 0) error stop 'hdfor_test_declare: failed'
print '(A,I0,A)', 'hdfor_test_declare: ok (', checks, ' checks)'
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

   subroutine test_kinds(filename, level)
   !< Every kind, declared in an order and written in another, beside datasets written at once; read back.
   character(*), intent(in)  :: filename !< Name of the file.
   integer(I4P), intent(in)  :: level    !< Level of compression of the declared datasets.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   real(R8P),    allocatable :: r8(:,:,:), r8_(:,:,:) !< Reals, written and read.
   real(R4P),    allocatable :: r4(:,:), r4_(:,:)     !< Reals, written and read.
   integer(I8P), allocatable :: i8(:), i8_(:)         !< Integers, written and read.
   integer(I4P), allocatable :: i4(:,:), i4_(:,:)     !< Integers, written and read.
   integer(I2P), allocatable :: i2(:), i2_(:)         !< Integers, written and read.
   integer(I1P), allocatable :: i1(:,:), i1_(:,:)     !< Integers, written and read.
   integer(I4P)              :: plain(7), plain_(7)   !< A dataset written at once.
   integer(I4P)              :: i                     !< Counter.

   allocate(r8(40,30,20), r4(300,200), i8(5000), i4(70,90), i2(3000), i1(128,40))
   r8 = reshape([(sin(real(i, R8P) / 300._R8P), i=1, size(r8))], shape(r8))
   r4 = reshape([(real(i, R4P) / 7._R4P, i=1, size(r4))], shape(r4))
   i8 = [(int(i, I8P) * 1000000007_I8P, i=1, size(i8))]
   i4 = reshape([(i - 3000, i=1, size(i4))], shape(i4))
   i2 = [(int(mod(i, 30000), I2P), i=1, size(i2))]
   i1 = reshape([(int(mod(i, 100), I1P), i=1, size(i1))], shape(i1))
   plain = [(i * i, i=1, 7)]
   call f%create(filename, error)
   call check(error%code == HDF5_OK, filename//': created')
   call f%declare('/fields/r8', 0._R8P, shape(r8, kind=I8P), error, compression=level)
   call check(error%code == HDF5_OK, filename//': r8 declared')
   call f%declare('/fields/r4', 0._R4P, shape(r4, kind=I8P), error, compression=level)
   call f%declare('/i8', 0_I8P, shape(i8, kind=I8P), error, compression=level)
   call f%write('/plain', plain, error)
   call check(error%code == HDF5_OK, filename//': written at once, between the declarations')
   call f%declare('/fields/i4', 0_I4P, shape(i4, kind=I8P), error, compression=level)
   call f%declare('/i2', 0_I2P, shape(i2, kind=I8P), error, compression=level)
   call f%declare('/i1', 0_I1P, shape(i1, kind=I8P), error, compression=level)
   call f%declare('/one', 0._R8P, [integer(I8P) ::], error)
   call check(error%code == HDF5_OK, filename//': a single number declared')
   call f%write('/fields/r8', 3.5_R8P, error, attribute='scale')
   call check(error%code == HDF5_OK, filename//': an attribute of a declared dataset, before its data')
   call f%write('/i1', i1, error)
   call f%write('/i2', i2, error)
   call f%write('/fields/i4', i4, error)
   call f%write('/i8', i8, error)
   call f%write('/fields/r4', r4, error)
   call f%write('/fields/r8', r8, error)
   call check(error%code == HDF5_OK, filename//': r8 written')
   call f%write('/one', 2.25_R8P, error)
   call check(error%code == HDF5_OK, filename//': the single number written')
   call f%close(error)
   call check(error%code == HDF5_OK, filename//': closed')
   call f%open(filename, error)
   call check(error%code == HDF5_OK, filename//': opened')
   call f%read_allocatable('/fields/r8', r8_, error)
   call check(error%code == HDF5_OK .and. all(r8_ == r8), filename//': r8 read back')
   call f%read_allocatable('/fields/r4', r4_, error)
   call check(error%code == HDF5_OK .and. all(r4_ == r4), filename//': r4 read back')
   call f%read_allocatable('/i8', i8_, error)
   call check(error%code == HDF5_OK .and. all(i8_ == i8), filename//': i8 read back')
   call f%read_allocatable('/fields/i4', i4_, error)
   call check(error%code == HDF5_OK .and. all(i4_ == i4), filename//': i4 read back')
   call f%read_allocatable('/i2', i2_, error)
   call check(error%code == HDF5_OK .and. all(i2_ == i2), filename//': i2 read back')
   call f%read_allocatable('/i1', i1_, error)
   call check(error%code == HDF5_OK .and. all(i1_ == i1), filename//': i1 read back')
   call f%read('/plain', plain_, error)
   call check(error%code == HDF5_OK .and. all(plain_ == plain), filename//': the dataset written at once read back')
   call f%close
   call delete(filename)
   endsubroutine test_kinds

   subroutine test_flush(filename)
   !< Compressed datasets declared and written before a flush, then more after it.
   character(*), intent(in)  :: filename !< Name of the file.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   real(R8P), allocatable    :: a(:,:), b(:)   !< The data.
   real(R8P), allocatable    :: a_(:,:), b_(:) !< The data, read back.
   integer(I4P)              :: i              !< Counter.

   allocate(a(1000,300), b(500))
   a = reshape([(cos(real(i, R8P) / 900._R8P), i=1, size(a))], shape(a))
   b = [(real(i, R8P), i=1, size(b))]
   call f%create(filename, error)
   call f%declare('/a', 0._R8P, shape(a, kind=I8P), error, compression=4)
   call f%write('/a', a, error)
   call f%flush(error)
   call check(error%code == HDF5_OK, filename//': flushed after a compressed dataset')
   call f%declare('/b', 0._R8P, shape(b, kind=I8P), error, compression=4)
   call f%write('/b', b, error)
   call f%close(error)
   call check(error%code == HDF5_OK, filename//': closed after a second compressed dataset')
   call f%open(filename, error)
   call f%read_allocatable('/a', a_, error)
   call check(error%code == HDF5_OK .and. all(a_ == a), filename//': the dataset before the flush read back')
   call f%read_allocatable('/b', b_, error)
   call check(error%code == HDF5_OK .and. all(b_ == b), filename//': the dataset after the flush read back')
   call f%close
   call delete(filename)
   endsubroutine test_flush

   subroutine test_nonblocking(filename)
   !< Writes started (`nonblocking=.true.`) by one process: written before the call returns, in place, copied, from a strided
   !< section and of integers, then `wait` (nothing left to wait for); read back. The copied array and the section are
   !< overwritten right after the call.
   character(*), intent(in)               :: filename !< Name of the file.
   type(hdf5_file)                        :: f        !< The file.
   type(hdf5_error)                       :: error    !< The error.
   real(R8P),    allocatable, asynchronous :: a(:,:), b(:,:), z(:,:) !< The data.
   integer(I4P), allocatable, asynchronous :: k(:)                   !< Integers.
   real(R8P),    allocatable              :: a_(:,:), b_(:,:), z_(:), expected(:) !< The data read back, and expected.
   integer(I4P), allocatable              :: k_(:)    !< The integers, read back.
   integer(I4P)                           :: i        !< Counter.

   allocate(a(30,20), z(2,30))
   a = reshape([(real(i, R8P) * 0.5_R8P, i=1, size(a))], shape(a))
   b = a + 1._R8P
   z(1,:) = a(:,1) * 3._R8P
   z(2,:) = -1._R8P
   expected = z(1,:)
   k = [(i * 7_I4P, i=1, 17)]
   call f%create(filename, error)
   call f%declare('/in_place', 0._R8P, shape(a, kind=I8P), error)
   call f%declare('/copied', 0._R8P, shape(b, kind=I8P), error)
   call f%declare('/strided', 0._R8P, [30_I8P], error)
   call f%declare('/integers', 0_I4P, [17_I8P], error)
   call check(error%code == HDF5_OK, filename//': declared')
   call f%write('/in_place', a, error, nonblocking=.true.)
   call check(error%code == HDF5_OK, filename//': started in place')
   call f%write('/copied', b, error, nonblocking=.true., copy=.true.)
   b = -1._R8P
   call check(error%code == HDF5_OK, filename//': started copied')
   call f%write('/strided', z(1,:), error, nonblocking=.true.)
   z = -2._R8P
   call check(error%code == HDF5_OK, filename//': started from a strided section')
   call f%write('/integers', k, error, nonblocking=.true.)
   call check(error%code == HDF5_OK, filename//': integers started')
   call f%wait(error)
   call check(error%code == HDF5_OK, filename//': waited')
   call f%close(error)
   call check(error%code == HDF5_OK, filename//': closed')
   call f%open(filename, error)
   call f%read_allocatable('/in_place', a_, error)
   call check(error%code == HDF5_OK .and. all(a_ == a), filename//': in place, read back')
   call f%read_allocatable('/copied', b_, error)
   call check(error%code == HDF5_OK .and. all(b_ == a + 1._R8P), filename//': copied, read back')
   call f%read_allocatable('/strided', z_, error)
   call check(error%code == HDF5_OK .and. all(z_ == expected), filename//': the strided section, read back')
   call f%read_allocatable('/integers', k_, error)
   call check(error%code == HDF5_OK .and. all(k_ == k), filename//': integers, read back')
   call f%close
   call delete(filename)
   endsubroutine test_nonblocking

   subroutine test_errors(filename)
   !< What a declared dataset refuses.
   character(*), intent(in) :: filename !< Name of the file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   real(R8P)                :: x(10,4)  !< The data.

   x = 1._R8P
   call f%declare('/x', 0._R8P, shape(x, kind=I8P), error)
   call check(error%code == HDF5_ERROR_STATE, 'declared before the file is created')
   call f%create(filename, error)
   call f%declare('/x', 0._R8P, shape(x, kind=I8P), error, owner=1_I4P)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'an owner that is not a rank of the file')
   call f%declare('/x', .true., shape(x, kind=I8P), error)
   call check(error%code == HDF5_ERROR_KIND, 'declared of a kind HDFor does not write')
   call f%declare('/x', 0._R8P, shape(x, kind=I8P), error, compression=12_I4P)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'declared with a level of compression out of range')
   call f%declare('/x', 0._R8P, shape(x, kind=I8P), error)
   call check(error%code == HDF5_OK, 'declared')
   call f%declare('/x', 0._R8P, shape(x, kind=I8P), error)
   call check(error%code == HDF5_ERROR_EXISTS, 'declared twice')
   call f%write('/x', int(x, I4P), error)
   call check(error%code == HDF5_ERROR_KIND, 'written of another kind')
   call f%write('/x', x(1:5,:), error)
   call check(error%code == HDF5_ERROR_SHAPE, 'written with another shape')
   call f%write('/x', x, error, compression=3_I4P)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'written with another compression')
   call f%write('/x', x, error)
   call check(error%code == HDF5_OK, 'written')
   call f%write('/x', x, error)
   call check(error%code == HDF5_ERROR_EXISTS, 'written twice')
   call f%close(error)
   call check(error%code == HDF5_ERROR_STATE, 'closed after a declaration refused (declared twice): not finished')
   call delete(filename)
   call f%create(filename, error)
   call f%declare('/y', 0._R8P, shape(x, kind=I8P), error, compression=2_I4P)
   call f%close(error)
   call check(error%code == HDF5_ERROR_STATE, 'closed with a compressed dataset declared and not written')
   call delete(filename)
   endsubroutine test_errors
   subroutine test_text(filename)
   !< Text declared, with the length of the model, and written later: shorter texts padded, a longer one refused.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   character(10)            :: names(3) !< The texts read back.
   character(:), allocatable :: title   !< A text read back.
   character(:), allocatable :: mold    !< The model of the texts.
   integer                   :: length  !< Their length less one.

   call f%create(filename, error)
   length = 9 + int(len(filename) / 1000) ! 9, but known only at run time
   mold = repeat(' ', length + 1)         ! through a variable: nvfortran 26.9 gives repeat() in the call the length 1 (#3)
   call f%declare('/names', mold, [3_I8P], error)
   call check(.not.error%failed(), 'text declared: '//trim(error%message))
   call f%declare('/title', 'model of 16 chars', [integer(I8P) ::], error)
   call check(.not.error%failed(), 'a single text declared: '//trim(error%message))
   call f%declare('/packed', repeat(' ', 10), [3_I8P], error, compression=6_I4P)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'text declared compressed, refused: '//trim(error%message))
   call f%write('/names', [character(11) :: 'eleven char', 'b', 'c'], error)
   call check(error%code == HDF5_ERROR_SHAPE, 'texts longer than declared, refused: '//trim(error%message))
   call f%write('/names', [character(6) :: 'block', 'u', 'energy'], error)
   call check(.not.error%failed(), 'shorter texts written, padded: '//trim(error%message))
   call f%write('/title', 'a run', error)
   call check(.not.error%failed(), 'a single text written: '//trim(error%message))
   call f%close(error)
   call check(.not.error%failed(), 'text: closed '//trim(error%message))
   call f%open(filename, error)
   call f%read('/names', names, error)
   call check(.not.error%failed() .and. names(1) == 'block' .and. names(2) == 'u' .and. names(3) == 'energy', &
              'texts read back: '//trim(error%message))
   call f%read_allocatable('/title', title, error)
   call check(.not.error%failed() .and. title == 'a run', 'a single text read back: '//trim(error%message))
   call f%close(error)
   if (.not.is_kept) call delete(filename)
   endsubroutine test_text
endprogram hdfor_test_declare

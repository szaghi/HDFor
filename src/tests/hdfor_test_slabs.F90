!< HDFor test: parts of datasets, boxes, read and written through a handle.
program hdfor_test_slabs
!< HDFor test: parts of datasets, boxes, read and written through a handle.
!<
!< Datasets of the six kinds and of rank 1 to 7, in one piece and compressed, are declared and written by boxes with a stride, then
!< read whole and by boxes chosen at random; every element is a known function of its place, so each box is checked against what
!< it must hold. Then the refusals. Last, a compressed dataset of 128 MB (2 GB with HDFOR_TEST_LARGE) is read by a box of 1 % of
!< its elements: the bytes read from the file, counted by the system, must be less than 3 % of the file (with LFortran, whose
!< runtime reads ahead in threads of its own, the number is printed and not checked).
!< With the environment variable HDFOR_TEST_OUTPUT the files go to that directory and stay there, for scripts/judge.py and
!< scripts/check_slabs.py.
use, intrinsic :: iso_fortran_env, only : compiler_version
use hdfor
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
character(:), allocatable :: output       !< Directory of the files.
character(512)            :: argument     !< Value of an environment variable.
logical                   :: is_kept      !< The files stay.
logical                   :: is_large     !< The large dataset is of 2 GB.
integer(I4P)              :: checks = 0   !< Checks done.
integer(I4P)              :: failures = 0 !< Checks failed.

call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
is_kept = argument /= ''
output = ''
if (is_kept) output = trim(argument)//'/'
call get_environment_variable('HDFOR_TEST_LARGE', argument)
is_large = argument /= ''
call test_kinds(output//'hdfor_written_slabs.h5')
call test_errors(output//'hdfor_written_slabs_errors.h5')
call test_large(output//'hdfor_written_slabs_large.h5')
if (failures > 0) error stop 'hdfor_test_slabs: failed'
print '(A,I0,A)', 'hdfor_test_slabs: ok (', checks, ' checks)'
contains
   subroutine check(passed, what)
   !< Count a check, and tell which one failed.
   logical,      intent(in) :: passed !< The check passed.
   character(*), intent(in) :: what   !< What was checked.

   checks = checks + 1_I4P
   if (.not.passed) then
      failures = failures + 1_I4P
      print '(A)', 'FAILED: '//what
   endif
   endsubroutine check

   pure function dims_of(r) result(dims)
   !< Dimensions of the dataset of rank r: none a multiple of a chunk, some odd.
   integer(I4P), intent(in) :: r       !< Rank.
   integer(I8P)             :: dims(r) !< Dimensions.
   integer(I8P), parameter  :: all_(7,7) = reshape([37_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, &
                                                    9_I8P, 7_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, &
                                                    5_I8P, 4_I8P, 6_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, &
                                                    3_I8P, 4_I8P, 2_I8P, 5_I8P, 0_I8P, 0_I8P, 0_I8P, &
                                                    3_I8P, 2_I8P, 2_I8P, 3_I8P, 4_I8P, 0_I8P, 0_I8P, &
                                                    2_I8P, 3_I8P, 1_I8P, 2_I8P, 2_I8P, 3_I8P, 0_I8P, &
                                                    3_I8P, 2_I8P, 2_I8P, 1_I8P, 2_I8P, 2_I8P, 3_I8P], [7, 7])

   dims = all_(1:r,r)
   endfunction dims_of

   pure function box_index(dims, start, count, stride) result(list)
   !< Return the places, from 0, of the elements of a box in their dataset, in the order of Fortran.
   integer(I8P), intent(in)  :: dims(:)   !< Dimensions of the dataset.
   integer(I8P), intent(in)  :: start(:)  !< First element, from 1.
   integer(I8P), intent(in)  :: count(:)  !< Elements.
   integer(I8P), intent(in)  :: stride(:) !< Steps.
   integer(I8P), allocatable :: list(:)   !< The places.
   integer(I8P)              :: j(size(dims)) !< Element of the box.
   integer(I8P)              :: e, at, step !< Counters.
   integer(I4P)              :: k         !< Counter.

   allocate(list(product(count)))
   j = 0_I8P
   do e = 1_I8P, size(list, kind=I8P)
      at = 0_I8P
      step = 1_I8P
      do k = 1, size(dims)
         at = at + (start(k) - 1_I8P + j(k) * stride(k)) * step
         step = step * dims(k)
      enddo
      list(e) = at
      do k = 1, size(dims)
         j(k) = j(k) + 1_I8P
         if (j(k) < count(k)) exit
         j(k) = 0_I8P
      enddo
   enddo
   endfunction box_index

   function next(seed)
   !< Return a number from 0 to huge, and the next seed (a linear congruential generator: the same boxes at every run).
   integer(I4P), intent(inout) :: seed !< Seed.
   integer(I4P)                :: next !< The number.

   seed = int(mod(1103515245_I8P * seed + 12345_I8P, 2147483648_I8P), I4P)
   next = seed / 65536_I4P
   endfunction next

   pure function values_I1P(list) result(x)
   !< Values of kind I1P at places.
   integer(I8P), intent(in) :: list(:)         !< Places.
   integer(I1P)             :: x(size(list))   !< Values.
   x = int(mod(list, 101_I8P) - 50_I8P, I1P)
   endfunction values_I1P

   pure function values_I2P(list) result(x)
   !< Values of kind I2P at places.
   integer(I8P), intent(in) :: list(:)         !< Places.
   integer(I2P)             :: x(size(list))   !< Values.
   x = int(mod(list * 7_I8P, 30011_I8P) - 15000_I8P, I2P)
   endfunction values_I2P

   pure function values_I4P(list) result(x)
   !< Values of kind I4P at places.
   integer(I8P), intent(in) :: list(:)         !< Places.
   integer(I4P)             :: x(size(list))   !< Values.
   x = int(list * 3_I8P - 7_I8P, I4P)
   endfunction values_I4P

   pure function values_I8P(list) result(x)
   !< Values of kind I8P at places.
   integer(I8P), intent(in) :: list(:)         !< Places.
   integer(I8P)             :: x(size(list))   !< Values.
   x = list * 1000003_I8P
   endfunction values_I8P

   pure function values_R4P(list) result(x)
   !< Values of kind R4P at places.
   integer(I8P), intent(in) :: list(:)         !< Places.
   real(R4P)                :: x(size(list))   !< Values.
   x = real(list, R4P) * 0.5_R4P
   endfunction values_R4P

   pure function values_R8P(list) result(x)
   !< Values of kind R8P at places.
   integer(I8P), intent(in) :: list(:)         !< Places.
   real(R8P)                :: x(size(list))   !< Values.
   x = real(list, R8P) * 0.25_R8P - 3._R8P
   endfunction values_R8P

   subroutine test_kinds(filename)
   !< Every kind, every rank, in one piece and compressed: written by boxes, read whole and by boxes.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.

   call f%create(filename, error)
   call check(.not.error%failed(), 'create '//filename)
   call write_kind_R8P(f)
   call write_kind_R4P(f)
   call write_kind_I8P(f)
   call write_kind_I4P(f)
   call write_kind_I2P(f)
   call write_kind_I1P(f)
   call f%close(error)
   call check(.not.error%failed(), 'close '//filename//' '//trim(error%message))
   call f%open(filename, error)
   call check(.not.error%failed(), 'open '//filename)
   call read_kind_R8P(f)
   call read_kind_R4P(f)
   call read_kind_I8P(f)
   call read_kind_I4P(f)
   call read_kind_I2P(f)
   call read_kind_I1P(f)
   call f%close(error)
   if (.not.is_kept) call delete(filename)
   endsubroutine test_kinds

   subroutine test_errors(filename)
   !< What is refused: a box beyond its dataset, a handle of another file, a dataset not declared, another kind, a chunk rewritten.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f, g     !< The files.
   type(hdf5_dataset)       :: d, e     !< Datasets.
   type(hdf5_error)         :: error    !< The error.
   real(R8P)                :: x(4)     !< A box.
   integer(I4P)             :: i(4)     !< A box of another kind.
   integer(I4P)             :: n        !< Counter.

   x = 1._R8P
   call f%create(filename, error)
   call f%declare('/plain', 0._R8P, [10_I8P, 3_I8P], error)
   call f%declare('/packed', 0._R8P, [10_I8P, 3_I8P], error, compression=1_I4P)
   call f%declare('/sparse', 0._R8P, [10_I8P, 3_I8P], error, compression=1_I4P)
   call f%write('/whole', x, error)
   d = f%dataset('/plain', error)
   call f%write(d, x, error, start=[8_I8P, 3_I8P])
   call check(error%code == HDF5_ERROR_SHAPE, 'a box beyond its dataset: '//trim(error%message))
   call f%write(d, x, error, start=[0_I8P, 1_I8P])
   call check(error%code == HDF5_ERROR_ARGUMENT, 'a box from 0: '//trim(error%message))
   call f%write(d, x, error, stride=[0_I8P, 1_I8P])
   call check(error%code == HDF5_ERROR_ARGUMENT, 'a stride of 0: '//trim(error%message))
   call f%write(d, x, error, start=[1_I8P])
   call check(error%code == HDF5_ERROR_ARGUMENT, 'a start of another rank: '//trim(error%message))
   call f%write(d, x, error, count=[3_I8P, 1_I8P])
   call check(error%code == HDF5_ERROR_SHAPE, 'a count for another number of elements: '//trim(error%message))
   call f%write(d, i, error)
   call check(error%code == HDF5_ERROR_KIND, 'another kind: '//trim(error%message))
   call f%write(d, x, error)
   call check(.not.error%failed(), 'a box written: '//trim(error%message))
   call f%write('/plain', reshape([(1._R8P, n=1, 30)], [10, 3]), error)
   call check(error%code == HDF5_ERROR_EXISTS, 'written whole after a box: '//trim(error%message))
   e = f%dataset('/whole', error)
   call f%write(e, x, error)
   call check(error%code == HDF5_ERROR_STATE, 'a box of a dataset not declared: '//trim(error%message))
   e = f%dataset('/nothing', error)
   call check(error%code == HDF5_ERROR_NOT_FOUND, 'the handle of nothing: '//trim(error%message))
   e = f%dataset('/packed', error)
   call f%write(e, x, error, count=[4_I8P, 1_I8P])
   call f%write(e, x, error, count=[4_I8P, 1_I8P])
   call check(.not.error%failed(), 'a chunk filled in part, written again: '//trim(error%message))
   call f%write(e, [(1._R8P, n=1, 30)], error, count=[10_I8P, 3_I8P])
   call check(.not.error%failed(), 'the chunk complete: '//trim(error%message))
   call f%write(e, x, error)
   call check(error%code == HDF5_ERROR_EXISTS, 'a chunk complete and compressed, written again: '//trim(error%message))
   e = f%dataset('/sparse', error)
   call f%write(e, [(2._R8P, n=1, 10)], error, count=[10_I8P, 1_I8P])
   call g%create(filename//'.other.h5', error)
   call g%write(d, x, error)
   call check(error%code == HDF5_ERROR_STATE, 'the handle of another file: '//trim(error%message))
   call g%close(error)
   call delete(filename//'.other.h5')
   call f%close(error)
   call check(.not.error%failed(), 'closed, the chunks never written as zeros: '//trim(error%message))
   call f%read(d, x, error)
   call check(error%code == HDF5_ERROR_STATE, 'a handle once its file is closed: '//trim(error%message))
   call f%open(filename, error)
   call f%read(d, x, error)
   call check(error%code == HDF5_ERROR_STATE, 'a handle of the file as it was open before: '//trim(error%message))
   d = f%dataset('/sparse', error)
   call f%read(d, x, error, start=[1_I8P, 3_I8P], count=[4_I8P, 1_I8P])
   call check(.not.error%failed() .and. all(x == 0._R8P), 'elements never written read zeros: '//trim(error%message))
   call f%read(d, x, error, start=[7_I8P, 1_I8P], count=[4_I8P, 1_I8P])
   call check(.not.error%failed() .and. all(x == 2._R8P), 'those written, their values: '//trim(error%message))
   call f%read(d, i, error)
   call check(error%code == HDF5_ERROR_KIND, 'read as another kind: '//trim(error%message))
   call f%close(error)
   if (.not.is_kept) call delete(filename)
   endsubroutine test_errors

   subroutine test_large(filename)
   !< A compressed dataset written by boxes, then read by a box of 1 % of its elements: few chunks are read.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_dataset)       :: d        !< The dataset.
   type(hdf5_error)         :: error    !< The error.
   real(R8P), allocatable   :: x(:,:)   !< A slab.
   integer(I8P)             :: dims(2)  !< Dimensions.
   integer(I8P)             :: slab     !< Columns of a slab written.
   integer(I8P)             :: before   !< Bytes read by the program before the box.
   integer(I8P)             :: file_bytes !< Bytes of the file.
   integer(I8P)             :: j, k, m  !< Counters.
   logical                  :: is_right !< Every slab is written.

   dims = [4096_I8P, 4096_I8P]           ! 128 MB of 8-byte reals
   if (is_large) dims(2) = 65536_I8P     ! 2 GB
   slab = 256_I8P
   call f%create(filename, error)
   call f%declare('/field', 0._R8P, dims, error, compression=1_I4P)
   d = f%dataset('/field', error)
   allocate(x(dims(1), slab))
   is_right = .true.
   do j = 0_I8P, dims(2) / slab - 1_I8P
      do k = 1_I8P, slab
         x(:,k) = value_at(dims(1) * (j * slab + k - 1_I8P) + [(m, m=0_I8P, dims(1) - 1_I8P)])
      enddo
      call f%write(d, x, error, start=[1_I8P, j * slab + 1_I8P])
      is_right = is_right .and. .not.error%failed()
   enddo
   call f%close(error)
   call check(is_right .and. .not.error%failed(), 'large: written by slabs '//trim(error%message))
   inquire(file=filename, size=file_bytes)
   call f%open(filename, error)
   d = f%dataset('/field', error)
   deallocate(x)
   allocate(x(dims(1), dims(2) / 100_I8P))
   before = bytes_read()
   call f%read(d, x, error, start=[1_I8P, dims(2) / 2_I8P])
   associate(read_ => bytes_read() - before)
      print '(A,I0,A,I0,A,F6.2,A)', 'hdfor_test_slabs: 1 % of the large dataset read with ', read_, ' bytes of ', &
            file_bytes, ' (', 100._R8P * real(read_, R8P) / real(file_bytes, R8P), ' %)'
      ! LFortran 0.69's runtime reads ahead in threads of its own: the system counts 11 %, HDFor asks for 2 %
      call check(.not.error%failed() .and. (read_ < file_bytes * 3_I8P / 100_I8P .or. &
                                             index(compiler_version(), 'LFortran') > 0), 'large: 1 % read with '// &
                 trim(str(read_))//' bytes of '//trim(str(file_bytes))//' '//trim(error%message))
   endassociate
   call check(all(x(:,5) == value_at(dims(1) * (dims(2) / 2_I8P + 3_I8P) + [(m, m=0_I8P, dims(1) - 1_I8P)])), 'large: values')
   call f%close(error)
   if (.not.is_kept) call delete(filename)
   endsubroutine test_large

   elemental function value_at(place) result(value)
   !< Value of the large dataset at a place.
   integer(I8P), intent(in) :: place !< The place, from 0.
   real(R8P)                :: value !< The value.
   value = sin(real(place, R8P) * 1.e-3_R8P)
   endfunction value_at

   function bytes_read()
   !< Return the bytes the program has read so far, as Linux counts them (/proc/self/io, rchar); -1 elsewhere.
   integer(I8P)   :: bytes_read !< The bytes.
   character(256) :: line       !< A line.
   integer(I4P)   :: unit, ios  !< The file, its status.

   bytes_read = -1_I8P
   open(newunit=unit, file='/proc/self/io', action='read', status='old', iostat=ios)
   if (ios /= 0_I4P) return
   do
      read(unit, '(A)', iostat=ios) line
      if (ios /= 0_I4P) exit
      if (line(1:6) == 'rchar:') read(line(7:), *) bytes_read
   enddo
   close(unit)
   endfunction bytes_read

   pure function str(n)
   !< Return a number as text.
   integer(I8P), intent(in) :: n   !< The number.
   character(24)            :: str !< The text.
   write(str, '(I0)') n
   endfunction str

   subroutine delete(filename)
   !< Delete a file.
   character(*), intent(in) :: filename !< The file.
   integer(I4P)             :: unit     !< Its unit.
   integer(I4P)             :: ios      !< Status.

   open(newunit=unit, file=filename, status='old', iostat=ios)
   if (ios == 0_I4P) close(unit, status='delete')
   endsubroutine delete
#define KIND_NAME 'R8P'
#define VARTYPE real(R8P)
#define WRITE_KIND write_kind_R8P
#define READ_KIND read_kind_R8P
#define VALUES_OF values_R8P
#include "hdfor_test_slabs_kind.INC"
#define KIND_NAME 'R4P'
#define VARTYPE real(R4P)
#define WRITE_KIND write_kind_R4P
#define READ_KIND read_kind_R4P
#define VALUES_OF values_R4P
#include "hdfor_test_slabs_kind.INC"
#define KIND_NAME 'I8P'
#define VARTYPE integer(I8P)
#define WRITE_KIND write_kind_I8P
#define READ_KIND read_kind_I8P
#define VALUES_OF values_I8P
#include "hdfor_test_slabs_kind.INC"
#define KIND_NAME 'I4P'
#define VARTYPE integer(I4P)
#define WRITE_KIND write_kind_I4P
#define READ_KIND read_kind_I4P
#define VALUES_OF values_I4P
#include "hdfor_test_slabs_kind.INC"
#define KIND_NAME 'I2P'
#define VARTYPE integer(I2P)
#define WRITE_KIND write_kind_I2P
#define READ_KIND read_kind_I2P
#define VALUES_OF values_I2P
#include "hdfor_test_slabs_kind.INC"
#define KIND_NAME 'I1P'
#define VARTYPE integer(I1P)
#define WRITE_KIND write_kind_I1P
#define READ_KIND read_kind_I1P
#define VALUES_OF values_I1P
#include "hdfor_test_slabs_kind.INC"
endprogram hdfor_test_slabs

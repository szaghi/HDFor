!< HDFor test: datasets that grow.
program hdfor_test_grow
!< HDFor test: datasets that grow.
!<
!< The reference file `src/tests/files/chunks_grow.h5` (scripts/make_files.py grow) holds datasets that can grow without limit,
!< in the newer format: an extensible array lists the chunks of those that grow one way, a version 2 B-tree those that grow more
!< ways. Every kind, without and with filters, holes, a dataset grown one row at a time, the array with its coordinates swizzled,
!< paged, and a B-tree two levels deep: each is read whole and by boxes, and compared with the values that wrote it. The file is
!< read from the root of the repository.
!< Then a time series of 1,000 steps of a field of 64 x 64 is written one step at a time, in one piece and compressed, flushed
!< every 100 steps; a copy taken after the flush at step 500 reads as those 500 steps, and the whole reads equal to the same array
!< written at once. Then the refusals. With HDFOR_TEST_OUTPUT the files written stay in that directory.
use hdfor
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
character(*), parameter :: REFERENCE = 'src/tests/files/chunks_grow.h5' !< The reference file.
integer(I4P)            :: checks = 0   !< Checks done.
integer(I4P)            :: failures = 0 !< Checks failed.
character(512)          :: argument     !< Value of an environment variable.
character(:), allocatable :: output     !< Directory of the files written: they stay there, for scripts/judge.py.

call test_read(REFERENCE)
call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
output = ''
if (argument /= '') output = trim(argument)//'/'
call test_series(output//'hdfor_written_grow.h5', output//'hdfor_written_grow_at_500.h5')
call test_grow_errors(output//'hdfor_written_grow_errors.h5')
if (failures > 0) error stop 'hdfor_test_grow: failed'
print '(A,I0,A)', 'hdfor_test_grow: ok (', checks, ' checks)'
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

   pure function integers(list) result(v)
   !< The integer of the reference files at each place, from 0: mod(7 i + 3, 100) - 50.
   integer(I8P), intent(in) :: list(:)       !< Places.
   integer(I8P)             :: v(size(list)) !< Values.
   v = mod(7_I8P * list + 3_I8P, 100_I8P) - 50_I8P
   endfunction integers

   pure function values_R8P(list) result(x)
   !< Values of kind R8P: i/2 - 3.
   integer(I8P), intent(in) :: list(:)       !< Places.
   real(R8P)                :: x(size(list)) !< Values.
   x = real(list, R8P) / 2._R8P - 3._R8P
   endfunction values_R8P

   pure function values_R4P(list) result(x)
   !< Values of kind R4P.
   integer(I8P), intent(in) :: list(:)       !< Places.
   real(R4P)                :: x(size(list)) !< Values.
   x = real(list, R4P) / 2._R4P - 3._R4P
   endfunction values_R4P

   pure function values_I8P(list) result(x)
   !< Values of kind I8P.
   integer(I8P), intent(in) :: list(:)       !< Places.
   integer(I8P)             :: x(size(list)) !< Values.
   x = integers(list)
   endfunction values_I8P

   pure function values_I4P(list) result(x)
   !< Values of kind I4P.
   integer(I8P), intent(in) :: list(:)       !< Places.
   integer(I4P)             :: x(size(list)) !< Values.
   x = int(integers(list), I4P)
   endfunction values_I4P

   pure function values_I2P(list) result(x)
   !< Values of kind I2P.
   integer(I8P), intent(in) :: list(:)       !< Places.
   integer(I2P)             :: x(size(list)) !< Values.
   x = int(integers(list), I2P)
   endfunction values_I2P

   pure function values_I1P(list) result(x)
   !< Values of kind I1P.
   integer(I8P), intent(in) :: list(:)       !< Places.
   integer(I1P)             :: x(size(list)) !< Values.
   x = int(integers(list), I1P)
   endfunction values_I1P

   subroutine test_read(filename)
   !< Read every dataset of the reference file.
   character(*), intent(in)  :: filename  !< The file.
   type(hdf5_file)           :: f         !< The file.
   type(hdf5_error)          :: error     !< The error.
   character(*), parameter   :: INDEXES(2) = ['earray', 'btree2'] !< The indexes.
   character(*), parameter   :: FILTERS(3) = ['plain  ', 'deflate', 'all    '] !< The filters.
   character(:), allocatable :: group     !< A group.
   integer(I4P), allocatable :: k2(:,:)   !< A dataset of rank 2.
   integer(I4P)              :: expected(7,10) !< Its values.
   real(R8P), allocatable    :: r3(:,:,:) !< A dataset of rank 3.
   integer(I1P), allocatable :: k1(:)     !< A dataset of rank 1.
   integer(I1P), allocatable :: d2(:,:)   !< A large dataset of rank 2.
   integer(I1P)              :: box(5)    !< A box of the paged array.
   type(hdf5_dataset)        :: d         !< A dataset.
   integer(I8P)              :: i, j      !< Counters.
   integer(I4P)              :: n, m      !< Counters.

   call f%open(filename, error)
   call check(.not.error%failed(), 'open '//filename//' '//trim(error%message))
   do n = 1, size(INDEXES)
      do m = 1, size(FILTERS)
         group = '/'//INDEXES(n)//'/'//trim(FILTERS(m))//'/'
         call read_kind_R8P(f, group//'R8P_2')
         call read_kind_R4P(f, group//'R4P_2')
         call read_kind_I8P(f, group//'I8P_2')
         call read_kind_I4P(f, group//'I4P_2')
         call read_kind_I2P(f, group//'I2P_2')
         call read_kind_I1P(f, group//'I1P_2')
         call read_kind_I4P(f, group//'grown')
         if (INDEXES(n) == 'earray') call read_kind_I4P(f, group//'swizzled')
         call f%read_allocatable(group//'R8P_3', r3, error)
         call check(.not.error%failed() .and. all(shape(r3) == [6, 4, 5]) .and. &
                    all(reshape(r3, [120]) == values_R8P([(i, i=0_I8P, 119_I8P)])), group//'R8P_3 '//trim(error%message))
         call f%read_allocatable(group//'holes', k2, error)
         expected = -7_I4P
         do i = 5_I8P, 8_I8P
            do j = 4_I8P, 6_I8P
               expected(j:j,i) = values_I4P([(i - 5_I8P) * 3_I8P + j - 4_I8P])
            enddo
         enddo
         call check(.not.error%failed() .and. all(k2 == expected), group//'holes '//trim(error%message))
      enddo
   enddo
   ! the array of 140,000 chunks of one element, the last 6,000 never written: its data blocks are paged
   call f%read_allocatable('/earray/plain/long', k1, error)
   call check(.not.error%failed() .and. size(k1) == 140000 .and. &
              all(k1(1:134000) == values_I1P([(i, i=0_I8P, 133999_I8P)])) .and. all(k1(134001:) == -7_I1P), &
              '/earray/plain/long '//trim(error%message))
   d = f%dataset('/earray/plain/long', error)
   call f%read(d, box, error, start=[133998_I8P])
   call check(.not.error%failed() .and. all(box == [values_I1P([133997_I8P, 133998_I8P, 133999_I8P]), -7_I1P, -7_I1P]), &
              '/earray/plain/long, a box across the last page written '//trim(error%message))
   call f%read_allocatable('/earray/deflate/long', k1, error)
   call check(.not.error%failed() .and. size(k1) == 20000 .and. all(k1 == values_I1P([(i, i=0_I8P, 19999_I8P)])), &
              '/earray/deflate/long '//trim(error%message))
   ! a B-tree of 22,500 chunks, two levels deep
   call f%read_allocatable('/btree2/plain/deep', d2, error)
   call check(.not.error%failed() .and. all(shape(d2) == [300, 300]) .and. &
              all(reshape(d2, [90000]) == values_I1P([(i, i=0_I8P, 89999_I8P)])), '/btree2/plain/deep '//trim(error%message))
   call f%close(error)
   endsubroutine test_read
   pure function field(t) result(x)
   !< The field of a step.
   integer(I4P), intent(in) :: t       !< The step, from 1.
   real(R8P)                :: x(64,64) !< The field.
   integer(I4P)             :: i, j    !< Counters.

   do j = 1, 64
      do i = 1, 64
         x(i,j) = sin(0.01_R8P * real(i + 64 * j, R8P)) + 0.5_R8P * real(t, R8P)
      enddo
   enddo
   endfunction field

   subroutine test_series(filename, copy)
   !< A time series written one step at a time, flushed every 100 steps; a copy of the file after the flush at step 500.
   character(*), intent(in) :: filename !< The file.
   character(*), intent(in) :: copy     !< The copy.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   type(hdf5_dataset)       :: plain, packed, steps !< The datasets that grow.
   real(R8P), allocatable   :: all_(:,:,:), back(:,:,:) !< The series written at once, and read back.
   integer(I4P), allocatable :: numbers(:) !< The steps read back.
   integer(I4P)             :: t        !< The step.
   logical                  :: is_right !< Every step is written.

   call f%create(filename, error)
   call f%declare('/series/plain', 0._R8P, [64_I8P, 64_I8P, 0_I8P], error, max_dims=[64_I8P, 64_I8P, HDF5_UNLIMITED])
   call check(.not.error%failed(), 'series: declared, in one piece '//trim(error%message))
   call f%declare('/series/packed', 0._R8P, [64_I8P, 64_I8P, 0_I8P], error, compression=1_I4P, &
                  max_dims=[64_I8P, 64_I8P, HDF5_UNLIMITED])
   call check(.not.error%failed(), 'series: declared, compressed '//trim(error%message))
   call f%declare('/series/steps', 0_I4P, [0_I8P], error, max_dims=[HDF5_UNLIMITED])
   plain = f%dataset('/series/plain', error)
   packed = f%dataset('/series/packed', error)
   steps = f%dataset('/series/steps', error)
   is_right = .not.error%failed()
   allocate(all_(64,64,1000))
   do t = 1, 1000
      all_(:,:,t) = field(t)
      call f%append(plain, all_(:,:,t), error)
      is_right = is_right .and. .not.error%failed()
      call f%append(packed, all_(:,:,t), error)
      is_right = is_right .and. .not.error%failed()
      call f%append(steps, t, error)
      is_right = is_right .and. .not.error%failed()
      if (mod(t, 100) == 0) then
         call f%flush(error)
         is_right = is_right .and. .not.error%failed()
         if (t == 500) call copy_file(filename, copy)
      endif
      if (.not.is_right) exit
   enddo
   call check(is_right, 'series: 1,000 steps appended, one at a time '//trim(error%message))
   call f%write('/series/at_once', all_, error)
   call f%close(error)
   call check(.not.error%failed(), 'series: closed '//trim(error%message))
   call f%open(copy, error)
   call f%read_allocatable('/series/plain', back, error)
   call check(.not.error%failed() .and. all(shape(back) == [64, 64, 500]) .and. all(back == all_(:,:,1:500)), &
              'series: the copy after the flush at step 500 holds 500 steps '//trim(error%message))
   call f%read_allocatable('/series/packed', back, error)
   call check(.not.error%failed() .and. all(shape(back) == [64, 64, 500]) .and. all(back == all_(:,:,1:500)), &
              'series: the copy, compressed '//trim(error%message))
   call f%close(error)
   call f%open(filename, error)
   call f%read_allocatable('/series/plain', back, error)
   call check(.not.error%failed() .and. all(shape(back) == [64, 64, 1000]) .and. all(back == all_), &
              'series: equal to the array written at once '//trim(error%message))
   call f%read_allocatable('/series/packed', back, error)
   call check(.not.error%failed() .and. all(shape(back) == [64, 64, 1000]) .and. all(back == all_), &
              'series: compressed, equal to the array written at once '//trim(error%message))
   call f%read_allocatable('/series/steps', numbers, error)
   call check(.not.error%failed() .and. size(numbers) == 1000 .and. all(numbers == [(t, t=1, 1000)]), &
              'series: 1,000 numbers appended one by one '//trim(error%message))
   call f%close(error)
   if (output == '') call delete(filename)
   if (output == '') call delete(copy)
   endsubroutine test_series

   subroutine test_grow_errors(filename)
   !< What is refused, and boxes in the part grown.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   type(hdf5_dataset)       :: d, fixed, limited !< Datasets.
   integer(I4P)             :: k(4,10)  !< A dataset read back.
   integer(I4P)             :: expected(4,10) !< Its values.
   integer(I4P)             :: n        !< Counter.

   call f%create(filename, error)
   call f%declare('/wrong', 0_I4P, [4_I8P, 3_I8P], error, max_dims=[5_I8P, 3_I8P])
   call check(error%code == HDF5_ERROR_ARGUMENT, 'grows along another dimension than the last: '//trim(error%message))
   call f%close(error)
   call f%create(filename, error)
   call f%declare('/text', 'abc', [3_I8P], error, max_dims=[HDF5_UNLIMITED])
   call check(error%code == HDF5_ERROR_ARGUMENT, 'a text that grows: '//trim(error%message))
   call f%close(error)
   call f%create(filename, error)
   call f%declare('/fixed', 0_I4P, [4_I8P, 3_I8P], error)
   call f%declare('/limited', 0_I4P, [4_I8P, 3_I8P], error, max_dims=[4_I8P, 5_I8P])
   call f%declare('/boxes', 0_I4P, [4_I8P, 3_I8P], error, max_dims=[4_I8P, HDF5_UNLIMITED])
   fixed = f%dataset('/fixed', error)
   limited = f%dataset('/limited', error)
   d = f%dataset('/boxes', error)
   call f%extend(fixed, [4_I8P, 6_I8P], error)
   call check(error%code == HDF5_ERROR_STATE, 'a dataset that does not grow: '//trim(error%message))
   call f%close(error)
   call f%create(filename, error)
   call f%declare('/limited', 0_I4P, [4_I8P, 3_I8P], error, max_dims=[4_I8P, 5_I8P])
   call f%declare('/boxes', 0_I4P, [4_I8P, 3_I8P], error, max_dims=[4_I8P, HDF5_UNLIMITED])
   limited = f%dataset('/limited', error)
   d = f%dataset('/boxes', error)
   call f%extend(limited, [4_I8P, 6_I8P], error)
   call check(error%code == HDF5_ERROR_SHAPE, 'beyond its limit: '//trim(error%message))
   call f%append(d, [1_I4P, 2_I4P, 3_I4P, 4_I4P], error, start=[1_I8P]) ! not shared: no boxes to place
   call check(error%code == HDF5_ERROR_ARGUMENT, 'start given to a dataset not shared: '//trim(error%message))
   call f%close(error)
   call f%create(filename, error)
   call f%declare('/boxes', 0_I4P, [4_I8P, 3_I8P], error, max_dims=[4_I8P, HDF5_UNLIMITED])
   d = f%dataset('/boxes', error)
   call f%extend(d, [4_I8P, 2_I8P], error) ! smaller: the rows past it dropped (2.8); hdfor_test_shrink tests it
   call check(.not.error%failed(), 'shrunk '//trim(error%message))
   call f%close(error)
   call f%create(filename, error)
   call f%declare('/boxes', 0_I4P, [4_I8P, 3_I8P], error, max_dims=[4_I8P, HDF5_UNLIMITED])
   d = f%dataset('/boxes', error)
   call f%append(d, reshape([(1_I4P, n=1, 8)], [2, 2, 2]), error)
   call check(error%code == HDF5_ERROR_RANK, 'appended with another rank: '//trim(error%message))
   call f%extend(d, [4_I8P, 10_I8P], error)
   call check(.not.error%failed(), 'extended '//trim(error%message))
   call f%write(d, reshape([(n, n=1, 8)], [4, 2]), error, start=[1_I8P, 5_I8P])
   call check(.not.error%failed(), 'a box in the part grown '//trim(error%message))
   call f%close(error)
   call check(.not.error%failed(), 'closed '//trim(error%message))
   call f%open(filename, error)
   call f%read('/boxes', k, error)
   expected = 0_I4P
   expected(:,5:6) = reshape([(n, n=1, 8)], [4, 2])
   call check(.not.error%failed() .and. all(k == expected), 'the box in the part grown, zeros elsewhere '//trim(error%message))
   call f%close(error)
   if (output == '') call delete(filename)
   endsubroutine test_grow_errors

   subroutine copy_file(from, to)
   !< Copy a file while HDFor has it open, as the system sees it: what a program killed at that moment would leave. By the system's
   !< cp: Fortran may not connect a file open on a unit to another one (nvfortran refuses it).
   character(*), intent(in) :: from  !< The file.
   character(*), intent(in) :: to    !< The copy.
   integer(I4P)             :: status !< Exit status of the copy.

   call execute_command_line('cp '//from//' '//to, exitstat=status)
   call check(status == 0_I4P, 'copied with cp: '//from)
   endsubroutine copy_file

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
#define READ_KIND read_kind_R8P
#define VALUES_OF values_R8P
#include "hdfor_test_grow_kind.INC"
#define KIND_NAME 'R4P'
#define VARTYPE real(R4P)
#define READ_KIND read_kind_R4P
#define VALUES_OF values_R4P
#include "hdfor_test_grow_kind.INC"
#define KIND_NAME 'I8P'
#define VARTYPE integer(I8P)
#define READ_KIND read_kind_I8P
#define VALUES_OF values_I8P
#include "hdfor_test_grow_kind.INC"
#define KIND_NAME 'I4P'
#define VARTYPE integer(I4P)
#define READ_KIND read_kind_I4P
#define VALUES_OF values_I4P
#include "hdfor_test_grow_kind.INC"
#define KIND_NAME 'I2P'
#define VARTYPE integer(I2P)
#define READ_KIND read_kind_I2P
#define VALUES_OF values_I2P
#include "hdfor_test_grow_kind.INC"
#define KIND_NAME 'I1P'
#define VARTYPE integer(I1P)
#define READ_KIND read_kind_I1P
#define VALUES_OF values_I1P
#include "hdfor_test_grow_kind.INC"
endprogram hdfor_test_grow

!< HDFor test: datasets written and read back.
program hdfor_test_write
!< HDFor test: datasets written and read back.
!<
!< With the environment variable HDFOR_TEST_OUTPUT the files go to that directory and stay there, for scripts/judge.py: that
!< HDFor reads what it writes does not prove that others do.
use hdfor
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
character(:), allocatable :: output       !< Directory of the files.
character(512)            :: argument     !< Value of the environment variable.
logical                   :: is_kept      !< The files stay.
integer(I4P)              :: checks = 0   !< Checks done.
integer(I4P)              :: failures = 0 !< Checks failed.
integer(I4P), parameter   :: SIZES(7) = [0, 1, 8, 9, 46, 5000, 100000] !< Datasets of the files.
integer(I4P)              :: i            !< Counter.

call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
is_kept = argument /= ''
output = ''
if (is_kept) output = trim(argument)//'/'
call test_kinds(output//'hdfor_written_kinds.h5')
do i = 1, size(SIZES)
   call test_number(output//'hdfor_written_number.h5', SIZES(i))
enddo
call test_names(output//'hdfor_written_names.h5')
call test_shapes(output//'hdfor_written_shapes.h5')
call test_errors
if (failures > 0) error stop 'hdfor_test_write: failed'
print '(A,I0,A)', 'hdfor_test_write: ok (', checks, ' checks)'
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

   subroutine test_kinds(filename)
   !< Every kind and rank, and attributes of each kind.
   character(*), intent(in) :: filename !< Name of the file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.

   call f%create(filename, error)
   call check(.not.error%failed(), 'a file created '//trim(error%message))
   call write_kind_R8P(f, '/')
   call write_kind_R4P(f, '/')
   call write_kind_I8P(f, '/')
   call write_kind_I4P(f, '/')
   call write_kind_I2P(f, '/')
   call write_kind_I1P(f, '/')
   call f%close(error)
   call check(.not.error%failed(), 'and closed '//trim(error%message))
   call f%open(filename, error)
   call check(.not.error%failed(), 'and opened '//trim(error%message))
   call read_kind_R8P(f, '/')
   call read_kind_R4P(f, '/')
   call read_kind_I8P(f, '/')
   call read_kind_I4P(f, '/')
   call read_kind_I2P(f, '/')
   call read_kind_I1P(f, '/')
   call f%close
   call delete(filename)
   endsubroutine test_kinds

   subroutine test_number(filename, n)
   !< Files of no dataset to very many: each way of keeping the links.
   character(*), intent(in)  :: filename  !< Name of the file, without the number.
   integer(I4P), intent(in)  :: n         !< Datasets.
   type(hdf5_file)           :: f         !< The file.
   type(hdf5_error)          :: error     !< The error.
   character(:), allocatable :: name      !< Name of the file.
   character(:), allocatable :: list(:)   !< Names of the datasets.
   character(8)              :: digits    !< A number.
   integer(I4P)              :: x(2)      !< Data.
   integer(I4P)              :: j         !< Counter.
   logical                   :: is_right  !< Every dataset is right.

   write(digits, '(I0)') n
   name = filename(1:len(filename)-3)//'_'//trim(digits)//'.h5'
   call f%create(name, error)
   is_right = .not.error%failed()
   do j = 1, n
      write(digits, '(A,I7.7)') 'd', j
      call f%write(digits, [j, -j], error)
      is_right = is_right .and. .not.error%failed()
   enddo
   call f%close(error)
   call check(is_right .and. .not.error%failed(), name//' written '//trim(error%message))
   call f%open(name, error)
   call f%names('/', list, error)
   call check(size(list) == n .and. .not.error%failed(), name//' listed '//trim(error%message))
   is_right = .true.
   do j = 1, n, max(1, n/5000)
      write(digits, '(A,I7.7)') 'd', j
      call f%read(digits, x, error)
      is_right = is_right .and. .not.error%failed() .and. x(1) == j .and. x(2) == -j
   enddo
   call check(is_right, name//' read back '//trim(error%message))
   call f%close
   call delete(name)
   endsubroutine test_number

   subroutine test_names(filename)
   !< Names of one character and of 1024, of the same hash, not ASCII.
   character(*), intent(in)  :: filename !< Name of the file.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   character(1024)           :: long     !< A long name.
   character(:), allocatable :: list(:)  !< Names.
   integer(I4P)              :: x        !< Data.
   integer(I4P)              :: g, j     !< Counters.
   character(7)              :: group    !< A group.
   integer(I4P), parameter   :: LENGTHS(8) = [1, 2, 11, 12, 13, 255, 256, 1024] !< Characters of the names.
   logical                   :: is_right !< Every dataset is right.

   long = repeat('abcdefghijklmnopqrstuvwxyz0123456789_-+.', 26)
   call f%create(filename, error)
   do g = 1, 2 ! the links in the header, then in a heap
      write(group, '(A,I1,A)') 'group', g, '/'
      do j = 1, size(LENGTHS)
         call f%write(group//long(1:LENGTHS(j)), j, error)
         call check(.not.error%failed(), 'a long name written '//trim(error%message))
      enddo
      call f%write(group//'field_089791', 101, error)
      call f%write(group//'field_096447', 102, error)
      call check(.not.error%failed(), 'two names of the same hash written '//trim(error%message))
      if (g == 1) call f%create_group('/group2')
      if (g == 2) call f%write(group//'pressi'//char(195)//char(179)//'n', 103, error)
   enddo
   call f%close(error)
   call check(.not.error%failed(), 'names written '//trim(error%message))
   call f%open(filename, error)
   do g = 1, 2
      write(group, '(A,I1,A)') 'group', g, '/'
      is_right = .true.
      do j = 1, size(LENGTHS)
         call f%read(group//long(1:LENGTHS(j)), x, error)
         is_right = is_right .and. .not.error%failed() .and. x == j
      enddo
      call check(is_right, group//' long names read back '//trim(error%message))
      call f%read(group//'field_089791', x, error)
      is_right = .not.error%failed() .and. x == 101
      call f%read(group//'field_096447', x, error)
      call check(is_right .and. .not.error%failed() .and. x == 102, group//' names of the same hash read back')
   enddo
   call f%read('/group2/pressi'//char(195)//char(179)//'n', x, error)
   call check(.not.error%failed() .and. x == 103, 'a name that is not ASCII read back')
   call f%names('/group2', list, error)
   call check(size(list) == size(LENGTHS) + 3 .and. len(list) == 1024, 'names listed')
   call f%close
   call delete(filename)
   endsubroutine test_names

   subroutine test_shapes(filename)
   !< Empty datasets, sections of arrays, text.
   character(*), intent(in)  :: filename  !< Name of the file.
   type(hdf5_file)           :: f         !< The file.
   type(hdf5_error)          :: error     !< The error.
   real(R8P)                 :: x(6,4)    !< Values.
   real(R8P), allocatable    :: y(:,:)    !< Values.
   character(5)              :: t(2)      !< Texts.
   character(:), allocatable :: u         !< A text.
   integer(I4P)              :: j, k      !< Counters.

   do k = 1, 4
      do j = 1, 6
         x(j,k) = j + 10 * k
      enddo
   enddo
   call f%create(filename, error)
   call f%write('/empty', x(1:0,:), error)
   call check(.not.error%failed(), 'an empty dataset written '//trim(error%message))
   call f%write('/section', x(2:6:2,1:4:3), error)
   call check(.not.error%failed(), 'a section of an array written')
   call f%write('/text', 'pressure', error)
   call f%write('/texts', ['one  ', 'three'], error)
   call f%write('/blank', '', error)
   call f%write('/section', 'Pa', error, attribute='unit')
   call check(.not.error%failed(), 'text written '//trim(error%message))
   call f%close(error)
   call f%open(filename, error)
   call f%read_allocatable('/empty', y, error)
   call check(.not.error%failed() .and. size(y, dim=1) == 0 .and. size(y, dim=2) == 4, 'an empty dataset read back')
   call f%read_allocatable('/section', y, error)
   call check(.not.error%failed() .and. all(shape(y) == [3, 2]), 'a section read back')
   call check(all(y == x(2:6:2,1:4:3)), 'and its values')
   call f%read_allocatable('/text', u, error)
   call check(.not.error%failed() .and. u == 'pressure', 'a text read back')
   call f%read('/texts', t, error)
   call check(.not.error%failed() .and. t(1) == 'one' .and. t(2) == 'three', 'texts read back')
   call f%read_allocatable('/blank', u, error)
   call check(.not.error%failed() .and. u == '', 'an empty text read back')
   call f%read_allocatable('/section', u, error, attribute='unit')
   call check(.not.error%failed() .and. u == 'Pa', 'an attribute of text read back')
   call f%close
   call delete(filename)
   endsubroutine test_shapes

   subroutine test_errors()
   !< What cannot be written.
   type(hdf5_file)  :: f     !< The file.
   type(hdf5_error) :: error !< The error.
   integer(I4P)     :: x     !< Data.

   call f%write('/a', 1, error)
   call check(error%code == HDF5_ERROR_STATE, 'a file that is not open')
   call f%create('no/such/directory/file.h5', error)
   call check(error%code == HDF5_ERROR_OPEN, 'a directory that does not exist')
   call f%create('hdfor_test_write.tmp', error)
   call f%write('/a', 1, error)
   call f%write('/a', 2, error)
   call check(error%code == HDF5_ERROR_EXISTS, 'a dataset written twice: '//trim(error%message))
   call f%write('/a/b', 2, error)
   call check(error%code == HDF5_ERROR_EXISTS, 'a dataset below a dataset: '//trim(error%message))
   call f%write('/', 2, error)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'a dataset without a name: '//trim(error%message))
   call f%write('/'//repeat('a', 1025), 2, error)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'a name too long')
   call f%write('/b', 2, error, attribute='unit')
   call check(error%code == HDF5_ERROR_NOT_FOUND, 'an attribute of nothing: '//trim(error%message))
   call f%write('/a', 2, error, attribute='unit')
   call f%write('/a', 2, error, attribute='unit')
   call check(error%code == HDF5_ERROR_EXISTS, 'an attribute written twice: '//trim(error%message))
   call f%write('/a', 2, error, attribute='')
   call check(error%code == HDF5_ERROR_ARGUMENT, 'an attribute without a name')
   call check(f%has('/a') .and. .not.f%has('/b'), 'what a file being written holds')
   call f%read('/a', x, error) ! a file being written is read as it is so far (2.8)
   call check(.not.error%failed() .and. x == 1, 'a read from a file being written: what was written '//trim(error%message))
   call f%close(error)
   call check(.not.error%failed(), 'the file is sound after the errors')
   call f%open('hdfor_test_write.tmp', error)
   call f%read('/a', x, error)
   call check(.not.error%failed() .and. x == 1, 'and holds what was written')
   call f%write('/c', 1, error)
   call check(error%code == HDF5_ERROR_STATE, 'a write to a file being read')
   call f%close
   open(newunit=x, file='hdfor_test_write.tmp', status='old')
   close(x, status='delete')
   endsubroutine test_errors

   elemental function integer_value(j) result(v)
   !< Return the value of an integer element.
   integer(I4P), intent(in) :: j !< Elements before it.
   integer(I4P)             :: v !< Its value.

   v = mod(7 * j + 3, 100) - 50
   endfunction integer_value

   elemental function real_value(j) result(v)
   !< Return the value of a real element.
   integer(I4P), intent(in) :: j !< Elements before it.
   real(R8P)                :: v !< Its value.

   v = real(j, R8P) / 2._R8P - 3._R8P
   endfunction real_value
#define KIND_NAME 'R8P'
#define VARTYPE real(R8P)
#define WRITE_KIND write_kind_R8P
#define READ_KIND read_kind_R8P
#define EXPECTED expected_R8P
#define VALUE_OF(j) real(real_value(j), R8P)
#include "hdfor_test_write_kind.INC"
#define KIND_NAME 'R4P'
#define VARTYPE real(R4P)
#define WRITE_KIND write_kind_R4P
#define READ_KIND read_kind_R4P
#define EXPECTED expected_R4P
#define VALUE_OF(j) real(real_value(j), R4P)
#include "hdfor_test_write_kind.INC"
#define KIND_NAME 'I8P'
#define VARTYPE integer(I8P)
#define WRITE_KIND write_kind_I8P
#define READ_KIND read_kind_I8P
#define EXPECTED expected_I8P
#define VALUE_OF(j) int(integer_value(j), I8P)
#include "hdfor_test_write_kind.INC"
#define KIND_NAME 'I4P'
#define VARTYPE integer(I4P)
#define WRITE_KIND write_kind_I4P
#define READ_KIND read_kind_I4P
#define EXPECTED expected_I4P
#define VALUE_OF(j) int(integer_value(j), I4P)
#include "hdfor_test_write_kind.INC"
#define KIND_NAME 'I2P'
#define VARTYPE integer(I2P)
#define WRITE_KIND write_kind_I2P
#define READ_KIND read_kind_I2P
#define EXPECTED expected_I2P
#define VALUE_OF(j) int(integer_value(j), I2P)
#include "hdfor_test_write_kind.INC"
#define KIND_NAME 'I1P'
#define VARTYPE integer(I1P)
#define WRITE_KIND write_kind_I1P
#define READ_KIND read_kind_I1P
#define EXPECTED expected_I1P
#define VALUE_OF(j) int(integer_value(j), I1P)
#include "hdfor_test_write_kind.INC"
endprogram hdfor_test_write

!< HDFor test: attributes read, in the headers and in the heaps, in each version of the format.
program hdfor_test_attributes
!< HDFor test: attributes read, in the headers and in the heaps, in each version of the format.
!<
!< The files are those of scripts/make_files.py, read from the root of the repository.
use hdfor
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
character(*), parameter  :: FILES = 'src/tests/files/' !< Where the files are.
character(11), parameter :: NAMES(3) = ['superblock0', 'superblock2', 'superblock3'] !< The files.
integer(I4P)             :: checks = 0   !< Checks done.
integer(I4P)             :: failures = 0 !< Checks failed.
integer(I4P)             :: i            !< Counter.

do i = 1, size(NAMES)
   call test_file(FILES//NAMES(i)//'.h5')
enddo
if (failures > 0) error stop 'hdfor_test_attributes: failed'
print '(A,I0,A)', 'hdfor_test_attributes: ok (', checks, ' checks)'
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

   subroutine test_file(filename)
   !< Read every attribute of a reference file.
   character(*), intent(in)  :: filename !< Its name.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   character(:), allocatable :: list(:)  !< Names.
   character(12)             :: t        !< A text.
   character(3)              :: name     !< Name of an attribute.
   integer(I4P), allocatable :: k(:)     !< Integers.
   integer(I8P), allocatable :: d(:)     !< Dimensions.
   real(R8P), allocatable    :: x(:)     !< Reals.
   logical                   :: is_right !< All the values are right.
   integer(I4P)              :: j, l     !< Counters.

   call f%open(filename, error)
   call test_attribute_R8P(f)
   call test_attribute_R4P(f)
   call test_attribute_I8P(f)
   call test_attribute_I4P(f)
   call test_attribute_I2P(f)
   call test_attribute_I1P(f)
   call f%read('/attributes', t, error, attribute='text')
   call check(.not.error%failed() .and. t == 'kg/m3', filename//' a text '//trim(error%message))
   call f%attribute_names('/attributes', list, error)
   call check(.not.error%failed() .and. size(list) == 13, filename//' names of the attributes of a group')
   if (size(list) == 13) call check(list(1) == 'I1P_0' .and. list(13) == 'text', filename//' sorted')
   call f%attribute_names('/', list, error)
   call check(.not.error%failed() .and. size(list) == 0, filename//' an object without attributes')
   call f%attribute_names('/many_attributes', list, error)
   call check(.not.error%failed() .and. size(list) >= 40, filename//' names of many attributes '//trim(error%message))
   is_right = .true.
   do j = 0, 39
      write(name, '(A,I2.2)') 'a', j
      call f%read_allocatable('/many_attributes', k, error, attribute=name)
      if (error%failed()) then
         is_right = .false.
         exit
      endif
      is_right = is_right .and. size(k) == j + 1
      do l = 1, size(k)
         is_right = is_right .and. k(l) == mod(7 * (l - 1) + 3, 100) - 50
      enddo
   enddo
   call check(is_right, filename//' values of many attributes '//trim(error%message))
   if (f%has('/many_attributes', attribute='large')) then
      call f%read_allocatable('/many_attributes', x, error, attribute='large')
      call check(.not.error%failed() .and. size(x) == 600, filename//' an attribute above 4 kB '//trim(error%message))
      if (allocated(x)) call check(x(1) == -3._R8P .and. x(600) == 296.5_R8P, filename//' and its values')
   endif
   call check(.not.f%has('/many_attributes', attribute='b00'), filename//' an attribute that is not there, in a heap')
   call check(.not.f%has('/attributes', attribute='b00'), filename//' an attribute that is not there, in a header')
   call check(.not.f%has('/no/object', attribute='b00'), filename//' an attribute of nothing')
   call f%read_allocatable('/attributes', k, error, attribute='b00')
   call check(error%code == HDF5_ERROR_NOT_FOUND, filename//' its error: '//trim(error%message))
   call f%read_allocatable('/attributes', k, error, attribute='R8P_2')
   call check(error%code == HDF5_ERROR_KIND, filename//' a wrong kind: '//trim(error%message))
   call f%read_allocatable('/attributes', k, error, attribute='I4P_2')
   call check(error%code == HDF5_ERROR_RANK, filename//' a wrong rank: '//trim(error%message))
   call check(f%kind_of('/attributes', attribute='R4P_0') == 'R4P', filename//' the kind of an attribute')
   call check(f%kind_of('/attributes', attribute='none') == '', filename//' the kind of no attribute')
   call f%dims('/attributes', d, error, attribute='I1P_2')
   call check(size(d) == 2 .and. d(1) == 3_I8P .and. d(2) == 2_I8P, filename//' the dimensions of an attribute')
   call f%close
   endsubroutine test_file
#define KIND_NAME 'R8P'
#define VARTYPE real(R8P)
#define TEST_ATTRIBUTE test_attribute_R8P
#define VALUE_OF(j) (real(j, R8P) / 2 - 3)
#include "hdfor_test_attributes_kind.INC"
#define KIND_NAME 'R4P'
#define VARTYPE real(R4P)
#define TEST_ATTRIBUTE test_attribute_R4P
#define VALUE_OF(j) (real(j, R4P) / 2 - 3)
#include "hdfor_test_attributes_kind.INC"
#define KIND_NAME 'I8P'
#define VARTYPE integer(I8P)
#define TEST_ATTRIBUTE test_attribute_I8P
#define VALUE_OF(j) int(mod(7 * (j) + 3, 100) - 50, I8P)
#include "hdfor_test_attributes_kind.INC"
#define KIND_NAME 'I4P'
#define VARTYPE integer(I4P)
#define TEST_ATTRIBUTE test_attribute_I4P
#define VALUE_OF(j) int(mod(7 * (j) + 3, 100) - 50, I4P)
#include "hdfor_test_attributes_kind.INC"
#define KIND_NAME 'I2P'
#define VARTYPE integer(I2P)
#define TEST_ATTRIBUTE test_attribute_I2P
#define VALUE_OF(j) int(mod(7 * (j) + 3, 100) - 50, I2P)
#include "hdfor_test_attributes_kind.INC"
#define KIND_NAME 'I1P'
#define VARTYPE integer(I1P)
#define TEST_ATTRIBUTE test_attribute_I1P
#define VALUE_OF(j) int(mod(7 * (j) + 3, 100) - 50, I1P)
#include "hdfor_test_attributes_kind.INC"
endprogram hdfor_test_attributes

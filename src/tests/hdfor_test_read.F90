!< HDFor test: datasets read, every kind, rank and byte order, in each version of the format.
program hdfor_test_read
!< HDFor test: datasets read, every kind, rank and byte order, in each version of the format.
!<
!< The files are those of scripts/make_files.py, read from the root of the repository; their values are computed here again.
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
if (failures > 0) error stop 'hdfor_test_read: failed'
print '(A,I0,A)', 'hdfor_test_read: ok (', checks, ' checks)'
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
   !< Read every dataset of a reference file.
   character(*), intent(in) :: filename                         !< Its name.
   type(hdf5_file)          :: f                                !< The file.
   type(hdf5_error)         :: error                            !< The error.
   character(10), parameter :: GROUPS(2) = ['/kinds/le/', '/kinds/be/'] !< The two byte orders.
   integer(I4P)             :: g                                !< Counter.

   call f%open(filename, error)
   call check(.not.error%failed(), filename//' opened')
   do g = 1, size(GROUPS)
      call test_kind_R8P(f, GROUPS(g))
      call test_kind_R4P(f, GROUPS(g))
      call test_kind_I8P(f, GROUPS(g))
      call test_kind_I4P(f, GROUPS(g))
      call test_kind_I2P(f, GROUPS(g))
      call test_kind_I1P(f, GROUPS(g))
   enddo
   call test_layouts(f)
   call test_text(f)
   call test_errors(f)
   call f%close
   endsubroutine test_file

   subroutine test_layouts(f)
   !< Data in the header, never written, empty.
   type(hdf5_file), intent(inout) :: f        !< The file.
   type(hdf5_error)               :: error    !< The error.
   real(R8P)                      :: x(3,2)   !< Reals.
   integer(I4P)                   :: k(3,2)   !< Integers.
   real(R8P), allocatable         :: y(:,:)   !< Reals.
   integer(I8P), allocatable      :: d(:)     !< Dimensions.

   call f%read('/layout/compact', x, error)
   call check(.not.error%failed() .and. all(reshape(x, [6]) == expected_R8P(6)), 'a compact dataset '//trim(error%message))
   call f%read('/layout/never_written', k, error)
   call check(.not.error%failed() .and. all(k == -7), 'a dataset never written gives its fill value '//trim(error%message))
   call f%read('/layout/never_written_zero', x, error)
   call check(.not.error%failed() .and. all(x == 0._R8P), 'a dataset never written gives zeros '//trim(error%message))
   call f%read_allocatable('/layout/empty', y, error)
   call check(.not.error%failed() .and. size(y) == 0 .and. size(y, dim=1) == 3, 'an empty dataset '//trim(error%message))
   call f%dims('/layout/empty', d, error)
   call check(size(d) == 2 .and. d(1) == 3_I8P .and. d(2) == 0_I8P, 'its dimensions')
   call f%read('/layout/null', x, error)
   call check(error%code == HDF5_ERROR_SHAPE, 'a dataset without data')
   call f%dims('/layout/compact', d, error)
   call check(size(d) == 2 .and. d(1) == 3_I8P .and. d(2) == 2_I8P, 'the dimensions, the fastest first')
   call f%dims('/kinds/le/I1P_0', d, error)
   call check(size(d) == 0 .and. .not.error%failed(), 'a single value has no dimensions')
   call f%read('/links/relative', x(1:2,1), error)
   call check(.not.error%failed() .and. all(x(1:2,1) == expected_R8P(2)), 'a dataset behind soft links')
   endsubroutine test_layouts

   subroutine test_text(f)
   !< Text, single and in an array, with every padding.
   type(hdf5_file), intent(inout) :: f       !< The file.
   type(hdf5_error)               :: error   !< The error.
   character(20)                  :: t       !< A text.
   character(3)                   :: s       !< A short text.
   character(4)                   :: a(5)    !< Texts.
   character(1)                   :: b(5)    !< Short texts.
   character(:), allocatable      :: u       !< A text.
   character(:), allocatable      :: v(:)    !< Texts.

   call f%read('/text/scalar_null', t, error)
   call check(.not.error%failed() .and. t == 'pressure', 'text padded with zeros '//trim(error%message))
   call f%read('/text/scalar_space', t, error)
   call check(.not.error%failed() .and. t == 'pressure', 'text padded with blanks')
   call f%read('/text/scalar_term', t, error)
   call check(.not.error%failed() .and. t == 'pressure', 'text ended by a zero')
   s = 'abc'
   call f%read('/text/scalar_term', s, error)
   call check(error%code == HDF5_ERROR_SHAPE .and. s == 'abc', 'text too long for the variable')
   call f%read_allocatable('/text/scalar_space', u, error)
   call check(.not.error%failed() .and. len(u) == 8 .and. u == 'pressure', 'text that takes its length')
   call f%read('/text/array', a, error)
   call check(.not.error%failed() .and. a(1) == 'r' .and. a(5) == 'rE', 'an array of text')
   call f%read('/text/array', a(1:4), error)
   call check(error%code == HDF5_ERROR_SHAPE, 'an array of text of another size')
   call f%read('/text/array', b, error)
   call check(error%code == HDF5_ERROR_SHAPE, 'an array of text too long for the variable')
   call f%read_allocatable('/text/array', v, error)
   call check(.not.error%failed() .and. size(v) == 5, 'an array of text that takes its shape')
   if (allocated(v)) call check(v(2) == 'ru', 'and its values')
   call f%read('/text/array', t, error)
   call check(error%code == HDF5_ERROR_RANK, 'an array of text into a single text')
   call check(f%kind_of('/text/array') == 'text', 'the kind of text')
   endsubroutine test_text

   subroutine test_errors(f)
   !< A wrong kind, rank, shape and name: each its error, and the variable untouched.
   type(hdf5_file), intent(inout) :: f         !< The file.
   type(hdf5_error)               :: error     !< The error.
   real(R8P)                      :: x(4,3,2)  !< Reals.
   real(R8P)                      :: y(4,2,3)  !< Reals of another shape.
   real(R8P)                      :: z(4,3)    !< Reals of another rank.
   real(R4P)                      :: s(4,3,2)  !< Reals of another kind.
   integer(I4P)                   :: k(2)      !< Integers.
   integer(I8P)                   :: k8(3)     !< Integers, kind I8P.
   logical                        :: b(2)      !< Logicals.
   real(R4P)                      :: h(3)      !< Reals, kind R4P.
   character(16)                  :: what      !< What a dataset is.
   character(:), allocatable      :: words     !< A text of variable length.
   integer(I4P), allocatable      :: virtual(:), target_(:) !< A virtual dataset, its source.
   type(hdf5_error)               :: e2        !< Another error.

   s = 5._R4P
   call f%read('/kinds/le/R8P_3', s, error)
   call check(error%code == HDF5_ERROR_KIND .and. all(s == 5._R4P), 'a wrong kind: '//trim(error%message))
   call check(index(error%message, 'R8P') > 0 .and. index(error%message, 'R4P') > 0, 'the message names both kinds')
   z = 5._R8P
   call f%read('/kinds/le/R8P_3', z, error)
   call check(error%code == HDF5_ERROR_RANK .and. all(z == 5._R8P), 'a wrong rank: '//trim(error%message))
   y = 5._R8P
   call f%read('/kinds/le/R8P_3', y, error)
   call check(error%code == HDF5_ERROR_SHAPE .and. all(y == 5._R8P), 'a wrong shape: '//trim(error%message))
   x = 5._R8P
   call f%read('/kinds/le/R8P_33', x, error)
   call check(error%code == HDF5_ERROR_NOT_FOUND .and. all(x == 5._R8P), 'a wrong name: '//trim(error%message))
   call f%read('/kinds/le', x, error)
   call check(error%code == HDF5_ERROR_NOT_FOUND .and. all(x == 5._R8P), 'a group is not a dataset: '//trim(error%message))
   call f%read_allocatable('/outside/text_variable', words, error)
   call check(.not.error%failed() .and. words == 'a string of variable length', 'text of variable length read (2.6): '// &
              trim(error%message))
   call refused(f, 'compound', 'compound')
   call f%read('/outside/unsigned', k8, error)
   call check(.not.error%failed() .and. all(k8 == [0_I8P, 1_I8P, 2_I8P]), 'unsigned integers read into a wider kind (3.1) '// &
              trim(error%message))
   call f%read('/outside/half', h, error)
   call check(.not.error%failed() .and. all(h == [0._R4P, 1._R4P, 2._R4P]), 'reals of 2 bytes read into R4P (3.2) '// &
              trim(error%message))
   call f%read('/outside/boolean', k, error)
   call check(.not.error%failed() .and. all(k == [1, 0]), 'booleans read as their integers (3.1) '//trim(error%message))
   call f%read('/outside/boolean', b, error)
   call check(.not.error%failed() .and. b(1) .and. .not.b(2), 'booleans read as logicals (3.1) '//trim(error%message))
   what = f%kind_of('/outside/compound', error)
   call check(what == 'compound' .and. .not.error%failed(), 'what HDFor does not read has a name')
   if (f%has('/outside/virtual')) then ! read since szaghi/HDFor#4 4.4 (hdfor_test_virtual has the rest)
      call f%read_allocatable('/outside/virtual', virtual, error)
      call f%read_allocatable('/groups/target', target_, e2)
      call check(.not.error%failed() .and. allocated(virtual) .and. allocated(target_), 'a virtual dataset read: '// &
                 trim(error%message))
      if (allocated(virtual) .and. allocated(target_)) call check(all(virtual == target_), 'a virtual dataset, its values')
   endif
   endsubroutine test_errors

   subroutine refused(f, name, kind_)
   !< Check that a dataset is refused by the name of its kind.
   type(hdf5_file), intent(inout) :: f     !< The file.
   character(*),    intent(in)    :: name  !< Name of the dataset.
   character(*),    intent(in)    :: kind_ !< Its kind.
   type(hdf5_error)               :: error !< The error.
   integer(I4P)                   :: k(2)  !< Integers.

   k = 5
   call f%read('/outside/'//name, k, error)
   call check(error%code == HDF5_ERROR_UNSUPPORTED .and. index(error%message, kind_) > 0 .and. all(k == 5), &
              name//' refused: '//trim(error%message))
   endsubroutine refused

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
#define TEST_KIND test_kind_R8P
#define EXPECTED expected_R8P
#define VALUE_OF(j) real(real_value(j), R8P)
#include "hdfor_test_read_kind.INC"
#define KIND_NAME 'R4P'
#define VARTYPE real(R4P)
#define TEST_KIND test_kind_R4P
#define EXPECTED expected_R4P
#define VALUE_OF(j) real(real_value(j), R4P)
#include "hdfor_test_read_kind.INC"
#define KIND_NAME 'I8P'
#define VARTYPE integer(I8P)
#define TEST_KIND test_kind_I8P
#define EXPECTED expected_I8P
#define VALUE_OF(j) int(integer_value(j), I8P)
#include "hdfor_test_read_kind.INC"
#define KIND_NAME 'I4P'
#define VARTYPE integer(I4P)
#define TEST_KIND test_kind_I4P
#define EXPECTED expected_I4P
#define VALUE_OF(j) int(integer_value(j), I4P)
#include "hdfor_test_read_kind.INC"
#define KIND_NAME 'I2P'
#define VARTYPE integer(I2P)
#define TEST_KIND test_kind_I2P
#define EXPECTED expected_I2P
#define VALUE_OF(j) int(integer_value(j), I2P)
#include "hdfor_test_read_kind.INC"
#define KIND_NAME 'I1P'
#define VARTYPE integer(I1P)
#define TEST_KIND test_kind_I1P
#define EXPECTED expected_I1P
#define VALUE_OF(j) int(integer_value(j), I1P)
#include "hdfor_test_read_kind.INC"
endprogram hdfor_test_read

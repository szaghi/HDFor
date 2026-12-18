!< HDFor test: numbers read in another kind than the file's (szaghi/HDFor#4, D5).
program hdfor_test_convert
!< HDFor test: numbers read in another kind than the file's (szaghi/HDFor#4, D5).
!<
!< The 36 pairs of the six kinds: each read without `convert` if it widens (the value cannot change), refused otherwise
!< with HDF5_ERROR_KIND; each read with `convert=.true.`, the values equal. Values that do not fit refused either way:
!< integers too large, reals too large, NaN into an integer; reals into integers toward zero. Whole datasets, arrays that
!< take the shape, attributes, parts through a handle. Integers written unsigned (`unsigned=.true.`), their bits as they
!< are: with HDFOR_TEST_OUTPUT the file stays in that directory, for scripts/check_kinds.py (h5py reads uint8 to uint64).
use hdfor
use, intrinsic :: ieee_arithmetic, only : ieee_is_nan, ieee_quiet_nan, ieee_value, ieee_positive_inf
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
character(3), parameter :: KINDS(6) = ['I1P', 'I2P', 'I4P', 'I8P', 'R4P', 'R8P'] !< The six kinds.
logical,      parameter :: SILENT(6,6) = reshape([ &      !< Read without convert: (from, to), the file's kind first.
   .true. , .false., .false., .false., .false., .false., & ! into I1P
   .true. , .true. , .false., .false., .false., .false., & ! into I2P
   .true. , .true. , .true. , .false., .false., .false., & ! into I4P
   .true. , .true. , .true. , .true. , .false., .false., & ! into I8P
   .true. , .true. , .false., .false., .true. , .false., & ! into R4P
   .true. , .true. , .true. , .false., .true. , .true. ], [6, 6]) ! into R8P
character(*), parameter :: FILENAME = 'hdfor_test_convert.h5' !< The file.
type(hdf5_file)         :: f            !< The file.
type(hdf5_error)        :: error        !< The error.
integer(I4P)            :: checks = 0   !< Checks done.
integer(I4P)            :: failures = 0 !< Checks failed.
integer(I4P)            :: a, b         !< Kinds.

call write_file
call f%open(FILENAME, error)
call check(.not.error%failed(), 'opened '//trim(error%message))
do a = 1, 6
   do b = 1, 6
      call read_pair(KINDS(a), KINDS(b), SILENT(a,b))
   enddo
enddo
call read_limits
call read_others
call f%close(error)
call read_library
call write_unsigned
call delete(FILENAME)
if (failures > 0) error stop 'hdfor_test_convert: failed'
print '(A,I0,A)', 'hdfor_test_convert: ok (', checks, ' checks)'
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

   subroutine write_file()
   !< The values -3, 0, 100 in each kind; values that do not fit in narrower kinds.
   real(R8P)    :: nan, inf !< A NaN, an infinity.
   integer(I4P) :: k        !< Counter.

   nan = ieee_value(1._R8P, ieee_quiet_nan)
   inf = ieee_value(1._R8P, ieee_positive_inf)
   call f%create(FILENAME, error)
   call f%write('/I1P', [-3_I1P, 0_I1P, 100_I1P], error)
   call f%write('/I2P', [-3_I2P, 0_I2P, 100_I2P], error)
   call f%write('/I4P', [-3_I4P, 0_I4P, 100_I4P], error)
   call f%write('/I8P', [-3_I8P, 0_I8P, 100_I8P], error)
   call f%write('/R4P', [-3._R4P, 0._R4P, 100._R4P], error)
   call f%write('/R8P', [-3._R8P, 0._R8P, 100._R8P], error)
   call f%write('/limits/I2P_128', [127_I2P, 128_I2P], error)
   call f%write('/limits/I2P_minus_129', [-128_I2P, -129_I2P], error)
   call f%write('/limits/I8P_huge', [huge(1_I8P)], error)
   call f%write('/limits/I4P_huge', [huge(1_I4P), -huge(1_I4P) - 1_I4P], error)
   call f%write('/limits/R8P_large', [1.e300_R8P], error)
   call f%write('/limits/R8P_1e10', [1.e10_R8P], error)
   call f%write('/limits/R8P_nan', [nan], error)
   call f%write('/limits/R8P_inf', [inf], error)
   call f%write('/limits/R8P_2_63', [2._R8P**63], error)
   call f%write('/limits/R8P_minus_2_63', [-2._R8P**63], error)
   call f%write('/limits/R8P_fractions', [2.75_R8P, -2.75_R8P, 0.5_R8P], error)
   call f%write('/limits/I8P_2_53_1', [2_I8P**53 + 1_I8P], error)
   call f%write('/attributes', 1_I4P, error)
   call f%write('/attributes', [7_I2P, -8_I2P], error, attribute='short')
   call f%write('/attributes', 2.5_R8P, error, attribute='real')
   call f%write('/series', reshape([(int(k, I2P), k=1, 12)], [3, 4]), error)
   call check(.not.error%failed(), 'written '//trim(error%message))
   call f%close(error)
   endsubroutine write_file

   subroutine read_pair(from, to, is_silent)
   !< Read the dataset of a kind into a variable of another: without convert, then with it.
   character(*), intent(in) :: from      !< The kind of the file.
   character(*), intent(in) :: to        !< The kind of the variable.
   logical,      intent(in) :: is_silent !< It is read without convert.
   real(R8P)                :: got(3)    !< The values read.
   integer(I4P)             :: k         !< 0 without convert, 1 with it.

   do k = 0, 1
      call read_as('/'//from, to, k == 1, got)
      if (k == 0 .and. .not.is_silent) then
         call check(error%code == HDF5_ERROR_KIND .and. index(error%message, 'convert=.true.') > 0, &
                    from//' into '//to//' refused without convert: '//trim(error%message))
      else
         call check(.not.error%failed() .and. all(got == [-3._R8P, 0._R8P, 100._R8P]), &
                    from//' into '//to//merge(' with convert   ', ' without convert', k == 1)//': '//trim(error%message))
      endif
   enddo
   endsubroutine read_pair

   subroutine read_as(path, to, convert, got)
   !< Read a dataset of three values into a variable of a kind; return them as reals.
   character(*), intent(in)  :: path    !< The dataset.
   character(*), intent(in)  :: to      !< The kind of the variable.
   logical,      intent(in)  :: convert !< With convert.
   real(R8P),    intent(out) :: got(3)  !< The values read.
   integer(I1P)              :: x1(3)   !< A variable, kind I1P.
   integer(I2P)              :: x2(3)   !< A variable, kind I2P.
   integer(I4P)              :: x4(3)   !< A variable, kind I4P.
   integer(I8P)              :: x8(3)   !< A variable, kind I8P.
   real(R4P)                 :: y4(3)   !< A variable, kind R4P.
   real(R8P)                 :: y8(3)   !< A variable, kind R8P.

   got = -999._R8P
   select case(to)
   case('I1P')
      x1 = 0_I1P
      call f%read(path, x1, error, convert=convert)
      got = real(x1, R8P)
   case('I2P')
      x2 = 0_I2P
      call f%read(path, x2, error, convert=convert)
      got = real(x2, R8P)
   case('I4P')
      x4 = 0_I4P
      call f%read(path, x4, error, convert=convert)
      got = real(x4, R8P)
   case('I8P')
      x8 = 0_I8P
      call f%read(path, x8, error, convert=convert)
      got = real(x8, R8P)
   case('R4P')
      y4 = 0._R4P
      call f%read(path, y4, error, convert=convert)
      got = real(y4, R8P)
   case('R8P')
      y8 = 0._R8P
      call f%read(path, y8, error, convert=convert)
      got = y8
   endselect
   endsubroutine read_as

   subroutine read_limits()
   !< Values that do not fit, refused with or without convert; those that do, read.
   integer(I1P) :: x1(2)  !< A variable, kind I1P.
   integer(I4P) :: x4(2)  !< A variable, kind I4P.
   integer(I8P) :: x8(1)  !< A variable, kind I8P.
   real(R4P)    :: y4(1)  !< A variable, kind R4P.
   real(R8P)    :: y8(1)  !< A variable, kind R8P.
   real(R8P)    :: z8(2)  !< A variable, kind R8P.
   integer(I4P) :: w4(3)  !< A variable, kind I4P.

   call f%read('/limits/I2P_128', x1, error, convert=.true.)
   call check(error%code == HDF5_ERROR_KIND .and. index(error%message, '128') > 0, '128 into I1P: '//trim(error%message))
   call f%read('/limits/I2P_minus_129', x1, error, convert=.true.)
   call check(error%code == HDF5_ERROR_KIND .and. index(error%message, '-129') > 0, '-129 into I1P: '//trim(error%message))
   call f%read('/limits/I8P_huge', x4(1:1), error, convert=.true.)
   call check(error%code == HDF5_ERROR_KIND, 'huge(I8P) into I4P: '//trim(error%message))
   call f%read('/limits/I4P_huge', x8(1:1), error)
   call check(error%code == HDF5_ERROR_SHAPE, 'a shape that is not, before the kind is looked at')
   call f%read('/limits/I4P_huge', z8, error)
   call check(.not.error%failed() .and. z8(1) == 2147483647._R8P .and. z8(2) == -2147483648._R8P, &
              'huge(I4P) into R8P, exactly, without convert')
   call f%read('/limits/R8P_large', y4, error, convert=.true.)
   call check(error%code == HDF5_ERROR_KIND .and. index(error%message, 'E+300') > 0, '1e300 into R4P: '//trim(error%message))
   call f%read('/limits/R8P_1e10', x4(1:1), error, convert=.true.)
   call check(error%code == HDF5_ERROR_KIND, '1e10 into I4P: '//trim(error%message))
   call f%read('/limits/R8P_1e10', x8, error, convert=.true.)
   call check(.not.error%failed() .and. x8(1) == 10000000000_I8P, '1e10 into I8P')
   call f%read('/limits/R8P_nan', x4(1:1), error, convert=.true.)
   call check(error%code == HDF5_ERROR_KIND .and. index(error%message, 'NaN') > 0, 'NaN into I4P: '//trim(error%message))
   call f%read('/limits/R8P_nan', y4, error, convert=.true.)
   call check(.not.error%failed() .and. ieee_is_nan(y4(1)), 'NaN into R4P')
   call f%read('/limits/R8P_inf', y4, error, convert=.true.)
   call check(.not.error%failed() .and. y4(1) > huge(1._R4P), 'an infinity into R4P')
   call f%read('/limits/R8P_2_63', x8, error, convert=.true.)
   call check(error%code == HDF5_ERROR_KIND, '2**63 into I8P: '//trim(error%message))
   call f%read('/limits/R8P_minus_2_63', x8, error, convert=.true.)
   call check(.not.error%failed() .and. x8(1) == -huge(1_I8P) - 1_I8P, '-2**63 into I8P')
   call f%read('/limits/R8P_fractions', w4, error, convert=.true.)
   call check(.not.error%failed() .and. all(w4 == [2_I4P, -2_I4P, 0_I4P]), 'reals into integers toward zero')
   call f%read('/limits/I8P_2_53_1', y8, error)
   call check(error%code == HDF5_ERROR_KIND, '2**53+1 into R8P refused without convert')
   call f%read('/limits/I8P_2_53_1', y8, error, convert=.true.)
   call check(.not.error%failed() .and. y8(1) == 2._R8P**53, '2**53+1 into R8P, rounded, with convert')
   endsubroutine read_limits

   subroutine read_others()
   !< Arrays that take the shape, attributes, parts through a handle.
   type(hdf5_dataset)        :: d       !< A handle.
   real(R8P), allocatable    :: y8(:,:) !< An array that takes the shape.
   integer(I1P), allocatable :: x1(:,:) !< An array that takes the shape.
   integer(I4P)              :: x4(2)   !< A variable, kind I4P.
   integer(I1P)              :: s1(2)   !< A part, kind I1P.
   real(R4P)                 :: y4      !< A variable, kind R4P.
   real(R8P)                 :: p8(2,2) !< A part, kind R8P.
   integer(I4P)              :: r4      !< A variable, kind I4P.

   call f%read_allocatable('/series', y8, error)
   call check(.not.error%failed() .and. allocated(y8), 'I2P into an allocatable R8P '//trim(error%message))
   if (allocated(y8)) call check(all(shape(y8) == [3, 4]) .and. y8(3,4) == 12._R8P, 'its shape and values')
   call f%read_allocatable('/series', x1, error)
   call check(error%code == HDF5_ERROR_KIND .and. .not.allocated(x1), 'I2P into an allocatable I1P refused, untouched')
   call f%read_allocatable('/series', x1, error, convert=.true.)
   call check(.not.error%failed() .and. allocated(x1), 'I2P into an allocatable I1P with convert')
   call f%read('/attributes', x4, error, attribute='short')
   call check(.not.error%failed() .and. all(x4 == [7_I4P, -8_I4P]), 'an attribute I2P into I4P')
   call f%read('/attributes', y4, error, attribute='real')
   call check(error%code == HDF5_ERROR_KIND, 'an attribute R8P into R4P refused without convert')
   call f%read('/attributes', r4, error, attribute='real', convert=.true.)
   call check(.not.error%failed() .and. r4 == 2_I4P, 'an attribute R8P into I4P with convert')
   d = f%dataset('/series', error)
   call f%read(d, p8, error, start=[2_I8P, 3_I8P])
   call check(.not.error%failed() .and. all(p8 == reshape([8._R8P, 9._R8P, 11._R8P, 12._R8P], [2, 2])), &
              'a part, I2P into R8P, through a handle '//trim(error%message))
   call f%read(d, s1, error, start=[1_I8P, 1_I8P], count=[2_I8P, 1_I8P])
   call check(error%code == HDF5_ERROR_KIND, 'a part, I2P into I1P, refused without convert')
   call f%read(d, s1, error, start=[1_I8P, 1_I8P], count=[2_I8P, 1_I8P], convert=.true.)
   call check(.not.error%failed() .and. all(s1 == [1_I1P, 2_I1P]), 'a part, I2P into I1P, with convert')
   endsubroutine read_others

   subroutine read_library()
   !< Files of the library: big-endian, chunked and compressed data read in another kind, as in their own.
   type(hdf5_file)           :: g        !< A file of the library.
   integer(I8P)              :: x8(2)    !< A variable, kind I8P.
   real(R8P)                 :: y8(2)    !< A variable, kind R8P.
   integer(I2P), allocatable :: own(:,:) !< The data in their own kind.
   real(R8P),    allocatable :: as8(:,:) !< The data as reals.

   call g%open('src/tests/files/superblock3.h5', error)
   call g%read('/kinds/be/I2P_1', x8, error)
   call check(.not.error%failed() .and. all(x8 == [-47_I8P, -40_I8P]), 'the library: big-endian I2P into I8P')
   call g%read('/kinds/be/R4P_1', y8, error)
   call check(.not.error%failed() .and. all(y8 == [-3._R8P, -2.5_R8P]), 'the library: big-endian R4P into R8P')
   call g%close(error)
   call g%open('src/tests/files/chunks_superblock3.h5', error)
   call g%read_allocatable('/deflate/I2P_2', own, error)
   call g%read_allocatable('/deflate/I2P_2', as8, error)
   call check(.not.error%failed() .and. allocated(own) .and. allocated(as8), 'the library: compressed I2P into R8P')
   if (allocated(own) .and. allocated(as8)) call check(all(real(own, R8P) == as8), 'the library: the same values')
   call g%close(error)
   endsubroutine read_library

   subroutine write_unsigned()
   !< Integers of 1 to 8 bytes written unsigned: datasets, an attribute, a dataset declared, one compressed; reals refused.
   type(hdf5_file)           :: g        !< The file.
   character(512)            :: argument !< Value of HDFOR_TEST_OUTPUT.
   character(:), allocatable :: name     !< The file.
   integer(I4P)              :: x4(2)    !< A variable, kind I4P.
   integer(I4P)              :: k        !< Counter.

   call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
   name = 'hdfor_written_unsigned.h5'
   if (argument /= '') name = trim(argument)//'/'//name
   call g%create(name, error)
   call g%write('/u8', [0_I1P, 127_I1P, -127_I1P - 1_I1P, -1_I1P], error, unsigned=.true.)
   call g%write('/u16', [0_I2P, huge(1_I2P), -huge(1_I2P) - 1_I2P, -1_I2P], error, unsigned=.true.)
   call g%write('/u32', [0_I4P, huge(1_I4P), -huge(1_I4P) - 1_I4P, -1_I4P], error, unsigned=.true.)
   call g%write('/u64', [0_I8P, huge(1_I8P), -huge(1_I8P) - 1_I8P, -1_I8P], error, unsigned=.true.)
   call g%write('/u8', [-1_I4P, -2_I4P], error, attribute='u32', unsigned=.true.)
   call g%write('/u8_scalar', -1_I1P, error, unsigned=.true.)
   call g%write('/u16_packed', [(int(-k, I2P), k=1, 1000)], error, compression=6_I4P, unsigned=.true.)
   call g%declare('/u32_declared', 0_I4P, [3_I8P], error, unsigned=.true.)
   call g%write('/u32_declared', [-1_I4P, 0_I4P, 1_I4P], error)
   call g%write('/signed', [-1_I4P], error)
   call check(.not.error%failed(), 'unsigned written '//trim(error%message))
   call g%write('/real', [1._R8P], error, unsigned=.true.)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'unsigned reals refused: '//trim(error%message))
   call g%declare('/real_declared', 1._R4P, [2_I8P], error, unsigned=.true.)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'unsigned reals refused when declared: '//trim(error%message))
   call g%close(error)
   call check(.not.error%failed(), 'closed '//trim(error%message))
   call g%open(name, error)
   call check(g%kind_of('/u32') == 'U4P' .and. g%kind_of('/signed') == 'I4P', 'unsigned told apart: '//g%kind_of('/u32'))
   call g%read('/u32', x4, error)
   call check(error%code == HDF5_ERROR_KIND, 'unsigned of 4 bytes into I4P: refused without convert (D6): '// &
              trim(error%message))
   call g%close(error)
   if (argument == '') call delete(name)
   endsubroutine write_unsigned

   subroutine delete(name)
   !< Delete a file.
   character(*), intent(in) :: name      !< The file.
   integer(I4P)             :: unit, ios !< Its unit, status.

   open(newunit=unit, file=name, status='old', iostat=ios)
   if (ios == 0_I4P) close(unit, status='delete')
   endsubroutine delete
endprogram hdfor_test_convert

!< HDFor test: the kinds and types Fortran has not, or has otherwise (szaghi/HDFor#4, phase 3).
program hdfor_test_types
!< HDFor test: the kinds and types Fortran has not, or has otherwise (szaghi/HDFor#4, phase 3).
!<
!< Unsigned integers (3.1, D6 A): those h5py writes (src/tests/files/unsigned.h5) are read into the next wider signed kind,
!< silently; into their own width only with `convert=.true.`, a value that does not fit an error; one of 8 bytes into `I8P`,
!< a value above huge(I8P) an error. Both byte orders, chunked and compressed, attributes, parts through a handle. Then the
!< integers HDFor writes unsigned, read back as their values. With HDFOR_TEST_OUTPUT the files stay in that directory.
use hdfor
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
character(*), parameter   :: REFERENCE = 'src/tests/files/' !< The reference files of the library.
character(512)            :: argument     !< Value of HDFOR_TEST_OUTPUT.
character(:), allocatable :: output       !< Directory of the files written.
integer(I4P)              :: checks = 0   !< Checks done.
integer(I4P)              :: failures = 0 !< Checks failed.

call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
output = ''
if (argument /= '') output = trim(argument)//'/'
call read_unsigned
call write_unsigned(output//'hdfor_written_types_unsigned.h5')
if (failures > 0) error stop 'hdfor_test_types: failed'
print '(A,I0,A)', 'hdfor_test_types: ok (', checks, ' checks)'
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

   subroutine read_unsigned()
   !< Read the unsigned integers h5py wrote.
   type(hdf5_file)           :: f          !< The file.
   type(hdf5_error)          :: error      !< The error.
   type(hdf5_dataset)        :: d          !< A handle.
   integer(I1P)              :: i1(4)      !< Integers, kind I1P.
   integer(I2P)              :: i2(4)      !< Integers, kind I2P.
   integer(I4P)              :: i4(4)      !< Integers, kind I4P.
   integer(I8P)              :: i8(4)      !< Integers, kind I8P.
   integer(I8P)              :: j8(3)      !< Integers, kind I8P, three.
   real(R4P)                 :: r4(4)      !< Reals, kind R4P.
   real(R8P)                 :: r8(4)      !< Reals, kind R8P.
   integer(I4P), allocatable :: table(:,:) !< A table, read whole.
   integer(I4P)              :: row(3)     !< A row of it.
   character(*), parameter   :: ORDERS(2) = ['    ', '_be '] !< Suffixes of the byte orders.
   integer(I4P)              :: o          !< Counter.
   character(:), allocatable :: s          !< Suffix of a byte order.

   call f%open(REFERENCE//'unsigned.h5', error)
   call check(.not.error%failed(), 'unsigned.h5 opened '//trim(error%message))
   call check(f%kind_of('/u1') == 'U1P' .and. f%kind_of('/u2') == 'U2P' .and. f%kind_of('/u4') == 'U4P' .and. &
              f%kind_of('/u8') == 'U8P', 'unsigned integers have a kind of their own: '//f%kind_of('/u1'))
   do o = 1, 2
      s = trim(ORDERS(o))
      call f%read('/u1'//s, i2, error)
      call check(.not.error%failed() .and. all(i2 == [0_I2P, 1_I2P, 127_I2P, 255_I2P]), 'uint8 into I2P'//s//' '// &
                 trim(error%message))
      call f%read('/u2'//s, i4, error)
      call check(.not.error%failed() .and. all(i4 == [0_I4P, 1_I4P, 32767_I4P, 65535_I4P]), 'uint16 into I4P'//s//' '// &
                 trim(error%message))
      call f%read('/u4'//s, i8, error)
      call check(.not.error%failed() .and. all(i8 == [0_I8P, 1_I8P, 2147483647_I8P, 4294967295_I8P]), 'uint32 into I8P'// &
                 s//' '//trim(error%message))
      call f%read('/u8'//s, j8, error)
      call check(.not.error%failed() .and. all(j8 == [0_I8P, 1_I8P, huge(1_I8P)]), 'uint64 into I8P, every value '// &
                 'fits'//s//' '//trim(error%message))
   enddo
   call f%read('/u1', i8, error)
   call check(.not.error%failed() .and. all(i8 == [0_I8P, 1_I8P, 127_I8P, 255_I8P]), 'uint8 into I8P '//trim(error%message))
   call f%read('/u1', r4, error)
   call check(.not.error%failed() .and. all(r4 == [0._R4P, 1._R4P, 127._R4P, 255._R4P]), 'uint8 into R4P '// &
              trim(error%message))
   call f%read('/u4', r8, error)
   call check(.not.error%failed() .and. all(r8 == [0._R8P, 1._R8P, 2147483647._R8P, 4294967295._R8P]), 'uint32 into R8P '// &
              trim(error%message))
   i1 = 5_I1P
   call f%read('/u1', i1, error)
   call check(error%code == HDF5_ERROR_KIND .and. index(error%message, 'convert') > 0 .and. all(i1 == 5_I1P), &
              'uint8 into I1P, its own width: refused without convert: '//trim(error%message))
   call f%read('/u1', i1, error, convert=.true.)
   call check(error%code == HDF5_ERROR_KIND .and. index(error%message, '255') > 0, 'uint8 into I1P with convert: 255 does '// &
              'not fit: '//trim(error%message))
   call f%read('/u4', i4, error)
   call check(error%code == HDF5_ERROR_KIND, 'uint32 into I4P: refused without convert: '//trim(error%message))
   call f%read('/u8', r8(1:3), error)
   call check(error%code == HDF5_ERROR_KIND, 'uint64 into R8P: not exact, refused without convert: '//trim(error%message))
   call f%read('/u8_big', j8, error)
   call check(error%code == HDF5_ERROR_KIND .and. index(error%message, '9223372036854775808') > 0, &
              'uint64 above huge(I8P): refused by its value: '//trim(error%message))
   call f%read('/u8_big', j8, error, convert=.true.)
   call check(error%code == HDF5_ERROR_KIND .and. index(error%message, '18446744073709551615') == 0 .and. &
              index(error%message, '9223372036854775808') > 0, 'uint64 above huge(I8P): refused with convert too')
   call f%read('/', i8, error, attribute='u4')
   call check(.not.error%failed() .and. all(i8 == [0_I8P, 1_I8P, 2147483647_I8P, 4294967295_I8P]), 'an attribute, uint32 '// &
              trim(error%message))
   call check(f%kind_of('/', attribute='u2') == 'U2P', 'the kind of an unsigned attribute')
   call f%read_allocatable('/u2_table', table, error)
   call check(.not.error%failed() .and. all(shape(table) == [3, 2]), 'uint16, chunked and compressed, into an allocatable '// &
              trim(error%message))
   if (all(shape(table) == [3, 2])) call check(all(table == reshape([60000, 60001, 60002, 60003, 60004, 60005], [3, 2])), &
                                               'their values')
   d = f%dataset('/u2_table', error)
   call f%read(d, row, error, start=[1_I8P, 2_I8P])
   call check(.not.error%failed() .and. all(row == [60003, 60004, 60005]), 'uint16, a row through a handle '// &
              trim(error%message))
   call f%close(error)
   endsubroutine read_unsigned

   subroutine write_unsigned(filename)
   !< Integers written unsigned by HDFor, read back as their values.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   integer(I2P)             :: i2(4)    !< Integers, kind I2P.
   integer(I8P)             :: i8(4)    !< Integers, kind I8P.

   call f%create(filename, error)
   call f%write('/u8', [0_I1P, 127_I1P, -127_I1P - 1_I1P, -1_I1P], error, unsigned=.true.)
   call f%write('/u64', [0_I8P, huge(1_I8P), -huge(1_I8P) - 1_I8P, -1_I8P], error, unsigned=.true.)
   call check(f%kind_of('/u8') == 'U1P', 'an unsigned dataset being written, its kind: '//f%kind_of('/u8'))
   call f%close(error)
   call check(.not.error%failed(), 'unsigned integers written '//trim(error%message))
   call f%open(filename, error)
   call f%read('/u8', i2, error)
   call check(.not.error%failed() .and. all(i2 == [0_I2P, 127_I2P, 128_I2P, 255_I2P]), 'the bits of I1P written unsigned, '// &
              'read as their values '//trim(error%message))
   call f%read('/u64', i8, error)
   call check(error%code == HDF5_ERROR_KIND .and. index(error%message, '9223372036854775808') > 0, &
              'uint64 written from -huge-1: read, above huge(I8P): '//trim(error%message))
   call f%close(error)
   endsubroutine write_unsigned
endprogram hdfor_test_types

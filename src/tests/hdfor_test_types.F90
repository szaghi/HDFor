!< HDFor test: the kinds and types Fortran has not, or has otherwise (szaghi/HDFor#4, phase 3).
program hdfor_test_types
!< HDFor test: the kinds and types Fortran has not, or has otherwise (szaghi/HDFor#4, phase 3).
!<
!< Unsigned integers (3.1, D6 A): those h5py writes (src/tests/files/unsigned.h5) are read into the next wider signed kind,
!< silently; into their own width only with `convert=.true.`, a value that does not fit an error; one of 8 bytes into `I8P`,
!< a value above huge(I8P) an error. Both byte orders, chunked and compressed, attributes, parts through a handle. Then the
!< integers HDFor writes unsigned, read back as their values.
!<
!< Enumerations (3.1): those h5py writes (src/tests/files/enums.h5, superblock 3, and enums_superblock0.h5, the oldest
!< encoding), of signed and unsigned bases, big-endian, of 8 bytes, attributes: read as their integers, their names and
!< values by `enumeration`. h5py's booleans read into logicals; bitfields read as unsigned integers. Logicals written by
!< HDFor as h5py's booleans, read back.
!<
!< Reals of 2 bytes (3.2): NumPy's float16, both byte orders, read exactly into R4P and R8P. Reals of 16 bytes (IEEE
!< binary128, src/tests/files/reals.h5): into R8P with convert, rounded, one above its range an error; built with -DPENF_R16P,
!< into real(R16P) as they are, and written.
!<
!< Complex numbers (3.2): those h5py writes, a compound of two reals `r` and `i` (or `real` and `imag`), both byte orders,
!< chunked and compressed, an attribute (src/tests/files/complex.h5); HDF5 2.0's complex class (complex_class.h5). Written by
!< HDFor as h5py's compound, read back.
!<
!< Array, opaque and bitfield types (3.3, src/tests/files/arrays.h5): an array type is read as numbers of its base, its
!< dimensions before those of the data; nested, big-endian, an attribute; opaque data as bytes, a first dimension of their
!< size. With HDFOR_TEST_OUTPUT the files stay in that directory.
use hdfor
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P, R16P
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_is_nan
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
call read_enums('enums')
call read_enums('enums_superblock0')
call write_logicals(output//'hdfor_written_types_logical.h5')
call read_reals
call read_complex
call read_arrays
call write_complex(output//'hdfor_written_types_complex.h5')
#ifdef PENF_R16P
call write_quads(output//'hdfor_written_types_quad.h5')
#endif
if (argument == '') then ! no directory asked: the files go
   call delete('hdfor_written_types_quad.h5')
   call delete('hdfor_written_types_complex.h5')
   call delete('hdfor_written_types_unsigned.h5')
   call delete('hdfor_written_types_logical.h5')
endif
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

   subroutine read_enums(label)
   !< Read the enumerations, booleans and bitfields h5py wrote.
   character(*), intent(in)  :: label     !< The file, without .h5.
   type(hdf5_file)           :: f         !< The file.
   type(hdf5_error)          :: error     !< The error.
   logical                   :: b(3)      !< Logicals.
   logical                   :: flag      !< A logical.
   integer(I1P)              :: i1(3)     !< Integers, kind I1P.
   integer(I2P)              :: i2(4)     !< Integers, kind I2P.
   integer(I4P)              :: levels(3,2) !< Integers, kind I4P.
   integer(I4P)              :: i4(3)     !< Integers, kind I4P.
   integer(I8P)              :: i8(3)     !< Integers, kind I8P.
   integer(I8P)              :: w(2)      !< Integers, kind I8P.
   character(:), allocatable :: names(:)  !< Names of the members of an enumeration.
   integer(I8P), allocatable :: values(:) !< Their values.

   call f%open(REFERENCE//label//'.h5', error)
   call check(.not.error%failed(), label//': opened '//trim(error%message))
   call check(f%kind_of('/bool') == 'I1P', label//': booleans are integers of 1 byte: '//f%kind_of('/bool'))
   call f%read('/bool', b, error)
   call check(.not.error%failed() .and. b(1) .and. .not.b(2) .and. b(3), label//': booleans into logicals '//trim(error%message))
   call f%read('/bool', i1, error)
   call check(.not.error%failed() .and. all(i1 == [1_I1P, 0_I1P, 1_I1P]), label//': booleans into I1P '//trim(error%message))
   call f%enumeration('/bool', names, values, error)
   call check(.not.error%failed() .and. size(names) == 2 .and. size(values) == 2, label//': the members of a boolean '// &
              trim(error%message))
   if (size(names) == 2) call check(of(names, values, 'FALSE') == 0_I8P &
                                    .and. of(names, values, 'TRUE') == 1_I8P, label//': FALSE 0, TRUE 1')
   call f%read('/', flag, error, attribute='flag')
   call check(.not.error%failed() .and. flag, label//': a boolean attribute, rank 0 '//trim(error%message))
   call check(f%kind_of('/colors') == 'U1P', label//': an enumeration of uint8: '//f%kind_of('/colors'))
   call f%read('/colors', i2, error)
   call check(.not.error%failed() .and. all(i2 == [2_I2P, 0_I2P, 1_I2P, 1_I2P]), label//': its integers '//trim(error%message))
   call f%enumeration('/colors', names, values, error)
   call check(.not.error%failed() .and. size(names) == 3, label//': its three members '//trim(error%message))
   if (size(names) == 3) call check(of(names, values, 'RED') == 0_I8P .and. of(names, values, 'GREEN') == 1_I8P &
                                    .and. of(names, values, 'BLUE') == 2_I8P, &
                                    label//': RED 0, GREEN 1, BLUE 2')
   call f%read('/levels_be', levels, error)
   call check(.not.error%failed() .and. all(levels == reshape([-5, 0, 300, 300, 300, -5], [3, 2])), label//': an '// &
              'enumeration of big-endian I2P, rank 2 '//trim(error%message))
   call f%enumeration('/levels_be', names, values, error)
   if (size(names) == 3) call check(of(names, values, 'LOW') == -5_I8P &
                                    .and. of(names, values, 'HIGH') == 300_I8P, label//': LOW -5, HIGH 300')
   call f%read('/wide', w, error)
   call check(.not.error%failed() .and. all(w == [-1_I8P, 2_I8P**40]), label//': an enumeration of I8P '//trim(error%message))
   call f%enumeration('/wide', names, values, error)
   if (size(names) == 2) call check(of(names, values, 'A_RATHER_LONG_NAME_OF_A_MEMBER') == 2_I8P**40 &
                                    .and. of(names, values, 'SHORT') == -1_I8P, &
                                    label//': a long name, a large value')
   call f%read('/', i2(1:2), error, attribute='colors')
   call check(.not.error%failed() .and. all(i2(1:2) == [1_I2P, 2_I2P]), label//': an attribute, an enumeration '// &
              trim(error%message))
   call f%enumeration('/', names, values, error, attribute='colors')
   call check(.not.error%failed() .and. size(names) == 3, label//': the members of an attribute '//trim(error%message))
   call f%enumeration('/bits8', names, values, error)
   call check(error%code == HDF5_ERROR_KIND .and. size(names) == 0, label//': not an enumeration: '//trim(error%message))
   call check(f%kind_of('/bits8') == 'U1P' .and. f%kind_of('/bits16_be') == 'U2P', label//': bitfields are unsigned '// &
              'integers: '//f%kind_of('/bits8'))
   call f%read('/bits8', i2(1:3), error)
   call check(.not.error%failed() .and. all(i2(1:3) == [0_I2P, 1_I2P, 255_I2P]), label//': a bitfield of 8 bits '// &
              trim(error%message))
   call f%read('/bits16_be', i4, error)
   call check(.not.error%failed() .and. all(i4 == [0, 1, 65535]), label//': a bitfield of 16 bits, big-endian '// &
              trim(error%message))
   call f%read('/bits32', i8, error)
   call check(.not.error%failed() .and. all(i8 == [0_I8P, 1_I8P, 4294967295_I8P]), label//': a bitfield of 32 bits '// &
              trim(error%message))
   call f%close(error)
   endsubroutine read_enums

   subroutine write_logicals(filename)
   !< Logicals written by HDFor, as h5py's booleans, read back.
   character(*), intent(in)  :: filename  !< The file.
   type(hdf5_file)           :: f         !< The file.
   type(hdf5_error)          :: error     !< The error.
   logical                   :: b(4)      !< Logicals.
   logical                   :: flag      !< A logical.
   logical, allocatable      :: grid(:,:) !< Logicals, rank 2.
   integer(I1P)              :: i1(4)     !< Integers.
   character(:), allocatable :: names(:)  !< Names of the members of an enumeration.
   integer(I8P), allocatable :: values(:) !< Their values.
   logical                   :: mask(30,20) !< A mask.
   integer(I4P)              :: i, j      !< Counters.

   do j = 1, 20
      do i = 1, 30
         mask(i,j) = mod(i + j, 3) == 0
      enddo
   enddo
   call f%create(filename, error)
   call f%write('/flags', [.true., .false., .false., .true.], error)
   call f%write('/flags', .true., error, attribute='checked')
   call f%write('/mask', mask, error, compression=6)
   call check(f%kind_of('/flags') == 'I1P', 'logicals being written: integers of 1 byte: '//f%kind_of('/flags'))
   call f%write('/flags', [.true.], error)
   call check(error%code == HDF5_ERROR_EXISTS, 'logicals written twice: '//trim(error%message))
   call f%close(error)
   call check(.not.error%failed(), 'logicals written '//trim(error%message))
   call f%open(filename, error)
   call f%read('/flags', b, error)
   call check(.not.error%failed() .and. all(b .eqv. [.true., .false., .false., .true.]), 'logicals read back '// &
              trim(error%message))
   call f%read('/flags', i1, error)
   call check(.not.error%failed() .and. all(i1 == [1_I1P, 0_I1P, 0_I1P, 1_I1P]), 'logicals as integers '//trim(error%message))
   call f%read('/flags', flag, error, attribute='checked')
   call check(.not.error%failed() .and. flag, 'a logical attribute read back '//trim(error%message))
   call f%read_allocatable('/mask', grid, error)
   call check(.not.error%failed() .and. all(shape(grid) == [30, 20]), 'logicals compressed, rank 2 '//trim(error%message))
   if (all(shape(grid) == [30, 20])) call check(all(grid .eqv. mask), 'their values')
   call f%enumeration('/flags', names, values, error)
   call check(.not.error%failed() .and. size(names) == 2, 'logicals are an enumeration '//trim(error%message))
   if (size(names) == 2) call check(names(1) == 'FALSE' .and. names(2) == 'TRUE' .and. all(values == [0_I8P, 1_I8P]), &
                                    'FALSE 0, TRUE 1, as h5py writes them')
   call f%close(error)
   endsubroutine write_logicals

   subroutine read_reals()
   !< Read the reals of 2 and of 16 bytes.
   type(hdf5_file)  :: f       !< The file.
   type(hdf5_error) :: error   !< The error.
   real(R4P)        :: h4(7)   !< Reals of 2 bytes, into R4P.
   real(R8P)        :: h8(7)   !< Reals of 2 bytes, into R8P.
   real(R4P)        :: a(2)    !< An attribute.
   real(R8P)        :: q8(6)   !< Reals of 16 bytes, into R8P.
   real(R8P)        :: big(1)  !< A real of 16 bytes above the range of R8P.
   integer(I4P)     :: k(7)    !< Integers.
   integer(I4P)     :: o       !< Counter.
   character(3)     :: suffix(2) = ['   ', '_be'] !< The byte orders.
#ifdef PENF_R16P
   real(R16P)       :: q(6)    !< Reals of 16 bytes.
   real(R16P)       :: w(7)    !< Reals of 2 bytes, into R16P.
#endif

   call f%open(REFERENCE//'reals.h5', error)
   call check(.not.error%failed(), 'reals.h5 opened '//trim(error%message))
   call check(f%kind_of('/half') == 'R2P' .and. f%kind_of('/quad') == 'R16P', 'reals of 2 and 16 bytes have a kind: '// &
              f%kind_of('/half')//' '//f%kind_of('/quad'))
   do o = 1, 2
      call f%read('/half'//trim(suffix(o)), h4, error)
      call check(.not.error%failed() .and. all(h4(1:5) == [0._R4P, 1.5_R4P, -2.25_R4P, 65504._R4P, 2._R4P**(-24)]) .and. &
                 .not.ieee_is_finite(h4(6)) .and. h4(6) > 0._R4P .and. ieee_is_nan(h4(7)), 'float16 into R4P'// &
                 trim(suffix(o))//' '//trim(error%message))
      call f%read('/half'//trim(suffix(o)), h8, error)
      call check(.not.error%failed() .and. all(h8(1:5) == [0._R8P, 1.5_R8P, -2.25_R8P, 65504._R8P, 2._R8P**(-24)]) .and. &
                 ieee_is_nan(h8(7)), 'float16 into R8P'//trim(suffix(o))//' '//trim(error%message))
      call f%read('/quad'//trim(suffix(o)), q8, error)
      call check(error%code == HDF5_ERROR_KIND .and. index(error%message, 'convert') > 0, 'a real of 16 bytes into R8P: '// &
                 'refused without convert: '//trim(error%message))
      call f%read('/quad'//trim(suffix(o)), q8, error, convert=.true.)
      call check(.not.error%failed() .and. all(q8(1:5) == [1.5_R8P, -2.25_R8P, 1._R8P, 2._R8P**(-1000), 0._R8P]) .and. &
                 .not.ieee_is_finite(q8(6)) .and. q8(6) < 0._R8P, 'reals of 16 bytes into R8P, rounded'//trim(suffix(o))// &
                 ' '//trim(error%message))
   enddo
   call f%read('/', a, error, attribute='half')
   call check(.not.error%failed() .and. all(a == [0.5_R4P, -0.5_R4P]), 'an attribute of float16 '//trim(error%message))
   call f%read('/half', k, error, convert=.true.)
   call check(error%code == HDF5_ERROR_KIND, 'float16 into integers: inf does not fit: '//trim(error%message))
   call f%read('/quad_big', big, error, convert=.true.)
   call check(error%code == HDF5_ERROR_KIND .and. index(error%message, '2000') > 0, 'a real of 16 bytes above the range '// &
              'of R8P: '//trim(error%message))
#ifdef PENF_R16P
   call f%read('/quad', q, error)
   call check(.not.error%failed() .and. all(q(1:5) == [1.5_R16P, -2.25_R16P, 1._R16P + 2._R16P**(-100), 2._R16P**(-1000), &
              0._R16P]) .and. .not.ieee_is_finite(q(6)), 'reals of 16 bytes into R16P, as they are '//trim(error%message))
   call f%read('/quad_be', q, error)
   call check(.not.error%failed() .and. q(3) == 1._R16P + 2._R16P**(-100), 'big-endian, into R16P '//trim(error%message))
   call f%read('/half', w, error)
   call check(.not.error%failed() .and. all(w(1:5) == [0._R16P, 1.5_R16P, -2.25_R16P, 65504._R16P, 2._R16P**(-24)]), &
              'float16 into R16P, widened '//trim(error%message))
#endif
   call f%close(error)
   endsubroutine read_reals

#ifdef PENF_R16P
   subroutine write_quads(filename)
   !< Reals of 16 bytes written, read back.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   real(R16P)               :: x(4)     !< Reals of 16 bytes.
   real(R16P), allocatable  :: y(:,:)   !< Reals of 16 bytes, rank 2.
   real(R16P)               :: s        !< One.
   real(R8P)                :: d(4)     !< Into R8P.
   complex(R16P)            :: q(2)     !< Complex numbers of 16 bytes a part.
   integer(I4P)             :: i        !< Counter.

   x = [1._R16P / 3._R16P, huge(1._R16P), tiny(1._R16P), -0.5_R16P]
   call f%create(filename, error)
   call f%write('/quad', x, error)
   call f%write('/grid', reshape([(real(i, R16P) / 7._R16P, i=1, 60)], [6, 10]), error, compression=4)
   call f%write('/', 1._R16P / 3._R16P, error, attribute='third')
   call f%write('/q', [cmplx(1._R16P / 3._R16P, -1._R16P, R16P), cmplx(2._R16P, 0.5_R16P, R16P)], error)
   call check(f%kind_of('/quad') == 'R16P', 'reals of 16 bytes being written: '//f%kind_of('/quad'))
   call f%close(error)
   call check(.not.error%failed(), 'reals of 16 bytes written '//trim(error%message))
   call f%open(filename, error)
   call f%read('/quad', x, error)
   call check(.not.error%failed() .and. x(1) == 1._R16P / 3._R16P .and. x(2) == huge(1._R16P) .and. &
              x(3) == tiny(1._R16P) .and. x(4) == -0.5_R16P, 'reals of 16 bytes read back '//trim(error%message))
   call f%read_allocatable('/grid', y, error)
   call check(.not.error%failed() .and. all(shape(y) == [6, 10]), 'compressed, rank 2 '//trim(error%message))
   if (all(shape(y) == [6, 10])) call check(all(y == reshape([(real(i, R16P) / 7._R16P, i=1, 60)], [6, 10])), 'their values')
   call f%read('/', s, error, attribute='third')
   call check(.not.error%failed() .and. s == 1._R16P / 3._R16P, 'an attribute of 16 bytes '//trim(error%message))
   call f%read('/quad', d, error, convert=.true.)
   call check(error%code == HDF5_ERROR_KIND, 'huge(R16P) into R8P: does not fit: '//trim(error%message))
   call f%read('/q', q, error)
   call check(.not.error%failed() .and. q(1) == cmplx(1._R16P / 3._R16P, -1._R16P, R16P) .and. &
              q(2) == cmplx(2._R16P, 0.5_R16P, R16P), 'complex numbers of 16 bytes a part read back '//trim(error%message))
   call f%close(error)
   endsubroutine write_quads
#endif

   subroutine read_complex()
   !< Read complex numbers, as h5py writes them and in HDF5 2.0's class.
   type(hdf5_file)              :: f        !< The file.
   type(hdf5_error)             :: error    !< The error.
   complex(R4P)                 :: z4(3)    !< Complex numbers, kind R4P.
   complex(R8P)                 :: z8(3)    !< Complex numbers, kind R8P.
   complex(R8P)                 :: one      !< A complex number.
   complex(R8P), allocatable    :: table(:,:) !< Complex numbers, rank 2.
   real(R8P)                    :: r(3)     !< Reals.
   integer(I8P), allocatable    :: dims(:)  !< Dimensions.
   integer(I4P)                 :: i        !< Counter.
   character(9)                 :: names(4) = ['c16      ', 'c16_be   ', 'c16_named', 'c8       '] !< Datasets.
   complex(R8P), parameter      :: VALUES(3) = [(1._R8P, 2._R8P), (3._R8P, -4._R8P), (-0.5_R8P, 0.25_R8P)] !< Their values.
   complex(R4P), parameter      :: VALUES4(3) = [(1._R4P, 2._R4P), (3._R4P, -4._R4P), (-0.5_R4P, 0.25_R4P)] !< In R4P (LFortran
                                                                                                         !< 0.69 refuses cmplx(z, kind=))

   call f%open(REFERENCE//'complex.h5', error)
   call check(.not.error%failed(), 'complex.h5 opened '//trim(error%message))
   call check(f%kind_of('/c8') == 'C4P' .and. f%kind_of('/c16') == 'C8P', 'complex numbers have a kind: '//f%kind_of('/c8'))
   do i = 1, size(names)
      call f%read('/'//trim(names(i)), z8, error)
      call check(.not.error%failed() .and. all(z8 == VALUES), 'complex into complex(R8P): '//trim(names(i))//' '// &
                 trim(error%message))
   enddo
   call f%read('/c8', z4, error)
   call check(.not.error%failed() .and. all(z4 == VALUES4), 'complex64 into complex(R4P) '//trim(error%message))
   call f%read('/c16', z4, error)
   call check(error%code == HDF5_ERROR_KIND .and. index(error%message, 'convert') > 0, 'complex128 into complex(R4P): '// &
              'refused without convert: '//trim(error%message))
   call f%read('/c16', z4, error, convert=.true.)
   call check(.not.error%failed() .and. all(z4 == VALUES4), 'complex128 into complex(R4P), converted '// &
              trim(error%message))
   call f%read('/c16', r, error)
   call check(error%code == HDF5_ERROR_KIND, 'complex numbers into reals: refused: '//trim(error%message))
   call f%read('/c16', one, error)
   call check(error%code == HDF5_ERROR_RANK, 'complex numbers of rank 1 into rank 0: '//trim(error%message))
   call f%dims('/c16', dims, error)
   call check(.not.error%failed() .and. size(dims) == 1, 'the dimensions of complex numbers: theirs '//trim(error%message))
   if (size(dims) == 1) call check(dims(1) == 3_I8P, 'three of them')
   call f%read_allocatable('/c16_table', table, error)
   call check(.not.error%failed() .and. all(shape(table) == [3, 2]), 'complex numbers chunked, compressed, rank 2 '// &
              trim(error%message))
   if (all(shape(table) == [3, 2])) call check(all(table == reshape([(cmplx(i, i + 6, kind=R8P), i=0, 5)], [3, 2])), &
                                               'their values')
   call f%read('/', z4(1:2), error, attribute='c8')
   call check(.not.error%failed() .and. all(z4(1:2) == VALUES4(1:2)), 'an attribute of complex numbers '// &
              trim(error%message))
   call f%close(error)
   call f%open(REFERENCE//'complex_class.h5', error)
   call check(.not.error%failed(), 'complex_class.h5 opened '//trim(error%message))
   if (.not.error%failed()) then
      call check(f%kind_of('/complex_f4') == 'C4P' .and. f%kind_of('/complex_f8') == 'C8P', 'HDF5 2.0 complex numbers have '// &
                 'a kind: '//f%kind_of('/complex_f4'))
      call f%read('/complex_f8', z8, error)
      call check(.not.error%failed() .and. all(z8 == VALUES), 'HDF5 2.0 complex numbers of R8P '//trim(error%message))
      call f%read('/complex_f4', z8, error)
      call check(.not.error%failed() .and. all(z8 == VALUES), 'HDF5 2.0 complex numbers of R4P into R8P '//trim(error%message))
      call f%close(error)
   endif
   endsubroutine read_complex

   subroutine read_arrays()
   !< Read the array class, nested, in an attribute; opaque data as bytes.
   type(hdf5_file)           :: f          !< The file.
   type(hdf5_error)          :: error      !< The error.
   type(hdf5_dataset)        :: d          !< A handle.
   real(R8P)                 :: v(3,2,4)   !< Arrays of 2 by 3 reals, four of them.
   real(R8P), allocatable    :: w(:,:,:)   !< The same, taking the shape.
   real(R8P)                 :: flat(24)   !< The same, of rank 1: refused.
   integer(I4P)              :: t(3,2)     !< Arrays of three big-endian integers, two of them.
   integer(I4P)              :: n(2,2,3)   !< Arrays of arrays.
   real(R4P)                 :: weights(4) !< An attribute, an array of four reals.
   integer(I1P)              :: bytes(4,2) !< Opaque data, as bytes.
   integer(I8P), allocatable :: dims(:)    !< Dimensions.
   integer(I4P)              :: i          !< Counter.

   call f%open(REFERENCE//'arrays.h5', error)
   call check(.not.error%failed(), 'arrays.h5 opened '//trim(error%message))
   call check(f%kind_of('/vectors') == 'R8P', 'an array of reals is read as reals: '//f%kind_of('/vectors'))
   call f%dims('/vectors', dims, error)
   call check(.not.error%failed() .and. size(dims) == 3, 'its dimensions: those of an element first '//trim(error%message))
   if (size(dims) == 3) call check(all(dims == [3_I8P, 2_I8P, 4_I8P]), 'they are 3, 2, 4')
   call f%read('/vectors', v, error)
   call check(.not.error%failed() .and. all(v == reshape([(real(i, R8P), i=0, 23)], [3, 2, 4])), 'arrays of 2 by 3 reals '// &
              trim(error%message))
   call f%read_allocatable('/vectors', w, error)
   call check(.not.error%failed() .and. all(shape(w) == [3, 2, 4]), 'into an allocatable '//trim(error%message))
   call f%read('/vectors', flat, error)
   call check(error%code == HDF5_ERROR_RANK, 'into rank 1: refused: '//trim(error%message))
   call f%read('/triples_be', t, error)
   call check(.not.error%failed() .and. all(t == reshape([-3, -2, -1, 0, 1, 2], [3, 2])), 'arrays of big-endian I2P, '// &
              'widened '//trim(error%message))
   call f%read('/nested', n, error)
   call check(.not.error%failed() .and. all(n == reshape([(i, i=0, 11)], [2, 2, 3])), 'arrays of arrays '//trim(error%message))
   call f%read('/', weights, error, attribute='weights')
   call check(.not.error%failed() .and. all(weights == [0.5_R4P, 0.25_R4P, 0.125_R4P, 0.125_R4P]), 'an attribute, an '// &
              'array of four reals '//trim(error%message))
   call check(f%kind_of('/opaque') == 'opaque', 'opaque data have a name: '//f%kind_of('/opaque'))
   call f%dims('/opaque', dims, error)
   call check(.not.error%failed() .and. size(dims) == 2, 'opaque data: their bytes a first dimension '//trim(error%message))
   if (size(dims) == 2) call check(all(dims == [4_I8P, 2_I8P]), 'they are 4, 2')
   call f%read('/opaque', bytes, error)
   call check(.not.error%failed() .and. all(bytes(:,1) == [1_I1P, 2_I1P, 3_I1P, 4_I1P]) .and. &
              all(bytes(:,2) == [-1_I1P, 0_I1P, 16_I1P, 32_I1P]), 'opaque data read as bytes '//trim(error%message))
   d = f%dataset('/vectors', error)
   call f%read(d, v(:,:,1), error, start=[1_I8P, 1_I8P, 1_I8P])
   call check(error%code == HDF5_ERROR_UNSUPPORTED, 'arrays by parts through a handle: not yet: '//trim(error%message))
   call f%close(error)
   endsubroutine read_arrays

   subroutine write_complex(filename)
   !< Complex numbers written, read back.
   character(*), intent(in)  :: filename   !< The file.
   type(hdf5_file)           :: f          !< The file.
   type(hdf5_error)          :: error      !< The error.
   complex(R8P)              :: z(4)       !< Complex numbers.
   complex(R8P)              :: zw(4)      !< Those written.
   complex(R4P)              :: s          !< One.
   complex(R8P), allocatable :: grid(:,:)  !< Complex numbers, rank 2.
   integer(I4P)              :: i          !< Counter.

   zw = [cmplx(1._R8P, -1._R8P, R8P), cmplx(0._R8P, 0._R8P, R8P), cmplx(huge(1._R8P), tiny(1._R8P), R8P), &
         cmplx(-0.5_R8P, 1._R8P / 3._R8P, R8P)]
   call f%create(filename, error)
   call f%write('/z', zw, error)
   call f%write('/grid', reshape([(cmplx(i, -i, kind=R8P), i=1, 40)], [5, 8]), error, compression=5)
   call f%write('/', (1.5_R4P, -2.5_R4P), error, attribute='s')
   call check(f%kind_of('/z') == 'C8P', 'complex numbers being written: '//f%kind_of('/z'))
   call f%close(error)
   call check(.not.error%failed(), 'complex numbers written '//trim(error%message))
   call f%open(filename, error)
   call f%read('/z', z, error)
   call check(.not.error%failed() .and. all(z == zw), 'complex numbers read back '//trim(error%message))
   call f%read_allocatable('/grid', grid, error)
   call check(.not.error%failed() .and. all(shape(grid) == [5, 8]), 'compressed, rank 2 '//trim(error%message))
   if (all(shape(grid) == [5, 8])) call check(all(grid == reshape([(cmplx(i, -i, kind=R8P), i=1, 40)], [5, 8])), &
                                              'their values')
   call f%read('/', s, error, attribute='s')
   call check(.not.error%failed() .and. s == (1.5_R4P, -2.5_R4P), 'an attribute, complex(R4P) '//trim(error%message))
   call f%close(error)
   endsubroutine write_complex

   subroutine delete(name)
   !< Delete a file.
   character(*), intent(in) :: name      !< The file.
   integer(I4P)             :: unit, ios !< Its unit, status.

   open(newunit=unit, file=name, status='old', iostat=ios)
   if (ios == 0_I4P) close(unit, status='delete')
   endsubroutine delete

   function of(names, values, name) result(v)
   !< Return the value of a member of an enumeration, -huge if there is none.
   character(*), intent(in) :: names(:)  !< Names of its members.
   integer(I8P), intent(in) :: values(:) !< Their values.
   character(*), intent(in) :: name      !< The name.
   integer(I8P)             :: v         !< Its value.
   integer(I4P)             :: k         !< Counter.

   v = -huge(1_I8P)
   do k = 1, size(names)
      if (names(k) == name) v = values(k)
   enddo
   endfunction of
endprogram hdfor_test_types

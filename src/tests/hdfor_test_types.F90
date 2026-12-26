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
!< size.
!<
!< Compound types (3.4, D7 option A): h5py's structured arrays (src/tests/files/compounds.h5 and compounds_superblock0.h5)
!< and a table of PyTables (pytables.h5) read by member, nested members by path, every kind of member; tables written by
!< HDFor from one array per member (`hdf5_table`), read back.
!<
!< Sequences of variable length (3.5): h5py's vlen_dtype (src/tests/files/sequences.h5), empty ones, rank 2, unsigned,
!< chunked and compressed, an attribute, read as values and starts; written by HDFor, read back.
!<
!< References (3.6): those h5py writes, before HDF5 1.12 (src/tests/files/references.h5, references_superblock0.h5), to
!< objects and to regions (a box, a hyperslab with a step, all, none, an attribute); those of HDF5 1.12 on, made by
!< scripts/make_references.c (references_revised.h5), to objects, attributes and regions (a box, points, all); written by
!< HDFor, read back. The time class (times.h5) read as the integers of its seconds. With HDFOR_TEST_OUTPUT the files stay in
!< that directory.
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
call kind_names
call read_unsigned
call write_unsigned(output//'hdfor_written_types_unsigned.h5')
call read_enums('enums')
call read_enums('enums_superblock0')
call write_logicals(output//'hdfor_written_types_logical.h5')
call read_reals
call read_complex
call read_arrays
call read_compounds('compounds')
call read_compounds('compounds_superblock0')
call read_compound_arrays
call read_pytables
call write_tables(output//'hdfor_written_types_tables.h5')
call read_sequences
call write_sequences(output//'hdfor_written_types_sequences.h5')
call read_references_old('references')
call read_references_old('references_superblock0')
call read_references_revised
call read_times
call write_references(output//'hdfor_written_types_references.h5')
call write_reused(output//'hdfor_written_types_reused_a.h5', output//'hdfor_written_types_reused_b.h5')
call write_complex(output//'hdfor_written_types_complex.h5')
#ifdef PENF_R16P
call write_quads(output//'hdfor_written_types_quad.h5')
#endif
if (argument == '') then ! no directory asked: the files go
   call delete('hdfor_written_types_quad.h5')
   call delete('hdfor_written_types_complex.h5')
   call delete('hdfor_written_types_tables.h5')
   call delete('hdfor_written_types_sequences.h5')
   call delete('hdfor_written_types_references.h5')
   call delete('hdfor_written_types_reused_a.h5')
   call delete('hdfor_written_types_reused_b.h5')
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
   complex(R4P), parameter      :: VALUES4(3) = [(1._R4P, 2._R4P), (3._R4P, -4._R4P), (-0.5_R4P, 0.25_R4P)] !< In R4P.
   ! VALUES4: LFortran 0.69 refuses cmplx(z, kind=) of a complex z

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

   subroutine read_compounds(label)
   !< Read the compounds h5py wrote, by member.
   character(*), intent(in)  :: label     !< The file, without .h5.
   type(hdf5_file)           :: f         !< The file.
   type(hdf5_error)          :: error     !< The error.
   character(:), allocatable :: names(:)  !< Members.
   character(:), allocatable :: texts(:)  !< Texts.
   character(8)              :: words(4)  !< Texts of fixed length.
   integer(I4P)              :: ids(4)    !< Integers.
   integer(I4P), allocatable :: many(:)   !< Integers, taking the shape.
   integer(I1P)              :: flags(4)  !< Booleans, as integers.
   real(R8P)                 :: x(4)      !< Reals.
   real(R4P)                 :: px(4)     !< Reals, kind R4P.
   real(R8P)                 :: v(3,4)    !< Arrays of three reals.
   real(R8P)                 :: scale     !< A real.
   integer(I8P)              :: a(3)      !< Integers, kind I8P.
   integer(I4P)              :: c(3)      !< Unsigned integers, widened.
   integer(I8P), allocatable :: dims(:)   !< Dimensions.
   integer(I4P)              :: i         !< Counter.

   call f%open(REFERENCE//label//'.h5', error)
   call check(.not.error%failed(), label//': opened '//trim(error%message))
   call check(f%kind_of('/particles') == 'compound', label//': a compound: '//f%kind_of('/particles'))
   call f%members('/particles', names, error)
   call check(.not.error%failed() .and. size(names) == 9, label//': its members, nested ones by path '//trim(error%message))
   if (size(names) == 9) call check(names(1) == 'id' .and. names(3) == 'name' .and. names(4) == 'pos/x' .and. &
                                    names(5) == 'pos/y' .and. names(6) == 'v' .and. names(8) == 'z' .and. &
                                    names(9) == 'label', label//': id, x, name, pos/x, pos/y, v, flag, z, label')
   call f%read('/particles', ids, error, member='id')
   call check(.not.error%failed() .and. all(ids == [10, 20, 30, 40]), label//': a member of integers '//trim(error%message))
   call f%read('/particles', x, error, member='x')
   call check(.not.error%failed() .and. all(x == [0.5_R8P, 1.5_R8P, 2.5_R8P, 3.5_R8P]), label//': a member of reals '// &
              trim(error%message))
   call f%read('/particles', words, error, member='name')
   call check(.not.error%failed() .and. words(1) == 'alpha' .and. words(4) == 'delta', label//': a member of text '// &
              trim(error%message))
   call f%read('/particles', px, error, member='pos/x')
   call check(.not.error%failed() .and. all(px == [1._R4P, 2._R4P, 3._R4P, 4._R4P]), label//': a nested member '// &
              trim(error%message))
   call f%read('/particles', px, error, member='/pos/y')
   call check(.not.error%failed() .and. all(px == [-1._R4P, -2._R4P, -3._R4P, -4._R4P]), label//': a nested member, '// &
              'from the root '//trim(error%message))
   call check(f%kind_of('/particles', member='pos/x') == 'R4P' .and. f%kind_of('/particles', member='name') == 'text' .and. &
              f%kind_of('/particles', member='z') == 'C8P', label//': the kinds of members')
   call f%dims('/particles', dims, error, member='v')
   call check(.not.error%failed() .and. size(dims) == 2, label//': the dimensions of an array member '//trim(error%message))
   if (size(dims) == 2) call check(all(dims == [3_I8P, 4_I8P]), label//': 3 by 4')
   call f%read('/particles', v, error, member='v')
   call check(.not.error%failed() .and. all(v == reshape([(real(i, R8P), i=0, 11)], [3, 4])), label//': an array member '// &
              trim(error%message))
   call f%read('/particles', flags, error, member='flag')
   call check(.not.error%failed() .and. all(flags == [1_I1P, 0_I1P, 1_I1P, 0_I1P]), label//': a boolean member '// &
              trim(error%message))
   call f%read_allocatable('/particles', texts, error, member='label')
   call check(.not.error%failed() .and. size(texts) == 4, label//': a member of text of variable length '// &
              trim(error%message))
   if (size(texts) == 4) call check(texts(1) == 'one' .and. texts(2) == '' .and. texts(3) == 'three', label//': its texts')
   call f%read('/particles', x, error)
   call check(error%code == HDF5_ERROR_UNSUPPORTED, label//': a compound whole: refused: '//trim(error%message))
   call f%read('/particles', x, error, member='w')
   call check(error%code == HDF5_ERROR_NOT_FOUND, label//': a member that is not there: '//trim(error%message))
   call f%read('/particles', x, error, member='pos')
   call check(error%code == HDF5_ERROR_KIND, label//': a compound member whole: refused: '//trim(error%message))
   call f%read('/kinds', x, error, member='x')
   call check(error%failed(), label//': a member of what is not there: '//trim(error%message))
   call f%read_allocatable('/particles_packed', many, error, member='id')
   call check(.not.error%failed() .and. size(many) == 200, label//': a member, chunked and compressed '//trim(error%message))
   if (size(many) == 200) call check(all(many(1:4) == [10, 20, 30, 40]) .and. all(many(197:200) == [10, 20, 30, 40]), &
                                     label//': its values')
   call f%read('/mixed_be', a, error, member='a')
   call check(.not.error%failed() .and. all(a == [-1_I8P, 2_I8P**40, 3_I8P]), label//': a big-endian member '// &
              trim(error%message))
   call f%read('/mixed_be', c, error, member='c')
   call check(.not.error%failed() .and. all(c == [65535, 0, 7]), label//': an unsigned member '//trim(error%message))
   call f%read('/', scale, error, attribute='meta', member='scale')
   call check(.not.error%failed() .and. scale == 0.125_R8P, label//': a member of an attribute '//trim(error%message))
   call f%close(error)
   endsubroutine read_compounds

   subroutine read_compound_arrays()
   !< Read the members of arrays of compounds (compound_arrays.h5, as h5dump's tarray5.h5): the array's dimensions after
   !< the member's own, the inner array the faster; contiguous, chunked and compressed, nested.
   type(hdf5_file)           :: f       !< The file.
   type(hdf5_error)          :: error   !< The error.
   integer(I4P), allocatable :: i2(:,:) !< Member i, an array of 2 an element.
   integer(I4P), allocatable :: i3(:,:,:) !< Member i, an array of 2 arrays of 3.
   real(R4P), allocatable    :: f3(:,:,:) !< Member f, 4 numbers in each compound.
   integer(I8P), allocatable :: dims(:) !< Dimensions.
   character(:), allocatable :: listed(:) !< Members.
   integer(I4P)              :: e, a, k, n !< Counters.
   logical                   :: same    !< The values are those written.
   character(10), parameter  :: NAMES(2) = ['contiguous', 'chunked   '] !< The datasets of an array of 2.

   call f%open(REFERENCE//'compound_arrays.h5', error)
   call check(.not.error%failed(), 'compound arrays: the file '//trim(error%message))
   do k = 1, size(NAMES)
      call f%dims('/'//trim(NAMES(k)), dims, error, member='i')
      call check(.not.error%failed() .and. size(dims) == 2, 'compound arrays, '//trim(NAMES(k))//': dims of i '// &
                 trim(error%message))
      if (size(dims) == 2) call check(all(dims == [2_I8P, 3_I8P]), 'compound arrays, '//trim(NAMES(k))//': dims 2, 3')
      call f%read_allocatable('/'//trim(NAMES(k)), i2, error, member='i')
      call check(.not.error%failed(), 'compound arrays, '//trim(NAMES(k))//': member i '//trim(error%message))
      if (allocated(i2)) call check(all(shape(i2) == [2, 3]) .and. all(i2 == reshape([0, 1, 10, 11, 20, 21], [2, 3])), &
                                    'compound arrays, '//trim(NAMES(k))//': its values')
      call f%read_allocatable('/'//trim(NAMES(k)), f3, error, member='f')
      call check(.not.error%failed(), 'compound arrays, '//trim(NAMES(k))//': member f '//trim(error%message))
      same = allocated(f3)
      if (same) same = all(shape(f3) == [4, 2, 3])
      if (same) then
         do e = 0, 2
            do a = 0, 1
               do n = 0, 3
                  same = same .and. abs(f3(n+1,a+1,e+1) - (e + a / 10._R4P + n / 100._R4P)) < 1e-6_R4P
               enddo
            enddo
         enddo
      endif
      call check(same, 'compound arrays, '//trim(NAMES(k))//': the numbers of f, an array in each compound')
   enddo
   call f%members('/nested', listed, error)
   call check(.not.error%failed() .and. size(listed) == 2, 'compound arrays, nested: its members '//trim(error%message))
   if (size(listed) == 2) call check(listed(1) == 'i' .and. listed(2) == 'f', 'compound arrays, nested: i and f')
   call f%read_allocatable('/nested', i3, error, member='i')
   call check(.not.error%failed(), 'compound arrays, nested: member i '//trim(error%message))
   same = allocated(i3)
   if (same) same = all(shape(i3) == [3, 2, 3])
   if (same) then
      do e = 0, 2
         do a = 0, 5
            same = same .and. i3(mod(a, 3)+1, a/3+1, e+1) == 10 * e + a
         enddo
      enddo
   endif
   call check(same, 'compound arrays, nested: the inner array the faster')
   call f%close(error)
   endsubroutine read_compound_arrays

   subroutine read_pytables()
   !< Read a table of PyTables, by member.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   integer(I4P), allocatable :: ids(:)   !< Integers.
   real(R8P), allocatable    :: e(:)     !< Reals.
   real(R4P), allocatable    :: y(:)     !< Reals, kind R4P.
   real(R8P), allocatable    :: v(:,:)   !< Arrays of three reals.
   character(:), allocatable :: names(:) !< Texts.
   integer(I4P)              :: i        !< Counter.

   call f%open(REFERENCE//'pytables.h5', error)
   call check(.not.error%failed(), 'pytables.h5 opened '//trim(error%message))
   call f%read_allocatable('/particles', ids, error, member='id')
   call check(.not.error%failed() .and. size(ids) == 100, 'PyTables: a column of integers '//trim(error%message))
   if (size(ids) == 100) call check(all(ids == [(i, i=0, 99)]), 'PyTables: its values')
   call f%read_allocatable('/particles', e, error, member='energy')
   if (allocated(e)) call check(.not.error%failed() .and. all(e == [(real(i, R8P) / 4._R8P, i=0, 99)]), 'PyTables: a '// &
                                'column of reals '//trim(error%message))
   call f%read_allocatable('/particles', y, error, member='pos/y')
   if (allocated(y)) call check(.not.error%failed() .and. all(y == [(-real(i, R4P), i=0, 99)]), 'PyTables: a nested '// &
                                'column '//trim(error%message))
   call f%read_allocatable('/particles', v, error, member='v')
   call check(.not.error%failed() .and. all(shape(v) == [3, 100]), 'PyTables: an array column '//trim(error%message))
   if (all(shape(v) == [3, 100])) call check(all(v(:,8) == [7._R8P, 14._R8P, 21._R8P]), 'PyTables: its values')
   call f%read_allocatable('/particles', names, error, member='name')
   call check(.not.error%failed() .and. size(names) == 100, 'PyTables: a column of text '//trim(error%message))
   if (size(names) == 100) call check(names(1) == 'p0' .and. names(100) == 'p99', 'PyTables: its texts')
   call f%close(error)
   endsubroutine read_pytables

   subroutine write_tables(filename)
   !< Tables written from one array per member, read back.
   character(*), intent(in)  :: filename  !< The file.
   type(hdf5_file)           :: f         !< The file.
   type(hdf5_error)          :: error     !< The error.
   type(hdf5_table)          :: t         !< A table.
   type(hdf5_table)          :: bad       !< A table with a mistake.
   type(hdf5_table)          :: big       !< A table compressed.
   integer(I4P)              :: ids(3)    !< Integers.
   real(R8P)                 :: x(3)      !< Reals.
   real(R4P)                 :: v(2,3)    !< Arrays of two reals.
   character(3)              :: words(3)  !< Texts.
   integer(I2P)              :: u(3)      !< Unsigned integers, widened.
   character(:), allocatable :: names(:)  !< Members.
   integer(I4P), allocatable :: many(:)   !< Integers.
   integer(I4P)              :: i         !< Counter.

   call t%add('id', [1_I4P, 2_I4P, 3_I4P])
   call t%add('x', [0.5_R8P, -1._R8P, 1._R8P / 3._R8P])
   call t%add('name', ['a  ', 'bb ', 'ccc'])
   call t%add('v', reshape([1._R4P, 2._R4P, 3._R4P, 4._R4P, 5._R4P, 6._R4P], [2, 3]))
   call t%add('n', [-1_I1P, 0_I1P, 1_I1P], unsigned=.true.)
   call big%add('i', [(i, i=1, 1000)])
   call big%add('r', [(real(i, R8P), i=1, 1000)])
   call bad%add('a', [1_I4P, 2_I4P])
   call bad%add('b', [1._R8P])
   call f%create(filename, error)
   call f%write('/table', t, error)
   call check(.not.error%failed(), 'a table written '//trim(error%message))
   call f%write('/', t, error, attribute='table')
   call f%write('/big', big, error, compression=6)
   call check(f%kind_of('/table') == 'compound', 'a table being written is a compound: '//f%kind_of('/table'))
   call f%write('/bad', bad, error)
   call check(error%code == HDF5_ERROR_SHAPE, 'a table whose members have other rows: '//trim(error%message))
   call bad%add('a', [3_I4P])
   call f%close(error)
   call check(.not.error%failed(), 'tables written, closed '//trim(error%message))
   call f%open(filename, error)
   call f%members('/table', names, error)
   call check(.not.error%failed() .and. size(names) == 5, 'the members of a table '//trim(error%message))
   if (size(names) == 5) call check(names(1) == 'id' .and. names(4) == 'v' .and. names(5) == 'n', 'in their order')
   call f%read('/table', ids, error, member='id')
   call check(.not.error%failed() .and. all(ids == [1, 2, 3]), 'a table: its integers '//trim(error%message))
   call f%read('/table', x, error, member='x')
   call check(.not.error%failed() .and. all(x == [0.5_R8P, -1._R8P, 1._R8P / 3._R8P]), 'its reals '//trim(error%message))
   call f%read('/table', words, error, member='name')
   call check(.not.error%failed() .and. words(1) == 'a' .and. words(3) == 'ccc', 'its texts '//trim(error%message))
   call f%read('/table', v, error, member='v')
   call check(.not.error%failed() .and. all(v == reshape([1._R4P, 2._R4P, 3._R4P, 4._R4P, 5._R4P, 6._R4P], [2, 3])), &
              'its arrays '//trim(error%message))
   call f%read('/table', u, error, member='n')
   call check(.not.error%failed() .and. all(u == [255_I2P, 0_I2P, 1_I2P]), 'its unsigned integers '//trim(error%message))
   call f%read('/', ids, error, attribute='table', member='id')
   call check(.not.error%failed() .and. all(ids == [1, 2, 3]), 'a table as an attribute '//trim(error%message))
   call f%read_allocatable('/big', many, error, member='i')
   call check(.not.error%failed() .and. size(many) == 1000, 'a table compressed '//trim(error%message))
   if (size(many) == 1000) call check(all(many == [(i, i=1, 1000)]), 'its values')
   call f%close(error)
   endsubroutine write_tables

   subroutine read_sequences()
   !< Read the sequences h5py wrote.
   type(hdf5_file)           :: f         !< The file.
   type(hdf5_error)          :: error     !< The error.
   integer(I4P), allocatable :: v4(:)     !< Values, kind I4P.
   integer(I2P), allocatable :: v2(:)     !< Values, kind I2P.
   real(R8P), allocatable    :: r8(:)     !< Values, kind R8P.
   integer(I8P), allocatable :: starts(:) !< Where each starts.
   integer(I4P)              :: i, j, k   !< Counters.
   logical                   :: is_right  !< Every value is right.

   call f%open(REFERENCE//'sequences.h5', error)
   call check(.not.error%failed(), 'sequences.h5 opened '//trim(error%message))
   call check(f%kind_of('/ints') == 'sequence', 'sequences have a name: '//f%kind_of('/ints'))
   call f%read_sequences('/ints', v4, starts, error)
   call check(.not.error%failed() .and. size(v4) == 6 .and. size(starts) == 5, 'four sequences of I4P, one empty '// &
              trim(error%message))
   if (size(v4) == 6 .and. size(starts) == 5) call check(all(v4 == [1, 2, 3, 4, 5, 6]) .and. &
                                                         all(starts == [1_I8P, 4_I8P, 4_I8P, 5_I8P, 7_I8P]), 'their values')
   call f%read_sequences('/ints', r8, starts, error)
   call check(.not.error%failed() .and. size(r8) == 6, 'sequences of I4P into R8P, widened '//trim(error%message))
   call f%read_sequences('/ints', v2, starts, error)
   call check(error%code == HDF5_ERROR_KIND, 'sequences of I4P into I2P: refused without convert: '//trim(error%message))
   call f%read_sequences('/grid', r8, starts, error)
   call check(.not.error%failed() .and. size(starts) == 7, 'sequences of rank 2 '//trim(error%message))
   if (size(starts) == 7) then ! the order of Fortran: (j, i), j fastest; the sequence (i, j) holds i + j + 1 values, k / 2
      is_right = .true.
      k = 0
      do i = 0, 1
         do j = 0, 2
            k = k + 1
            is_right = is_right .and. starts(k + 1) - starts(k) == i + j + 1
         enddo
      enddo
      call check(is_right .and. r8(starts(6)+2) == 1._R8P, 'their lengths, in the order of Fortran')
   endif
   call f%read_sequences('/bytes', v2, starts, error)
   call check(.not.error%failed() .and. all(v2 == [255_I2P, 0_I2P, 7_I2P, 128_I2P]), 'sequences of uint8, widened '// &
              trim(error%message))
   call f%read_sequences('/packed', v4, starts, error)
   call check(.not.error%failed() .and. size(starts) == 301, 'sequences chunked and compressed '//trim(error%message))
   if (size(starts) == 301) call check(starts(301) - 1 == 600 .and. v4(starts(299)) == 298, 'their values')
   call f%read_sequences('/', v2, starts, error, attribute='lengths')
   call check(.not.error%failed() .and. all(v2 == [1_I2P, 2_I2P, 3_I2P]) .and. all(starts == [1_I8P, 3_I8P, 4_I8P]), &
              'an attribute of sequences '//trim(error%message))
   call f%read_sequences('/ints', v4, starts, error, attribute='nothing')
   call check(error%failed(), 'sequences that are not there: '//trim(error%message))
   call f%close(error)
   call f%open(REFERENCE//'unsigned.h5', error)
   call f%read_sequences('/u4', r8, starts, error)
   call check(error%code == HDF5_ERROR_KIND, 'not sequences: '//trim(error%message))
   call f%close(error)
   endsubroutine read_sequences

   subroutine write_sequences(filename)
   !< Sequences written by HDFor, read back.
   character(*), intent(in)  :: filename  !< The file.
   type(hdf5_file)           :: f         !< The file.
   type(hdf5_error)          :: error     !< The error.
   real(R8P), allocatable    :: r8(:)     !< Values.
   integer(I1P), allocatable :: i1(:)     !< Values.
   integer(I8P), allocatable :: starts(:) !< Where each starts.

   call f%create(filename, error)
   call f%write_sequences('/cells', [0.5_R8P, 1.5_R8P, 2.5_R8P, -1._R8P, 7._R8P], [1_I8P, 3_I8P, 3_I8P, 6_I8P], error)
   call check(.not.error%failed(), 'sequences written '//trim(error%message))
   call f%write_sequences('/', [1_I1P, -1_I1P], [1_I8P, 2_I8P, 3_I8P], error, attribute='flags')
   call f%write_sequences('/wrong', [1_I1P], [2_I8P, 2_I8P], error)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'starts that do not start at 1: '//trim(error%message))
   call f%write_sequences('/none', [integer(I1P) ::], [1_I8P], error)
   call check(.not.error%failed(), 'no sequences '//trim(error%message))
   call check(f%kind_of('/cells') == 'sequence', 'sequences being written: '//f%kind_of('/cells'))
   call f%close(error)
   call check(.not.error%failed(), 'closed '//trim(error%message))
   call f%open(filename, error)
   call f%read_sequences('/cells', r8, starts, error)
   call check(.not.error%failed() .and. size(r8) == 5 .and. size(starts) == 4, 'sequences read back '//trim(error%message))
   if (size(r8) == 5 .and. size(starts) == 4) call check(all(r8 == [0.5_R8P, 1.5_R8P, 2.5_R8P, -1._R8P, 7._R8P]) .and. &
                                                         all(starts == [1_I8P, 3_I8P, 3_I8P, 6_I8P]), 'their values')
   call f%read_sequences('/', i1, starts, error, attribute='flags')
   call check(.not.error%failed() .and. all(i1 == [1_I1P, -1_I1P]) .and. all(starts == [1_I8P, 2_I8P, 3_I8P]), &
              'an attribute of sequences read back '//trim(error%message))
   call f%read_sequences('/none', i1, starts, error)
   call check(.not.error%failed() .and. size(i1) == 0 .and. size(starts) == 1, 'no sequences read back '// &
              trim(error%message))
   call f%close(error)
   endsubroutine write_sequences

   subroutine read_references_old(label)
   !< Read the references h5py wrote, in the encoding before HDF5 1.12.
   character(*), intent(in)       :: label      !< The file, without .h5.
   type(hdf5_file)                :: f          !< The file.
   type(hdf5_error)               :: error      !< The error.
   character(:), allocatable      :: targets(:) !< Paths.
   type(hdf5_region), allocatable :: regions(:) !< Regions.

   call f%open(REFERENCE//label//'.h5', error)
   call check(.not.error%failed(), label//': opened '//trim(error%message))
   call check(f%kind_of('/objects') == 'reference', label//': references have a name: '//f%kind_of('/objects'))
   call f%read_references('/objects', targets, error)
   call check(.not.error%failed() .and. size(targets) == 4, label//': four references to objects '//trim(error%message))
   if (size(targets) == 4) call check(targets(1) == '/group' .and. targets(2) == '/group/grid' .and. &
                                      targets(3) == '/line' .and. targets(4) == '', label//': their paths, one null')
   call f%read_references('/', targets, error, attribute='objects')
   call check(.not.error%failed() .and. size(targets) == 2, label//': an attribute of references '//trim(error%message))
   if (size(targets) == 2) call check(targets(1) == '/line' .and. targets(2) == '/group', label//': its paths')
   call f%read_regions('/regions', regions, error)
   call check(.not.error%failed() .and. size(regions) == 4, label//': four references to regions '//trim(error%message))
   if (size(regions) == 4) then
      call check(regions(1)%path == '/group/grid' .and. size(regions(1)%start, 2) == 1, label//': a box of the grid')
      if (size(regions(1)%start, 2) == 1) call check(all(regions(1)%start(:,1) == [3_I8P, 2_I8P]) .and. &
                                                     all(regions(1)%count(:,1) == [3_I8P, 2_I8P]), label//': from (3,2), 3 by 2')
      call check(size(regions(2)%start, 2) == 3, label//': a hyperslab with a step: three boxes')
      if (size(regions(2)%start, 2) == 3) call check(all(regions(2)%start(1,:) == 2_I8P) .and. &
                                                     all(regions(2)%start(2,:) == [1_I8P, 3_I8P, 5_I8P]) .and. &
                                                     all(regions(2)%count == 1_I8P), label//': (2,1), (2,3), (2,5)')
      call check(regions(3)%path == '/line' .and. regions(3)%is_all .and. size(regions(3)%start, 2) == 1, &
                 label//': all of the line')
      if (size(regions(3)%start, 2) == 1) call check(regions(3)%start(1,1) == 1_I8P .and. regions(3)%count(1,1) == 10_I8P, &
                                                     label//': one box, its shape')
   endif
   call f%read_regions('/rows', regions, error)
   call check(.not.error%failed() .and. size(regions) == 1, label//': rows of the grid '//trim(error%message))
   if (size(regions) == 1) call check(size(regions(1)%start, 2) == 3, label//': three rows, three boxes')
   call f%read_regions('/objects', regions, error)
   call check(error%code == HDF5_ERROR_KIND, label//': references to objects are not regions: '//trim(error%message))
   call f%read_references('/line', targets, error)
   call check(error%code == HDF5_ERROR_KIND, label//': reals are not references: '//trim(error%message))
   call f%close(error)
   endsubroutine read_references_old

   subroutine read_references_revised()
   !< Read the references of HDF5 1.12 on.
   type(hdf5_file)                :: f          !< The file.
   type(hdf5_error)               :: error      !< The error.
   character(:), allocatable      :: targets(:) !< Paths.
   character(:), allocatable      :: names(:)   !< Names of attributes.
   type(hdf5_region), allocatable :: regions(:) !< Regions.

   call f%open(REFERENCE//'references_revised.h5', error)
   call check(.not.error%failed(), 'references_revised.h5 opened '//trim(error%message))
   call f%read_references('/objects', targets, error, attributes=names)
   call check(.not.error%failed() .and. size(targets) == 4, 'revised: four references '//trim(error%message))
   if (size(targets) == 4) call check(targets(1) == '/group' .and. targets(2) == '/group/grid' .and. &
                                      targets(3) == '/line' .and. targets(4) == '/line', 'revised: their paths')
   if (size(names) == 4) call check(names(4) == 'unit' .and. names(1) == '', 'revised: a reference to an attribute')
   call f%read_regions('/regions', regions, error)
   call check(.not.error%failed() .and. size(regions) == 3, 'revised: three regions '//trim(error%message))
   if (size(regions) == 3) then
      if (size(regions(1)%start, 2) == 1) call check(all(regions(1)%start(:,1) == [3_I8P, 2_I8P]) .and. &
                                                     all(regions(1)%count(:,1) == [3_I8P, 2_I8P]), 'revised: a box')
      call check(size(regions(2)%start, 2) == 3, 'revised: three points')
      if (size(regions(2)%start, 2) == 3) call check(all(regions(2)%start(:,2) == [4_I8P, 3_I8P]) .and. &
                                                     all(regions(2)%start(:,3) == [6_I8P, 5_I8P]), 'revised: (4,3), (6,5)')
      call check(regions(3)%path == '/line' .and. regions(3)%is_all, 'revised: all of the line')
   endif
   call f%close(error)
   endsubroutine read_references_revised

   subroutine read_times()
   !< Read the time class: seconds, as integers of their width.
   type(hdf5_file)  :: f     !< The file.
   type(hdf5_error) :: error !< The error.
   integer(I4P)     :: t4(2) !< Seconds, 4 bytes.
   integer(I8P)     :: t8(2) !< Seconds, 8 bytes.

   call f%open(REFERENCE//'times.h5', error)
   call check(.not.error%failed(), 'times.h5 opened '//trim(error%message))
   call f%read('/time32', t4, error)
   call check(.not.error%failed() .and. all(t4 == [-1, 1700000000]), 'times of 4 bytes, as integers '//trim(error%message))
   call f%read('/time64', t8, error)
   call check(.not.error%failed() .and. all(t8 == [-1_I8P, 1700000000_I8P]), 'times of 8 bytes, as integers '// &
              trim(error%message))
   call f%close(error)
   endsubroutine read_times

   subroutine kind_names
   !< The names `kind_of` gives, part of the API (docs/reference): one object of the reference files for each.
   call kind_is('chunks_grow', '/btree2', '', 'group')
   call kind_is('chunks_grow', '/btree2/all/I1P_2', '', 'I1P')
   call kind_is('arrays', '/triples_be', '', 'I2P')
   call kind_is('arrays', '/nested', '', 'I4P')
   call kind_is('chunks_grow', '/btree2/all/I8P_2', '', 'I8P')
   call kind_is('enums', '/bits8', '', 'U1P')
   call kind_is('enums', '/bits16_be', '', 'U2P')
   call kind_is('enums', '/bits32', '', 'U4P')
   call kind_is('filters', '/expected/scaleoffset_le_u8', '', 'U8P')
   call kind_is('reals', '/half', '', 'R2P')
   call kind_is('chunks_grow', '/btree2/all/R4P_2', '', 'R4P')
   call kind_is('arrays', '/vectors', '', 'R8P')
   call kind_is('reals', '/quad', '', 'R16P')
   call kind_is('complex_class', '/complex_f4', '', 'C4P')
   call kind_is('complex_class', '/complex_f8', '', 'C8P')
   call kind_is('chunks_layout5', '/all/text', '', 'text')
   call kind_is('compounds', '/mixed_be', '', 'compound')
   call kind_is('sequences', '/bytes', '', 'sequence')
   call kind_is('references', '/objects', '', 'reference')
   call kind_is('arrays', '/opaque', '', 'opaque')
   call kind_is('shared_version1', '/kind', '', 'other')
   call kind_is('superblock0', '/links/dangling', '', '')
   call kind_is('scales', '/field', 'DIMENSION_LIST', 'sequence')
   call kind_is('scales', '/group/z', 'REFERENCE_LIST', 'compound')
   endsubroutine kind_names

   subroutine kind_is(label, path, attribute, expected)
   !< Check what `kind_of` gives for an object, or an attribute of it, of a reference file.
   character(*), intent(in) :: label, path, attribute, expected !< The file, the object, its attribute (blank: none), the name.
   type(hdf5_file)          :: f                                 !< The file.
   type(hdf5_error)         :: error                             !< The error.
   character(16)            :: found                             !< What kind_of gives.

   call f%open(REFERENCE//label//'.h5', error)
   if (len_trim(attribute) > 0) then
      found = f%kind_of(path, error, attribute=attribute)
   else
      found = f%kind_of(path, error)
   endif
   call check(.not.error%failed() .and. found == expected, 'kind_of '//label//' '//path//' '//attribute//': ['//trim(found)// &
              '], not ['//expected//'] '//trim(error%message))
   call f%close
   endsubroutine kind_is

   subroutine write_reused(first, second)
   !< One object writes a file with references, then another: the second gets nothing of the first (its references were put,
   !< at their places, into the second file before the writer was reset at create).
   character(*), intent(in)  :: first, second !< The files.
   type(hdf5_file)           :: f             !< The file, both times.
   type(hdf5_error)          :: error         !< The error.
   real(R8P), allocatable    :: y(:)          !< A dataset of the second, read back.

   call f%create(first, error)
   call f%write('/x', [1._R8P, 2._R8P, 3._R8P], error)
   call f%write_references('/refs', ['/x', '/x', '/x', '/x'], error)
   call f%close(error)
   call f%create(second, error)
   call f%write('/y', spread(7._R8P, 1, 400), error)
   call f%write('/x', [5._R8P], error)
   call f%close(error)
   call check(.not.error%failed(), 'reused: written '//trim(error%message))
   call f%open(second, error)
   call f%read_allocatable('/y', y, error)
   call check(.not.error%failed() .and. allocated(y), 'reused: read '//trim(error%message))
   if (allocated(y)) call check(size(y) == 400 .and. all(abs(y - 7._R8P) < 1.e-12_R8P), &
                                'reused: the second file has none of the references of the first in its data')
   call f%close
   endsubroutine write_reused

   subroutine write_references(filename)
   !< References written by HDFor, read back.
   character(*), intent(in)       :: filename   !< The file.
   type(hdf5_file)                :: f          !< The file.
   type(hdf5_error)               :: error      !< The error.
   character(:), allocatable      :: targets(:) !< Paths.
   type(hdf5_region)              :: r(3)       !< Regions written.
   type(hdf5_region), allocatable :: regions(:) !< Regions read.
   integer(I4P), allocatable      :: values(:,:) !< The grid.
   integer(I4P)                   :: i          !< Counter.

   call f%create(filename, error)
   call f%write('/group/grid', reshape([(i, i=0, 29)], [6, 5]), error)
   call f%write('/line', [(real(i, R8P), i=0, 9)], error)
   call f%write_references('/objects', ['/group     ', '/group/grid', '           ', '/line      '], error)
   call check(.not.error%failed(), 'references written '//trim(error%message))
   call f%write_references('/wrong', ['/nothing'], error)
   call check(error%code == HDF5_ERROR_NOT_FOUND, 'a reference to nothing: '//trim(error%message))
   r(1)%path = '/group/grid'
   r(1)%start = reshape([3_I8P, 2_I8P, 1_I8P, 5_I8P], [2, 2])
   r(1)%count = reshape([3_I8P, 2_I8P, 6_I8P, 1_I8P], [2, 2])
   r(2)%path = '/line'
   r(2)%is_all = .true.
   r(3)%path = ''
   call f%write_regions('/regions', r, error)
   call check(.not.error%failed(), 'regions written '//trim(error%message))
   call f%write('/late', 1._R8P, error) ! written after: the objects pointed to stay where they are told
   call f%close(error)
   call check(.not.error%failed(), 'closed '//trim(error%message))
   call f%open(filename, error)
   call f%read_references('/objects', targets, error)
   call check(.not.error%failed() .and. size(targets) == 4, 'references read back '//trim(error%message))
   if (size(targets) == 4) call check(targets(1) == '/group' .and. targets(2) == '/group/grid' .and. targets(3) == '' .and. &
                                      targets(4) == '/line', 'their paths, one null')
   call f%read_regions('/regions', regions, error)
   call check(.not.error%failed() .and. size(regions) == 3, 'regions read back '//trim(error%message))
   if (size(regions) == 3) then
      call check(regions(1)%path == '/group/grid' .and. size(regions(1)%start, 2) == 2, 'a region of two boxes')
      if (size(regions(1)%start, 2) == 2) call check(all(regions(1)%start == r(1)%start) .and. &
                                                     all(regions(1)%count == r(1)%count), 'its boxes')
      call check(regions(2)%path == '/line' .and. regions(2)%is_all, 'all of the line')
      call check(regions(3)%path == '', 'a null region')
   endif
   call f%read_allocatable('/group/grid', values, error)
   call check(.not.error%failed() .and. values(3, 2) == 8, 'the grid pointed to '//trim(error%message))
   call f%close(error)
   endsubroutine write_references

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

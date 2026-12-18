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
!< HDFor as h5py's booleans, read back. With HDFOR_TEST_OUTPUT the files stay in that directory.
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
call read_enums('enums')
call read_enums('enums_superblock0')
call write_logicals(output//'hdfor_written_types_logical.h5')
if (argument == '') then ! no directory asked: the files go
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

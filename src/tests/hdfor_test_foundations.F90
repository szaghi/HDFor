!< HDFor test: the byte store, the encoding of numbers, the checksums and the errors.
program hdfor_test_foundations
!< HDFor test: the byte store, the encoding of numbers, the checksums and the errors.
use hdfor_bytes
use hdfor_checksum
use hdfor_error
use hdfor_store
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
character(*), parameter :: FILENAME = 'hdfor_test_foundations.tmp' !< Scratch file.
integer(I4P)            :: checks = 0 !< Checks done.
integer(I4P)            :: failures = 0 !< Checks failed.

call test_checksums
call test_bytes
call test_swap
call test_store
call test_errors
if (failures > 0) error stop 'hdfor_test_foundations: failed'
print '(A,I0,A)', 'hdfor_test_foundations: ok (', checks, ' checks)'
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

   subroutine test_checksums()
   !< The published values of each checksum, and those of Python's zlib and h5py's filter on the same bytes.
   type(byte_writer)         :: w          !< A block.
   integer(I1P), allocatable :: bytes(:)   !< The bytes of the test, 1 MB.
   integer(I8P)              :: i          !< Counter.
   integer(I8P), parameter   :: N = 1000003_I8P !< Their number.

   call w%put_text('Four score and seven years ago')
   call check(lookup3(w%b, w%n) == 393676113_I8P, 'lookup3 of Four score and seven years ago is 17770551')
   call check(lookup3(w%b, 0_I8P) == 3735928559_I8P, 'lookup3 of nothing is deadbeef')
   w = byte_writer()
   call w%put_text('Wikipedia')
   call check(adler32(w%b, w%n) == 300286872_I8P, 'adler32 of Wikipedia is 11e60398')
   w = byte_writer()
   call w%put_text('abcdef')
   call check(fletcher32(w%b, w%n) == 1347824173_I8P, 'fletcher32 of abcdef, by pairs of bytes, higher first')
   allocate(bytes(N))
   do i = 1_I8P, N
      bytes(i) = to_i1p(mod(i * i + 7_I8P * i, 256_I8P))
   enddo
   call check(adler32(bytes, N) == 2414104135_I8P, 'adler32 of 1 MB')
   call check(fletcher32(bytes, N - 1_I8P) == 3461129514_I8P, 'fletcher32 of 1 MB')
   call check(fletcher32(bytes, N) == 3514237739_I8P, 'fletcher32 of an odd number of bytes')
   call check(lookup3(bytes, N) == 2856026474_I8P, 'lookup3 of 1 MB')
   endsubroutine test_checksums

   subroutine test_bytes()
   !< Numbers and text to bytes and back.
   type(byte_writer)         :: w        !< A block.
   type(byte_cursor)         :: c        !< Its reader.
   integer(I1P), allocatable, target :: b(:) !< The bytes.
   character(:), allocatable :: text     !< A text.
   integer(I8P)              :: value    !< A number.
   integer(I8P)              :: i        !< Counter.

   call w%put(255_I8P, 1)
   call w%put(65534_I8P, 2)
   call w%put(4294967293_I8P, 4)
   call w%put(-2_I8P, 8)
   call w%put_text('FRHP')
   call w%align(8_I8P)
   call w%put(UNDEFINED_ADDRESS, 4)
   call w%put(UNDEFINED_ADDRESS, 8)
   call w%patch(0_I8P, 7_I8P, 1)
   call check(w%n == 36_I8P, 'the size of a block')
   b = w%b(1:w%n)
   c%b => b
   c%n = w%n
   call check(c%get(1) == 7_I8P, 'an integer overwritten')
   call check(c%get(2) == 65534_I8P, 'an unsigned integer of 2 bytes')
   call check(c%get(4) == 4294967293_I8P, 'an unsigned integer of 4 bytes')
   call check(c%get(8) == -2_I8P, 'an integer of 8 bytes')
   call check(c%is_text('FRHP'), 'a text recognized')
   call c%skip(5_I8P)
   call check(c%get_address(4) == UNDEFINED_ADDRESS, 'the undefined address of 4 bytes')
   call check(c%get_address(8) == UNDEFINED_ADDRESS, 'the undefined address of 8 bytes')
   call check(c%left() == 0_I8P .and. .not.c%short, 'the whole block read')
   value = c%get(1)
   call check(value == 0_I8P .and. c%short, 'a read past the end gives zero and is remembered')
   c%at = 15_I8P
   c%short = .false.
   text = c%get_text(4_I8P)
   call check(text == 'FRHP', 'a text read')
   text = c%get_text(1000_I8P)
   call check(len(text) == 0 .and. c%short, 'a text past the end is empty')
   c%at = 0_I8P
   c%short = .false.
   call c%skip(-1_I8P)
   call check(c%short, 'a negative skip is refused')
   value = c%get(9)
   c%at = 34_I8P
   c%short = .false.
   call check(.not.c%is_text('FRHP'), 'a text longer than what is left')
   call check(c%short, 'and it is remembered')
   w = byte_writer()
   do i = 1_I8P, 1000_I8P
      call w%put_bytes([to_i1p(mod(i, 256_I8P))], 1_I8P)
   enddo
   call w%pad(10_I8P)
   call check(w%n == 1000_I8P .and. w%b(1000) == -24_I1P, 'a block that grows byte by byte')
   call check(is_host_little(), 'this machine is little-endian, as every one the tests run on')
   endsubroutine test_bytes

   subroutine test_swap()
   !< The order of the bytes.
   integer(I1P) :: i1(2) !< Integers.
   integer(I2P) :: i2(2) !< Integers.
   integer(I4P) :: i4(2) !< Integers.
   integer(I8P) :: i8(2) !< Integers.
   real(R4P)    :: r4(2) !< Reals.
   real(R8P)    :: r8(2) !< Reals.

   i1 = [1_I1P, -2_I1P]
   call swap_bytes(i1, 2_I8P)
   call check(all(i1 == [1_I1P, -2_I1P]), 'a byte has no order')
   i2 = [1_I2P, -2_I2P]
   call swap_bytes(i2, 2_I8P)
   call check(all(i2 == [256_I2P, -257_I2P]), 'the bytes of 2-byte integers reversed')
   i4 = [1_I4P, -2_I4P]
   call swap_bytes(i4, 2_I8P)
   call check(all(i4 == [16777216_I4P, -16777217_I4P]), 'the bytes of 4-byte integers reversed')
   i8 = [1_I8P, -2_I8P]
   call swap_bytes(i8, 2_I8P)
   call check(all(i8 == [72057594037927936_I8P, -72057594037927937_I8P]), 'the bytes of 8-byte integers reversed')
   r4 = [1.5_R4P, -0.1_R4P]
   call swap_bytes(r4, 2_I8P)
   call swap_bytes(r4, 2_I8P)
   call check(all(r4 == [1.5_R4P, -0.1_R4P]), 'the bytes of 4-byte reals reversed twice')
   r8 = [1.5_R8P, -0.1_R8P]
   call swap_bytes(r8, 2_I8P)
   call swap_bytes(r8, 2_I8P)
   call check(all(r8 == [1.5_R8P, -0.1_R8P]), 'the bytes of 8-byte reals reversed twice')
   endsubroutine test_swap

   subroutine test_store()
   !< Numbers of each kind to a file and back, at any position.
   type(stream_store) :: store !< The file.
   type(hdf5_error)   :: error !< The error.
   integer(I1P)       :: i1(3) !< Integers.
   integer(I2P)       :: i2(3) !< Integers.
   integer(I4P)       :: i4(3) !< Integers.
   integer(I8P)       :: i8(3) !< Integers.
   real(R4P)          :: r4(3) !< Reals.
   real(R8P)          :: r8(3) !< Reals.
   integer(I4P)       :: unit  !< Logical unit.

   call store%create(FILENAME, error)
   call store%write_R8P(100_I8P, [1._R8P, 2._R8P, 3._R8P], 3_I8P, error)
   call store%write_R4P(88_I8P, [4._R4P, 5._R4P, 6._R4P], 3_I8P, error)
   call store%write_I8P(64_I8P, [7_I8P, 8_I8P, 9_I8P], 3_I8P, error)
   call store%write_I4P(51_I8P, [10_I4P, 11_I4P, 12_I4P], 3_I8P, error)
   call store%write_I2P(45_I8P, [13_I2P, 14_I2P, 15_I2P], 3_I8P, error)
   call store%write_I1P(0_I8P, [16_I1P, 17_I1P, 18_I1P], 3_I8P, error)
   call store%flush(error)
   call check(store%bytes() == 124_I8P, 'the size of a file being written')
   call store%create(FILENAME//'.other', error)
   call store%open(FILENAME, error)
   call check(.not.error%failed(), 'a file is written without error')
   call store%open(FILENAME//'.other', error)
   call check(store%bytes() == 0_I8P, 'an empty file')
   call store%close(error)
   open(newunit=unit, file=FILENAME//'.other', status='old')
   close(unit, status='delete')
   call store%open(FILENAME, error)
   call check(store%bytes() == 124_I8P, 'the size of a file')
   call store%read_I1P(0_I8P, i1, 3_I8P, error)
   call store%read_I2P(45_I8P, i2, 3_I8P, error)
   call store%read_I4P(51_I8P, i4, 3_I8P, error)
   call store%read_I8P(64_I8P, i8, 3_I8P, error)
   call store%read_R4P(88_I8P, r4, 3_I8P, error)
   call store%read_R8P(100_I8P, r8, 3_I8P, error)
   call check(.not.error%failed(), 'a file is read without error')
   call check(all(i1 == [16_I1P, 17_I1P, 18_I1P]), 'numbers of kind I1P')
   call check(all(i2 == [13_I2P, 14_I2P, 15_I2P]), 'numbers of kind I2P')
   call check(all(i4 == [10_I4P, 11_I4P, 12_I4P]), 'numbers of kind I4P')
   call check(all(i8 == [7_I8P, 8_I8P, 9_I8P]), 'numbers of kind I8P')
   call check(all(r4 == [4._R4P, 5._R4P, 6._R4P]), 'numbers of kind R4P')
   call check(all(r8 == [1._R8P, 2._R8P, 3._R8P]), 'numbers of kind R8P')
   call store%read_I1P(3_I8P, i1, 3_I8P, error)
   call check(all(i1 == 0_I1P), 'what was never written is zero')
   call store%read_R8P(108_I8P, r8, 3_I8P, error)
   call check(error%code == HDF5_ERROR_IO .and. error%position == 108_I8P, 'a read past the end is an error')
   call check(all(r8 == [1._R8P, 2._R8P, 3._R8P]), 'and changes nothing')
   error = hdf5_error()
   call store%read_I1P(122_I8P, i1, 3_I8P, error)
   call check(error%code == HDF5_ERROR_IO, 'a read past the end, kind I1P')
   error = hdf5_error()
   call store%read_I2P(119_I8P, i2, 3_I8P, error)
   call check(error%code == HDF5_ERROR_IO, 'a read past the end, kind I2P')
   error = hdf5_error()
   call store%read_I4P(500_I8P, i4, 3_I8P, error)
   call check(error%code == HDF5_ERROR_IO, 'a read past the end, kind I4P')
   error = hdf5_error()
   call store%read_I8P(-1_I8P, i8, 3_I8P, error)
   call check(error%code == HDF5_ERROR_IO, 'a read before the start, kind I8P')
   error = hdf5_error()
   call store%read_R4P(huge(1_I8P), r4, 3_I8P, error)
   call check(error%code == HDF5_ERROR_IO, 'a read at the largest position, kind R4P')
   error = hdf5_error()
   call store%close(error)
   open(newunit=unit, file=FILENAME, status='old')
   close(unit, status='delete')
   call store%open(FILENAME, error)
   call check(error%code == HDF5_ERROR_OPEN, 'a file that does not exist is an error')
   error = hdf5_error()
   call store%create('no/such/directory/file.h5', error)
   call check(error%code == HDF5_ERROR_OPEN, 'a file in a directory that does not exist is an error')
   error = hdf5_error()
   call store%open('.', error)
   call store%read_I1P(0_I8P, i1, 3_I8P, error)
   call check(error%failed(), 'a directory is not a file')
   endsubroutine test_store

   subroutine test_errors()
   !< The first error is kept, and the caller gets it.
   type(hdf5_error) :: error  !< The error.
   type(hdf5_error) :: caller !< The caller's.

   call check(.not.error%failed(), 'no error at first')
   call error%set(HDF5_ERROR_KIND, 'the first', 12_I8P)
   call error%set(HDF5_ERROR_SHAPE, 'the second')
   call check(error%failed() .and. error%code == HDF5_ERROR_KIND .and. error%position == 12_I8P, 'the first error wins')
   call conclude(error, caller)
   call check(caller%code == HDF5_ERROR_KIND .and. trim(caller%message) == 'the first', 'the caller gets the error')
   call check(text_of(-120_I8P) == '-120', 'an integer as text')
   endsubroutine test_errors
endprogram hdfor_test_foundations

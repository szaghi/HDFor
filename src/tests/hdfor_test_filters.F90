!< HDFor test: datasets through szip, n-bit, scale-offset, LZF and zstd read as h5py reads them (szaghi/HDFor#4 4.3).
program hdfor_test_filters
!< HDFor test: datasets through szip, n-bit, scale-offset, LZF and zstd read as h5py reads them (szaghi/HDFor#4 4.3).
!<
!< src/tests/files/filters.h5 (scripts/make_files.py filters, h5py 3.16 with hdf5plugin) holds each dataset under /filtered,
!< and under /expected the values h5py reads of it, compressed by deflate only. Each pair must be read the same: integers into
!< 8 bytes (`convert=.true.`, so that every width and sign is compared), reals into 8 bytes, text as text. Then damaged chunks:
!< each byte of a chunk of each filter turned over, in turn, must give values or an error, never a crash. Then n-bit and
!< scale-offset written (6.4): integers of each width, unsigned too, reals by decimal digits, with deflate or not, a dataset
!< declared and written by boxes; read back as written (reals within half a unit of their last digit); the file, kept with
!< HDFOR_TEST_OUTPUT (hdfor_written_bits.h5, its values under /expected), read by h5py as h5py writes the same
!< (scripts/check_bits.py). Refused: n-bit of reals, values that do not fit, both filters, an attribute, a single number.
use hdfor
use hdfor_chunk, only : chunk_list, list_chunks
use hdfor_context, only : hdf5_context
use hdfor_dataset, only : data_source, dataset_source
use hdfor_group, only : resolve
use hdfor_header, only : object_header, read_header
use hdfor_store, only : stream_store
use hdfor_superblock, only : read_superblock
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
character(*), parameter   :: FILE_NAME = 'src/tests/files/filters.h5' !< The file.
character(*), parameter   :: SCRATCH = 'hdfor_test_filters.tmp'      !< A damaged copy.
type(hdf5_file)           :: f            !< The file.
type(hdf5_error)          :: error        !< The error.
character(:), allocatable :: names(:)     !< Its datasets.
integer(I4P)              :: checks = 0   !< Checks done.
integer(I4P)              :: failures = 0 !< Checks failed.
integer(I4P)              :: i            !< Counter.

call f%open(FILE_NAME, error)
call check(.not.error%failed(), 'opened '//trim(error%message))
call f%names('/filtered', names, error)
call check(.not.error%failed() .and. size(names) >= 40, 'the datasets listed '//trim(error%message))
do i = 1, size(names)
   call compare(trim(names(i)))
enddo
call f%close
call test_damage
call test_write
if (failures > 0) error stop 'hdfor_test_filters: failed'
print '(A,I0,A)', 'hdfor_test_filters: ok (', checks, ' checks)'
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

   subroutine compare(name)
   !< Read a filtered dataset and its twin, and compare them.
   character(*), intent(in)  :: name    !< Its name.
   integer(I8P), allocatable :: a(:,:), b(:,:) !< Integers.
   real(R8P), allocatable    :: x(:,:), y(:,:) !< Reals.
   character(:), allocatable :: s(:), t(:)     !< Text.
   character(:), allocatable :: kind_          !< Its kind.
   type(hdf5_error)          :: e1, e2  !< The errors.

   kind_ = f%kind_of('/expected/'//name)
   if (kind_ == 'R8P' .or. kind_ == 'R4P') then
      call f%read_allocatable('/filtered/'//name, x, e1, convert=.true.)
      call f%read_allocatable('/expected/'//name, y, e2, convert=.true.)
      call check(.not.e1%failed() .and. .not.e2%failed(), name//' read '//trim(e1%message)//trim(e2%message))
      if (allocated(x) .and. allocated(y)) call check(all(shape(x) == shape(y)) .and. all(x == y), name//' as h5py reads it')
   elseif (kind_ == 'text') then
      call f%read_allocatable('/filtered/'//name, s, e1)
      call f%read_allocatable('/expected/'//name, t, e2)
      call check(.not.e1%failed() .and. .not.e2%failed(), name//' read '//trim(e1%message)//trim(e2%message))
      if (allocated(s) .and. allocated(t)) call check(size(s) == size(t) .and. all(s == t), name//' as h5py reads it')
   else
      call f%read_allocatable('/filtered/'//name, a, e1, convert=.true.)
      call f%read_allocatable('/expected/'//name, b, e2, convert=.true.)
      call check(.not.e1%failed() .and. .not.e2%failed(), name//' read '//trim(e1%message)//trim(e2%message))
      if (allocated(a) .and. allocated(b)) call check(all(shape(a) == shape(b)) .and. all(a == b), name//' as h5py reads it')
   endif
   endsubroutine compare

   subroutine test_damage()
   !< Turn over, in turn, bytes of the first chunk of a dataset of each filter: values or an error, never a crash nor a hang.
   character(*), parameter   :: TARGETS(6) = [character(24) :: 'szip_le_i4', 'szip_le_i4_ec', 'nbit_le_i2_12_0', &
                                              'scaleoffset_le_i4', 'lzf', 'zstd_3'] !< The datasets damaged.
   integer(I1P), allocatable :: whole(:)  !< The file.
   integer(I1P), allocatable :: copy(:)   !< The file damaged.
   integer(I8P), allocatable :: a(:,:)    !< Integers read.
   real(R8P), allocatable    :: x(:,:)    !< Reals read.
   type(hdf5_file)           :: g         !< The copy.
   type(hdf5_error)          :: e         !< The error.
   integer(I8P)              :: address   !< Address of the first chunk.
   integer(I8P)              :: bytes     !< Its bytes.
   integer(I8P)              :: k, step   !< Counters.
   integer(I4P)              :: unit, t, refused, read_ !< Counters.

   open(newunit=unit, file=FILE_NAME, access='stream', form='unformatted', status='old', action='read')
   allocate(whole(file_size(FILE_NAME)))
   read(unit) whole
   close(unit)
   do t = 1, size(TARGETS)
      call chunk_of('/filtered/'//trim(TARGETS(t)), address, bytes)
      call check(address > 0_I8P .and. bytes > 0_I8P, trim(TARGETS(t))//': its first chunk found')
      if (address <= 0_I8P) cycle
      refused = 0
      read_ = 0
      step = max(1_I8P, bytes / 60_I8P)
      do k = 0_I8P, bytes - 1_I8P, step
         copy = whole
         copy(address+k+1_I8P) = not(copy(address+k+1_I8P))
         open(newunit=unit, file=SCRATCH, access='stream', form='unformatted', status='replace', action='write')
         write(unit) copy
         close(unit)
         call g%open(SCRATCH, e)
         if (index(TARGETS(t), 'lzf') > 0 .or. index(TARGETS(t), 'zstd') > 0) then
            call g%read_allocatable('/filtered/'//trim(TARGETS(t)), x, e, convert=.true.)
         else
            call g%read_allocatable('/filtered/'//trim(TARGETS(t)), a, e, convert=.true.)
         endif
         if (e%failed()) then
            refused = refused + 1
         else
            read_ = read_ + 1
         endif
         call g%close
      enddo
      call check(refused + read_ > 0, trim(TARGETS(t))//': damaged chunks read or refused, no crash')
   enddo
   open(newunit=unit, file=SCRATCH, status='old')
   close(unit, status='delete')
   endsubroutine test_damage

   subroutine test_write()
   !< n-bit and scale-offset written, read back.
   character(512)            :: argument  !< HDFOR_TEST_OUTPUT.
   character(:), allocatable :: out       !< The file written.
   type(hdf5_file)           :: w         !< It.
   type(hdf5_dataset)        :: d         !< A dataset declared.
   type(hdf5_info)           :: about     !< What is known of a dataset.
   integer(I1P)              :: k1(97)
   integer(I2P)              :: k2(300)
   integer(I4P)              :: k4(50, 40), u4(64)
   integer(I8P)              :: k8(500)
   real(R4P)                 :: y(20, 30)
   real(R8P)                 :: x(1000), z(6, 7)
   integer(I8P), allocatable :: back8(:)
   integer(I1P), allocatable :: back1(:)
   integer(I2P), allocatable :: back2(:)
   integer(I4P), allocatable :: back4(:,:), backu(:)
   real(R4P), allocatable    :: backy(:,:)
   real(R8P), allocatable    :: backx(:), backz(:,:)
   integer                   :: n, unit

   call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
   out = 'hdfor_written_bits.h5'
   if (argument /= '') out = trim(argument)//'/hdfor_written_bits.h5'
   k1 = [(int(mod(n * 5, 31) - 16, I1P), n=1, 97)]
   k2 = [(int(mod(n * 37, 2047) - 1023, I2P), n=1, 300)]
   k4 = reshape([(mod(n * 7919, 100000), n=1, 2000)], [50, 40])
   u4 = [(int(n * 1000003, I4P), n=1, 64)] ! unsigned: their bits as they are, below 2**31 here
   k8 = [(int(n, I8P) * 1000000_I8P, n=1, 500)]
   y = reshape([(cos(0.1_R4P * n), n=1, 600)], [20, 30])
   x = [(sin(0.01_R8P * n) * 1000._R8P, n=1, 1000)]
   z = reshape([(real(n, R8P) / 7._R8P, n=1, 42)], [6, 7])
   call w%create(out, error)
   call w%write('/nbit_i1_5', k1, error, nbit=5_I4P)
   call w%write('/nbit_i2_12', k2, error, nbit=12_I4P)
   call w%write('/nbit_u4_31', u4, error, nbit=31_I4P, unsigned=.true.)
   call w%write('/nbit_i8_40_deflate', k8, error, nbit=40_I4P, compression=4_I4P)
   call w%write('/scaleoffset_i4', k4, error, scale_offset=0_I4P)
   call w%write('/scaleoffset_i8_bits', k8, error, scale_offset=30_I4P)
   call w%write('/scaleoffset_r8_3', x, error, scale_offset=3_I4P)
   call w%write('/scaleoffset_r4_2_deflate', y, error, scale_offset=2_I4P, compression=6_I4P)
   call check(.not.error%failed(), 'n-bit and scale-offset written '//trim(error%message))
   call w%declare('/scaleoffset_r8_declared', 0._R8P, [6_I8P, 7_I8P], error, scale_offset=4_I4P)
   d = w%dataset('/scaleoffset_r8_declared', error)
   call w%write(d, z(:, 1:3), error, start=[1_I8P, 1_I8P])
   call w%write(d, z(:, 4:7), error, start=[1_I8P, 4_I8P])
   call check(.not.error%failed(), 'scale-offset declared, written by boxes '//trim(error%message))
   call w%write('/expected/k1', k1, error)
   call w%write('/expected/k2', k2, error)
   call w%write('/expected/u4', u4, error, unsigned=.true.)
   call w%write('/expected/k4', k4, error)
   call w%write('/expected/k8', k8, error)
   call w%write('/expected/x', x, error)
   call w%write('/expected/y', y, error)
   call w%write('/expected/z', z, error)
   call w%write('/refused', [1._R8P, 2._R8P], error, nbit=10_I4P)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'n-bit of reals refused: '//trim(error%message))
   call w%write('/refused', [5000_I2P], error, nbit=12_I4P)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'values that do not fit refused: '//trim(error%message))
   call w%write('/refused', [1_I4P, 2_I4P], error, nbit=10_I4P, scale_offset=0_I4P)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'both filters refused: '//trim(error%message))
   call w%write('/nbit_i1_5', [1_I4P, 2_I4P], error, attribute='a', nbit=10_I4P)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'an attribute refused: '//trim(error%message))
   call w%declare('/refused', 0_I4P, [integer(I8P) ::], error, nbit=10_I4P)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'a single number refused: '//trim(error%message))
   call w%close(error)
   call check(.not.error%failed(), 'closed '//trim(error%message))
   call w%open(out, error)
   call w%read_allocatable('/nbit_i1_5', back1, error)
   call check(.not.error%failed() .and. all(back1 == k1), 'n-bit of 1 byte read back '//trim(error%message))
   call w%read_allocatable('/nbit_i2_12', back2, error)
   call check(.not.error%failed() .and. all(back2 == k2), 'n-bit of 2 bytes read back '//trim(error%message))
   call w%read_allocatable('/nbit_u4_31', back8, error)
   call check(.not.error%failed() .and. all(back8 == int(u4, I8P)), 'n-bit unsigned read back (into I8P) '//trim(error%message))
   call w%read_allocatable('/nbit_i8_40_deflate', back8, error)
   call check(.not.error%failed() .and. all(back8 == k8), 'n-bit and deflate read back '//trim(error%message))
   call w%read_allocatable('/scaleoffset_i4', back4, error)
   call check(.not.error%failed() .and. all(back4 == k4), 'scale-offset of integers read back '//trim(error%message))
   call w%read_allocatable('/scaleoffset_i8_bits', back8, error)
   call check(.not.error%failed() .and. all(back8 == k8), 'scale-offset of 30 bits read back '//trim(error%message))
   call w%read_allocatable('/scaleoffset_r8_3', backx, error)
   call check(.not.error%failed() .and. maxval(abs(backx - x)) <= 0.5e-3_R8P + 1.e-9_R8P, &
              'scale-offset of reals, 3 digits '//trim(error%message))
   call w%read_allocatable('/scaleoffset_r4_2_deflate', backy, error)
   call check(.not.error%failed() .and. maxval(abs(backy - y)) <= 0.5e-2_R4P + 1.e-5_R4P, &
              'scale-offset of reals of 4 bytes, 2 digits, and deflate '//trim(error%message))
   call w%read_allocatable('/scaleoffset_r8_declared', backz, error)
   call check(.not.error%failed() .and. maxval(abs(backz - z)) <= 0.5e-4_R8P + 1.e-9_R8P, &
              'scale-offset declared and written by boxes, read back '//trim(error%message))
   call w%info('/scaleoffset_r4_2_deflate', about, error)
   call check(size(about%filters) == 3, 'its filters: scale-offset, deflate, Fletcher-32')
   if (size(about%filters) == 3) call check(about%filters(1) == 'scaleoffset' .and. about%filters(2) == 'deflate', &
                                            'in that order')
   call w%info('/nbit_i2_12', about, error)
   call check(about%storage < 600_I8P, 'n-bit stores fewer bytes')
   call w%close
   if (argument == '') then
      open(newunit=unit, file=out, status='old')
      close(unit, status='delete')
   endif
   endsubroutine test_write

   subroutine chunk_of(path, address, bytes)
   !< Return the address and bytes of the first chunk of a dataset, as its index lists them (the modules of the library).
   character(*), intent(in)    :: path    !< The dataset.
   integer(I8P), intent(out)   :: address !< Address of its first chunk.
   integer(I8P), intent(out)   :: bytes   !< Its bytes.
   type(hdf5_context)          :: context !< The file.
   type(object_header), target :: header  !< Header of the dataset.
   type(data_source)           :: source  !< Its data.
   type(chunk_list)            :: list    !< Its chunks.
   type(hdf5_error)            :: e       !< The error.
   integer(I8P)                :: at      !< Address of its header.

   address = -1_I8P
   bytes = 0_I8P
   allocate(stream_store :: context%store)
   call context%store%open(FILE_NAME, e)
   if (.not.e%failed()) call read_superblock(context, e)
   if (.not.e%failed()) call resolve(context, path, at, e)
   if (.not.e%failed()) call read_header(context, at, header, e)
   if (.not.e%failed()) call dataset_source(context, header, source, e)
   if (.not.e%failed()) call list_chunks(context, source%chunks, source%shape%dims(1:source%shape%rank), source%element%n, &
                                         list, e)
   if (.not.e%failed() .and. list%n > 0_I8P) then
      address = list%address(1)
      bytes = list%bytes(1)
   endif
   call context%store%close(e)
   endsubroutine chunk_of

   function file_size(name) result(n)
   !< Return the bytes of a file.
   character(*), intent(in) :: name !< Its name.
   integer(I8P)             :: n    !< Its bytes.

   inquire(file=name, size=n)
   endfunction file_size
endprogram hdfor_test_filters

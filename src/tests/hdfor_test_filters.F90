!< HDFor test: datasets through szip, n-bit, scale-offset, LZF and zstd read as h5py reads them (szaghi/HDFor#4 4.3).
program hdfor_test_filters
!< HDFor test: datasets through szip, n-bit, scale-offset, LZF and zstd read as h5py reads them (szaghi/HDFor#4 4.3).
!<
!< src/tests/files/filters.h5 (scripts/make_files.py filters, h5py 3.16 with hdf5plugin) holds each dataset under /filtered,
!< and under /expected the values h5py reads of it, compressed by deflate only. Each pair must be read the same: integers into
!< 8 bytes (`convert=.true.`, so that every width and sign is compared), reals into 8 bytes, text as text. Then damaged chunks:
!< each byte of a chunk of each filter turned over, in turn, must give values or an error, never a crash.
use hdfor
use hdfor_chunk, only : chunk_list, list_chunks
use hdfor_context, only : hdf5_context
use hdfor_dataset, only : data_source, dataset_source
use hdfor_group, only : resolve
use hdfor_header, only : object_header, read_header
use hdfor_store, only : stream_store
use hdfor_superblock, only : read_superblock
use penf, only : I1P, I4P, I8P, R8P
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

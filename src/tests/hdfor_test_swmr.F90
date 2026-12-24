!< HDFor test: a file read while it is written (szaghi/HDFor#4 6.2).
program hdfor_test_swmr
!< HDFor test: a file read while it is written (szaghi/HDFor#4 6.2).
!<
!< A writer (`create(..., swmr=.true.)`) grows a series and flushes; a reader of the same file, another `hdf5_file`, `refresh`es
!< and reads it after each flush: it reads every row written so far, never a state it cannot read. The series keeps its
!< address from its first flush on (a reader of the HDF5 library holds it); the superblock is of version 3, and once the file
!< is closed no longer flagged as written (scripts/check_swmr.sh: the flags while it is, as h5py's SWMR readers need them).
!< Where the compiler does not open a file a second time in the same program (nvfortran), the reader is this program run
!< again, as a process of its own (`hdfor_test_swmr read STEP`), after each flush. scripts/check_swmr.sh runs the writer and
!< three readers (HDFor, h5py with HDF5 1.14 and 2.0) as processes of their own.
use hdfor
use penf, only : I1P, I4P, I8P
implicit none
character(*), parameter   :: FILENAME = 'hdfor_test_swmr.h5' !< The file.
type(hdf5_file)           :: writer, reader !< The file, written and read.
type(hdf5_error)          :: error          !< The error.
type(hdf5_dataset)        :: d              !< The series.
type(hdf5_info)           :: about          !< What is known of it.
integer(I4P), allocatable :: x(:,:)         !< The series read.
integer(I8P)              :: address        !< Its address after its first flush.
integer(I1P)              :: superblock(12) !< The first bytes of the file.
integer(I4P)              :: checks = 0     !< Checks done.
integer(I4P)              :: failures = 0   !< Checks failed.
integer(I4P)              :: step, j, k, unit !< Counters, unit.
logical                   :: is_right       !< The rows read are those written.
logical                   :: is_apart       !< The reader is another process.
character(512)            :: argument       !< An argument of the command.
character(:), allocatable :: self_          !< The command of this program.
integer                   :: status         !< Exit status of the reader apart.

call get_command_argument(1, argument)
if (trim(argument) == 'read') then
   call read_apart()
else
   call write_and_read()
endif
contains
   subroutine write_and_read()
   !< The writer, and the reader in this program or apart.

   call get_command_argument(0, argument)
   self_ = trim(argument)

   call writer%create(FILENAME, error, swmr=.true.)
   call writer%declare('/series', 0_I4P, [10_I8P, 0_I8P], error, max_dims=[10_I8P, HDF5_UNLIMITED])
   call writer%flush(error)
   call check(.not.error%failed(), 'created, declared, flushed '//trim(error%message))
   call reader%open(FILENAME, error) ! the bytes of the file are not read by a unit of its own: HDFor has it open (nvfortran
   is_apart = error%failed()        ! refuses a file on two units; nor does it open it a second time: the reader goes apart)
   if (is_apart) then
      print '(A)', 'hdfor_test_swmr: the file not opened twice in one program: the reader is another process'
      call execute_command_line(self_//' read 0', exitstat=status)
      call check(status == 0, 'read while it is written, by another process')
      call read_address()
   else
      call reader%info('/', about, error)
      call check(about%superblock == 3_I8P, 'superblock 3 while it is written')
      call reader%info('/series', about, error)
      address = about%address
   endif
   d = writer%dataset('/series', error)
   is_right = .true.
   do step = 1_I4P, 50_I4P
      call writer%append(d, [(step * 1000_I4P + j, j=1_I4P, 10_I4P)], error)
      call writer%flush(error)
      if (error%failed()) exit
      if (is_apart) then
         call execute_command_line(self_//' read '//text(int(step, I8P))//' '//text(address), exitstat=status)
         if (status /= 0) is_right = .false.
         cycle
      endif
      call reader%refresh(error)
      if (.not.error%failed()) call reader%read_allocatable('/series', x, error)
      if (error%failed() .or. .not.allocated(x)) then
         is_right = .false.
         exit
      endif
      if (size(x, 2) /= step) is_right = .false.
      do k = 1_I4P, size(x, 2)
         if (any(x(:,k) /= [(k * 1000_I4P + j, j=1_I4P, 10_I4P)])) is_right = .false.
      enddo
      call reader%info('/series', about, error)
      if (about%address /= address) is_right = .false.
   enddo
   call check(is_right, 'each flush read by the reader: every row, the series at its address '//trim(error%message))
   call writer%close(error)
   call check(.not.error%failed(), 'closed '//trim(error%message))
   if (is_apart) then
      call reader%open(FILENAME, error)
   else
      call reader%refresh(error)
   endif
   call reader%read_allocatable('/series', x, error)
   call check(.not.error%failed() .and. size(x, 2) == 50, 'read once it is closed '//trim(error%message))
   call reader%close
   call read_superblock()
   call check(superblock(9) == 3_I1P .and. superblock(12) == 0_I1P, 'closed: no longer flagged as written')
   open(newunit=unit, file=FILENAME, status='old')
   close(unit, status='delete')
   if (failures > 0) error stop 'hdfor_test_swmr: failed'
   print '(A,I0,A)', 'hdfor_test_swmr: ok (', checks, ' checks)'
   endsubroutine write_and_read

   subroutine read_apart()
   !< The reader as a process of its own (`read STEP ADDRESS`): the file open while it is written, its superblock of version 3,
   !< the series of STEP rows, each as written, at ADDRESS; at step 0 the address goes to hdfor_test_swmr.address. Exit status 1
   !< if it is not so.
   integer(I4P) :: rows   !< Rows expected.
   integer(I8P) :: at     !< Address expected.
   integer      :: u      !< Unit.
   logical      :: is_ok  !< As expected.

   call get_command_argument(2, argument)
   read(argument, *) rows
   call reader%open(FILENAME, error)
   if (error%failed()) error stop 'hdfor_test_swmr read: '//trim(error%message)
   call reader%info('/', about, error)
   if (about%superblock /= 3_I8P) error stop 'hdfor_test_swmr read: not of superblock 3'
   call reader%info('/series', about, error)
   if (rows == 0_I4P) then
      open(newunit=u, file=FILENAME//'.address', status='replace', action='write')
      write(u, *) about%address
      close(u)
      call reader%close
      return
   endif
   call get_command_argument(3, argument)
   read(argument, *) at
   call reader%read_allocatable('/series', x, error)
   is_ok = .not.error%failed() .and. allocated(x) .and. about%address == at
   if (is_ok) is_ok = size(x, 2) == rows
   if (is_ok) then
      do k = 1_I4P, size(x, 2)
         if (any(x(:,k) /= [(k * 1000_I4P + j, j=1_I4P, 10_I4P)])) is_ok = .false.
      enddo
   endif
   call reader%close
   if (.not.is_ok) error stop 'hdfor_test_swmr read: the rows, or the address, not as written '//trim(error%message)
   endsubroutine read_apart

   subroutine read_address()
   !< Read the address of the series that the reader apart found at step 0.
   integer :: u !< Unit.

   open(newunit=u, file=FILENAME//'.address', status='old', action='read')
   read(u, *) address
   close(u, status='delete')
   endsubroutine read_address

   pure function text(n) result(t)
   !< Return an integer as text.
   integer(I8P), intent(in)  :: n      !< The integer.
   character(:), allocatable :: t      !< Its text.
   character(32)             :: buffer !< Its digits.

   write(buffer, '(I0)') n
   t = trim(buffer)
   endfunction text

   subroutine read_superblock()
   !< Read the first bytes of the file: the signature, the version of the superblock, its flags.
   integer :: u !< Unit.

   open(newunit=u, file=FILENAME, access='stream', form='unformatted', status='old', action='read')
   read(u) superblock
   close(u)
   endsubroutine read_superblock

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
endprogram hdfor_test_swmr

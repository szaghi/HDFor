!< HDFor test: files opened, groups listed and names found, in each version of the format.
program hdfor_test_groups
!< HDFor test: files opened, groups listed and names found, in each version of the format.
!<
!< The files are those of scripts/make_files.py, read from the root of the repository.
use hdfor
use penf, only : I1P, I4P, I8P
implicit none
character(*), parameter :: FILES = 'src/tests/files/'               !< Where the files are.
character(*), parameter :: SCRATCH = 'hdfor_test_groups.tmp'        !< Scratch file.
character(11), parameter :: NAMES(3) = ['superblock0', 'superblock2', 'superblock3'] !< The files.
integer(I4P)            :: checks = 0   !< Checks done.
integer(I4P)            :: failures = 0 !< Checks failed.
integer(I4P)            :: i            !< Counter.

do i = 1, size(NAMES)
   call test_file(FILES//NAMES(i)//'.h5')
enddo
call test_user_block
call test_damage
do i = 1, size(NAMES)
   call test_random_damage(FILES//NAMES(i)//'.h5')
enddo
call test_refusals
call test_unknown_messages
call test_damaged_messages
if (failures > 0) error stop 'hdfor_test_groups: failed'
print '(A,I0,A)', 'hdfor_test_groups: ok (', checks, ' checks)'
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
   !< List and search a reference file.
   character(*), intent(in)  :: filename   !< Its name.
   type(hdf5_file)           :: f          !< The file.
   type(hdf5_error)          :: error      !< The error.
   character(:), allocatable :: list(:)    !< Names.
   character(16)             :: what       !< What an object is.
   character(5)              :: name       !< A name.
   character(8)              :: path       !< A path.
   integer(I4P), parameter   :: SIZES(4) = [1, 8, 9, 1000] !< Links of the groups.
   integer(I4P)              :: j, k       !< Counters.
   logical                   :: is_right   !< All the names are right.

   call f%open(filename, error)
   call check(.not.error%failed(), filename//' opened: '//trim(error%message))
   call f%names('/', list, error)
   call check(.not.error%failed(), filename//' root listed: '//trim(error%message))
   call check(size(list) == 9, filename//' objects of the root')
   if (size(list) == 9) then
      call check(list(1) == 'attributes' .and. list(5) == 'links' .and. list(9) == 'text', filename//' names of the root')
   endif
   do j = 1, size(SIZES)
      write(path, '(A,I0)') 'n', SIZES(j)
      call f%names('/groups/'//trim(path), list, error)
      call check(.not.error%failed(), filename//' '//trim(path)//' listed: '//trim(error%message))
      is_right = size(list) == SIZES(j)
      do k = 1, size(list)
         write(name, '(A,I4.4)') 'l', k - 1
         is_right = is_right .and. list(k) == name
         is_right = is_right .and. f%has('/groups/'//trim(path)//'/'//name)
      enddo
      call check(is_right, filename//' names of '//trim(path))
      call check(.not.f%has('/groups/'//trim(path)//'/absent'), filename//' a name that comes before all')
      call check(.not.f%has('/groups/'//trim(path)//'/l0000a'), filename//' a name that is not there')
      call check(.not.f%has('/groups/'//trim(path)//'/z'), filename//' a name that comes after all')
   enddo
   what = f%kind_of('/')
   call check(what == 'group', filename//' the root is a group')
   what = f%kind_of('nest/a/b/c/deep')
   call check(what == 'R8P', filename//' a nested dataset')
   what = f%kind_of('//nest///a/./b/')
   call check(what == 'group', filename//' a path with slashes to spare')
   what = f%kind_of('/links/absolute')
   call check(what == 'R8P', filename//' an absolute soft link')
   what = f%kind_of('/links/relative')
   call check(what == 'R8P', filename//' a soft link to a soft link')
   what = f%kind_of('/links/group/b/c/deep')
   call check(what == 'R8P', filename//' a path through a soft link')
   what = f%kind_of('/links/dangling')
   call check(what == '', filename//' a soft link to nothing')
   call f%names('/nest/empty', list, error)
   call check(size(list) == 0 .and. .not.error%failed(), filename//' an empty group')
   call f%names('/links/loop', list, error)
   call check(error%code == HDF5_ERROR_NOT_FOUND, filename//' a soft link to itself')
   call f%names('/nest/a/b/c/deep', list, error)
   call check(error%code == HDF5_ERROR_NOT_FOUND, filename//' a dataset is not a group')
   call check(.not.f%has('/nest/a/b/c/deep/more'), filename//' nothing below a dataset')
   call f%close(error)
   call check(.not.error%failed(), filename//' closed')
   endsubroutine test_file

   subroutine read_bytes(filename, bytes)
   !< Read a whole file.
   character(*),              intent(in)  :: filename !< Its name.
   integer(I1P), allocatable, intent(out) :: bytes(:) !< Its bytes.
   integer(I4P)                           :: unit     !< Logical unit.
   integer(I8P)                           :: n        !< Size of the file.

   open(newunit=unit, file=filename, access='stream', form='unformatted', status='old', action='read')
   inquire(unit=unit, size=n)
   allocate(bytes(n))
   read(unit) bytes
   close(unit)
   endsubroutine read_bytes

   subroutine write_bytes(zeros, bytes)
   !< Write the scratch file: zeros, then bytes.
   integer(I4P), intent(in) :: zeros    !< How many zeros.
   integer(I1P), intent(in) :: bytes(:) !< The bytes.
   integer(I4P)             :: unit     !< Logical unit.
   integer(I4P)             :: j        !< Counter.

   open(newunit=unit, file=SCRATCH, access='stream', form='unformatted', status='replace', action='write')
   write(unit) (0_I1P, j=1, zeros)
   write(unit) bytes
   close(unit)
   endsubroutine write_bytes

   subroutine delete_scratch()
   !< Delete the scratch file.
   integer(I4P) :: unit !< Logical unit.

   open(newunit=unit, file=SCRATCH, status='old')
   close(unit, status='delete')
   endsubroutine delete_scratch

   subroutine test_user_block()
   !< A file behind a user block: the addresses count from the superblock.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   integer(I1P), allocatable :: bytes(:) !< Bytes of a file.

   call read_bytes(FILES//'superblock2.h5', bytes)
   call write_bytes(1024, bytes)
   call f%open(SCRATCH, error)
   call check(.not.error%failed(), 'a file behind a user block opened')
   call check(f%has('/groups/n1000/l0500'), 'and searched')
   call f%close
   call delete_scratch
   endsubroutine test_user_block

   subroutine test_damage()
   !< One byte changed in each structure with a checksum: the error tells which.
   call damage('superblock', 'superblock', 20_I8P, HDF5_ERROR_CHECKSUM)
   call damage('OHDR', 'object header', 9_I8P, HDF5_ERROR_CHECKSUM)
   call damage('FRHP', 'fractal heap', 20_I8P, HDF5_ERROR_CHECKSUM)
   call damage('FHDB', 'block of a fractal heap', 40_I8P, HDF5_ERROR_CHECKSUM)
   call damage('FHIB', 'block of a fractal heap', 25_I8P, HDF5_ERROR_CHECKSUM)
   call damage('BTHD', 'B-tree', 12_I8P, HDF5_ERROR_CHECKSUM)
   call damage('BTLF', 'node of a B-tree', 12_I8P, HDF5_ERROR_CHECKSUM)
   call delete_scratch
   endsubroutine test_damage

   subroutine damage(signature, what, at, code)
   !< Change a byte of every structure with a signature, and read the file.
   character(*), intent(in)  :: signature !< The signature, or `superblock`.
   character(*), intent(in)  :: what      !< Name of the structure in the message.
   integer(I8P), intent(in)  :: at        !< Bytes before the one to change.
   integer(I4P), intent(in)  :: code      !< The error expected.
   type(hdf5_file)           :: f         !< The file.
   type(hdf5_error)          :: error     !< The error.
   integer(I1P), allocatable :: bytes(:)  !< Bytes of a file.
   character(:), allocatable :: list(:)   !< Names.
   integer(I1P)              :: s(4)      !< Bytes of the signature.
   integer(I8P)              :: j         !< Counter.
   logical                   :: is_found  !< The structure is in the file.

   call read_bytes(FILES//'superblock2.h5', bytes)
   if (signature == 'superblock') then
      bytes(at+1) = ieor(bytes(at+1), 1_I1P)
      is_found = .true.
   else
      is_found = .false.
      s = [(int(iachar(signature(j:j)), I1P), j=1, 4)]
      do j = 1, size(bytes, kind=I8P) - at
         if (all(bytes(j:j+3) == s)) then
            bytes(j+at) = ieor(bytes(j+at), 1_I1P)
            is_found = .true.
         endif
      enddo
   endif
   call check(is_found, signature//' is in the file')
   call write_bytes(0, bytes)
   call f%open(SCRATCH, error)
   if (.not.error%failed()) call f%names('/groups/n1000', list, error)
   call check(error%code == code .and. index(error%message, what) > 0, 'a byte changed in '//signature//': '// &
              trim(error%message))
   call f%close
   endsubroutine damage

   subroutine test_random_damage(filename)
   !< Bytes changed anywhere, where there is no checksum too: the reader gives an error or goes on, and never crashes.
   character(*), intent(in)  :: filename  !< A reference file.
   type(hdf5_file)           :: f         !< The file.
   type(hdf5_error)          :: error     !< The error.
   integer(I1P), allocatable :: whole(:)  !< Bytes of the file.
   integer(I1P), allocatable :: bytes(:)  !< The same, some changed.
   integer(I8P)              :: seed      !< State of the sequence of bytes to change.
   integer(I8P)              :: at        !< Byte to change.
   integer(I4P)              :: refused   !< Files refused.
   integer(I4P)              :: j, k      !< Counters.
   integer(I4P), parameter   :: CASES = 400 !< Files tried.

   call read_bytes(filename, whole)
   seed = 20261215_I8P
   refused = 0
   do j = 1, CASES
      bytes = whole
      do k = 1, 1 + mod(j, 4)
         seed = mod(seed * 48271_I8P, 2147483647_I8P)
         at = mod(seed, size(whole, kind=I8P))
         if (mod(j, 3) == 0) at = mod(seed, 2048_I8P) ! more often near the root
         seed = mod(seed * 48271_I8P, 2147483647_I8P)
         bytes(at+1) = int(mod(seed, 256_I8P) - 128_I8P, I1P)
      enddo
      if (mod(j, 10) == 0) bytes = bytes(1:at+1) ! a file cut
      call write_bytes(0, bytes)
      call f%open(SCRATCH, error)
      if (.not.error%failed()) call visit(f, '', 0, error)
      if (error%failed()) refused = refused + 1
      call f%close
   enddo
   call check(refused > 0 .and. refused < CASES, filename//' damaged at random')
   call delete_scratch
   endsubroutine test_random_damage

   recursive subroutine visit(f, path, depth, error)
   !< List a group and what is below it.
   type(hdf5_file),  intent(inout) :: f       !< The file.
   character(*),     intent(in)    :: path    !< Path of the group.
   integer(I4P),     intent(in)    :: depth   !< Groups above it.
   type(hdf5_error), intent(inout) :: error   !< The last error.
   character(:), allocatable       :: list(:) !< Names.
   character(16)                   :: what    !< What an object is.
   type(hdf5_error)                :: one     !< An error.
   integer(I4P)                    :: j       !< Counter.

   call f%names(path//'/', list, one)
   if (one%failed()) error = one
   do j = 1, min(size(list), 40)
      what = f%kind_of(path//'/'//trim(list(j)), one)
      if (one%failed()) error = one
      if (what == 'group' .and. depth < 6) call visit(f, path//'/'//trim(list(j)), depth + 1, error)
   enddo
   endsubroutine visit

   subroutine test_refusals()
   !< What is not an HDF5 file, and a file that is not open.
   type(hdf5_file)           :: f       !< The file.
   type(hdf5_error)          :: error   !< The error.
   character(:), allocatable :: list(:) !< Names.

   call f%names('/', list, error)
   call check(error%code == HDF5_ERROR_STATE .and. size(list) == 0, 'a file that is not open')
   call f%open('fobos', error)
   call check(error%code == HDF5_ERROR_SIGNATURE, 'a file that is not HDF5')
   call f%open('no_such_file.h5', error)
   call check(error%code == HDF5_ERROR_OPEN, 'a file that does not exist')
   call f%open(FILES//'bad/changed_byte.h5', error)
   if (.not.error%failed()) call f%names('/', list, error)
   call check(error%code == HDF5_ERROR_CHECKSUM, 'the reference file with a changed byte')
   call f%open(FILES//'bad/wrong_heap_id.h5', error)
   if (.not.error%failed()) call f%names('/', list, error)
   call check(error%code == HDF5_ERROR_FORMAT, 'the reference file with a wrong heap identifier')
   call f%close(error)
   call f%close(error)
   call check(.not.error%failed(), 'a file closed twice')
   endsubroutine test_refusals

   subroutine test_unknown_messages()
   !< A message of a type no reader understands (bad/unknown_message.h5): skipped unless its flags say otherwise: bit 7, no
   !< reader opens the object; bit 3, no reader that changes the file opens it. As the HDF5 library does.
   character(*), parameter   :: COPY = 'hdfor_test_groups_unknown.tmp' !< A copy, opened to be changed.
   type(hdf5_file)           :: f       !< The file.
   type(hdf5_error)          :: error   !< The error.
   integer(I4P), allocatable :: x(:)    !< Values.
   integer(I1P), allocatable :: bytes(:) !< The file.
   integer(I4P)              :: unit    !< Logical unit.
   integer(I8P)              :: n       !< Its bytes.

   call f%open(FILES//'bad/unknown_message.h5', error)
   call check(.not.error%failed(), 'unknown messages: the file opens')
   call f%read_allocatable('/ignored', x, error)
   call check(.not.error%failed() .and. all(x == [0, 1, 2, 3, 4, 5]), 'unknown messages: one without flags is skipped')
   call f%read_allocatable('/for_change', x, error)
   call check(.not.error%failed() .and. all(x == [0, 1, 2, 3, 4, 5]), 'unknown messages: bit 3, the file opened to read')
   call f%read_allocatable('/always', x, error)
   call check(error%code == HDF5_ERROR_UNSUPPORTED, 'unknown messages: bit 7 refuses the object')
   call check(index(error%message, 'message of type 9') > 0, 'unknown messages: the refusal names the type, '// &
              trim(error%message))
   call f%close(error)

   open(newunit=unit, file=FILES//'bad/unknown_message.h5', access='stream', form='unformatted', action='read')
   inquire(unit=unit, size=n)
   allocate(bytes(n))
   read(unit) bytes
   close(unit)
   open(newunit=unit, file=COPY, access='stream', form='unformatted', action='write', status='replace')
   write(unit) bytes
   close(unit)
   call f%open(COPY, error, action='readwrite')
   call check(.not.error%failed(), 'unknown messages: the copy opens to be changed')
   call f%read_allocatable('/ignored', x, error)
   call check(.not.error%failed() .and. all(x == [0, 1, 2, 3, 4, 5]), 'unknown messages: changing, one without flags')
   call f%read_allocatable('/for_change', x, error)
   call check(error%code == HDF5_ERROR_UNSUPPORTED, 'unknown messages: bit 3 refuses the object of a file being changed')
   call f%close(error)
   open(newunit=unit, file=COPY, status='old')
   close(unit, status='delete')
   endsubroutine test_unknown_messages

   subroutine test_damaged_messages()
   !< Messages damaged as in the HDF5 library's own test files (bad/damaged_messages.h5): a fill value longer than its message,
   !< new and old, and a layout of version 2 of dimensionality 0 are refused, as the library refuses them, even where the
   !< data are all written; a sound layout of version 2 reads.
   type(hdf5_file)           :: f     !< The file.
   type(hdf5_error)          :: error !< The error.
   integer(I4P), allocatable :: x(:)  !< Values.

   call f%open(FILES//'bad/damaged_messages.h5', error)
   call check(.not.error%failed(), 'damaged messages: the file opens')
   call f%read_allocatable('/layout_v2', x, error)
   call check(.not.error%failed() .and. all(x == [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]), 'damaged messages: a layout of version 2')
   call f%read_allocatable('/fill_cut', x, error)
   call check(error%code == HDF5_ERROR_FORMAT, 'damaged messages: a fill value longer than its message')
   call f%read_allocatable('/fill_old_cut', x, error)
   call check(error%code == HDF5_ERROR_FORMAT, 'damaged messages: an old fill value longer than its message')
   call f%read_allocatable('/layout_v2_rank0', x, error)
   call check(error%code == HDF5_ERROR_FORMAT, 'damaged messages: a layout of version 2 of dimensionality 0')
   call f%close(error)
   endsubroutine test_damaged_messages
endprogram hdfor_test_groups

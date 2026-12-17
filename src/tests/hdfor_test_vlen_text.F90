!< HDFor test: text of variable length (szaghi/HDFor#4, step 2.6).
program hdfor_test_vlen_text
!< HDFor test: text of variable length (szaghi/HDFor#4, step 2.6).
!<
!< The files h5py writes from Python `str` (src/tests/files/vlen.h5, superblock 3, and vlen_superblock0.h5): attributes and
!< datasets read into fixed-length and allocatable variables; empty texts, UTF-8 bytes, a text above 4 kB, more texts than one
!< collection of the global heap holds, chunked and compressed, never written, ASCII. Then text written by HDFor, of variable
!< length (`variable=.true.`) and fixed in UTF-8 (`encoding='utf-8'`), datasets and attributes, in a file new and in a file of
!< the library changed: with HDFOR_TEST_OUTPUT the files stay in that directory for scripts/check_vlen.py (h5py reads `str`).
use hdfor
use penf, only : I4P, I8P
implicit none
character(*), parameter :: REFERENCE = 'src/tests/files/' !< The reference files of the library.
character(512)            :: argument     !< Value of HDFOR_TEST_OUTPUT.
character(:), allocatable :: output       !< Directory of the files written.
integer(I4P)            :: checks = 0   !< Checks done.
integer(I4P)            :: failures = 0 !< Checks failed.

call read_library('vlen')
call read_library('vlen_superblock0')
call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
output = ''
if (argument /= '') output = trim(argument)//'/'
call write_texts(output//'hdfor_written_vlen.h5')
call change_library(output//'hdfor_changed_vlen.h5')
if (failures > 0) error stop 'hdfor_test_vlen_text: failed'
print '(A,I0,A)', 'hdfor_test_vlen_text: ok (', checks, ' checks)'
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

   subroutine read_library(label)
   !< Read the texts of variable length h5py wrote.
   character(*), intent(in)  :: label    !< The file, without .h5.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   character(:), allocatable :: text     !< A text.
   character(:), allocatable :: texts(:) !< Texts.
   character(40)             :: fixed    !< A text into a variable of fixed length.
   character(4)              :: short    !< A variable too short.
   character(8)              :: pair(2)  !< Two texts.
   integer(I4P)              :: i        !< Counter.
   logical                   :: is_right !< Every text is right.
   character(5), parameter   :: CAFE = 'caf'//achar(195)//achar(169) !< UTF-8 bytes of café.

   call f%open(REFERENCE//label//'.h5', error)
   call check(.not.error%failed(), label//': opened '//trim(error%message))
   call check(f%kind_of('/words') == 'text', label//': text of variable length is text: '//f%kind_of('/words'))
   call f%read('/', fixed, error, attribute='title')
   call check(.not.error%failed() .and. fixed == 'a file of variable-length text', label//': an attribute into a fixed '// &
              'text: '//trim(error%message))
   call f%read_allocatable('/', text, error, attribute='title')
   call check(.not.error%failed() .and. text == 'a file of variable-length text' .and. len(text) == 30, &
              label//': an attribute into an allocatable')
   call f%read('/', short, error, attribute='title')
   call check(error%code == HDF5_ERROR_SHAPE, label//': a variable too short: '//trim(error%message))
   call f%read_allocatable('/', text, error, attribute='empty')
   call check(.not.error%failed() .and. len(text) == 0, label//': an empty attribute')
   call f%read_allocatable('/', texts, error, attribute='words')
   call check(.not.error%failed() .and. size(texts) == 4, label//': an attribute of four texts '//trim(error%message))
   if (size(texts) == 4) call check(texts(1) == 'alpha' .and. texts(2) == '' .and. &
                                    texts(3) == 'a longer text, with spaces' .and. texts(4) == CAFE, label//': their values')
   call f%read_allocatable('/scalar', text, error)
   call check(.not.error%failed() .and. text == 'one text', label//': a dataset, one text')
   call f%read_allocatable('/words', texts, error)
   call check(.not.error%failed() .and. size(texts) == 5 .and. len(texts) == 5000, label//': five texts, the longest 5000')
   if (size(texts) == 5) call check(texts(1) == 'alpha' .and. texts(4) == CAFE .and. texts(5) == repeat('x', 5000) .and. &
                                    len_trim(texts(2)) == 0, label//': their values')
   call f%read_allocatable('/words', text, error, attribute='note')
   call check(.not.error%failed() .and. text == 'an attribute of a dataset', label//': an attribute of a dataset')
   call f%read_allocatable('/many', texts, error)
   is_right = .not.error%failed() .and. size(texts) == 3000
   if (is_right) then
      do i = 0, 2999
         is_right = is_right .and. texts(i+1) == 'text '//itoa(i)
      enddo
   endif
   call check(is_right, label//': 3000 texts, more than one collection '//trim(error%message))
   call f%read_allocatable('/packed', texts, error)
   is_right = .not.error%failed() .and. size(texts) == 500
   if (is_right) then
      do i = 0, 499
         is_right = is_right .and. texts(i+1) == 'row '//itoa(i)
      enddo
   endif
   call check(is_right, label//': chunked and compressed '//trim(error%message))
   call f%read_allocatable('/never_written', texts, error)
   call check(.not.error%failed() .and. size(texts) == 3, label//': never written '//trim(error%message))
   if (size(texts) == 3) call check(all(texts == ''), label//': empty texts')
   call f%read('/ascii', pair, error)
   call check(.not.error%failed() .and. pair(1) == 'plain' .and. pair(2) == 'bytes', label//': ASCII into fixed texts')
   call f%read_allocatable('/table', texts, error)
   call check(error%code == HDF5_ERROR_RANK, label//': texts of rank 2 are not read: '//trim(error%message))
   call f%close(error)
   endsubroutine read_library

   subroutine write_texts(filename)
   !< Text of variable length, and fixed in UTF-8, written by HDFor; read back.
   character(*), intent(in)  :: filename !< The file.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   character(:), allocatable :: text     !< A text.
   character(:), allocatable :: texts(:) !< Texts.
   character(12), allocatable :: many(:) !< Texts, more than a collection holds.
   character(6)              :: words(4) !< Texts with trailing blanks.
   character(5), parameter   :: CAFE = 'caf'//achar(195)//achar(169) !< UTF-8 bytes of café.
   integer(I4P)              :: i        !< Counter.
   logical                   :: is_right !< Every text is right.

   words = [character(6) :: 'alpha', '', 'gamma ', CAFE]
   allocate(many(70000))
   do i = 1, size(many)
      write(many(i), '(A,I0)') 'text ', i
   enddo
   call f%create(filename, error)
   call f%write('/scalar', 'one text', error, variable=.true.)
   call f%write('/words', words, error, variable=.true., encoding='utf-8')
   call f%write('/many', many, error, variable=.true.)
   call f%write('/long', repeat('y', 9000), error, variable=.true.)
   call f%write('/', 'a file of HDFor', error, attribute='title', variable=.true.)
   call f%write('/words', words(1:3), error, attribute='list', variable=.true.)
   call f%write('/fixed', CAFE, error, encoding='utf-8')
   call f%write('/', 'fixed, UTF-8', error, attribute='fixed', encoding='utf-8')
   call check(.not.error%failed(), 'text of variable length written '//trim(error%message))
   call f%write('/packed', words, error, variable=.true., compression=6_I4P)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'compressed text of variable length refused: '//trim(error%message))
   call f%write('/latin', 'x', error, encoding='latin-1')
   call check(error%code == HDF5_ERROR_ARGUMENT, 'an encoding that is not one: '//trim(error%message))
   call f%close(error)
   call check(.not.error%failed(), 'closed '//trim(error%message))
   call f%open(filename, error)
   call f%read_allocatable('/scalar', text, error)
   call check(.not.error%failed() .and. text == 'one text' .and. len(text) == 8, 'read back: a text')
   call f%read_allocatable('/words', texts, error)
   call check(.not.error%failed() .and. size(texts) == 4 .and. len(texts) == 5, 'read back: texts without their blanks')
   if (size(texts) == 4) call check(texts(1) == 'alpha' .and. texts(2) == '' .and. texts(3) == 'gamma' .and. &
                                    texts(4) == CAFE, 'read back: their values')
   call f%read_allocatable('/many', texts, error)
   is_right = .not.error%failed() .and. size(texts) == 70000
   if (is_right) then
      do i = 1, size(many)
         is_right = is_right .and. texts(i) == many(i)
      enddo
   endif
   call check(is_right, 'read back: 70000 texts, two collections '//trim(error%message))
   call f%read_allocatable('/long', text, error)
   call check(.not.error%failed() .and. text == repeat('y', 9000), 'read back: a text of 9000 bytes')
   call f%read_allocatable('/', text, error, attribute='title')
   call check(.not.error%failed() .and. text == 'a file of HDFor', 'read back: an attribute')
   call f%read_allocatable('/words', texts, error, attribute='list')
   call check(.not.error%failed() .and. size(texts) == 3, 'read back: an attribute of texts')
   call f%read_allocatable('/fixed', text, error)
   call check(.not.error%failed() .and. text == CAFE, 'read back: fixed text in UTF-8')
   call f%close(error)
   if (output == '') call delete(filename)
   endsubroutine write_texts

   subroutine change_library(filename)
   !< A file of the library changed: text of variable length added to it, next to what h5py wrote.
   character(*), intent(in)  :: filename !< The copy changed.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   character(:), allocatable :: texts(:) !< Texts.
   integer(I4P)              :: status   !< Exit status of the copy.

   call execute_command_line('cp '//REFERENCE//'vlen.h5 '//filename, exitstat=status)
   call f%open(filename, error, action='readwrite')
   call f%write('/added', ['first ', 'second'], error, variable=.true.)
   call f%write('/words', 'added by HDFor', error, attribute='added', variable=.true.)
   call check(status == 0_I4P .and. .not.error%failed(), 'texts added to a file of the library '//trim(error%message))
   call f%close(error)
   call f%open(filename, error)
   call f%read_allocatable('/added', texts, error)
   call check(.not.error%failed() .and. size(texts) == 2, 'read back from the file changed')
   if (size(texts) == 2) call check(texts(1) == 'first' .and. texts(2) == 'second', 'their values')
   call f%read_allocatable('/many', texts, error)
   call check(.not.error%failed() .and. size(texts) == 3000, 'what h5py wrote, still read')
   call f%close(error)
   if (output == '') call delete(filename)
   endsubroutine change_library

   subroutine delete(name)
   !< Delete a file.
   character(*), intent(in) :: name      !< The file.
   integer(I4P)             :: unit, ios !< Its unit, status.

   open(newunit=unit, file=name, status='old', iostat=ios)
   if (ios == 0_I4P) close(unit, status='delete')
   endsubroutine delete

   function itoa(i) result(text)
   !< Return an integer as text.
   integer(I4P), intent(in)  :: i    !< The integer.
   character(:), allocatable :: text !< Its text.
   character(12)             :: buffer !< A buffer.

   write(buffer, '(I0)') i
   text = trim(buffer)
   endfunction itoa
endprogram hdfor_test_vlen_text

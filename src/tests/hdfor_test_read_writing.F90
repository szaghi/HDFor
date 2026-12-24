!< HDFor test: a file read while it is written.
program hdfor_test_read_writing
!< HDFor test: a file read while it is written.
!<
!< A file being written, created or changed, is read as it is so far: `has` (attributes too), `dims`, `kind_of`, `names` (by
!< creation too), `attribute_names`, `link_target`, `read` and `read_allocatable`, of datasets of every kind written whole,
!< compressed, declared and written later, growing (the last chunk filled in part, held in memory), compressed and growing,
!< text of fixed and of variable length, through soft links. Reading changes nothing: the file is byte for byte the one written
!< with the same calls and no reads. Then a file changed: what was there before and what is added, both read before the
!< file is closed. With HDFOR_TEST_OUTPUT the files written stay in that directory.
use hdfor
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
integer(I4P)              :: checks = 0   !< Checks done.
integer(I4P)              :: failures = 0 !< Checks failed.
character(512)            :: argument     !< Value of an environment variable.
character(:), allocatable :: output       !< Directory of the files written.
logical                   :: is_kept      !< The files stay.

call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
is_kept = argument /= ''
output = ''
if (is_kept) output = trim(argument)//'/'
call test_created(output//'hdfor_written_read_writing.h5', .true.)
call test_created(output//'hdfor_written_read_writing_quiet.h5', .false.)
call check(same_bytes(output//'hdfor_written_read_writing.h5', output//'hdfor_written_read_writing_quiet.h5'), &
           'a file read while written is the one written without reads, byte for byte')
call test_changed(output//'hdfor_written_read_writing.h5', output//'hdfor_changed_read_writing.h5')
if (.not.is_kept) then
   call delete(output//'hdfor_written_read_writing.h5')
   call delete(output//'hdfor_written_read_writing_quiet.h5')
   call delete(output//'hdfor_changed_read_writing.h5')
endif
if (failures > 0) error stop 'hdfor_test_read_writing: failed'
print '(A,I0,A)', 'hdfor_test_read_writing: ok (', checks, ' checks)'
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

   subroutine test_created(filename, reads)
   !< Write a file, and read it while it is written (with `reads`), or the same file without the reads.
   character(*), intent(in)  :: filename !< The file.
   logical,      intent(in)  :: reads    !< Read it while it is written.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   type(hdf5_dataset)        :: d        !< A growing dataset.
   type(hdf5_dataset)        :: p        !< A growing dataset, compressed.
   real(R8P)                 :: field(6, 5) !< A field.
   real(R8P), allocatable    :: r8(:,:)  !< Read back.
   real(R4P), allocatable    :: r4(:)    !< Read back.
   integer(I8P), allocatable :: i8(:)    !< Read back.
   integer(I4P), allocatable :: i4(:)    !< Read back.
   integer(I2P), allocatable :: i2(:)    !< Read back.
   integer(I1P), allocatable :: i1(:)    !< Read back.
   integer(I8P), allocatable :: dims(:)  !< Dimensions read.
   integer(I8P)              :: rows(4, 30) !< The rows appended.
   integer(I8P), allocatable :: got(:,:) !< The rows read.
   character(:), allocatable :: list(:)  !< Names read.
   character(:), allocatable :: text     !< A text read.
   character(:), allocatable :: target   !< A link read.
   character(:), allocatable :: words(:) !< Texts read.
   integer(I4P)              :: t, i     !< Counters.
   logical                   :: is_there, is_not !< Attributes there, and not.
   character(16)             :: what     !< What an object is.

   field = reshape([(real(i, R8P) / 4._R8P, i=1, 30)], [6, 5])
   rows = reshape([(int(i, I8P) * 3_I8P - 7_I8P, i=1, 120)], [4, 30])
   call f%create(filename, error)
   call f%write('/plain/field', field, error)
   call f%write('/plain/field', 'cells', error, attribute='kind')
   call f%write('/plain/field', [1_I4P, 2_I4P, 3_I4P], error, attribute='ids')
   call f%write('/plain/r4', [1.5_R4P, -2.25_R4P], error)
   call f%write('/plain/i8', [huge(1_I8P), -huge(1_I8P)], error)
   call f%write('/plain/i4', [7_I4P, -8_I4P, 9_I4P], error)
   call f%write('/plain/i2', [300_I2P, -301_I2P], error)
   call f%write('/plain/i1', [12_I1P, -13_I1P, 14_I1P, -15_I1P], error)
   call f%write('/packed/field', field, error, compression=6)
   call f%write('/text/fixed', ['alpha', 'beta ', 'gamma'], error)
   call f%write('/text/variable', ['one  ', 'three'], error, variable=.true.)
   call f%link('/links/to_field', '/plain/field', error)
   call f%create_group('/ordered', error, track_order=.true.)
   call f%create_group('/ordered/zz', error)
   call f%create_group('/ordered/aa', error)
   call f%declare('/declared/later', 0._R8P, [6_I8P, 5_I8P], error)
   call f%declare('/grow/rows', 0_I8P, [4_I8P, 0_I8P], error, max_dims=[4_I8P, HDF5_UNLIMITED])
   call f%declare('/grow/packed', 0_I8P, [4_I8P, 0_I8P], error, max_dims=[4_I8P, HDF5_UNLIMITED], compression=4)
   call f%declare('/grow/types', 0_I1P, [0_I8P], error, max_dims=[HDF5_UNLIMITED], unsigned=.true.)
   call check(.not.error%failed(), 'written before the reads '//trim(error%message))
   d = f%dataset('/grow/rows', error)
   p = f%dataset('/grow/packed', error)
   if (reads) then
      call f%read_allocatable('/plain/field', r8, error)
      call check(.not.error%failed() .and. all(shape(r8) == [6, 5]) .and. all(r8 == field), &
                 'a field, read while the file is written '//trim(error%message))
      call f%read_allocatable('/packed/field', r8, error)
      call check(.not.error%failed() .and. all(r8 == field), 'a field compressed, read back '//trim(error%message))
      call f%read_allocatable('/links/to_field', r8, error)
      call check(.not.error%failed() .and. all(r8 == field), 'a field, through a soft link '//trim(error%message))
      call f%read_allocatable('/plain/r4', r4, error)
      call check(.not.error%failed() .and. all(r4 == [1.5_R4P, -2.25_R4P]), 'R4P read back '//trim(error%message))
      call f%read_allocatable('/plain/i8', i8, error)
      call check(.not.error%failed() .and. all(i8 == [huge(1_I8P), -huge(1_I8P)]), 'I8P read back '//trim(error%message))
      call f%read_allocatable('/plain/i4', i4, error)
      call check(.not.error%failed() .and. all(i4 == [7_I4P, -8_I4P, 9_I4P]), 'I4P read back '//trim(error%message))
      call f%read_allocatable('/plain/i2', i2, error)
      call check(.not.error%failed() .and. all(i2 == [300_I2P, -301_I2P]), 'I2P read back '//trim(error%message))
      call f%read_allocatable('/plain/i1', i1, error)
      call check(.not.error%failed() .and. all(i1 == [12_I1P, -13_I1P, 14_I1P, -15_I1P]), 'I1P read back '//trim(error%message))
      call f%read_allocatable('/plain/field', text, error, attribute='kind')
      call check(.not.error%failed() .and. text == 'cells', 'a text attribute read back '//trim(error%message))
      call f%read_allocatable('/plain/field', i4, error, attribute='ids')
      call check(.not.error%failed() .and. all(i4 == [1_I4P, 2_I4P, 3_I4P]), 'an attribute read back '//trim(error%message))
      is_there = f%has('/plain/field', error, attribute='ids') ! one call of the file per statement: each sets error
      is_not = .not.f%has('/plain/field', error, attribute='no')
      call check(is_there .and. is_not, 'attributes there, and not')
      call f%attribute_names('/plain/field', list, error)
      call check(.not.error%failed() .and. size(list) == 2, 'the names of the attributes '//trim(error%message))
      call f%dims('/plain/field', dims, error)
      call check(.not.error%failed() .and. all(dims == [6_I8P, 5_I8P]), 'the dimensions of a dataset '//trim(error%message))
      what = f%kind_of('/plain/i2', error)
      call check(what == 'I2P' .and. f%kind_of('/plain') == 'group', 'what objects are')
      call f%names('/plain', list, error)
      call check(.not.error%failed() .and. size(list) == 6, 'the names of a group '//trim(error%message))
      call f%names('/ordered', list, error, order='creation')
      call check(.not.error%failed() .and. size(list) == 2, 'a group by creation '//trim(error%message))
      if (size(list) == 2) call check(list(1) == 'zz' .and. list(2) == 'aa', 'a group by creation, in order')
      call f%link_target('/links/to_field', target, error)
      call check(.not.error%failed() .and. target == '/plain/field', 'a soft link read '//trim(error%message))
      call f%read_allocatable('/text/fixed', words, error)
      call check(.not.error%failed() .and. size(words) == 3, 'text of fixed length read back '//trim(error%message))
      if (size(words) == 3) call check(words(3) == 'gamma', 'text of fixed length, its values')
      call f%read_allocatable('/text/variable', words, error)
      call check(.not.error%failed() .and. size(words) == 2, 'text of variable length read back '//trim(error%message))
      if (size(words) == 2) call check(words(2) == 'three', 'text of variable length, its values')
      call f%dims('/declared/later', dims, error)
      call check(.not.error%failed() .and. all(dims == [6_I8P, 5_I8P]), 'a dataset declared, not written yet: its dimensions')
   endif
   call f%write('/declared/later', field, error)
   if (reads) then
      call f%read_allocatable('/declared/later', r8, error)
      call check(.not.error%failed() .and. all(r8 == field), 'a dataset declared, written later, read '//trim(error%message))
   endif
   do t = 1, 30
      call f%append(d, rows(:, t), error)
      call f%append(p, rows(:, t), error)
      if (reads .and. mod(t, 7) == 0) then
         call f%read_allocatable('/grow/rows', got, error)
         call check(.not.error%failed() .and. size(got, 2) == t, 'growing, rows read at step ')
         if (size(got, 2) == t) call check(all(got == rows(:, 1:t)), 'growing, values read at a step')
         call f%read_allocatable('/grow/packed', got, error)
         call check(.not.error%failed() .and. size(got, 2) == t, 'growing and compressed, rows read at a step')
         if (size(got, 2) == t) call check(all(got == rows(:, 1:t)), 'growing and compressed, values read at a step')
         call f%write('/grow', int(t, I4P), error, attribute='step'//achar(48 + t / 7)) ! written after a read
      elseif (mod(t, 7) == 0) then
         call f%write('/grow', int(t, I4P), error, attribute='step'//achar(48 + t / 7))
      endif
      if (t == 14) call f%flush(error) ! a flush between the reads
   enddo
   call check(.not.error%failed(), 'appended, read and written in turn '//trim(error%message))
   call f%delete('/plain/field', error, attribute='ids')
   if (reads) then ! what the writer answers itself: kinds, dimensions, attributes
      call check(f%kind_of('/grow/types', error) == 'U1P', 'an unsigned dataset declared, its kind')
      call check(f%kind_of('/grow', error) == 'group', 'a group') ! one call of the file per statement
      call check(f%kind_of('/plain/r4', error) == 'R4P', 'a dataset')
      call f%dims('/grow/rows', dims, error)
      call check(.not.error%failed() .and. size(dims) == 2, 'a dataset grown, its dimensions')
      if (size(dims) == 2) call check(all(dims == [4_I8P, 30_I8P]), 'a dataset grown, its dimensions, 4 x 30')
      call check(.not.f%has('/plain/field', error, attribute='ids'), 'an attribute deleted')
      call check(f%has('/plain/field', error, attribute='kind'), 'another attribute there')
      call check(f%has('/grow', error, attribute='step1'), 'an attribute of a group')
      call check(.not.f%has('/grow', error, attribute='step9'), 'an attribute a group has not')
      call check(f%kind_of('/links/to_field', error) == 'R8P', 'through a soft link: the image')
   endif
   call f%close(error)
   call check(.not.error%failed(), 'closed after the reads '//trim(error%message))
   call f%open(filename, error)
   call f%read_allocatable('/grow/rows', got, error)
   call check(.not.error%failed() .and. all(shape(got) == [4, 30]), 'the rows, read when closed')
   if (all(shape(got) == [4, 30])) call check(all(got == rows), 'the rows, read when closed, their values')
   call f%read_allocatable('/grow/packed', got, error)
   if (all(shape(got) == [4, 30])) call check(all(got == rows), 'the rows compressed, read when closed, their values')
   call f%close(error)
   endsubroutine test_created

   subroutine test_changed(source, filename)
   !< Change a copy of a file, and read what was there and what is added before it is closed.
   character(*), intent(in)  :: source   !< The file copied.
   character(*), intent(in)  :: filename !< The copy, changed.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   type(hdf5_dataset)        :: d        !< A growing dataset.
   integer(I8P), allocatable :: got(:,:) !< Rows read.
   real(R8P), allocatable    :: r8(:,:)  !< A field read.
   integer(I4P), allocatable :: i4(:)    !< Values read.
   character(:), allocatable :: list(:)  !< Names read.

   call copy_file(source, filename)
   call f%open(filename, error, action='readwrite')
   call check(f%has('/plain/field', error), 'a file changed: what was there, before any write')
   call f%read_allocatable('/plain/field', r8, error)
   call check(.not.error%failed() .and. all(shape(r8) == [6, 5]), 'a file changed: a field there, read '//trim(error%message))
   call f%write('/added/i4', [4_I4P, 5_I4P], error)
   d = f%dataset('/grow/rows', error)
   call f%append(d, [1_I8P, 2_I8P, 3_I8P, 4_I8P], error)
   call f%read_allocatable('/added/i4', i4, error)
   call check(.not.error%failed() .and. all(i4 == [4_I4P, 5_I4P]), 'a file changed: a dataset added, read '//trim(error%message))
   call f%read_allocatable('/grow/rows', got, error)
   call check(.not.error%failed() .and. size(got, 2) == 31, 'a file changed: a dataset grown, read '//trim(error%message))
   if (size(got, 2) == 31) call check(all(got(:, 31) == [1_I8P, 2_I8P, 3_I8P, 4_I8P]), 'a file changed: the row added')
   call f%read_allocatable('/plain/field', r8, error)
   call check(.not.error%failed() .and. all(shape(r8) == [6, 5]), 'a file changed: what was there, after a write')
   call f%names('/', list, error)
   call check(.not.error%failed() .and. size(list) == 8, 'a file changed: the root, with the group added '// &
              trim(error%message))
   call f%close(error)
   call check(.not.error%failed(), 'a file changed and read, closed '//trim(error%message))
   call f%open(filename, error)
   call f%read_allocatable('/grow/rows', got, error)
   call check(.not.error%failed() .and. size(got, 2) == 31, 'a file changed and read, read when closed')
   call f%close(error)
   endsubroutine test_changed

   function same_bytes(a, b) result(same)
   !< Return true if two files have the same bytes.
   character(*), intent(in)  :: a, b  !< The files.
   logical                   :: same  !< They have.
   integer(I1P), allocatable :: x(:), y(:) !< Their bytes.

   call bytes_of(a, x)
   call bytes_of(b, y)
   same = size(x) == size(y)
   if (same) same = all(x == y)
   endfunction same_bytes

   subroutine bytes_of(filename, x)
   !< Read the bytes of a file.
   character(*),              intent(in)  :: filename !< The file.
   integer(I1P), allocatable, intent(out) :: x(:)     !< Its bytes.
   integer(I4P)                           :: unit     !< Logical unit.
   integer(I8P)                           :: n        !< Bytes.

   open(newunit=unit, file=filename, access='stream', form='unformatted', status='old', action='read')
   inquire(unit=unit, size=n)
   allocate(x(n))
   read(unit) x
   close(unit)
   endsubroutine bytes_of

   subroutine copy_file(from, to)
   !< Copy a file.
   character(*), intent(in)  :: from, to !< The files.
   integer(I1P), allocatable :: x(:)     !< Its bytes.
   integer(I4P)              :: unit     !< Logical unit.

   call bytes_of(from, x)
   open(newunit=unit, file=to, access='stream', form='unformatted', status='replace', action='write')
   write(unit) x
   close(unit)
   endsubroutine copy_file

   subroutine delete(filename)
   !< Delete a file.
   character(*), intent(in) :: filename !< The file.
   integer(I4P)             :: unit     !< Logical unit.
   integer(I4P)             :: iostat   !< Status.

   open(newunit=unit, file=filename, status='old', iostat=iostat)
   if (iostat == 0) close(unit, status='delete')
   endsubroutine delete
endprogram hdfor_test_read_writing

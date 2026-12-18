!< HDFor test: text of variable length that grows.
program hdfor_test_text_grow
!< HDFor test: text of variable length that grows.
!<
!< A dataset of text of variable length declared to grow (`variable=.true.`, `max_dims`, chunks asked or not) is appended to,
!< a few texts at a time, some empty, some long, across chunks; read while written and when closed, every text as appended
!< (trailing blanks dropped). Cut by `extend` and grown again. The refusals: rank 2, without `max_dims`, compressed, appended
!< to a dataset of numbers. With HDFOR_TEST_OUTPUT the file stays in that directory (h5py reads it as `str`:
!< scripts/check_vlen.py).
use hdfor
use penf, only : I4P, I8P
implicit none
integer(I4P)              :: checks = 0   !< Checks done.
integer(I4P)              :: failures = 0 !< Checks failed.
character(512)            :: argument     !< Value of an environment variable.
character(:), allocatable :: output       !< Directory of the files written.

call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
output = ''
if (argument /= '') output = trim(argument)//'/'
call test_grow(output//'hdfor_written_text_grow.h5')
call test_refused(output//'hdfor_written_text_grow_refused.h5')
if (argument == '') then
   call delete(output//'hdfor_written_text_grow.h5')
   call delete(output//'hdfor_written_text_grow_refused.h5')
endif
if (failures > 0) error stop 'hdfor_test_text_grow: failed'
print '(A,I0,A)', 'hdfor_test_text_grow: ok (', checks, ' checks)'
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

   function word(k) result(w)
   !< The text appended as the k-th: empty every 7th, long every 11th.
   integer(I4P), intent(in)  :: k !< Its number, from 1.
   character(:), allocatable :: w !< The text.

   if (mod(k, 7) == 0) then
      w = ''
   elseif (mod(k, 11) == 0) then
      w = repeat('long text ', 30)//'end'
   else
      w = 'name_'//repeat('x', mod(k, 5))//achar(48 + mod(k, 10))
   endif
   endfunction word

   subroutine test_grow(filename)
   !< Texts appended a few at a time, read back.
   character(*), intent(in)  :: filename !< The file.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   type(hdf5_dataset)        :: d, e     !< The datasets.
   character(400)            :: batch(3) !< A batch of texts.
   character(:), allocatable :: got(:)   !< Texts read.
   integer(I4P)              :: k, b, j  !< Counters.
   logical                   :: is_right !< Every text read is right.

   call f%create(filename, error)
   call f%declare('/FieldData/names', ' ', [0_I8P], error, max_dims=[HDF5_UNLIMITED], variable=.true., chunk_dims=[4_I8P])
   call f%declare('/default', ' ', [0_I8P], error, max_dims=[HDF5_UNLIMITED], variable=.true.)
   call check(.not.error%failed(), 'declared '//trim(error%message))
   d = f%dataset('/FieldData/names', error)
   e = f%dataset('/default', error)
   k = 0
   do b = 1, 10 ! 30 texts, 3 at a time, in chunks of 4
      do j = 1, 3
         batch(j) = word(k + j)
      enddo
      call f%append(d, batch, error)
      call f%append(e, batch(1:1), error)
      k = k + 3
      if (b == 5) then
         call f%read_allocatable('/FieldData/names', got, error)
         call check(.not.error%failed() .and. size(got) == 15, 'texts read while written '//trim(error%message))
         is_right = size(got) == 15
         do j = 1, min(15, size(got))
            is_right = is_right .and. trim(got(j)) == word(j)
         enddo
         call check(is_right, 'the texts read while written')
      endif
   enddo
   call check(.not.error%failed(), 'appended '//trim(error%message))
   call f%extend(d, [27_I8P], error) ! cut: the last three dropped, three others appended
   batch(1) = 'again 1'
   batch(2) = ''
   batch(3) = 'again 3'
   call f%append(d, batch, error)
   call check(.not.error%failed(), 'cut and appended again '//trim(error%message))
   call f%close(error)
   call check(.not.error%failed(), 'closed '//trim(error%message))
   call f%open(filename, error)
   call f%read_allocatable('/FieldData/names', got, error)
   call check(.not.error%failed() .and. size(got) == 30, '30 texts '//trim(error%message))
   is_right = size(got) == 30
   do j = 1, min(27, size(got))
      is_right = is_right .and. trim(got(j)) == word(j)
   enddo
   if (size(got) == 30) is_right = is_right .and. trim(got(28)) == 'again 1' .and. trim(got(29)) == '' .and. &
                                   trim(got(30)) == 'again 3'
   call check(is_right, 'every text as appended, those cut replaced')
   call f%read_allocatable('/default', got, error)
   call check(.not.error%failed() .and. size(got) == 10, 'chunks chosen by HDFor: 10 texts '//trim(error%message))
   if (size(got) == 10) call check(trim(got(4)) == word(10), 'chunks chosen by HDFor: the texts')
   call f%close(error)
   endsubroutine test_grow

   subroutine test_refused(filename)
   !< What is refused.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   type(hdf5_dataset)       :: d        !< A dataset.

   call f%create(filename, error)
   call f%declare('/rank2', ' ', [2_I8P, 0_I8P], error, max_dims=[2_I8P, HDF5_UNLIMITED], variable=.true.)
   call check(error%code == HDF5_ERROR_UNSUPPORTED, 'of rank 2: '//trim(error%message))
   call f%close(error)
   call f%create(filename, error)
   call f%declare('/fixed', ' ', [3_I8P], error, variable=.true.)
   call check(error%code == HDF5_ERROR_UNSUPPORTED, 'without max_dims: '//trim(error%message))
   call f%close(error)
   call f%create(filename, error)
   call f%declare('/packed', ' ', [0_I8P], error, max_dims=[HDF5_UNLIMITED], variable=.true., compression=3)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'compressed: '//trim(error%message))
   call f%close(error)
   call f%create(filename, error)
   call f%declare('/numbers', 0_I4P, [0_I8P], error, max_dims=[HDF5_UNLIMITED])
   d = f%dataset('/numbers', error)
   call f%append(d, ['a', 'b'], error)
   call check(error%failed(), 'texts appended to numbers: '//trim(error%message))
   call f%close(error)
   endsubroutine test_refused

   subroutine delete(filename)
   !< Delete a file.
   character(*), intent(in) :: filename !< The file.
   integer(I4P)             :: unit     !< Logical unit.
   integer(I4P)             :: iostat   !< Status.

   open(newunit=unit, file=filename, status='old', iostat=iostat)
   if (iostat == 0) close(unit, status='delete')
   endsubroutine delete
endprogram hdfor_test_text_grow

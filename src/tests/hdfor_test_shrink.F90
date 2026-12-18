!< HDFor test: datasets that grow, made smaller.
program hdfor_test_shrink
!< HDFor test: datasets that grow, made smaller.
!<
!< `extend` to fewer rows drops the rows past the end; the dataset then grows there again, with other values. Rows of 4
!< integers, plain and compressed: cut in the middle of a chunk filled in part, of a chunk complete and in the file, to a chunk
!< boundary, to nothing; a series of one value per step whose last value is replaced at every step (as VTKFortran writes its
!< Steps), read while it is written; a file changed, cut and grown again. Each is read back when the file is closed. With
!< HDFOR_TEST_OUTPUT the files written stay in that directory.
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
call test_rows(output//'hdfor_written_shrink.h5')
call test_steps(output//'hdfor_written_shrink_steps.h5')
call test_changed(output//'hdfor_written_shrink.h5', output//'hdfor_changed_shrink.h5')
if (argument == '') then
   call delete('hdfor_written_shrink.h5')
   call delete('hdfor_written_shrink_steps.h5')
   call delete('hdfor_changed_shrink.h5')
endif
if (failures > 0) error stop 'hdfor_test_shrink: failed'
print '(A,I0,A)', 'hdfor_test_shrink: ok (', checks, ' checks)'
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

   pure function row(t, salt) result(x)
   !< The row of a step: 4 integers.
   integer(I4P), intent(in) :: t    !< The step.
   integer(I4P), intent(in) :: salt !< Which writing.
   integer(I8P)             :: x(4) !< The row.
   integer(I4P)             :: k    !< Counter.

   x = [(int(t, I8P) * 10_I8P + int(salt, I8P) * 1000_I8P + int(k, I8P), k=1, 4)]
   endfunction row

   subroutine test_rows(filename)
   !< Rows cut in the middle of a chunk, at a complete chunk, to nothing, and grown again.
   character(*), intent(in)  :: filename !< The file.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   type(hdf5_dataset)        :: d(4)     !< The datasets.
   character(16), parameter  :: NAMES(4) = [character(16) :: '/plain/middle', '/packed/middle', '/plain/empty', &
                                            '/packed/empty'] !< Their paths.
   integer(I8P)              :: expected(4, 70000) !< The rows, as they end.
   integer(I8P), allocatable :: got(:,:) !< The rows read.
   integer(I4P)              :: t, k     !< Counters.

   call f%create(filename, error)
   do k = 1, 4
      call f%declare(trim(NAMES(k)), 0_I8P, [4_I8P, 0_I8P], error, max_dims=[4_I8P, HDF5_UNLIMITED], &
                     compression=merge(6, 0, mod(k, 2) == 0))
      d(k) = f%dataset(trim(NAMES(k)), error)
   enddo
   ! 50,000 rows: 1.6 MB, more than a chunk of 1 MB; cut to 40,000 (in the first chunk, complete and in the file), grown
   ! to 45,000 with other values, cut to 44,990 (in a chunk filled in part), grown to 70,000
   do t = 1, 50000
      do k = 1, 4
         call f%append(d(k), row(t, 0), error)
      enddo
   enddo
   do k = 1, 4
      call f%extend(d(k), [4_I8P, 40000_I8P], error)
   enddo
   call check(.not.error%failed(), 'cut to 40,000 rows '//trim(error%message))
   do t = 40001, 45000
      do k = 1, 2
         call f%append(d(k), row(t, 1), error)
      enddo
   enddo
   do k = 1, 2
      call f%extend(d(k), [4_I8P, 44990_I8P], error)
   enddo
   do t = 44991, 70000
      do k = 1, 2
         call f%append(d(k), row(t, 2), error)
      enddo
   enddo
   do k = 3, 4 ! to nothing, then grown
      call f%extend(d(k), [4_I8P, 0_I8P], error)
      do t = 1, 3
         call f%append(d(k), row(t, 3), error)
      enddo
   enddo
   call check(.not.error%failed(), 'cut and grown again '//trim(error%message))
   do t = 1, 40000
      expected(:, t) = row(t, 0)
   enddo
   do t = 40001, 44990
      expected(:, t) = row(t, 1)
   enddo
   do t = 44991, 70000
      expected(:, t) = row(t, 2)
   enddo
   do k = 1, 2
      call f%read_allocatable(trim(NAMES(k)), got, error)
      call check(.not.error%failed() .and. size(got, 2) == 70000, trim(NAMES(k))//': cut and grown, read while written')
      if (size(got, 2) == 70000) call check(all(got == expected), trim(NAMES(k))//': its values, read while written')
   enddo
   call f%close(error)
   call check(.not.error%failed(), 'closed '//trim(error%message))
   call f%open(filename, error)
   do k = 1, 2
      call f%read_allocatable(trim(NAMES(k)), got, error)
      call check(.not.error%failed() .and. size(got, 2) == 70000, trim(NAMES(k))//': 70,000 rows '//trim(error%message))
      if (size(got, 2) == 70000) call check(all(got == expected), trim(NAMES(k))//': the rows kept, and those written again')
   enddo
   do k = 3, 4
      call f%read_allocatable(trim(NAMES(k)), got, error)
      call check(.not.error%failed() .and. size(got, 2) == 3, trim(NAMES(k))//': cut to nothing, 3 rows again')
      if (size(got, 2) == 3) call check(all(got(:, 3) == row(3, 3)), trim(NAMES(k))//': the rows written again')
   enddo
   call f%close(error)
   endsubroutine test_rows

   subroutine test_steps(filename)
   !< A value per step, the last one replaced at each step: cut by one, then appended.
   character(*), intent(in)  :: filename !< The file.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   type(hdf5_dataset)        :: d        !< The steps.
   integer(I8P), allocatable :: got(:)   !< Read.
   integer(I4P)              :: t, again !< Counters.
   logical                   :: is_right !< Every read is right.

   call f%create(filename, error)
   call f%declare('/Steps/Offsets', 0_I8P, [0_I8P], error, max_dims=[HDF5_UNLIMITED])
   d = f%dataset('/Steps/Offsets', error)
   is_right = .true.
   do t = 1, 200
      call f%append(d, int(t, I8P), error)
      do again = 1, 3 ! the entry of the step written again: cut by one, appended
         call f%extend(d, [int(t - 1, I8P)], error)
         call f%append(d, int(t, I8P) * 100_I8P + int(again, I8P), error)
      enddo
      if (mod(t, 50) == 0) then
         call f%read_allocatable('/Steps/Offsets', got, error)
         is_right = is_right .and. .not.error%failed() .and. size(got) == t
         if (size(got) == t) is_right = is_right .and. got(t) == int(t, I8P) * 100_I8P + 3_I8P
      endif
   enddo
   call check(is_right .and. .not.error%failed(), 'steps: the last entry replaced, read while written '//trim(error%message))
   call f%close(error)
   call f%open(filename, error)
   call f%read_allocatable('/Steps/Offsets', got, error)
   call check(.not.error%failed() .and. size(got) == 200, 'steps: 200 entries '//trim(error%message))
   if (size(got) == 200) call check(all(got == [(int(t, I8P) * 100_I8P + 3_I8P, t=1, 200)]), 'steps: each the last written')
   call f%close(error)
   endsubroutine test_steps

   subroutine test_changed(source, filename)
   !< A file changed: a dataset there before cut, and grown again.
   character(*), intent(in)  :: source   !< The file copied.
   character(*), intent(in)  :: filename !< The copy, changed.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   type(hdf5_dataset)        :: d        !< The dataset.
   integer(I8P), allocatable :: got(:,:) !< Read.
   integer(I4P)              :: t        !< Counter.

   call copy_file(source, filename)
   call f%open(filename, error, action='readwrite')
   d = f%dataset('/packed/middle', error)
   call f%extend(d, [4_I8P, 30000_I8P], error)
   do t = 30001, 30010
      call f%append(d, row(t, 5), error)
   enddo
   call check(.not.error%failed(), 'a file changed: cut and grown '//trim(error%message))
   call f%close(error)
   call f%open(filename, error)
   call f%read_allocatable('/packed/middle', got, error)
   call check(.not.error%failed() .and. size(got, 2) == 30010, 'a file changed: 30,010 rows '//trim(error%message))
   if (size(got, 2) == 30010) call check(all(got(:, 30000) == row(30000, 0)) .and. all(got(:, 30010) == row(30010, 5)), &
                                         'a file changed: the rows kept, and those written again')
   call f%close(error)
   endsubroutine test_changed

   subroutine copy_file(from, to)
   !< Copy a file.
   character(*), intent(in)  :: from, to !< The files.
   integer(I4P)              :: unit     !< Logical unit.
   integer(I8P)              :: n        !< Bytes.
   character(1), allocatable :: x(:)     !< Its bytes.

   open(newunit=unit, file=from, access='stream', form='unformatted', status='old', action='read')
   inquire(unit=unit, size=n)
   allocate(x(n))
   read(unit) x
   close(unit)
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
endprogram hdfor_test_shrink

!< HDFor test: a file written by all the ranks, then changed by all the ranks.
program hdfor_test_mpi_change
!< HDFor test: a file written by all the ranks, then changed by all the ranks.
!<
!< The ranks write a dataset that grows, shared: a column of 4 values each, one step; close. They open it again together to
!< change it (`open(..., action='readwrite', store=mpi_store(comm))`, as VTKFortran continues a series in parallel): the
!< dataset there before is shared, each rank writes its column of a second step, the last step is cut by one column and
!< written again, an attribute is added and read while the file is written. Rank 0 then reads the file alone: every column
!< is the rank's. A compressed dataset there before is refused to grow in a file of several ranks.
use, intrinsic :: ieee_exceptions, only : ieee_get_halting_mode, ieee_set_halting_mode, ieee_usual
use hdfor
use hdfor_mpi, only : mpi_store
use mpi_f08
use penf, only : I4P, I8P
implicit none
integer                   :: me, ranks    !< This rank, the ranks.
integer(I4P)              :: checks = 0   !< Checks done.
integer(I4P)              :: failures = 0 !< Checks failed.
integer                   :: worst        !< Failures of the worst rank.
logical                   :: halting(3)   !< The floating-point exceptions that stop the program (debug modes).

call ieee_get_halting_mode(ieee_usual, halting) ! the MPI library may divide by zero while it starts (hwloc)
call ieee_set_halting_mode(ieee_usual, .false.)
call MPI_Init()
call ieee_set_halting_mode(ieee_usual, halting)
call MPI_Comm_rank(MPI_COMM_WORLD, me)
call MPI_Comm_size(MPI_COMM_WORLD, ranks)
call test_change('hdfor_mpi_change.h5')
call test_refused('hdfor_mpi_change_refused.h5')
call MPI_Allreduce(failures, worst, 1, MPI_INTEGER, MPI_MAX, MPI_COMM_WORLD)
if (me == 0) then
   call delete('hdfor_mpi_change.h5')
   call delete('hdfor_mpi_change_refused.h5')
endif
call MPI_Finalize()
if (worst > 0) error stop 'hdfor_test_mpi_change: failed'
if (me == 0) print '(A,I0,A,I0,A)', 'hdfor_test_mpi_change: ok (', checks, ' checks, ', ranks, ' ranks)'
contains
   subroutine check(passed, what)
   !< Count a check, and tell which one failed.
   logical,      intent(in) :: passed !< The check passed.
   character(*), intent(in) :: what   !< What was checked.

   checks = checks + 1_I4P
   if (.not.passed) then
      failures = failures + 1_I4P
      print '(A,I0,A)', 'FAILED (rank ', me, '): '//what
   endif
   endsubroutine check

   pure function column(rank, step) result(x)
   !< The column of a rank at a step.
   integer, intent(in) :: rank, step !< The rank, the step.
   integer(I8P)        :: x(4)       !< The column.
   integer             :: k          !< Counter.

   x = [(int(step, I8P) * 1000_I8P + int(rank, I8P) * 10_I8P + int(k, I8P), k=1, 4)]
   endfunction column

   subroutine test_change(filename)
   !< Written by the ranks, changed by them, read by rank 0.
   character(*), intent(in)  :: filename !< The file.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   type(hdf5_dataset)        :: d        !< The dataset.
   integer(I8P), allocatable :: got(:,:) !< The columns read.
   integer(I8P), allocatable :: step(:)  !< An attribute read.
   integer(I8P), allocatable :: none(:,:) !< No column.
   integer                   :: r        !< Counter.
   logical                   :: is_right !< Every column is right.

   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call f%declare('/columns', 0_I8P, [4_I8P, 0_I8P], error, max_dims=[4_I8P, HDF5_UNLIMITED], shared=.true., &
                  chunk_dims=[4_I8P, 3_I8P])
   d = f%dataset('/columns', error)
   call f%extend(d, [4_I8P, int(ranks, I8P)], error)
   call f%write(d, reshape(column(me, 1), [4, 1]), error, start=[1_I8P, int(me + 1, I8P)])
   call f%close(error)
   call check(.not.error%failed(), 'the first step, written by the ranks '//trim(error%message))
   call f%open(filename, error, action='readwrite', store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call check(.not.error%failed(), 'opened by the ranks to change it '//trim(error%message))
   d = f%dataset('/columns', error)
   call check(.not.error%failed(), 'the dataset there before, shared '//trim(error%message))
   call f%extend(d, [4_I8P, 2_I8P * ranks], error)
   call f%write(d, reshape(column(me, 2), [4, 1]), error, start=[1_I8P, int(ranks + me + 1, I8P)])
   call check(.not.error%failed(), 'the second step, written by the ranks '//trim(error%message))
   call f%extend(d, [4_I8P, 2_I8P * ranks - 1_I8P], error) ! the last column cut, written again
   call f%extend(d, [4_I8P, 2_I8P * ranks], error)
   if (me == ranks - 1) then
      call f%write(d, reshape(column(me, 3), [4, 1]), error, start=[1_I8P, 2_I8P * ranks])
   else
      allocate(none(4, 0)) ! nothing, joining the collective write (nvfortran 26.9 refuses reshape([integer(I8P) ::], [4, 0]))
      call f%write(d, none, error, start=[1_I8P, 2_I8P * ranks])
   endif
   call check(.not.error%failed(), 'the last column cut and written again '//trim(error%message))
   call f%write('/columns', [2_I8P], error, attribute='steps')
   call f%read_allocatable('/columns', step, error, attribute='steps')
   call check(.not.error%failed() .and. all(step == [2_I8P]), 'an attribute read while the file is changed')
   call f%close(error)
   call check(.not.error%failed(), 'closed after the change '//trim(error%message))
   call MPI_Barrier(MPI_COMM_WORLD)
   if (me /= 0) return
   call f%open(filename, error)
   call f%read_allocatable('/columns', got, error)
   call check(.not.error%failed() .and. all(shape(got) == [4, 2 * ranks]), 'read by rank 0 '//trim(error%message))
   if (.not.all(shape(got) == [4, 2 * ranks])) return
   is_right = .true.
   do r = 0, ranks - 1
      is_right = is_right .and. all(got(:, r + 1) == column(r, 1))
      if (r < ranks - 1) is_right = is_right .and. all(got(:, ranks + r + 1) == column(r, 2))
   enddo
   is_right = is_right .and. all(got(:, 2 * ranks) == column(ranks - 1, 3))
   call check(is_right, 'every column is that of its rank, the one written again too')
   call f%close(error)
   endsubroutine test_change

   subroutine test_refused(filename)
   !< A compressed dataset there before does not grow in a file of several ranks.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   type(hdf5_dataset)       :: d        !< The dataset.

   if (me == 0) then
      call f%create(filename, error)
      call f%declare('/packed', 0_I8P, [0_I8P], error, max_dims=[HDF5_UNLIMITED], compression=4)
      d = f%dataset('/packed', error)
      call f%append(d, [1_I8P, 2_I8P], error)
      call f%close(error)
   endif
   call MPI_Barrier(MPI_COMM_WORLD)
   call f%open(filename, error, action='readwrite', store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   d = f%dataset('/packed', error)
   if (ranks > 1) then
      call check(error%code == HDF5_ERROR_UNSUPPORTED, 'a compressed dataset there before, refused: '//trim(error%message))
   else
      call check(.not.error%failed(), 'a compressed dataset there before, one rank '//trim(error%message))
   endif
   call f%abandon(error)
   call f%close(error)
   endsubroutine test_refused

   subroutine delete(filename)
   !< Delete a file.
   character(*), intent(in) :: filename !< The file.
   integer                  :: unit     !< Logical unit.
   integer                  :: iostat   !< Status.

   open(newunit=unit, file=filename, status='old', iostat=iostat)
   if (iostat == 0) close(unit, status='delete')
   endsubroutine delete
endprogram hdfor_test_mpi_change

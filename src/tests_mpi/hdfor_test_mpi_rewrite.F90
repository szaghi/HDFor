!< HDFor test: the data of a dataset whose write is started are not written again, and are read as written (szaghi/HDFor#4 5.5).
program hdfor_test_mpi_rewrite
!< HDFor test: the data of a dataset whose write is started are not written again, and are read as written (szaghi/HDFor#4 5.5).
!<
!< Two writes of the same bytes both pending are not ordered by MPI: the second may reach the file first. HDFor never starts
!< one: the data of a declared dataset are written once. Every rank declares three datasets of each rank and starts the write
!< of its own, from one array; then, before `wait`, writes them again from another: at once (the first in place), started (the
!< first copied), and by a box through the handle. Each second write must be refused with HDF5_ERROR_EXISTS, before any byte.
!< Before `wait` each rank reads its first dataset back: the read completes what this rank started, and returns the first
!< values. After `close`, rank 0 reads the file: every dataset holds its first values. With HDFOR_TEST_OUTPUT the file goes to
!< that directory and stays there.
use hdfor
use hdfor_mpi, only : mpi_store
use, intrinsic :: ieee_exceptions, only : ieee_get_halting_mode, ieee_set_halting_mode, ieee_usual
use mpi_f08
use penf, only : I4P, I8P, R8P
implicit none
integer(I8P), parameter   :: N = 2_I8P**22  !< Reals of a dataset (32 MB).
character(*), parameter   :: NAMES(3) = ['in_place', 'started ', 'box     '] !< The datasets of a rank.
character(:), allocatable :: output         !< Directory of the file.
character(:), allocatable :: filename       !< Name of the file.
character(512)            :: argument       !< Value of an environment variable.
logical                   :: is_kept        !< The file stays.
integer                   :: me             !< This rank.
integer                   :: ranks          !< The ranks.
integer(I4P)              :: checks = 0     !< Checks done.
integer(I4P)              :: failures = 0   !< Checks failed.
integer(I4P)              :: all_failures   !< Checks failed, on every rank.
logical                   :: halting(3)     !< The floating-point exceptions that stop the program (debug modes).
real(R8P), allocatable, asynchronous :: first(:) !< The values written first: read in place until `wait`.
real(R8P), allocatable    :: second(:)      !< The values written again.
real(R8P), allocatable    :: y(:)           !< A dataset read.
type(hdf5_file)           :: f              !< The file.
type(hdf5_dataset)        :: d              !< A handle.
type(hdf5_error)          :: error          !< The error.
type(hdf5_error)          :: refused(3)     !< The errors of the writes again.
integer(I8P)              :: i              !< Counter.
integer                   :: r, k           !< Counters.

call ieee_get_halting_mode(ieee_usual, halting) ! the MPI library may divide by zero while it starts (hwloc)
call ieee_set_halting_mode(ieee_usual, .false.)
call MPI_Init
call ieee_set_halting_mode(ieee_usual, halting)
call MPI_Comm_rank(MPI_COMM_WORLD, me)
call MPI_Comm_size(MPI_COMM_WORLD, ranks)
call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
is_kept = argument /= ''
output = ''
if (is_kept) output = trim(argument)//'/'
filename = output//'hdfor_written_mpi_rewrite.h5'
allocate(first(N), second(N), y(N))
do i = 1_I8P, N
   first(i) = value_of(me, i)
   second(i) = -first(i) - 1._R8P
enddo

call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
call check(error%code == HDF5_OK, 'created')
do r = 0, ranks - 1
   do k = 1, size(NAMES)
      call f%declare(path_of(r, k), 0._R8P, [N], error, owner=int(r, I4P))
   enddo
enddo
call check(error%code == HDF5_OK, 'declared')
call f%write(path_of(me, 1), first, error, nonblocking=.true.)
call f%write(path_of(me, 2), first, error, nonblocking=.true., copy=.true.)
call f%write(path_of(me, 3), first, error, nonblocking=.true., copy=.true.)
call check(error%code == HDF5_OK, 'the writes started')

call f%write(path_of(me, 1), second, refused(1))
call check(refused(1)%code == HDF5_ERROR_EXISTS, path_of(me, 1)//', started in place, written again at once: refused')
call f%write(path_of(me, 2), second, refused(2), nonblocking=.true., copy=.true.)
call check(refused(2)%code == HDF5_ERROR_EXISTS, path_of(me, 2)//', started, started again: refused')
d = f%dataset(path_of(me, 3), refused(3))
if (refused(3)%code == HDF5_OK) call f%write(d, second(1:10), refused(3), start=[1_I8P])
call check(refused(3)%code == HDF5_ERROR_EXISTS, path_of(me, 3)//', started, a box written through the handle: refused')

call f%read(path_of(me, 1), y, error) ! before `wait`: the read completes what this rank started
call check(error%code == HDF5_OK .and. all(y == first), path_of(me, 1)//', read before wait: the values started')
call f%wait(error)
call check(error%code == HDF5_OK, 'waited')
call f%close(error)
call check(error%code == HDF5_OK, 'closed')

call MPI_Barrier(MPI_COMM_WORLD)
if (me == 0) then
   call f%open(filename, error)
   call check(error%code == HDF5_OK, 'opened again')
   do r = 0, ranks - 1
      do k = 1, size(NAMES)
         y = 0._R8P
         call f%read(path_of(r, k), y, error)
         call check(error%code == HDF5_OK .and. is_first(r, y), path_of(r, k)//': read again, the values written first')
      enddo
   enddo
   call f%close(error)
endif
call MPI_Barrier(MPI_COMM_WORLD)
if (me == 0 .and. .not.is_kept) then
   open(newunit=r, file=filename, status='old')
   close(r, status='delete')
endif
call MPI_Allreduce(failures, all_failures, 1, MPI_INTEGER, MPI_SUM, MPI_COMM_WORLD)
if (me == 0 .and. all_failures == 0) print '(A,I0,A,I0,A)', 'hdfor_test_mpi_rewrite: ok (', checks, ' checks, ', ranks, ' ranks)'
call MPI_Finalize
if (all_failures > 0) error stop 'hdfor_test_mpi_rewrite: failed'
contains
   subroutine check(passed, what)
   !< Count a check, and tell which one failed.
   logical,      intent(in) :: passed !< The check holds.
   character(*), intent(in) :: what   !< What is checked.

   checks = checks + 1
   if (passed) return
   failures = failures + 1
   print '(A,I0,A)', 'rank ', me, ' failed: '//what
   endsubroutine check

   function path_of(r, k) result(path)
   !< Return the path of a dataset of a rank.
   integer, intent(in)       :: r    !< The rank.
   integer, intent(in)       :: k    !< Which dataset.
   character(:), allocatable :: path !< Its path.
   character(32)             :: text !< The path, padded.

   write(text, '(A,I4.4,A)') '/rank', r, '/'//trim(NAMES(k))
   path = trim(text)
   endfunction path_of

   pure function is_first(r, y) result(is)
   !< Return true if a dataset read holds the values a rank writes first (a loop: an array constructor of 32 MB may be a
   !< temporary on the stack, which ifx keeps at 8 MB).
   integer,   intent(in) :: r    !< The rank.
   real(R8P), intent(in) :: y(:) !< The dataset read.
   logical               :: is   !< It holds them.
   integer(I8P)          :: i    !< Counter.

   is = .true.
   do i = 1_I8P, size(y, kind=I8P)
      if (y(i) /= value_of(r, i)) is = .false.
   enddo
   endfunction is_first

   pure function value_of(r, i) result(v)
   !< Return an element of the values a rank writes first.
   integer,      intent(in) :: r !< The rank.
   integer(I8P), intent(in) :: i !< The element.
   real(R8P)                :: v !< Its value.

   v = real(r, R8P) * 1.e6_R8P + real(i, R8P) * 1.e-3_R8P
   endfunction value_of
endprogram hdfor_test_mpi_rewrite

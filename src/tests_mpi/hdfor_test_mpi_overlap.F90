!< HDFor test: writes that return at once, completed while the ranks compute (szaghi/HDFor#4 5.5).
program hdfor_test_mpi_overlap
!< HDFor test: writes that return at once, completed while the ranks compute (szaghi/HDFor#4 5.5).
!<
!< Every rank declares the datasets of every rank, two of 2**22 reals each, and writes its own: in a first file at once; in a
!< second with `nonblocking=.true.`, MPI reading the array in place (D18 B), then computing as long as the first writes took,
!< then `wait`, the array left as it is until then; in a third with `copy=.true.` too, each rank overwriting its array right
!< after starting the writes (HDFor copied it, D18 A); in a fourth from a strided section, copied whatever is asked, and
!< overwritten at once; in a fifth in place and with no `wait`: `close` completes the writes. Each must be the first file, byte
!< for byte.
!<
!< The time of the writes in place with the computation, against the computation alone, is printed, and that of the writes
!< copied. With HDFOR_TEST_OVERLAP_TIMING the first must be below 1.3 (5.5's gate): a timing in a suite run on a loaded
!< machine is not a check. With HDFOR_TEST_OUTPUT the files go to that directory and stay there.
use hdfor
use hdfor_mpi, only : mpi_store
use, intrinsic :: ieee_exceptions, only : ieee_get_halting_mode, ieee_set_halting_mode, ieee_usual
use mpi_f08
use penf, only : I1P, I4P, I8P, R8P
implicit none
integer(I8P), parameter   :: N = 2_I8P**22  !< Reals of a dataset (32 MB).
integer,      parameter   :: OWNED = 2      !< Datasets of each rank.
integer,      parameter   :: AT_ONCE = 0    !< Written at once.
integer,      parameter   :: IN_PLACE = 1   !< Started, the array read in place.
integer,      parameter   :: COPIED = 2     !< Started, the array copied.
integer,      parameter   :: STRIDED = 3    !< Started from a strided section, copied.
character(:), allocatable :: output         !< Directory of the files.
character(512)            :: argument       !< Value of an environment variable.
logical                   :: is_kept        !< The files stay.
logical                   :: is_timed       !< The overlap is checked, not only printed.
integer                   :: me             !< This rank.
integer                   :: ranks          !< The ranks.
integer(I4P)              :: checks = 0     !< Checks done.
integer(I4P)              :: failures = 0   !< Checks failed.
integer(I4P)              :: all_failures   !< Checks failed, on every rank.
logical                   :: halting(3)     !< The floating-point exceptions that stop the program (debug modes).
real(R8P), allocatable, asynchronous :: x(:,:) !< The datasets of this rank.
real(R8P), allocatable    :: z(:,:,:)       !< The same, every other element of a larger array.
real(R8P)                 :: blocking       !< Time of the writes done at once, the slowest rank.
real(R8P)                 :: alone          !< Time of the computation alone, the slowest rank.
real(R8P)                 :: overlapped     !< Time of the writes started in place, the computation and the wait, the slowest rank.
real(R8P)                 :: copied_t       !< The same, the array copied.
real(R8P)                 :: parts(2) = 0._R8P !< Of the last written, the time to start the writes and the wait, the slowest rank.
real(R8P)                 :: parts_in(2)    !< Those of the writes in place.
integer(I8P)              :: iterations = 0 !< Iterations of the computation, as long as the writes at once.
real(R8P)                 :: unused         !< A time not used.
integer                   :: attempt        !< Counter.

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
call get_environment_variable('HDFOR_TEST_OVERLAP_TIMING', argument)
is_timed = argument /= ''
allocate(x(N, OWNED), z(2, N, OWNED))
call fill(x)
blocking = written(output//'hdfor_written_mpi_overlap_blocking.h5', AT_ONCE, .true.)
iterations = calibrated(blocking)
alone = timed_work(iterations)
do attempt = 1, 3 ! the computation as long as the writes at once, not shorter: a probe can be faster than the whole
   if (alone >= blocking) exit
   iterations = int(real(iterations, R8P) * blocking / max(alone, 1.e-9_R8P) * 1.05_R8P, I8P) + 1_I8P
   alone = timed_work(iterations)
enddo
overlapped = written(output//'hdfor_written_mpi_overlap.h5', IN_PLACE, .true.)
parts_in = parts
call fill(x)
copied_t = written(output//'hdfor_written_mpi_overlap_copy.h5', COPIED, .true.)
call fill(x)
z(1,:,:) = x
z(2,:,:) = 0._R8P
unused = written(output//'hdfor_written_mpi_overlap_strided.h5', STRIDED, .true.)
unused = written(output//'hdfor_written_mpi_overlap_close.h5', IN_PLACE, .false.) ! completed by close: its time says nothing
call compare(output//'hdfor_written_mpi_overlap_blocking.h5', output//'hdfor_written_mpi_overlap.h5', &
             'started in place, computed, waited')
call compare(output//'hdfor_written_mpi_overlap_blocking.h5', output//'hdfor_written_mpi_overlap_copy.h5', &
             'started copied, overwritten, computed, waited')
call compare(output//'hdfor_written_mpi_overlap_blocking.h5', output//'hdfor_written_mpi_overlap_strided.h5', &
             'started from a strided section, overwritten, computed, waited')
call compare(output//'hdfor_written_mpi_overlap_blocking.h5', output//'hdfor_written_mpi_overlap_close.h5', &
             'started in place, completed by close')
if (me == 0) then
   print '(A,F8.4,A,F8.4,A)', 'hdfor_test_mpi_overlap: writes at once ', blocking, ' s; computation ', alone, ' s'
   print '(A,F8.4,A,F8.4,A,F8.4,A,F6.3)', 'hdfor_test_mpi_overlap: in place: writes started ', parts_in(1), &
         ' s + computation + wait ', parts_in(2), ' s = ', overlapped, ' s; ratio ', overlapped / max(alone, 1.e-9_R8P)
   print '(A,F8.4,A,F6.3)', 'hdfor_test_mpi_overlap: copied: writes started, computation and wait ', copied_t, &
         ' s; ratio ', copied_t / max(alone, 1.e-9_R8P)
endif
if (is_timed) call check(overlapped < 1.3_R8P * alone, 'the writes in place overlap the computation (ratio below 1.3)')
call delete(output//'hdfor_written_mpi_overlap_blocking.h5')
call delete(output//'hdfor_written_mpi_overlap.h5')
call delete(output//'hdfor_written_mpi_overlap_copy.h5')
call delete(output//'hdfor_written_mpi_overlap_strided.h5')
call delete(output//'hdfor_written_mpi_overlap_close.h5')
call MPI_Allreduce(failures, all_failures, 1, MPI_INTEGER, MPI_SUM, MPI_COMM_WORLD)
if (me == 0 .and. all_failures == 0) print '(A,I0,A,I0,A)', 'hdfor_test_mpi_overlap: ok (', checks, ' checks, ', ranks, ' ranks)'
call MPI_Finalize
if (all_failures > 0) error stop 'hdfor_test_mpi_overlap: failed'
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

   subroutine delete(filename)
   !< Delete a file, unless the files are to stay. Rank 0 does it.
   character(*), intent(in) :: filename !< Its name.
   integer(I4P)             :: unit     !< Logical unit.

   call MPI_Barrier(MPI_COMM_WORLD)
   if (is_kept .or. me /= 0) return
   open(newunit=unit, file=filename, status='old')
   close(unit, status='delete')
   endsubroutine delete

   subroutine fill(y)
   !< The values of the datasets of this rank: each element its own.
   real(R8P), intent(out) :: y(:,:) !< The datasets.
   integer(I8P)           :: i      !< Counter.
   integer                :: d      !< Counter.

   do d = 1, OWNED
      do i = 1_I8P, N
         y(i,d) = real(me, R8P) * 1.e6_R8P + real(d, R8P) * 1.e3_R8P + real(i, R8P) * 1.e-3_R8P
      enddo
   enddo
   endsubroutine fill

   function path_of(r, d) result(path)
   !< Return the path of a dataset of a rank.
   integer, intent(in) :: r, d !< The rank and the dataset.
   character(32)       :: path !< Its path.

   write(path, '(A,I4.4,A,I1)') '/rank', r, '/d', d
   endfunction path_of

   function written(filename, how, waits) result(t)
   !< Write the file: every rank declares every dataset, writes its own; return the time of the writes (and, if they are only
   !< started, of the computation and the wait), the slowest rank. Started writes are left to `close` unless `waits`. Copied
   !< arrays are overwritten right after the writes start; an array read in place is left as it is until they are complete.
   character(*), intent(in) :: filename    !< Name of the file.
   integer,      intent(in) :: how         !< AT_ONCE, IN_PLACE, COPIED or STRIDED.
   logical,      intent(in) :: waits       !< Started writes are completed by `wait`, not by `close`.
   real(R8P)                :: t           !< The time.
   type(hdf5_file)          :: f           !< The file.
   type(hdf5_error)         :: error       !< The error.
   real(R8P)                :: mine        !< The time of this rank.
   real(R8P)                :: dummy       !< The result of the computation.
   real(R8P)                :: started     !< Time to start the writes.
   real(R8P)                :: t_wait      !< Time of the wait.
   integer                  :: r, d        !< Counters.

   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call check(error%code == HDF5_OK, filename//': created')
   do r = 0, ranks - 1
      do d = 1, OWNED
         call f%declare(trim(path_of(r, d)), 0._R8P, [N], error, owner=int(r, I4P))
      enddo
   enddo
   call check(error%code == HDF5_OK, filename//': declared')
   call MPI_Barrier(MPI_COMM_WORLD)
   mine = MPI_Wtime()
   do d = 1, OWNED
      select case (how)
      case (AT_ONCE)
         call f%write(trim(path_of(me, d)), x(:,d), error)
      case (IN_PLACE)
         call f%write(trim(path_of(me, d)), x(:,d), error, nonblocking=.true.)
      case (COPIED)
         call f%write(trim(path_of(me, d)), x(:,d), error, nonblocking=.true., copy=.true.)
      case (STRIDED)
         call f%write(trim(path_of(me, d)), z(1,:,d), error, nonblocking=.true.)
      endselect
      call check(error%code == HDF5_OK, filename//': '//trim(path_of(me, d))//' written')
   enddo
   if (how /= AT_ONCE) then
      started = MPI_Wtime() - mine
      if (how == COPIED) x = -1._R8P ! HDFor copied the values: the file must not see this
      if (how == STRIDED) z = -1._R8P
      if (waits) then
         dummy = work(iterations)
         t_wait = MPI_Wtime()
         call f%wait(error)
         t_wait = MPI_Wtime() - t_wait
         call check(error%code == HDF5_OK, filename//': waited')
         if (dummy < -1._R8P) print *, dummy ! the computation is used
         call MPI_Allreduce([started, t_wait], parts, 2, MPI_DOUBLE_PRECISION, MPI_MAX, MPI_COMM_WORLD)
      endif
   endif
   mine = MPI_Wtime() - mine
   call f%close(error)
   if (how == IN_PLACE) x = -1._R8P ! complete: the array is the caller's again
   call check(error%code == HDF5_OK, filename//': closed')
   call MPI_Allreduce(mine, t, 1, MPI_DOUBLE_PRECISION, MPI_MAX, MPI_COMM_WORLD)
   endfunction written

   function work(n) result(s)
   !< The computation: n iterations that do not touch memory.
   integer(I8P), intent(in) :: n !< Iterations.
   real(R8P)                :: s !< A result, so that the computation is not left out.
   integer(I8P)             :: k !< Counter.

   s = 0._R8P
   do k = 1_I8P, n
      s = s + sin(real(k, R8P) * 1.e-6_R8P)
   enddo
   endfunction work

   function calibrated(t) result(n)
   !< Return the iterations of the computation that take t seconds on this rank, the most over the ranks.
   real(R8P), intent(in) :: t     !< The time.
   integer(I8P)          :: n     !< The iterations.
   integer(I8P)          :: probe !< Iterations of a probe.
   real(R8P)             :: s     !< Its time.
   real(R8P)             :: dummy !< Its result.

   probe = 10000000_I8P
   s = MPI_Wtime()
   dummy = work(probe)
   s = MPI_Wtime() - s
   if (dummy < -1._R8P) print *, dummy
   n = max(1_I8P, int(t / max(s, 1.e-9_R8P) * real(probe, R8P), I8P))
   call MPI_Allreduce(MPI_IN_PLACE, n, 1, MPI_INTEGER8, MPI_MAX, MPI_COMM_WORLD)
   endfunction calibrated

   function timed_work(n) result(t)
   !< Return the time of the computation alone, the slowest rank.
   integer(I8P), intent(in) :: n     !< Iterations.
   real(R8P)                :: t     !< The time.
   real(R8P)                :: mine  !< The time of this rank.
   real(R8P)                :: dummy !< Its result.

   call MPI_Barrier(MPI_COMM_WORLD)
   mine = MPI_Wtime()
   dummy = work(n)
   mine = MPI_Wtime() - mine
   if (dummy < -1._R8P) print *, dummy
   call MPI_Allreduce(mine, t, 1, MPI_DOUBLE_PRECISION, MPI_MAX, MPI_COMM_WORLD)
   endfunction timed_work

   subroutine compare(one, other, what)
   !< Check, on rank 0, that two files are the same, byte for byte.
   character(*), intent(in)  :: one, other !< Their names.
   character(*), intent(in)  :: what       !< How the second was written.
   integer(I1P), allocatable :: a(:), b(:) !< Their bytes.
   integer(I4P)              :: unit       !< Logical unit.
   integer(I8P)              :: na, nb     !< Their sizes.
   logical                   :: same       !< They are the same.

   call MPI_Barrier(MPI_COMM_WORLD)
   if (me /= 0) return
   inquire(file=one, size=na)
   inquire(file=other, size=nb)
   same = na == nb .and. na > 0_I8P
   if (same) then
      allocate(a(na), b(nb))
      open(newunit=unit, file=one, access='stream', form='unformatted', status='old', action='read')
      read(unit) a
      close(unit)
      open(newunit=unit, file=other, access='stream', form='unformatted', status='old', action='read')
      read(unit) b
      close(unit)
      same = all(a == b)
   endif
   call check(same, what//': the file is the one written at once, byte for byte')
   endsubroutine compare
endprogram hdfor_test_mpi_overlap

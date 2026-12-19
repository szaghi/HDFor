!< HDFor test: shared datasets, every rank writing its box together (szaghi/HDFor#4, step 2.7).
program hdfor_test_mpi_shared
!< HDFor test: shared datasets, every rank writing its box together (szaghi/HDFor#4, step 2.7).
!<
!< A grid of 13 x 11 x 13 cut among the ranks unevenly (the cuts at 13 r**2 / ranks**2: rank 0 has nothing when there are
!< several), along its slowest dimension (long runs of the file) and along its fastest (many short runs). Every rank declares
!< the datasets shared, then writes its box through the handle, together. The file must be, byte by byte, the one rank 0
!< writes alone through a file of the system, with the same calls. A box refused on one rank (outside the dataset) is an
!< error there, and the others write theirs; a shared dataset compressed that grows, with an owner, or written whole, is refused.
!<
!< A time series of the grid: a shared dataset that grows, 10 steps appended by every rank, each its slab (`append(...,
!< start=)`), flushed after each; the file again that of one process, byte by byte.
!<
!< With HDFOR_TEST_OUTPUT the files go to that directory and stay there, for scripts/judge.py.
use hdfor
use hdfor_mpi, only : mpi_store
use, intrinsic :: ieee_exceptions, only : ieee_get_halting_mode, ieee_set_halting_mode, ieee_usual
use mpi_f08
use penf, only : I1P, I4P, I8P, R8P
implicit none
integer(I8P), parameter   :: N(3) = [13_I8P, 11_I8P, 13_I8P] !< The grid.
character(:), allocatable :: output       !< Directory of the files.
character(512)            :: argument     !< Value of an environment variable.
logical                   :: is_kept      !< The files stay.
integer                   :: me           !< This rank.
integer                   :: ranks        !< The ranks.
integer(I4P)              :: checks = 0   !< Checks done.
integer(I4P)              :: failures = 0 !< Checks failed.
integer(I4P)              :: all_failures !< Checks failed, on every rank.
logical                   :: halting(3)   !< The floating-point exceptions that stop the program (debug modes).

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
call test_shared(output//'hdfor_written_mpi_shared.h5', output//'hdfor_written_mpi_shared_alone.h5')
call test_refused(output//'hdfor_written_mpi_shared_refused.h5')
call test_grow(output//'hdfor_written_mpi_shared_steps.h5', output//'hdfor_written_mpi_shared_steps_alone.h5')
call MPI_Allreduce(failures, all_failures, 1, MPI_INTEGER, MPI_SUM, MPI_COMM_WORLD)
if (me == 0 .and. all_failures == 0) print '(A,I0,A,I0,A)', 'hdfor_test_mpi_shared: ok (', checks, ' checks, ', ranks, &
                                              ' ranks)'
call MPI_Finalize
if (all_failures > 0) error stop 'hdfor_test_mpi_shared: failed'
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

   pure function cut(r, of, along) result(c)
   !< Return the first element (from 0) of the part of a rank, along a dimension: the cuts at along r**2 / of**2.
   integer,      intent(in) :: r     !< The rank, or the ranks for the end.
   integer,      intent(in) :: of    !< The ranks.
   integer(I8P), intent(in) :: along !< Elements of the dimension.
   integer(I8P)             :: c     !< Its first element.

   c = along * int(r, I8P)**2 / int(of, I8P)**2
   endfunction cut

   elemental function value_of(i, j, k) result(v)
   !< Return the value of a point of the grid, from 1.
   integer(I8P), intent(in) :: i, j, k !< The point.
   real(R8P)                :: v       !< Its value.

   v = real(i, R8P) + 100._R8P * real(j, R8P) + 10000._R8P * real(k, R8P) + 0.25_R8P
   endfunction value_of

   subroutine box_values(first, count, x)
   !< Return the values of a box of the grid.
   integer(I8P), intent(in)               :: first(3) !< Its first point, from 1.
   integer(I8P), intent(in)               :: count(3) !< Its points, each way.
   real(R8P), allocatable, intent(out)    :: x(:,:,:) !< Its values.
   integer(I8P)                           :: i, j, k  !< Counters.

   allocate(x(count(1),count(2),count(3)))
   do k = 1, count(3)
      do j = 1, count(2)
         do i = 1, count(1)
            x(i,j,k) = value_of(first(1) + i - 1, first(2) + j - 1, first(3) + k - 1)
         enddo
      enddo
   enddo
   endsubroutine box_values

   subroutine write_grid(f, of, part)
   !< Declare the grid shared, cut two ways, and write the parts of the ranks given.
   type(hdf5_file), intent(inout) :: f        !< The file.
   integer,         intent(in)    :: of       !< The ranks the grid is cut among.
   integer,         intent(in)    :: part(:)  !< The parts this process writes, one call each.
   type(hdf5_dataset)             :: d        !< A handle.
   type(hdf5_error)               :: error    !< The error.
   real(R8P), allocatable         :: x(:,:,:) !< A box.
   integer(I8P)                   :: first(3), count(3) !< A box.
   integer                        :: p, q     !< Counters.
   logical                        :: is_right !< Every write goes.

   call f%create_group('/grid', error)
   call f%write('/grid', [N(1), N(2), N(3)], error, attribute='dims')
   call f%declare('/grid/z_slabs', 0._R8P, N, error, shared=.true.)
   call f%declare('/grid/x_slabs', 0._R8P, N, error, shared=.true.)
   call f%declare('/grid/rank', 0_I4P, N, error, shared=.true.)
   is_right = .not.error%failed()
   do p = 1, size(part)
      d = f%dataset('/grid/z_slabs', error)
      first = [1_I8P, 1_I8P, cut(part(p), of, N(3)) + 1_I8P]
      count = [N(1), N(2), cut(part(p) + 1, of, N(3)) - cut(part(p), of, N(3))]
      call box_values(first, count, x)
      call f%write(d, x, error, start=first)
      is_right = is_right .and. .not.error%failed()
      d = f%dataset('/grid/rank', error)
      call f%write(d, reshape([(int(part(p), I4P), q=1, int(product(count)))], count), error, start=first)
      is_right = is_right .and. .not.error%failed()
      d = f%dataset('/grid/x_slabs', error)
      first = [cut(part(p), of, N(1)) + 1_I8P, 1_I8P, 1_I8P]
      count = [cut(part(p) + 1, of, N(1)) - cut(part(p), of, N(1)), N(2), N(3)]
      call box_values(first, count, x)
      call f%write(d, x, error, start=first)
      is_right = is_right .and. .not.error%failed()
   enddo
   call check(is_right, 'the parts written '//trim(error%message))
   endsubroutine write_grid

   subroutine test_shared(filename, alone)
   !< The grid written by every rank, then by rank 0 alone; the two files the same, byte by byte; the values read back.
   character(*), intent(in)  :: filename !< The file of the ranks.
   character(*), intent(in)  :: alone    !< The file of rank 0 alone.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   real(R8P), allocatable    :: grid(:,:,:), expected(:,:,:) !< The grid read, and as it is.
   integer(I4P), allocatable :: owner(:,:,:) !< The rank of each point.
   integer(I8P), allocatable :: dims(:)  !< The dimensions, an attribute.
   integer                   :: r        !< Counter.

   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call write_grid(f, ranks, [me])
   ! read while it is written: every rank its own part, through the image of the file (2.8)
   call f%read_allocatable('/grid/rank', owner, error)
   call check(.not.error%failed() .and. all(shape(owner) == N), 'the grid read while written '//trim(error%message))
   if (all(shape(owner) == N)) call check(all(owner(:,:,cut(me, ranks, N(3))+1:cut(me + 1, ranks, N(3))) == me), &
                                          'its own part of the grid, read while written')
   call f%read_allocatable('/grid', dims, error, attribute='dims')
   call check(.not.error%failed() .and. all(dims == N), 'an attribute, read while written '//trim(error%message))
   call f%close(error)
   call check(.not.error%failed(), 'closed '//trim(error%message))
   if (me == 0) then
      call f%create(alone, error)
      call write_grid(f, ranks, [(r, r=0, ranks - 1)])
      call f%close(error)
      call check(.not.error%failed(), 'written alone '//trim(error%message))
      call check(same_bytes(filename, alone), 'the file of the ranks is that of one process, byte by byte')
      call f%open(filename, error)
      call box_values([1_I8P, 1_I8P, 1_I8P], N, expected)
      call f%read_allocatable('/grid/z_slabs', grid, error)
      call check(.not.error%failed() .and. all(grid == expected), 'the slabs along z read back')
      call f%read_allocatable('/grid/x_slabs', grid, error)
      call check(.not.error%failed() .and. all(grid == expected), 'the slabs along x read back')
      call f%read_allocatable('/grid/rank', owner, error)
      call check(.not.error%failed() .and. owner(1,1,N(3)) == ranks - 1, 'the rank of each point')
      call f%close(error)
   endif
   call delete(filename)
   call delete(alone)
   endsubroutine test_shared

   subroutine test_refused(filename)
   !< A box outside the dataset on one rank: an error there, the others write; a shared dataset compressed that grows, with an
   !< owner, or written whole: refused.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_dataset)       :: d        !< A handle.
   type(hdf5_error)         :: error    !< The error.
   integer(I4P)             :: x(2)     !< A box.
   integer(I4P)             :: y(2*ranks) !< The dataset read back.
   integer                  :: r        !< Counter.

   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call f%declare('/line', 0_I4P, [int(2 * ranks, I8P)], error, shared=.true.)
   x = [me + 1, me + 1]
   d = f%dataset('/line', error)
   if (me == ranks - 1 .and. ranks > 1) then
      call f%write(d, x, error, start=[int(2 * ranks, I8P)]) ! one element out
      call check(error%code == HDF5_ERROR_SHAPE, 'a box outside the dataset, on one rank: '//trim(error%message))
   else
      call f%write(d, x, error, start=[int(2 * me + 1, I8P)])
      call check(.not.error%failed(), 'the others write '//trim(error%message))
   endif
   call f%write('/line', x, error)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'a shared dataset written whole: '//trim(error%message))
   call f%close(error)
   call check(.not.error%failed(), 'closed after a box refused '//trim(error%message))
   if (me == 0) then
      call f%open(filename, error)
      call f%read('/line', y, error)
      do r = 0, ranks - 1
         if (r == ranks - 1 .and. ranks > 1) then
            call check(all(y(2*r+1:2*r+2) == 0_I4P), 'the box refused is not written')
         else
            call check(all(y(2*r+1:2*r+2) == r + 1), 'the box of a rank written')
         endif
      enddo
      call f%close(error)
   endif
   call delete(filename)
   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL)) ! a declaration refused: the file is not finished
   call f%declare('/packed', 0_I4P, [int(2 * ranks, I8P)], error, shared=.true., compression=6_I4P, &
                  max_dims=[HDF5_UNLIMITED])
   call check(error%code == HDF5_ERROR_UNSUPPORTED, 'a shared dataset compressed that grows: '//trim(error%message))
   call f%declare('/owned', 0_I4P, [2_I8P], error, shared=.true., owner=0_I4P)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'a shared dataset with an owner: '//trim(error%message))
   call f%close(error)
   call check(error%failed(), 'a declaration refused: the file not finished, on every rank')
   call delete(filename)
   endsubroutine test_refused

   subroutine write_steps(f, of, part)
   !< Declare the series shared and append 10 steps, the parts of the ranks given; flush after each step.
   type(hdf5_file), intent(inout) :: f        !< The file.
   integer,         intent(in)    :: of       !< The ranks the grid is cut among.
   integer,         intent(in)    :: part(:)  !< The parts this process appends, one call each.
   type(hdf5_dataset)             :: d        !< The handle.
   type(hdf5_error)               :: error    !< The error.
   real(R8P), allocatable         :: x(:,:,:) !< A slab of a step.
   integer(I8P)                   :: first(3), count(3) !< A slab.
   integer                        :: s, p     !< Counters.
   logical                        :: is_right !< Every step goes.

   call f%declare('/series/pressure', 0._R8P, [N(1), N(2), N(3), 0_I8P], error, shared=.true., &
                  max_dims=[N(1), N(2), N(3), HDF5_UNLIMITED])
   is_right = .not.error%failed()
   d = f%dataset('/series/pressure', error)
   do s = 1, 10
      do p = 1, size(part)
         first = [1_I8P, 1_I8P, cut(part(p), of, N(3)) + 1_I8P]
         count = [N(1), N(2), cut(part(p) + 1, of, N(3)) - cut(part(p), of, N(3))]
         call box_values(first, count, x)
         x = x + real(s, R8P) * 1.e6_R8P
         if (p == 1) then
            call f%append(d, x, error, start=first)            ! the dataset grows by a step, every rank its slab
         else
            call f%write(d, x, error, start=[first, int(s, I8P)]) ! one process alone: the other slabs of the step
         endif
         is_right = is_right .and. .not.error%failed()
      enddo
      call f%flush(error)
      is_right = is_right .and. .not.error%failed()
   enddo
   call check(is_right, 'the steps appended '//trim(error%message))
   endsubroutine write_steps

   subroutine test_grow(filename, alone)
   !< The series written by every rank, then by rank 0 alone: the same bytes; the values read back.
   character(*), intent(in) :: filename !< The file of the ranks.
   character(*), intent(in) :: alone    !< The file of rank 0 alone.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   real(R8P), allocatable   :: series(:,:,:,:), expected(:,:,:) !< The series read, and a step as it is.
   integer                  :: r, s     !< Counters.
   logical                  :: is_right !< Every step is right.

   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call write_steps(f, ranks, [me])
   call f%close(error)
   call check(.not.error%failed(), 'the series closed '//trim(error%message))
   if (me == 0) then
      call f%create(alone, error)
      call write_steps(f, ranks, [(r, r=0, ranks - 1)])
      call f%close(error)
      call check(same_bytes(filename, alone), 'the series of the ranks is that of one process, byte by byte')
      call f%open(filename, error)
      call f%read_allocatable('/series/pressure', series, error)
      is_right = .not.error%failed() .and. allocated(series)
      if (is_right) is_right = all(shape(series) == [int(N), 10])
      call box_values([1_I8P, 1_I8P, 1_I8P], N, expected)
      if (is_right) then
         do s = 1, 10
            is_right = is_right .and. all(series(:,:,:,s) == expected + real(s, R8P) * 1.e6_R8P)
         enddo
      endif
      call check(is_right, 'the 10 steps read back '//trim(error%message))
      call f%close(error)
   endif
   call delete(filename)
   call delete(alone)
   endsubroutine test_grow

   function same_bytes(a, b) result(is_same)
   !< Return true if two files have the same bytes.
   character(*), intent(in)  :: a, b     !< The files.
   logical                   :: is_same  !< They have.
   integer(I1P), allocatable :: x(:), y(:) !< Their bytes.
   integer                   :: unit     !< Logical unit.
   integer(I8P)              :: m, n     !< Their sizes.

   inquire(file=a, size=m)
   inquire(file=b, size=n)
   is_same = m == n .and. m > 0
   if (.not.is_same) then
      print '(A,I0,A,I0)', 'sizes: ', m, ' and ', n
      return
   endif
   allocate(x(m), y(n))
   open(newunit=unit, file=a, access='stream', form='unformatted', status='old', action='read')
   read(unit) x
   close(unit)
   open(newunit=unit, file=b, access='stream', form='unformatted', status='old', action='read')
   read(unit) y
   close(unit)
   is_same = all(x == y)
   endfunction same_bytes
endprogram hdfor_test_mpi_shared

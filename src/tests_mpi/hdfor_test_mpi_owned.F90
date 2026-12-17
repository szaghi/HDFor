!< HDFor test: one file written by all the ranks, each dataset by its owner.
program hdfor_test_mpi_owned
!< HDFor test: one file written by all the ranks, each dataset by its owner.
!<
!< Every rank declares the datasets of every rank; each writes its own. The file must hold, value by value and bit by bit, what
!< the ranks write each in a file of its own. A write by a rank that does not own the dataset, and a declaration that differs on
!< one rank, must be an error on every rank, within 10 s. Rank 0 owns no block: a rank with nothing to write.
!<
!< With HDFOR_TEST_OUTPUT the files go to that directory and stay there, for scripts/judge.py; with HDFOR_TEST_LARGE the ranks
!< also write a file above 4 GB, with no copy of their data (their peak memory is checked).
use hdfor
use hdfor_mpi, only : mpi_store
use, intrinsic :: ieee_exceptions, only : ieee_get_halting_mode, ieee_set_halting_mode, ieee_usual
use mpi_f08
use penf, only : I4P, I8P, R8P
implicit none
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
call test_owned(output//'hdfor_written_mpi_owned.h5')
if (ranks > 1) call test_wrong_owner(output//'hdfor_written_mpi_wrong_owner.h5')
if (ranks > 1) call test_mismatch(output//'hdfor_written_mpi_mismatch.h5')
call get_environment_variable('HDFOR_TEST_LARGE', argument)
if (argument /= '') call test_large(output//'hdfor_written_mpi_large.h5')
call MPI_Allreduce(failures, all_failures, 1, MPI_INTEGER, MPI_SUM, MPI_COMM_WORLD)
if (me == 0 .and. all_failures == 0) print '(A,I0,A,I0,A)', 'hdfor_test_mpi_owned: ok (', checks, ' checks, ', ranks, ' ranks)'
call MPI_Finalize
if (all_failures > 0) error stop 'hdfor_test_mpi_owned: failed'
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

   pure function owner_of(r) result(owns)
   !< Return the blocks of a rank: none for rank 0 when there are several ranks.
   integer, intent(in) :: r    !< The rank.
   integer             :: owns !< Its blocks.

   owns = 3
   if (ranks > 1 .and. r == 0) owns = 0
   endfunction owner_of

   function block_path(r, b, field) result(path)
   !< Return the path of a field of a block.
   integer,      intent(in)  :: r, b  !< The rank and the block.
   character(*), intent(in)  :: field !< The field.
   character(:), allocatable :: path  !< Its path.
   character(32)             :: buffer !< Room for the path.

   write(buffer, '(A,I0,A,I0,A)') '/rank_', r, '/block_', b, '/'
   path = trim(buffer)//field
   endfunction block_path

   subroutine block_data(r, b, p, id)
   !< Return the fields of a block: their shapes differ from block to block.
   integer,                   intent(in)  :: r, b  !< The rank and the block.
   real(R8P),    allocatable, intent(out) :: p(:,:,:) !< A field of reals.
   integer(I4P), allocatable, intent(out) :: id(:,:)  !< A field of integers.
   integer                                :: i        !< Counter.

   allocate(p(4+r, 3+b, 2), id(4+r, 3+b))
   p = reshape([(sin(real(r * 1000 + b * 100 + i, R8P)), i=1, size(p))], shape(p))
   id = reshape([(r * 1000 + b * 100 + i, i=1, size(id))], shape(id))
   endsubroutine block_data

   subroutine test_owned(filename)
   !< Every rank declares every block, writes its own; the file is the files of the ranks put together.
   character(*), intent(in)  :: filename  !< Name of the file.
   type(hdf5_file)           :: f, g      !< The file of all the ranks, the file of one.
   type(hdf5_error)          :: error     !< The error.
   real(R8P),    allocatable :: p(:,:,:), p_(:,:,:), q_(:,:,:) !< A field of reals: written, read from both files.
   integer(I4P), allocatable :: id(:,:), id_(:,:), jd_(:,:)    !< A field of integers: written, read from both files.
   integer(I8P), allocatable :: info_(:)  !< The blocks of each rank, read.
   character(64)             :: own       !< Name of the file of a rank.
   integer                   :: r, b      !< Counters.

   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call check(error%code == HDF5_OK, filename//': created by every rank')
   call f%declare('/info', 0_I8P, [int(ranks, I8P)], error)
   call f%write('/info', int(ranks, I4P), error, attribute='ranks')
   do r = 0, ranks - 1
      do b = 1, owner_of(r)
         call block_data(r, b, p, id)
         call f%declare(block_path(r, b, 'p'), 0._R8P, shape(p, kind=I8P), error, owner=int(r, I4P))
         call f%declare(block_path(r, b, 'id'), 0_I4P, shape(id, kind=I8P), error, owner=int(r, I4P))
      enddo
   enddo
   call check(error%code == HDF5_OK, filename//': every block declared')
   do b = 1, owner_of(me) ! the fields in an order the declarations do not follow
      call block_data(me, b, p, id)
      call f%write(block_path(me, b, 'id'), id, error)
      call check(error%code == HDF5_OK, filename//': '//block_path(me, b, 'id')//' written by its owner')
      call f%write(block_path(me, b, 'p'), p, error)
      call check(error%code == HDF5_OK, filename//': '//block_path(me, b, 'p')//' written by its owner')
   enddo
   if (me == 0) call f%write('/info', [(int(owner_of(r), I8P), r=0, ranks-1)], error)
   call f%close(error)
   call check(error%code == HDF5_OK, filename//': closed by every rank')
   write(own, '(A,I0,A)') 'hdfor_written_mpi_rank_', me, '.h5'
   call g%create(output//trim(own), error) ! the file of this rank alone, with the same data
   do b = 1, owner_of(me)
      call block_data(me, b, p, id)
      call g%write(block_path(me, b, 'p'), p, error)
      call g%write(block_path(me, b, 'id'), id, error)
   enddo
   call g%close(error)
   call MPI_Barrier(MPI_COMM_WORLD)
   if (me == 0) then
      call f%open(filename, error)
      call check(error%code == HDF5_OK, filename//': read')
      call f%read_allocatable('/info', info_, error)
      call check(error%code == HDF5_OK .and. size(info_) == ranks, filename//': the table of the blocks')
      do r = 0, ranks - 1
         write(own, '(A,I0,A)') 'hdfor_written_mpi_rank_', r, '.h5'
         call g%open(output//trim(own), error)
         do b = 1, owner_of(r)
            call f%read_allocatable(block_path(r, b, 'p'), p_, error)
            call g%read_allocatable(block_path(r, b, 'p'), q_, error)
            call check(error%code == HDF5_OK .and. all(transfer(p_, 0_I8P, size(p_)) == transfer(q_, 0_I8P, size(q_))), &
                       filename//': '//block_path(r, b, 'p')//' equal, bit by bit, to the file of its rank')
            call f%read_allocatable(block_path(r, b, 'id'), id_, error)
            call g%read_allocatable(block_path(r, b, 'id'), jd_, error)
            call check(error%code == HDF5_OK .and. all(id_ == jd_), &
                       filename//': '//block_path(r, b, 'id')//' equal to the file of its rank')
         enddo
         call g%close
      enddo
      call f%close
   endif
   call delete(filename)
   do r = 0, ranks - 1
      write(own, '(A,I0,A)') 'hdfor_written_mpi_rank_', r, '.h5'
      call delete(output//trim(own))
   enddo
   endsubroutine test_owned

   subroutine test_wrong_owner(filename)
   !< A rank writes a dataset it does not own: refused there, before any byte; the file stays sound, and `close` succeeds.
   character(*), intent(in) :: filename !< Name of the file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   real(R8P)                :: x(8)     !< The data.
   real(R8P)                :: start    !< When the test starts.

   x = 1._R8P
   start = MPI_Wtime()
   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call f%declare('/x', 0._R8P, [8_I8P], error, owner=1_I4P)
   if (me == 0) then
      call f%write('/x', x, error)
      call check(error%code == HDF5_ERROR_ARGUMENT, filename//': a write by a rank that does not own the dataset refused')
   endif
   if (me == 1) call f%write('/x', x, error)
   call f%close(error)
   call check(error%code == HDF5_OK, filename//': a write refused leaves the file sound: '//trim(error%message))
   call check(MPI_Wtime() - start < 10._R8P, filename//': within 10 s')
   call delete(filename)
   endsubroutine test_wrong_owner

   subroutine test_mismatch(filename)
   !< The last rank declares one more dataset: an error on every rank at `close`, within 10 s.
   character(*), intent(in) :: filename !< Name of the file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   real(R8P)                :: start    !< When the test starts.

   start = MPI_Wtime()
   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call f%declare('/x', 0._R8P, [8_I8P], error)
   if (me == ranks - 1) call f%declare('/extra', 0._R8P, [8_I8P], error)
   call f%close(error)
   call check(error%code == HDF5_ERROR_STATE, filename//': close fails on every rank when the declarations differ')
   call check(MPI_Wtime() - start < 10._R8P, filename//': within 10 s')
   call delete(filename)
   endsubroutine test_mismatch

   subroutine test_large(filename)
   !< A file above 4 GB: 18 datasets of 256 MiB, owned in turn by the ranks, each written from one array. The peak memory of a rank
   !< stays below two datasets: the array and the MPI library, no copy.
   character(*), intent(in)  :: filename !< Name of the file.
   integer(I8P), parameter   :: N = 33554432_I8P !< Numbers of a dataset: 256 MiB.
   integer,      parameter   :: DATASETS = 18    !< Datasets: 4.5 GiB.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   real(R8P),    allocatable :: x(:)     !< The data of a dataset.
   real(R8P),    allocatable :: x_(:)    !< The data, read.
   character(32)             :: path     !< Path of a dataset.
   integer(I8P)              :: i        !< Counter.
   integer                   :: d        !< Counter.

   allocate(x(N))
   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   do d = 1, DATASETS
      write(path, '(A,I0)') '/large_', d
      call f%declare(trim(path), 0._R8P, [N], error, owner=int(mod(d, ranks), I4P))
   enddo
   do d = 1, DATASETS
      if (mod(d, ranks) /= me) cycle
      write(path, '(A,I0)') '/large_', d
      do i = 1_I8P, N ! a loop, not an array constructor: no temporary of the size of the data
         x(i) = real(d, R8P) * 1.e9_R8P + real(i, R8P)
      enddo
      call f%write(trim(path), x, error)
   enddo
   call f%close(error)
   call check(error%code == HDF5_OK, filename//': a file above 4 GB closed')
   call check(peak_memory() < 2_I8P * N * 8_I8P, filename//': no copy of the data kept (peak memory below 2 datasets)')
   deallocate(x)
   call MPI_Barrier(MPI_COMM_WORLD)
   if (me == 0) then
      call f%open(filename, error)
      do d = 1, DATASETS
         write(path, '(A,I0)') '/large_', d
         call f%read_allocatable(trim(path), x_, error)
         call check(error%code == HDF5_OK .and. size(x_, kind=I8P) == N .and. &
                    x_(1) == real(d, R8P) * 1.e9_R8P + 1._R8P .and. x_(N) == real(d, R8P) * 1.e9_R8P + real(N, R8P), &
                    filename//': '//trim(path)//' read back above 4 GB')
      enddo
      call f%close
   endif
   call delete(filename)
   endsubroutine test_large

   function peak_memory() result(bytes)
   !< Return the peak resident memory of this process (Linux), bytes; 0 where it is not known.
   integer(I8P)   :: bytes  !< The peak.
   character(256) :: line   !< A line of /proc/self/status.
   integer        :: unit   !< Logical unit.
   integer        :: status !< Status of a read.

   bytes = 0_I8P
   open(newunit=unit, file='/proc/self/status', status='old', action='read', iostat=status)
   if (status /= 0) return
   do
      read(unit, '(A)', iostat=status) line
      if (status /= 0) exit
      if (line(1:6) == 'VmHWM:') then
         read(line(7:), *) bytes
         bytes = bytes * 1024_I8P
         exit
      endif
   enddo
   close(unit)
   endfunction peak_memory
endprogram hdfor_test_mpi_owned

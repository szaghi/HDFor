!< HDFor test: compressed datasets in one file written by all the ranks, each by its owner.
program hdfor_test_mpi_deflate
!< HDFor test: compressed datasets in one file written by all the ranks, each by its owner.
!<
!< Every rank declares every dataset compressed; each owner compresses its own and keeps the chunks until `flush` or `close`,
!< where the sizes go round and every rank places them the same way. The file must read, bit by bit, as the same datasets written
!< without compression, and be the size of the compressed files of the ranks put together, within 1 %. A compressed dataset that
!< its owner never writes must be an error on every rank at `close`.
!<
!< With HDFOR_TEST_OUTPUT the files go to that directory and stay there, for scripts/judge.py; with HDFOR_TEST_LARGE the ranks
!< also write 6 datasets of 256 MiB, and a rank must keep no more than its chunks compressed (its peak memory is checked).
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
call test_deflate(output//'hdfor_written_mpi_deflate')
call test_not_written(output//'hdfor_written_mpi_deflate_not_written.h5')
call get_environment_variable('HDFOR_TEST_LARGE', argument)
if (argument /= '') call test_large(output//'hdfor_written_mpi_deflate_large.h5')
call MPI_Allreduce(failures, all_failures, 1, MPI_INTEGER, MPI_SUM, MPI_COMM_WORLD)
if (me == 0 .and. all_failures == 0) print '(A,I0,A,I0,A)', 'hdfor_test_mpi_deflate: ok (', checks, ' checks, ', ranks, ' ranks)'
call MPI_Finalize
if (all_failures > 0) error stop 'hdfor_test_mpi_deflate: failed'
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
   !< Delete a file, unless the files are to stay. Rank 0 does it, when every rank is there.
   character(*), intent(in) :: filename !< Its name.
   integer(I4P)             :: unit     !< Logical unit.

   call MPI_Barrier(MPI_COMM_WORLD)
   if (is_kept .or. me /= 0) return
   open(newunit=unit, file=filename, status='old')
   close(unit, status='delete')
   endsubroutine delete

   function path_of(r, field) result(path)
   !< Return the path of a field of a rank.
   integer,      intent(in)  :: r      !< The rank.
   character(*), intent(in)  :: field  !< The field.
   character(:), allocatable :: path   !< Its path.
   character(32)             :: buffer !< Room for the path.

   write(buffer, '(A,I0,A)') '/rank_', r, '/'
   path = trim(buffer)//field
   endfunction path_of

   subroutine fields(r, p, id)
   !< Return the fields of a rank: a smooth one, which compresses some, and one in steps, which compresses much.
   integer,                   intent(in)  :: r        !< The rank.
   real(R8P),    allocatable, intent(out) :: p(:,:,:) !< A field of reals.
   integer(I4P), allocatable, intent(out) :: id(:,:)  !< A field of integers.
   integer                                :: i        !< Counter.

   allocate(p(200, 150 + 10 * r, 6), id(300, 220))
   p = reshape([(sin(real(i, R8P) / 3000._R8P) * real(r + 1, R8P), i=1, size(p))], shape(p))
   id = reshape([(r * 100 + i / 5000, i=1, size(id))], shape(id))
   endsubroutine fields

   subroutine write_all(filename, level)
   !< Every rank declares the fields of every rank, half before a flush and half after it; each writes its own.
   character(*), intent(in)  :: filename !< Name of the file.
   integer(I4P), intent(in)  :: level    !< Level of compression.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   real(R8P),    allocatable :: p(:,:,:) !< A field of reals.
   integer(I4P), allocatable :: id(:,:)  !< A field of integers.
   integer                   :: r        !< Counter.

   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   do r = 0, ranks - 1
      call fields(r, p, id)
      call f%declare(path_of(r, 'p'), 0._R8P, shape(p, kind=I8P), error, owner=int(r, I4P), compression=level)
   enddo
   call fields(me, p, id)
   call f%write(path_of(me, 'p'), p, error)
   call check(error%code == HDF5_OK, filename//': p written')
   call f%flush(error)
   call check(error%code == HDF5_OK, filename//': flushed by every rank')
   do r = 0, ranks - 1
      call fields(r, p, id)
      call f%declare(path_of(r, 'id'), 0_I4P, shape(id, kind=I8P), error, owner=int(r, I4P), compression=level)
   enddo
   call fields(me, p, id)
   call f%write(path_of(me, 'id'), id, error)
   call f%close(error)
   call check(error%code == HDF5_OK, filename//': closed by every rank')
   endsubroutine write_all

   subroutine test_deflate(basename)
   !< The compressed file: equal to the uncompressed one bit by bit, and the size of the compressed files of the ranks.
   character(*), intent(in)  :: basename !< Name of the files, without the extension.
   type(hdf5_file)           :: f, g     !< Two files.
   type(hdf5_error)          :: error    !< The error.
   real(R8P),    allocatable :: p(:,:,:), p_(:,:,:), q_(:,:,:) !< A field of reals: written, read from two files.
   integer(I4P), allocatable :: id(:,:), id_(:,:), jd_(:,:)    !< A field of integers: written, read from two files.
   character(:), allocatable :: own      !< Name of the file of this rank.
   character(16)             :: suffix   !< The rank, in the name of its file.
   integer(I8P)              :: bytes    !< Size of a file.
   integer(I8P)              :: one_file !< Size of the file of all the ranks (not `shared`: nvfortran 26.9, #3 B4).
   integer(I8P)              :: apart    !< Sizes of the files of the ranks, together.
   integer                   :: r        !< Counter.

   call write_all(basename//'.h5', 6_I4P)
   call write_all(basename//'_plain.h5', 0_I4P)
   write(suffix, '(A,I0,A)') '_rank_', me, '.h5'
   own = basename//trim(suffix)
   call g%create(own, error) ! the compressed file of this rank alone
   call fields(me, p, id)
   call g%write(path_of(me, 'p'), p, error, compression=6_I4P)
   call g%write(path_of(me, 'id'), id, error, compression=6_I4P)
   call g%close(error)
   inquire(file=own, size=bytes)
   call MPI_Allreduce(bytes, apart, 1, MPI_INTEGER8, MPI_SUM, MPI_COMM_WORLD)
   if (me == 0) then
      inquire(file=basename//'.h5', size=one_file)
      call check(abs(one_file - apart) <= apart / 100_I8P, &
                 basename//'.h5: the size of the compressed files of the ranks, within 1 %')
      call f%open(basename//'.h5', error)
      call check(error%code == HDF5_OK, basename//'.h5: read')
      call g%open(basename//'_plain.h5', error)
      do r = 0, ranks - 1
         call f%read_allocatable(path_of(r, 'p'), p_, error)
         call g%read_allocatable(path_of(r, 'p'), q_, error)
         call check(error%code == HDF5_OK .and. all(transfer(p_, 0_I8P, size(p_)) == transfer(q_, 0_I8P, size(q_))), &
                    basename//'.h5: '//path_of(r, 'p')//' equal, bit by bit, to the dataset not compressed')
         call f%read_allocatable(path_of(r, 'id'), id_, error)
         call g%read_allocatable(path_of(r, 'id'), jd_, error)
         call check(error%code == HDF5_OK .and. all(id_ == jd_), &
                    basename//'.h5: '//path_of(r, 'id')//' equal to the dataset not compressed')
      enddo
      call g%close
      call f%close
   endif
   call delete(basename//'.h5')
   call delete(basename//'_plain.h5')
   do r = 0, ranks - 1
      write(suffix, '(A,I0,A)') '_rank_', r, '.h5'
      call delete(basename//trim(suffix))
   enddo
   endsubroutine test_deflate

   subroutine test_not_written(filename)
   !< A compressed dataset that its owner does not write: an error on every rank at `close`.
   character(*), intent(in) :: filename !< Name of the file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.

   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call f%declare('/never', 0._R8P, [64_I8P, 64_I8P], error, owner=int(ranks - 1, I4P), compression=4_I4P)
   call f%close(error)
   call check(error%code == HDF5_ERROR_STATE, filename//': close fails on every rank, a compressed dataset not written')
   call delete(filename)
   endsubroutine test_not_written

   subroutine test_large(filename)
   !< 6 datasets of 256 MiB in steps, compressed, owned in turn by the ranks: a rank keeps only the chunks compressed.
   character(*), intent(in)  :: filename !< Name of the file.
   integer(I8P), parameter   :: N = 33554432_I8P !< Numbers of a dataset: 256 MiB.
   integer,      parameter   :: DATASETS = 6     !< Datasets.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   real(R8P),    allocatable :: x(:)     !< The data of a dataset.
   real(R8P),    allocatable :: x_(:)    !< The data, read.
   character(32)             :: path     !< Path of a dataset.
   integer(I8P)              :: base     !< Peak memory before the datasets.
   integer(I8P)              :: i        !< Counter.
   integer                   :: d        !< Counter.

   base = peak_memory()
   allocate(x(N))
   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   do d = 1, DATASETS
      write(path, '(A,I0)') '/large_', d
      call f%declare(trim(path), 0._R8P, [N], error, owner=int(mod(d, ranks), I4P), compression=1_I4P)
   enddo
   do d = 1, DATASETS
      if (mod(d, ranks) /= me) cycle
      write(path, '(A,I0)') '/large_', d
      do i = 1_I8P, N ! a loop, not an array constructor: no temporary of the size of the data
         x(i) = real(d, R8P) * 1.e9_R8P + real(i / 100000_I8P, R8P)
      enddo
      call f%write(trim(path), x, error)
   enddo
   call f%close(error)
   call check(error%code == HDF5_OK, filename//': closed')
   call check(peak_memory() - base < 5_I8P * N * 8_I8P / 4_I8P, &
              filename//': only the chunks compressed kept (peak memory below 1.25 datasets more than before)')
   deallocate(x)
   call MPI_Barrier(MPI_COMM_WORLD)
   if (me == 0) then
      call f%open(filename, error)
      do d = 1, DATASETS
         write(path, '(A,I0)') '/large_', d
         call f%read_allocatable(trim(path), x_, error)
         i = N
         call check(error%code == HDF5_OK .and. size(x_, kind=I8P) == N .and. x_(1) == real(d, R8P) * 1.e9_R8P .and. &
                    x_(N) == real(d, R8P) * 1.e9_R8P + real(i / 100000_I8P, R8P), filename//': '//trim(path)//' read back')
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
endprogram hdfor_test_mpi_deflate

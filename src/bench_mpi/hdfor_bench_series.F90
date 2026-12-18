!< HDFor benchmark: a time series of a grid shared by the ranks, by HDFor and by parallel HDF5, in turn.
program hdfor_bench_series
!< HDFor benchmark: a time series of a grid shared by the ranks, by HDFor and by parallel HDF5, in turn (szaghi/HDFor#4 G2).
!<
!< Usage: mpirun -np RANKS hdfor_bench_series DIRECTORY STEPS REPETITIONS [CELLS] [FLUSH] [CHUNK_BYTES]
!<
!< The grid is CELLS^3 (64 unless told), cut among the ranks along its last dimension; each of 5 fields is a dataset of reals of
!< 8 bytes that grows by a step, as VTKHDF writes a time series: every rank appends its slab of every field at every step, the
!< dataset growing by the step once. HDFor: `declare` with `shared=.true.` and `max_dims`, then `append` through the handle,
!< every rank its slab (collective MPI-IO). The library: the same chunks (HDFor's, asked with `chunk_dims`), `h5dset_extent_f`
!< at each step, a collective hyperslab write (`H5FD_MPIO_COLLECTIVE_F`). With FLUSH 1 the file is flushed after each step
!< (`flush`, `h5fflush_f`), as a program that keeps its steps readable does. The chunks are those VTKFortran makes, whole planes
!< of a step as many as fit in CHUNK_BYTES (1 MiB unless told, VTKFortran's default), given by `chunk_dims`; with 0, HDFor's own. A repetition is timed from a barrier to the
!< barrier after `close`; the disk is given the time to finish before each one. Rank 0 prints the medians and the smallest
!< times, seconds. Built by scripts/bench_series.sh.
use hdf5
use hdfor, only : hdf5_dataset, hdf5_error, hdf5_file, HDF5_UNLIMITED
use hdfor_mpi, only : mpi_store
use, intrinsic :: ieee_exceptions, only : ieee_get_halting_mode, ieee_set_halting_mode, ieee_usual
use mpi_f08
use penf, only : I4P, I8P, R8P
implicit none
integer(I4P), parameter   :: FIELDS = 5_I4P !< Datasets of the series.
real(R8P), allocatable    :: x(:,:,:,:)     !< The slab of this rank, of every field.
real(R8P), allocatable    :: seconds(:,:)   !< Times of HDFor and of the library.
integer(I8P), allocatable :: chunks(:)      !< The chunks of a field, as HDFor makes them, the fastest dimension first.
character(512)            :: argument       !< An argument.
character(:), allocatable :: directory      !< Where the files are.
integer(I8P)              :: N              !< Cells of the grid, each way.
integer(I8P)              :: first          !< The first plane of the slab of this rank, from 0.
integer(I8P)              :: planes         !< Its planes.
integer(I8P)              :: chunk_bytes    !< Bytes of a chunk at most, as VTKFortran asks; 0, HDFor's own chunks.
integer(I4P)              :: steps          !< Steps of the series.
integer(I4P)              :: repetitions    !< Repetitions.
integer(I4P)              :: r              !< Counter.
integer(I4P)              :: error          !< Status of the library.
integer                   :: me             !< This rank.
integer                   :: ranks          !< The ranks.
logical                   :: halting(3)     !< The floating-point exceptions that stop the program.
logical                   :: is_flushing    !< The file is flushed after each step.
real(R8P)                 :: megabytes      !< Size of the data.

call ieee_get_halting_mode(ieee_usual, halting)
call ieee_set_halting_mode(ieee_usual, .false.)
call MPI_Init
call ieee_set_halting_mode(ieee_usual, halting)
call MPI_Comm_rank(MPI_COMM_WORLD, me)
call MPI_Comm_size(MPI_COMM_WORLD, ranks)
call get_command_argument(1, argument)
directory = trim(argument)
call get_command_argument(2, argument)
read(argument, *) steps
call get_command_argument(3, argument)
read(argument, *) repetitions
call get_command_argument(4, argument)
N = 64_I8P
if (argument /= '') read(argument, *) N
call get_command_argument(5, argument)
is_flushing = trim(argument) == '1'
call get_command_argument(6, argument)
chunk_bytes = 1048576_I8P
if (argument /= '') read(argument, *) chunk_bytes
first = me * N / ranks
planes = (me + 1) * N / ranks - first
allocate(x(N,N,max(1_I8P, planes),FIELDS), seconds(repetitions,2))
call random_number(x)
call h5open_f(error)
call hdfor_write(directory//'/bench_series.h5') ! once, not timed: the chunks HDFor makes, and the page cache warmed
call library_write(directory//'/bench_series_library.h5')
do r = 1, repetitions
   seconds(r,1) = timed(.true.)
   seconds(r,2) = timed(.false.)
enddo
call h5close_f(error)
megabytes = real(N, R8P)**3 * real(FIELDS * steps, R8P) * 8.e-6_R8P
if (me == 0) print '(A,I0,A,I0,A,F8.1,A,A,A,2F10.4,A,2F10.4,A,F7.1,A)', 'series, ', ranks, ' ranks, ', steps, ' steps, ', &
   megabytes, ' MB', merge(', flushed each step', '                   ', is_flushing)//', chunks '//trim(chunk_text()), &
   '; HDFor median, min', &
   median(seconds(:,1)), minval(seconds(:,1)), '; library', median(seconds(:,2)), minval(seconds(:,2)), '; median ', &
   100._R8P * (median(seconds(:,1)) / median(seconds(:,2)) - 1._R8P), ' %'
call MPI_Finalize
contains
   function chunk_text() result(text)
   !< Return the shape of the chunks, as h5dump tells it.
   character(64) :: text !< The shape.

   write(text, '(A,I0,A,I0,A,I0,A,I0,A)') '(', chunks(4), ',', chunks(3), ',', chunks(2), ',', chunks(1), ')'
   endfunction chunk_text

   function name_of(v) result(name)
   !< Return the name of a field.
   integer(I4P), intent(in) :: v    !< Field.
   character(7)             :: name !< Its name.

   write(name, '(A,I1)') 'field_', v
   endfunction name_of

   function timed(is_hdfor) result(t)
   !< Write the file once, and return the time from a barrier to the barrier after `close`, seconds.
   logical, intent(in) :: is_hdfor !< HDFor writes it, or else the library.
   real(R8P)           :: t        !< The time.

   if (me == 0) call execute_command_line('sync '//directory) ! the disk has nothing left to write
   call MPI_Barrier(MPI_COMM_WORLD)
   t = MPI_Wtime()
   if (is_hdfor) then
      call hdfor_write(directory//'/bench_series.h5')
   else
      call library_write(directory//'/bench_series_library.h5')
   endif
   call MPI_Barrier(MPI_COMM_WORLD)
   t = MPI_Wtime() - t
   endfunction timed

   subroutine hdfor_write(filename)
   !< Write the series with HDFor.
   character(*), intent(in) :: filename !< Name of the file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_dataset)       :: d(FIELDS) !< The fields.
   type(hdf5_error)         :: failure  !< The error.
   integer(I4P)             :: s, v     !< Counters.

   call f%create(filename, failure, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   do v = 1, FIELDS
      if (chunk_bytes > 0_I8P) then ! VTKFortran's chunks: whole planes of a step, as many as fit
         call f%declare(name_of(v), 0._R8P, [N, N, N, 0_I8P], failure, shared=.true., max_dims=[N, N, N, HDF5_UNLIMITED], &
                        chunk_dims=[N, N, max(1_I8P, min(N, chunk_bytes / (8_I8P * N * N))), 1_I8P])
      else
         call f%declare(name_of(v), 0._R8P, [N, N, N, 0_I8P], failure, shared=.true., max_dims=[N, N, N, HDF5_UNLIMITED])
      endif
      d(v) = f%dataset(name_of(v), failure)
   enddo
   if (.not.allocated(chunks)) call f%chunk_dims(name_of(1), chunks, failure)
   do s = 1, steps
      do v = 1, FIELDS
         call f%append(d(v), x(:,:,1:planes,v), failure, start=[1_I8P, 1_I8P, first + 1_I8P])
      enddo
      if (is_flushing) call f%flush(failure)
   enddo
   call f%close(failure)
   if (failure%failed()) error stop 'hdfor_bench_series: HDFor failed: '//trim(failure%message)
   endsubroutine hdfor_write

   subroutine library_write(filename)
   !< Write the series with parallel HDF5: the chunks of HDFor, an extent and a collective hyperslab a step.
   character(*), intent(in) :: filename !< Name of the file.
   integer(HID_T)           :: file, fapl, dcpl, xfer, space, memory, dset(FIELDS) !< Identifiers.
   integer(HSIZE_T)         :: dims(4), most(4), chunk(4), offset(4), count(4) !< The fastest dimension first, as Fortran.
   integer(I4P)             :: s, v     !< Counters.

   call h5pcreate_f(H5P_FILE_ACCESS_F, fapl, error)
   call h5pset_fapl_mpio_f(fapl, MPI_COMM_WORLD, MPI_INFO_NULL, error)
   call h5fcreate_f(filename, H5F_ACC_TRUNC_F, file, error, access_prp=fapl)
   call h5pclose_f(fapl, error)
   dims = [int(N, HSIZE_T), int(N, HSIZE_T), int(N, HSIZE_T), 0_HSIZE_T] ! the Fortran API turns them, as HDFor does
   most = [int(N, HSIZE_T), int(N, HSIZE_T), int(N, HSIZE_T), H5S_UNLIMITED_F]
   chunk = int(chunks, HSIZE_T)
   call h5pcreate_f(H5P_DATASET_CREATE_F, dcpl, error)
   call h5pset_chunk_f(dcpl, 4, chunk, error)
   do v = 1, FIELDS
      call h5screate_simple_f(4, dims, space, error, most)
      call h5dcreate_f(file, name_of(v), H5T_NATIVE_DOUBLE, space, dset(v), error, dcpl)
      call h5sclose_f(space, error)
   enddo
   call h5pclose_f(dcpl, error)
   call h5pcreate_f(H5P_DATASET_XFER_F, xfer, error)
   call h5pset_dxpl_mpio_f(xfer, H5FD_MPIO_COLLECTIVE_F, error)
   count = [int(N, HSIZE_T), int(N, HSIZE_T), int(planes, HSIZE_T), 1_HSIZE_T]
   call h5screate_simple_f(4, count, memory, error)
   do s = 1, steps
      dims(4) = int(s, HSIZE_T)
      offset = [0_HSIZE_T, 0_HSIZE_T, int(first, HSIZE_T), int(s - 1, HSIZE_T)]
      do v = 1, FIELDS
         call h5dset_extent_f(dset(v), dims, error)
         call h5dget_space_f(dset(v), space, error)
         call h5sselect_hyperslab_f(space, H5S_SELECT_SET_F, offset, count, error)
         call h5dwrite_f(dset(v), H5T_NATIVE_DOUBLE, x(:,:,1:planes,v), count, error, memory, space, xfer)
         call h5sclose_f(space, error)
      enddo
      if (is_flushing) call h5fflush_f(file, H5F_SCOPE_GLOBAL_F, error)
   enddo
   call h5sclose_f(memory, error)
   call h5pclose_f(xfer, error)
   do v = 1, FIELDS
      call h5dclose_f(dset(v), error)
   enddo
   call h5fclose_f(file, error)
   if (error /= 0) error stop 'hdfor_bench_series: the library failed'
   endsubroutine library_write

   function median(t) result(m)
   !< Return the median of some times.
   real(R8P), intent(in) :: t(:) !< The times.
   real(R8P)             :: m    !< Their median.
   integer(I4P)          :: i    !< Counter.

   m = t(1)
   do i = 1, size(t)
      if (count(t < t(i)) <= size(t) / 2 .and. count(t <= t(i)) > size(t) / 2) m = t(i)
   enddo
   endfunction median
endprogram hdfor_bench_series

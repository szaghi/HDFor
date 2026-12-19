!< HDFor benchmark: one file written by all the ranks, by HDFor and by parallel HDF5, in turn.
program hdfor_bench_mpi
!< HDFor benchmark: one file written by all the ranks, by HDFor and by parallel HDF5, in turn.
!<
!< Usage: mpirun -np RANKS hdfor_bench_mpi DIRECTORY BLOCKS REPETITIONS [CELLS [ALIGN [THRESHOLD [HINTS [GATHER [ORDER]]]]]]
!<
!< ALIGN and THRESHOLD, bytes (0 and 1 unless told): the data of at least THRESHOLD bytes start at a multiple of ALIGN, for
!< both (HDFor: `mpi_store(comm, align=, threshold=)`; the library: `h5pset_alignment_f`). HINTS: `key=value,key=value`, an
!< MPI info object given to both (`mpi_store(comm, info=)`, `h5pset_fapl_mpio_f`); `-` for none. GATHER, bytes (0 unless told):
!< HDFor holds a rank's writes that follow one another up to them and writes them as one (`mpi_store(comm, gather=)`); the
!< library has nothing alike. ORDER `in-turn`: HDFor writes each block as soon as it is declared, the ranks together after it (a
!< barrier), in the order the library's collective creates impose on it; `all` (the default): every dataset declared first,
!< then every owner writes its blocks at once. A second line gives the phases of the last write of each, the slowest rank:
!< create, declare, write, close (the library's creates are in its writes, and HDFor's declarations when in turn; the ranks
!< wait for each other at the end of the writes, so that the close is the close alone); a third,
!< the medians of the same phases over the repetitions, and a fourth their minima: on NFS a stall of one rank's close, tens
!< of seconds now and then, sets the medians at 256 ranks (szaghi/HDFor#4 5.4).
!< With HDFOR_BENCH_FRESH=1 the library's file is deleted before it is created, as HDFor deletes its own (`create`): both start
!< from no file; else the library truncates the file of the repetition before (`H5F_ACC_TRUNC_F`). With HDFOR_BENCH_LIBRARY=0
!< HDFor writes alone: the library's times are then 1 s, meaningless (at 256 ranks and 10^5 datasets on NFS, parallel HDF5
!< 2.3 fails its creates: a checksum of its metadata read back wrong, szaghi/HDFor#4 5.4). With HDFOR_BENCH_SIZE_AT_CLOSE=0
!< HDFor does not set the size of its file before closing it (`mpi_store(comm, size_at_close=.false.)`).
!<
!< A block is 5 datasets of CELLS^3 reals of 8 bytes (38 unless told), owned by one rank, in turn. Both write the same file in the
!< same way: every rank creates every dataset (HDFor: `declare`; the library: `h5dcreate_f`, collective), the owner writes it
!< (independent transfers), every rank closes. A repetition is timed from a barrier to the barrier after `close`; the disk is
!< given the time to finish before each one. Rank 0 prints the medians and the smallest times, seconds. Built by
!< scripts/bench_mpi.sh: with src/bench/hdfor_bench.F90, the only sources of HDFor that use the HDF5 library.
use hdf5
use hdfor, only : hdf5_file, hdf5_error
use hdfor_mpi, only : mpi_store
use, intrinsic :: ieee_exceptions, only : ieee_get_halting_mode, ieee_set_halting_mode, ieee_usual
use mpi_f08
use penf, only : I4P, I8P, R8P
implicit none
integer(I4P), parameter   :: FIELDS = 5_I4P !< Datasets of a block.
real(R8P), allocatable    :: x(:,:,:,:,:)   !< Values of the blocks of this rank.
real(R8P), allocatable    :: seconds(:,:)   !< Times of HDFor and of the library.
character(512)            :: argument       !< An argument.
character(:), allocatable :: directory      !< Where the files are.
integer(I4P)              :: N              !< Cells of a block, each way.
integer                   :: align = 0      !< Alignment of the data, bytes.
integer                   :: threshold = 1  !< Smallest data aligned, bytes.
type(MPI_Info)            :: info           !< Hints.
character(512)            :: hints = '-'    !< Hints, as given.
integer                   :: gather = 0     !< Writes of a rank held up to these bytes, HDFor only.
logical                   :: in_turn = .false. !< HDFor writes block after block, the ranks together.
logical                   :: fresh = .false.   !< The library's file deleted before it is created, as HDFor's.
logical                   :: with_library = .true. !< The library writes too.
logical                   :: size_at_close = .true. !< HDFor sets the size of the file before it closes it.
real(R8P)                 :: phase(4,2) = 0._R8P !< Times of the last write, the slowest rank: create, declare, write, close;
                                                  !< HDFor, the library (declare and write together for it).
real(R8P), allocatable    :: phases(:,:,:)  !< The same, of each repetition.
integer(I4P)              :: k              !< Counter.
integer(I4P)              :: blocks         !< Blocks of a file.
integer(I4P)              :: repetitions    !< Repetitions.
integer(I4P)              :: r              !< Counter.
integer(I4P)              :: error          !< Status of the library.
integer                   :: me             !< This rank.
integer                   :: ranks          !< The ranks.
logical                   :: halting(3)     !< The floating-point exceptions that stop the program.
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
read(argument, *) blocks
call get_command_argument(3, argument)
read(argument, *) repetitions
call get_command_argument(4, argument)
N = 38_I4P
if (argument /= '') read(argument, *) N
call get_command_argument(5, argument)
if (argument /= '') read(argument, *) align
call get_command_argument(6, argument)
if (argument /= '') read(argument, *) threshold
call get_command_argument(7, argument)
if (argument /= '') hints = argument
call get_command_argument(8, argument)
if (argument /= '') read(argument, *) gather
call get_command_argument(9, argument)
in_turn = argument == 'in-turn'
call get_environment_variable('HDFOR_BENCH_FRESH', argument)
fresh = argument == '1'
call get_environment_variable('HDFOR_BENCH_LIBRARY', argument)
with_library = argument /= '0'
call get_environment_variable('HDFOR_BENCH_SIZE_AT_CLOSE', argument)
size_at_close = argument /= '0'
info = MPI_INFO_NULL
if (hints /= '-') call make_info(trim(hints))
allocate(x(N,N,N,FIELDS,max(1, owned(me))), seconds(repetitions,2), phases(4,2,repetitions))
call random_number(x)
call h5open_f(error)
! once, not timed: the first writer finds the memory of the page cache still to be allocated
if (with_library) call library_write(directory//'/bench_mpi_library.h5')
seconds(1,1) = timed(.true.)
seconds(:,2) = 1._R8P ! the library, if it does not write: its times say nothing
do r = 1, repetitions
   seconds(r,1) = timed(.true.)
   if (with_library) seconds(r,2) = timed(.false.)
   call MPI_Allreduce(phase, phases(:,:,r), 8, MPI_DOUBLE_PRECISION, MPI_MAX, MPI_COMM_WORLD)
enddo
call h5close_f(error)
megabytes = real(N, R8P)**3 * real(FIELDS * blocks, R8P) * 8.e-6_R8P
if (me == 0) print '(A,I0,A,F8.1,A,2F10.4,A,2F10.4,A,F7.1,A)', 'write, ', ranks, ' ranks, ', megabytes, &
   ' MB, align '//trim(text(align))//' from '//trim(text(threshold))//', hints '//trim(hints)//', gather '//trim(text(gather))//trim(merge(', in turn', '         ', in_turn))//trim(merge(', fresh', '       ', fresh))//'; HDFor median, min', &
   median(seconds(:,1)), minval(seconds(:,1)), '; library', median(seconds(:,2)), minval(seconds(:,2)), '; median ', &
   100._R8P * (median(seconds(:,1)) / median(seconds(:,2)) - 1._R8P), ' %'
call MPI_Allreduce(MPI_IN_PLACE, phase, 8, MPI_DOUBLE_PRECISION, MPI_MAX, MPI_COMM_WORLD)
if (me == 0) print '(A,4F9.4,A,4F9.4)', '  phases of the last write, the slowest rank (create, declare, write, close): HDFor', &
                   phase(:,1), '; library', phase(:,2)
if (me == 0) print '(A,4F9.4,A,4F9.4)', '  phases, medians of the slowest rank (create, declare, write, close):     HDFor', &
                   [(median(phases(k,1,:)), k=1, 4)], '; library', [(median(phases(k,2,:)), k=1, 4)]
if (me == 0) print '(A,4F9.4,A,4F9.4)', '  phases, minima of the slowest rank (create, declare, write, close):      HDFor', &
                   [(minval(phases(k,1,:)), k=1, 4)], '; library', [(minval(phases(k,2,:)), k=1, 4)]
if (hints /= '-') call MPI_Info_free(info)
call MPI_Finalize
contains
   function text(i) result(t)
   !< Return an integer as text.
   integer, intent(in) :: i !< The integer.
   character(20)       :: t !< Its text.

   write(t, '(I0)') i
   endfunction text

   subroutine make_info(given)
   !< Make the info object of hints `key=value,key=value`.
   character(*), intent(in) :: given !< The hints.
   integer                  :: first, comma, equal !< Positions.

   call MPI_Info_create(info)
   first = 1
   do while (first <= len(given))
      comma = index(given(first:), ',')
      if (comma == 0) comma = len(given) - first + 2
      equal = index(given(first:first+comma-2), '=')
      if (equal > 1) call MPI_Info_set(info, given(first:first+equal-2), given(first+equal:first+comma-2))
      first = first + comma
   enddo
   endsubroutine make_info

   pure function owned(rank) result(n)
   !< Return the blocks of a rank: block b is owned by rank mod(b - 1, ranks).
   integer, intent(in) :: rank !< The rank.
   integer(I4P)        :: n    !< Its blocks.

   n = blocks / ranks
   if (rank < mod(blocks, ranks)) n = n + 1
   endfunction owned

   function name_of(b, v) result(name)
   !< Return the name of a dataset.
   integer(I4P), intent(in) :: b    !< Block.
   integer(I4P), intent(in) :: v    !< Field.
   character(29)            :: name !< Its name.

   write(name, '(A,I9.9,A,I1)') 'block_', b, '-proc000000-q', v
   endfunction name_of

   function timed(is_hdfor) result(t)
   !< Write the file once, and return the time from a barrier to the barrier after `close`, seconds.
   logical, intent(in) :: is_hdfor !< HDFor writes it, or else the library.
   real(R8P)           :: t        !< The time.

   if (me == 0) call execute_command_line('sync '//directory) ! the disk has nothing left to write
   call MPI_Barrier(MPI_COMM_WORLD)
   t = MPI_Wtime()
   if (is_hdfor) then
      call hdfor_write(directory//'/bench_mpi.h5')
   else
      call library_write(directory//'/bench_mpi_library.h5')
   endif
   call MPI_Barrier(MPI_COMM_WORLD)
   t = MPI_Wtime() - t
   endfunction timed

   subroutine hdfor_write(filename)
   !< Write the file with HDFor.
   character(*), intent(in) :: filename !< Name of the file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: failure  !< The error.
   integer(I4P)             :: b, v, k  !< Counters.
   real(R8P)                :: t        !< A time.

   t = MPI_Wtime()
   call f%create(filename, failure, store=mpi_store(MPI_COMM_WORLD%MPI_VAL, info=info%MPI_VAL, align=align, &
                                                    threshold=threshold, gather=gather, size_at_close=size_at_close))
   if (in_turn) then
      phase(1,1) = MPI_Wtime() - t
      t = MPI_Wtime()
      k = 0
      do b = 1, blocks
         do v = 1, FIELDS
            call f%declare(name_of(b, v), 0._R8P, [int(N, I8P), int(N, I8P), int(N, I8P)], failure, owner=mod(b - 1, ranks))
         enddo
         if (mod(b - 1, ranks) == me) then
            k = k + 1
            do v = 1, FIELDS
               call f%write(name_of(b, v), x(:,:,:,v,k), failure)
            enddo
         endif
         call MPI_Barrier(MPI_COMM_WORLD)
      enddo
      phase(3,1) = MPI_Wtime() - t ! declared and written together, as the library
      t = MPI_Wtime()
      call f%close(failure)
      phase(4,1) = MPI_Wtime() - t
      if (failure%failed()) error stop 'hdfor_bench_mpi: HDFor failed: '//trim(failure%message)
      return
   endif
   phase(1,1) = MPI_Wtime() - t
   t = MPI_Wtime()
   do b = 1, blocks
      do v = 1, FIELDS
         call f%declare(name_of(b, v), 0._R8P, [int(N, I8P), int(N, I8P), int(N, I8P)], failure, owner=mod(b - 1, ranks))
      enddo
   enddo
   phase(2,1) = MPI_Wtime() - t
   t = MPI_Wtime()
   k = 0
   do b = me + 1, blocks, ranks
      k = k + 1
      do v = 1, FIELDS
         call f%write(name_of(b, v), x(:,:,:,v,k), failure)
      enddo
   enddo
   call MPI_Barrier(MPI_COMM_WORLD) ! the ranks start the close together: it does not hold their waits for each other
   phase(3,1) = MPI_Wtime() - t
   t = MPI_Wtime()
   call f%close(failure)
   phase(4,1) = MPI_Wtime() - t
   if (failure%failed()) error stop 'hdfor_bench_mpi: HDFor failed: '//trim(failure%message)
   endsubroutine hdfor_write

   subroutine library_write(filename)
   !< Write the file with parallel HDF5.
   character(*), intent(in) :: filename !< Name of the file.
   integer(HID_T)           :: file, fapl, space, dset !< Identifiers.
   integer(HSIZE_T)         :: dims(3)  !< Dimensions.
   integer(I4P)             :: b, v, k  !< Counters.
   real(R8P)                :: t        !< A time.

   dims = int(N, HSIZE_T)
   t = MPI_Wtime()
   if (fresh) then ! no file, as HDFor's create leaves it
      if (me == 0) call MPI_File_delete(filename, MPI_INFO_NULL)
      call MPI_Barrier(MPI_COMM_WORLD)
   endif
   call h5pcreate_f(H5P_FILE_ACCESS_F, fapl, error)
   call h5pset_fapl_mpio_f(fapl, MPI_COMM_WORLD, info, error)
   if (align > 0) call h5pset_alignment_f(fapl, int(threshold, HSIZE_T), int(align, HSIZE_T), error)
   call h5fcreate_f(filename, H5F_ACC_TRUNC_F, file, error, access_prp=fapl)
   call h5pclose_f(fapl, error)
   phase(1,2) = MPI_Wtime() - t
   t = MPI_Wtime()
   k = 0
   do b = 1, blocks
      if (mod(b - 1, ranks) == me) k = k + 1
      do v = 1, FIELDS
         call h5screate_simple_f(3, dims, space, error)
         call h5dcreate_f(file, name_of(b, v), H5T_NATIVE_DOUBLE, space, dset, error)
         if (mod(b - 1, ranks) == me) call h5dwrite_f(dset, H5T_NATIVE_DOUBLE, x(:,:,:,v,k), dims, error)
         call h5dclose_f(dset, error)
         call h5sclose_f(space, error)
      enddo
   enddo
   call MPI_Barrier(MPI_COMM_WORLD) ! as HDFor's
   phase(3,2) = MPI_Wtime() - t
   t = MPI_Wtime()
   call h5fclose_f(file, error)
   phase(4,2) = MPI_Wtime() - t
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
endprogram hdfor_bench_mpi

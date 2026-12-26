!< HDFor example: the calls of the guide's page on parallel files (docs/guide/parallel.md), at any number of ranks.
program hdfor_example_mpi_guide
!< HDFor example: the calls of the guide's page on parallel files (docs/guide/parallel.md), at any number of ranks.
!<
!< Built and run by the MPI tests (modes tests-*-mpi, `scripts/run_tests.sh`); its regions are shown in the page
!< (`scripts/docs_examples.sh` extracts them). Datasets owned by one rank, shared by all, growing, compressed; a rank that
!< gives up; writes that do not wait; the options of the file system; the file read back and changed. Every rank checks
!< what it reads back, and stops with an error if it differs.
use hdfor, only : hdf5_dataset, hdf5_error, hdf5_file, HDF5_UNLIMITED
use hdfor_mpi, only : mpi_store
use, intrinsic :: ieee_exceptions, only : ieee_get_halting_mode, ieee_set_halting_mode, ieee_usual
use mpi_f08, only : MPI_COMM_WORLD, MPI_Comm_rank, MPI_Comm_size, MPI_Finalize, MPI_Info, MPI_Info_create, MPI_Info_free, &
                    MPI_Info_set, MPI_Init
use penf, only : I8P, R8P
implicit none
integer(I8P), parameter   :: NX = 6, NY = 4, NZ = 3 !< Cells of a rank's piece.
integer(I8P), parameter   :: BLOCKS = 2             !< Blocks of each rank, for the writes that do not wait.
type(hdf5_file)           :: f                      !< The file.
type(hdf5_dataset)        :: d                      !< A dataset, by its handle.
type(hdf5_error)          :: error                  !< The error.
real(R8P)                 :: piece(NX,NY,NZ)        !< This rank's piece of a field.
real(R8P)                 :: back(NX,NY,NZ)         !< A piece read back.
real(R8P)                 :: q(NX,NY,BLOCKS)        !< This rank's blocks, changing while they are written.
real(R8P)                 :: flux(NX,NY,BLOCKS)     !< What changes them.
real(R8P)                 :: my_column(4)           !< This rank's column of a table that grows.
integer(I8P)              :: nx_all, ny_all, nz_all !< Cells of the whole field: the pieces one after the other along z.
integer(I8P)              :: i0, j0, k0             !< Where this rank's piece starts.
integer(I8P)              :: columns                !< Columns of the table before it grows.
integer                   :: me, ranks              !< This rank, the ranks.
integer                   :: comm                   !< The communicator, as the module mpi gives it.
integer                   :: r, b, step, steps      !< Counters.
logical                   :: failed                 !< This rank failed.
logical                   :: halting(3)             !< The floating-point exceptions that stop the program (debug modes).

call ieee_get_halting_mode(ieee_usual, halting) ! the MPI library may divide by zero while it starts (hwloc)
call ieee_set_halting_mode(ieee_usual, .false.)
call MPI_Init
call ieee_set_halting_mode(ieee_usual, halting)
call MPI_Comm_rank(MPI_COMM_WORLD, me)
call MPI_Comm_size(MPI_COMM_WORLD, ranks)
comm = MPI_COMM_WORLD%MPI_VAL
nx_all = NX ; ny_all = NY ; nz_all = NZ * ranks
i0 = 1 ; j0 = 1 ; k0 = 1 + NZ * me
piece = 100._R8P * me + 1._R8P
steps = 3

!region owned
call f%create('owned.h5', error, store=mpi_store(comm))   ! every rank
do r = 0, ranks - 1                                        ! every rank declares every block
   call f%declare(name_of(r), 0._R8P, dims_of(r), error, owner=r)
enddo
call f%write(name_of(me), piece, error)                   ! each rank its own, when it likes
call f%close(error)                                        ! every rank
!endregion owned
call check('owned')

call f%create('shared.h5', error, store=mpi_store(comm))
!region shared
call f%declare('/pressure', 0._R8P, [nx_all, ny_all, nz_all], error, shared=.true.)   ! every rank
d = f%dataset('/pressure', error)
call f%write(d, piece, error, start=[i0, j0, k0])                                      ! every rank, its piece, together
!endregion shared
!region series
call f%declare('/steps/pressure', 0._R8P, [nx_all, ny_all, nz_all, 0_I8P], error, shared=.true., &
               max_dims=[nx_all, ny_all, nz_all, HDF5_UNLIMITED])
d = f%dataset('/steps/pressure', error)
do step = 1, steps
   call f%append(d, piece, error, start=[i0, j0, k0])   ! every rank, its piece of the step
   call f%flush(error)                                    ! every rank: the steps so far, readable
enddo
!endregion series
call f%close(error)
call check('shared')

call f%create('compressed.h5', error, store=mpi_store(comm))
!region compressed
call f%declare('/pressure', 0._R8P, [nx_all, ny_all, nz_all], error, shared=.true., compression=6)   ! every rank
d = f%dataset('/pressure', error)
call f%write(d, piece, error, start=[i0, j0, k0])   ! each rank, its pieces, when it likes
call f%close(error)                                 ! every rank: the chunks gathered, compressed, written
!endregion compressed
call check('compressed')

call f%create('abandoned.h5', error, store=mpi_store(comm))
call f%declare(name_of(me), 0._R8P, dims_of(me), error, owner=me)
failed = me == ranks - 1                            ! the last rank fails
!region abandon
if (failed) call f%abandon(error)  ! this rank only
call f%close(error)                ! every rank: an error on every rank
!endregion abandon
if (.not.error%failed()) error stop 'hdfor_example_mpi_guide: a file given up by a rank closed without an error'
error = hdf5_error()

call f%create('overlap.h5', error, store=mpi_store(comm))
do r = 0, ranks - 1
   do b = 1, BLOCKS
      call f%declare(path_of(r, b), 0._R8P, [NX, NY], error, owner=r)
   enddo
enddo
q = 1._R8P
flux = 1._R8P
do b = 1, BLOCKS
   !region nonblocking
   call f%write(path_of(me, b), q(:,:,b), error, nonblocking=.true., copy=.true.) ! q may change at once
   q = q + 0.1_R8P * flux
   call f%wait(error)
   !endregion nonblocking
enddo
call f%close(error)
call check('nonblocking')

block
!region hints
type(MPI_Info) :: info
call MPI_Info_create(info)
call MPI_Info_set(info, 'cb_buffer_size', '16777216')   ! hints, for the MPI-IO of the machine
call f%create('run.h5', error, store=mpi_store(comm, info=info%MPI_VAL, align=1048576, threshold=65536))
!endregion hints
call f%declare('/field', 0._R8P, [nx_all, ny_all, nz_all], error, shared=.true.)
d = f%dataset('/field', error)
call f%write(d, piece, error, start=[i0, j0, k0])
do r = 0, ranks - 1
   call f%declare(name_of(r), 0._R8P, dims_of(r), error, owner=r)
enddo
call f%write(name_of(me), piece, error)
call f%close(error)
call MPI_Info_free(info)
endblock
call check('hints')

back = -1._R8P
!region read
call f%open('run.h5', error, store=mpi_store(comm))   ! every rank
call f%read(name_of(me), back, error)                  ! a dataset of its own
d = f%dataset('/field', error)                         ! a shared dataset: each rank its box
call f%read(d, back, error, start=[i0, j0, k0])
call f%close(error)                                    ! every rank
!endregion read
call check('read')
if (any(back /= piece)) error stop 'hdfor_example_mpi_guide: a box read back differs'

columns = 2
call f%create('series.h5', error, store=mpi_store(comm))
call f%declare('/columns', 0._R8P, [4_I8P, columns], error, shared=.true., max_dims=[4_I8P, HDF5_UNLIMITED])
call f%close(error)
my_column = real(me, R8P)
!region extend
call f%open('series.h5', error, action='readwrite', store=mpi_store(comm))
d = f%dataset('/columns', error)                      ! there before: shared by the ranks
call f%extend(d, [4_I8P, columns + ranks], error)
call f%write(d, my_column, error, start=[1_I8P, columns + me + 1])
call f%close(error)
!endregion extend
call check('extend')
call MPI_Finalize
contains
   function name_of(rank) result(name)
   !< Path of the block of a rank.
   integer, intent(in)       :: rank !< The rank.
   character(:), allocatable :: name !< Its path.
   character(16)             :: text !< Its path, built.

   write(text, '(A,I0)') '/block_', rank
   name = trim(text)
   endfunction name_of

   function dims_of(rank) result(dims)
   !< Dimensions of the block of a rank.
   integer, intent(in) :: rank    !< The rank.
   integer(I8P)        :: dims(3) !< Its dimensions.

   dims = [NX, NY, NZ] + 0 * rank
   endfunction dims_of

   function path_of(rank, b) result(name)
   !< Path of block b of a rank.
   integer, intent(in)       :: rank, b !< The rank, the block.
   character(:), allocatable :: name    !< Its path.
   character(24)             :: text    !< Its path, built.

   write(text, '(A,I0,A,I0)') '/q_', rank, '_', b
   name = trim(text)
   endfunction path_of

   subroutine check(what)
   !< Stop if the last step failed.
   character(*), intent(in) :: what !< The step.

   if (error%failed()) error stop 'hdfor_example_mpi_guide: '//what//': '//trim(error%message)
   endsubroutine check
endprogram hdfor_example_mpi_guide

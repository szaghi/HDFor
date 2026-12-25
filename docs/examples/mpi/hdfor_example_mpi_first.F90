!< HDFor example: the plate of the tutorial cut among the ranks of an MPI program, written in one file (docs/tutorial/09-mpi.md).
program hdfor_example_mpi_first
!< HDFor example: the plate of the tutorial cut among the ranks of an MPI program, written in one file (docs/tutorial/09-mpi.md).
!<
!< Built and run by the MPI tests (modes tests-*-mpi, `scripts/run_tests.sh`), at any number of ranks; its regions are shown in
!< the tutorial (`scripts/docs_examples.sh` extracts them). Each rank holds a strip of columns of the plate: the temperature is
!< one dataset shared by all, each rank writing its strip; each rank also owns a small dataset of its own, its residual. Rank 0
!< reads the file back: every strip where it belongs, every residual of its rank; a difference stops the program with an error.
use hdfor, only : hdf5_dataset, hdf5_error, hdf5_file
use hdfor_mpi, only : mpi_store
use, intrinsic :: ieee_exceptions, only : ieee_get_halting_mode, ieee_set_halting_mode, ieee_usual
use mpi_f08, only : MPI_COMM_WORLD, MPI_Barrier, MPI_Comm_rank, MPI_Comm_size, MPI_Finalize, MPI_Init
use penf, only : I8P, R8P
implicit none
integer(I8P), parameter   :: NX = 40       !< Rows of the plate.
integer(I8P), parameter   :: COLUMNS = 6   !< Columns of each rank's strip.
type(hdf5_file)           :: f             !< The file.
type(hdf5_dataset)        :: d             !< The temperature, shared.
type(hdf5_error)          :: error         !< The error.
real(R8P), allocatable    :: strip(:,:)    !< This rank's strip of the temperature, K.
real(R8P), allocatable    :: plate(:,:)    !< The whole plate, read back.
real(R8P)                 :: residual(1)   !< This rank's residual.
real(R8P), allocatable    :: back(:)       !< A residual read back.
character(16)             :: name          !< Path of a residual.
integer                   :: me, ranks     !< This rank, the ranks.
integer                   :: r             !< Counter.
integer(I8P)              :: j             !< Counter.
logical                   :: halting(3)    !< The floating-point exceptions that stop the program (debug modes).

call ieee_get_halting_mode(ieee_usual, halting) ! the MPI library may divide by zero while it starts (hwloc)
call ieee_set_halting_mode(ieee_usual, .false.)
call MPI_Init
call ieee_set_halting_mode(ieee_usual, halting)
call MPI_Comm_rank(MPI_COMM_WORLD, me)
call MPI_Comm_size(MPI_COMM_WORLD, ranks)
allocate(strip(NX,COLUMNS))
do j = 1, COLUMNS
   strip(:,j) = 300._R8P + me * COLUMNS + j       ! column me * COLUMNS + j of the plate
enddo
residual = 10._R8P ** (-me - 1)
!region write
call f%create('plate_mpi.h5', error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))      ! every rank
call f%declare('/temperature', 0._R8P, [NX, COLUMNS * ranks], error, shared=.true.) ! every rank, the same
do r = 0, ranks - 1                                                               ! every rank declares every residual
   write(name, '(A,I0)') '/residual_', r
   call f%declare(trim(name), 0._R8P, [1_I8P], error, owner=r)
enddo
d = f%dataset('/temperature', error)
call f%write(d, strip, error, start=[1_I8P, me * COLUMNS + 1_I8P])                 ! every rank its strip, together
write(name, '(A,I0)') '/residual_', me
call f%write(trim(name), residual, error)                                         ! each rank its own
call f%close(error)                                                               ! every rank
!endregion write
if (error%failed()) error stop error%message
call MPI_Barrier(MPI_COMM_WORLD)
if (me == 0) then
   !region read
   call f%open('plate_mpi.h5', error)                                             ! rank 0 alone, as any reader
   call f%read_allocatable('/temperature', plate, error)
   print '(A,2(I0,1X),A,I0,A)', 'the plate: ', shape(plate), 'from ', ranks, ' ranks'
   !endregion read
   do j = 1, size(plate, 2, kind=I8P)
      if (any(plate(:,j) /= 300._R8P + j)) error stop 'hdfor_example_mpi_first: a strip is not where it belongs'
   enddo
   do r = 0, ranks - 1
      write(name, '(A,I0)') '/residual_', r
      call f%read_allocatable(trim(name), back, error)
      if (error%failed() .or. back(1) /= 10._R8P ** (-r - 1)) error stop 'hdfor_example_mpi_first: a residual is wrong'
   enddo
   call f%close
   open(newunit=r, file='plate_mpi.h5', status='old')
   close(r, status='delete')
   print '(A)', 'hdfor_example_mpi_first: ok'
endif
call MPI_Finalize
endprogram hdfor_example_mpi_first

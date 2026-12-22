!< HDFor example: a checkpoint written while the ranks compute (non-blocking writes, docs/guide/parallel.md).
program hdfor_example_mpi_overlap
!< HDFor example: a checkpoint written while the ranks compute (non-blocking writes, docs/guide/parallel.md).
!<
!< Built and run by the MPI tests (modes tests-*-mpi, `scripts/run_tests.sh`), at any number of ranks; its regions are shown in
!< the guide (`scripts/docs_examples.sh` extracts them). Each rank owns BLOCKS blocks of a field: it starts the writes of its
!< blocks, computes the fluxes from the field while MPI writes it, waits, and only then changes the field. Rank 0 reads the
!< file back: every block of every rank must be the field as it was when its write started.
use hdfor, only : hdf5_error, hdf5_file
use hdfor_mpi, only : mpi_store
use, intrinsic :: ieee_exceptions, only : ieee_get_halting_mode, ieee_set_halting_mode, ieee_usual
use mpi_f08, only : MPI_COMM_WORLD, MPI_Barrier, MPI_Comm_rank, MPI_Comm_size, MPI_Finalize, MPI_Init
use penf, only : I4P, I8P, R8P
implicit none
integer(I8P), parameter :: NX = 64_I8P   !< Cells of a block, each way.
integer,      parameter :: BLOCKS = 4    !< Blocks of each rank.
!region field
real(R8P), allocatable, asynchronous, target :: q(:,:,:) !< The field: read by MPI, in place, until `wait`.
!endregion field
real(R8P), allocatable  :: flux(:,:,:)   !< The fluxes.
real(R8P), allocatable  :: back(:,:)     !< A block read back.
type(hdf5_file)         :: f             !< The checkpoint.
type(hdf5_error)        :: error         !< The error.
integer                 :: me            !< This rank.
integer                 :: ranks         !< The ranks.
integer                 :: r, b          !< Counters.
logical                 :: same          !< Every block is read back as written.
logical                 :: halting(3)    !< The floating-point exceptions that stop the program (debug modes).

call ieee_get_halting_mode(ieee_usual, halting) ! the MPI library may divide by zero while it starts (hwloc)
call ieee_set_halting_mode(ieee_usual, .false.)
call MPI_Init
call ieee_set_halting_mode(ieee_usual, halting)
call MPI_Comm_rank(MPI_COMM_WORLD, me)
call MPI_Comm_size(MPI_COMM_WORLD, ranks)
allocate(q(NX,NX,BLOCKS), flux(NX,NX,BLOCKS), back(NX,NX))
do b = 1, BLOCKS
   q(:,:,b) = field(me, b)
enddo

!region declare
call f%create('checkpoint.h5', error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
do r = 0, ranks - 1 ! every rank declares every block, in the same order
   do b = 1, BLOCKS
      call f%declare(path_of(r, b), 0._R8P, [NX, NX], error, owner=int(r, I4P))
   enddo
enddo
!endregion declare
!region overlap
do b = 1, BLOCKS
   call f%write(path_of(me, b), q(:,:,b), error, nonblocking=.true.) ! returns at once: MPI reads q(:,:,b) where it is
enddo
call fluxes(q, flux)   ! q is read, not changed: the writes go on
call f%wait(error)     ! every block is in the file: q is the program's again
q = q + 0.1_R8P * flux ! now q may change
call f%close(error)
!endregion overlap
if (error%failed()) error stop 'hdfor_example_mpi_overlap: '//trim(error%message)

call MPI_Barrier(MPI_COMM_WORLD)
if (me == 0) then
   same = .true.
   call f%open('checkpoint.h5', error)
   do r = 0, ranks - 1
      do b = 1, BLOCKS
         call f%read(path_of(r, b), back, error)
         same = same .and. .not.error%failed() .and. all(back == field(r, b))
      enddo
   enddo
   call f%close(error)
   open(newunit=r, file='checkpoint.h5', status='old')
   close(r, status='delete')
   if (.not.same) error stop 'hdfor_example_mpi_overlap: a block is not read back as written'
   print '(A,I0,A)', 'hdfor_example_mpi_overlap: ', BLOCKS, ' blocks of each rank written while computing, read back as written'
endif
call MPI_Finalize
contains
   !region fluxes
   subroutine fluxes(q, flux)
   !< The fluxes of the field: differences along the first dimension.
   real(R8P), intent(in), asynchronous :: q(:,:,:)    !< The field, read by MPI meanwhile: asynchronous here too.
   real(R8P), intent(out)              :: flux(:,:,:) !< The fluxes.

   flux = 0._R8P
   flux(2:,:,:) = q(2:,:,:) - q(:size(q,1)-1,:,:)
   endsubroutine fluxes
   !endregion fluxes

   function path_of(r, b) result(path)
   !< Return the path of a block of a rank.
   integer, intent(in)       :: r    !< The rank.
   integer, intent(in)       :: b    !< The block.
   character(:), allocatable :: path !< Its path.
   character(32)             :: text !< The path, padded.

   write(text, '(A,I4.4,A,I0)') '/rank', r, '/block', b
   path = trim(text)
   endfunction path_of

   pure function field(r, b) result(v)
   !< Return the field of a block of a rank, as it is first.
   integer, intent(in) :: r              !< The rank.
   integer, intent(in) :: b              !< The block.
   real(R8P)           :: v(NX,NX)       !< The field.
   integer(I8P)        :: i, j           !< Counters.

   do j = 1_I8P, NX
      do i = 1_I8P, NX
         v(i,j) = real(r, R8P) * 100._R8P + real(b, R8P) + real(i * j, R8P) * 1.e-4_R8P
      enddo
   enddo
   endfunction field
endprogram hdfor_example_mpi_overlap

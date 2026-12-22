!< HDFor example: a checkpoint of a field on the GPU, written while the GPU computes (docs/guide/parallel.md).
program hdfor_example_mpi_gpu
!< HDFor example: a checkpoint of a field on the GPU, written while the GPU computes (docs/guide/parallel.md).
!<
!< Built and run by the MPI tests (modes tests-*-mpi, `scripts/run_tests.sh`), at any number of ranks; its regions are shown in
!< the guide (`scripts/docs_examples.sh` extracts them). With nvfortran (mode tests-nvf-mpi, `-acc=gpu,host`) the field lives on
!< the GPU, one per rank of a node in turn; with no GPU, and with the other compilers, which read the directives as comments,
!< the same program runs on the host. Each rank owns BLOCKS blocks of a field with one ghost cell around each: it relaxes them
!< STEPS times, copies the field to the host, queues STEPS relaxations more on the GPU, starts the writes of the blocks (their
!< interiors, without the ghost cells: HDFor copies them while the GPU computes), then waits for both. Each rank reads its blocks back: they must be the
!< field as it was copied.
use hdfor, only : hdf5_error, hdf5_file
use hdfor_mpi, only : mpi_store
use, intrinsic :: ieee_exceptions, only : ieee_get_halting_mode, ieee_set_halting_mode, ieee_usual
use mpi_f08, only : MPI_Comm, MPI_COMM_TYPE_SHARED, MPI_COMM_WORLD, MPI_INFO_NULL, MPI_Barrier, MPI_Comm_free, &
                    MPI_Comm_rank, MPI_Comm_size, MPI_Comm_split_type, MPI_Finalize, MPI_Init
#ifdef _OPENACC
use openacc, only : acc_device_nvidia, acc_get_num_devices, acc_set_device_num
#endif
use penf, only : I4P, I8P, R8P
implicit none
integer(I8P), parameter :: NX = 32_I8P   !< Cells of a block, each way, without the ghost cells.
integer,      parameter :: BLOCKS = 4    !< Blocks of each rank.
integer,      parameter :: STEPS = 20    !< Steps of relaxation before and after the checkpoint.
!region field
real(R8P), allocatable, asynchronous, target :: q(:,:,:,:) !< The field, ghost cells included: on the GPU, its copy here.
real(R8P), allocatable  :: w(:,:,:,:)    !< The field relaxed, on the GPU only.
!endregion field
real(R8P), allocatable  :: kept(:,:,:,:) !< The interiors as they were copied, to check the file against.
real(R8P), allocatable  :: back(:,:,:)   !< A block read back.
type(hdf5_file)         :: f             !< The checkpoint.
type(hdf5_error)        :: error         !< The error.
integer                 :: me            !< This rank.
integer                 :: ranks         !< The ranks.
integer                 :: r, b, s       !< Counters.
logical                 :: same          !< Every block is read back as written.
logical                 :: on_gpu = .false. !< The field is on a GPU, apart from its copy on the host.
logical                 :: halting(3)    !< The floating-point exceptions that stop the program (debug modes).

call ieee_get_halting_mode(ieee_usual, halting) ! the MPI library may divide by zero while it starts (hwloc)
call ieee_set_halting_mode(ieee_usual, .false.)
call MPI_Init
call ieee_set_halting_mode(ieee_usual, halting)
call MPI_Comm_rank(MPI_COMM_WORLD, me)
call MPI_Comm_size(MPI_COMM_WORLD, ranks)
call pick_device
allocate(q(0:NX+1,0:NX+1,0:NX+1,BLOCKS), w(0:NX+1,0:NX+1,0:NX+1,BLOCKS))
do b = 1, BLOCKS
   q(:,:,:,b) = field(me, b)
enddo
w = q
!$acc enter data copyin(q, w)
do s = 1, STEPS
   call relax(q, w)
enddo

call f%create('checkpoint_gpu.h5', error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
do r = 0, ranks - 1 ! every rank declares every block, in the same order
   do b = 1, BLOCKS
      call f%declare(path_of(r, b), 0._R8P, [NX, NX, NX], error, owner=int(r, I4P))
   enddo
enddo
!$acc wait(1)
!$acc update self(q)
kept = q(1:NX,1:NX,1:NX,:) ! the interiors at the checkpoint, to check the file against
!region checkpoint
!$acc update self(q)      ! the field of this step, copied to the host: the GPU waits for this copy only
if (on_gpu) then          ! the next steps queued first (async): they change the field on the GPU, not its copy here
   do s = 1, STEPS
      call relax(q, w)
   enddo
endif
do b = 1, BLOCKS          ! the interior of a block is not contiguous: HDFor copies it, and the call returns
   call f%write(path_of(me, b), q(1:NX,1:NX,1:NX,b), error, nonblocking=.true.)
enddo
if (.not.on_gpu) then     ! on the host there is one field: the steps change it once HDFor has copied the blocks
   do s = 1, STEPS
      call relax(q, w)
   enddo
endif
call f%wait(error)        ! the blocks are in the file
!$acc wait(1)
call f%close(error)
!endregion checkpoint
if (error%failed()) error stop 'hdfor_example_mpi_gpu: '//trim(error%message)
!$acc exit data delete(q, w)

allocate(back(NX,NX,NX)) ! each rank its own blocks
call MPI_Barrier(MPI_COMM_WORLD)
same = .true.
call f%open('checkpoint_gpu.h5', error)
do b = 1, BLOCKS
   call f%read(path_of(me, b), back, error)
   same = same .and. .not.error%failed() .and. all(back == kept(:,:,:,b))
enddo
call f%close(error)
call MPI_Barrier(MPI_COMM_WORLD)
if (me == 0) then
   open(newunit=r, file='checkpoint_gpu.h5', status='old')
   close(r, status='delete')
endif
if (.not.same) error stop 'hdfor_example_mpi_gpu: a block is not read back as written'
if (me == 0) print '(A,I0,A)', 'hdfor_example_mpi_gpu: ', BLOCKS, &
                               ' blocks of each rank written while the GPU relaxed them, read back as written'
call MPI_Finalize
contains
   !region relax
   subroutine relax(q, w)
   !< Relax the field once, on the GPU: each cell the mean of its six neighbours. Queued (async), the host goes on.
   real(R8P), intent(inout) :: q(0:,0:,0:,:) !< The field, on the GPU: its copy on the host is not touched.
   real(R8P), intent(inout) :: w(0:,0:,0:,:) !< The field relaxed.
   integer(I8P)             :: i, j, k      !< Counters.
   integer                  :: b            !< Counter.

   !$acc parallel loop collapse(4) present(q, w) async(1)
   do b = 1, size(q, 4)
      do k = 1_I8P, NX
         do j = 1_I8P, NX
            do i = 1_I8P, NX
               w(i,j,k,b) = (q(i-1,j,k,b) + q(i+1,j,k,b) + q(i,j-1,k,b) + q(i,j+1,k,b) + q(i,j,k-1,b) + q(i,j,k+1,b)) / 6._R8P
            enddo
         enddo
      enddo
   enddo
   !$acc parallel loop collapse(4) present(q, w) async(1)
   do b = 1, size(q, 4)
      do k = 1_I8P, NX
         do j = 1_I8P, NX
            do i = 1_I8P, NX
               q(i,j,k,b) = w(i,j,k,b)
            enddo
         enddo
      enddo
   enddo
   endsubroutine relax
   !endregion relax

   subroutine pick_device
   !< Give each rank of a node one of its GPUs in turn (none: the host).
   type(MPI_Comm) :: node    !< The ranks of this node.
   integer        :: local   !< This rank among them.
#ifdef _OPENACC
   integer        :: devices !< The GPUs of the node.
#endif

   call MPI_Comm_split_type(MPI_COMM_WORLD, MPI_COMM_TYPE_SHARED, 0, MPI_INFO_NULL, node)
   call MPI_Comm_rank(node, local)
   call MPI_Comm_free(node)
#ifdef _OPENACC
   devices = acc_get_num_devices(acc_device_nvidia)
   on_gpu = devices > 0
   if (on_gpu) call acc_set_device_num(mod(local, devices), acc_device_nvidia)
#else
   if (local < 0) error stop 'hdfor_example_mpi_gpu: no rank in the node' ! local is used either way
#endif
   endsubroutine pick_device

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
   !< Return the field of a block of a rank, ghost cells included, as it is first.
   integer, intent(in) :: r                        !< The rank.
   integer, intent(in) :: b                        !< The block.
   real(R8P)           :: v(0:NX+1,0:NX+1,0:NX+1) !< The field.
   integer(I8P)        :: i, j, k                  !< Counters.

   do k = 0_I8P, NX + 1_I8P
      do j = 0_I8P, NX + 1_I8P
         do i = 0_I8P, NX + 1_I8P
            v(i,j,k) = real(r, R8P) * 100._R8P + real(b, R8P) + real(i * j + k, R8P) * 1.e-3_R8P
         enddo
      enddo
   enddo
   endfunction field
endprogram hdfor_example_mpi_gpu

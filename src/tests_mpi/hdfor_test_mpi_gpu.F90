!< HDFor test: a checkpoint of a field on the GPU written while the GPU computes (szaghi/HDFor#4 5.6, D19 B).
program hdfor_test_mpi_gpu
!< HDFor test: a checkpoint of a field on the GPU written while the GPU computes (szaghi/HDFor#4 5.6, D19 B).
!<
!< Each rank owns BLOCKS blocks of NX**3 cells with one ghost cell around each, on the GPU (nvfortran, mode tests-nvf-mpi,
!< `-acc=gpu,host`; one GPU of the node per rank in turn), else on the host (no GPU, or another compiler: the directives are
!< comments). Every rank declares the blocks of every rank. First the field is copied to the host and written at once: its
!< time sets how many steps of relaxation the GPU does next, timed alone, so that they last as long as the writes. Then the
!< checkpoint: the field copied to the host again, the interiors of its blocks written with `nonblocking=.true.` (HDFor copies
!< them: not contiguous), the same steps queued on the GPU (async), `wait`; its time against the steps alone is the ratio of
!< 5.6's gate. On a GPU, the same once more with the steps queued before the writes start, so that HDFor's copy overlaps them
!< too (the steps change the field on the GPU only). Each file must be, byte for byte, the one written at once from the same
!< values afterwards, and each rank reads its blocks back as they were copied.
!<
!< With HDFOR_TEST_GPU_TIMING the ratio must be below 1.3 (5.6's gate): a timing in a suite run on a loaded machine is not a
!< check. HDFOR_TEST_GPU_NX sets NX (default 32); with HDFOR_TEST_OUTPUT the files go to that directory and stay there.
use hdfor
use hdfor_mpi, only : mpi_store
use, intrinsic :: ieee_exceptions, only : ieee_get_halting_mode, ieee_set_halting_mode, ieee_usual
use mpi_f08
#ifdef _OPENACC
use openacc, only : acc_device_nvidia, acc_get_num_devices, acc_set_device_num
#endif
use penf, only : I1P, I4P, I8P, R8P
implicit none
integer,      parameter   :: BLOCKS = 4     !< Blocks of each rank.
integer,      parameter   :: HOW_AT_ONCE = 0    !< Copied from the GPU, written at once.
integer,      parameter   :: HOW_REFERENCE = 1  !< Written at once from the host, as it is.
integer,      parameter   :: HOW_STARTED = 2    !< Copied, the writes started, then the steps queued on the GPU.
integer,      parameter   :: HOW_QUEUED = 3     !< Copied, the steps queued on the GPU, then the writes started (a GPU only).
integer(I8P)              :: nx = 32_I8P    !< Cells of a block, each way, without the ghost cells.
character(:), allocatable :: output         !< Directory of the files.
character(512)            :: argument       !< Value of an environment variable.
logical                   :: is_kept        !< The files stay.
logical                   :: is_timed       !< The overlap is checked, not only printed.
logical                   :: on_gpu = .false. !< The field is on a GPU.
integer                   :: me             !< This rank.
integer                   :: ranks          !< The ranks.
integer(I4P)              :: checks = 0     !< Checks done.
integer(I4P)              :: failures = 0   !< Checks failed.
integer(I4P)              :: all_failures   !< Checks failed, on every rank.
logical                   :: halting(3)     !< The floating-point exceptions that stop the program (debug modes).
real(R8P), allocatable, asynchronous, target :: q(:,:,:,:) !< The field, ghost cells included: on the GPU, its copy here.
real(R8P), allocatable    :: w(:,:,:,:)     !< The field relaxed.
real(R8P), allocatable    :: kept(:,:,:,:)  !< The interiors as copied for the checkpoint.
real(R8P)                 :: step           !< Time of a step, the slowest rank.
real(R8P)                 :: at_once        !< Time of the copy and the writes at once, the slowest rank.
real(R8P)                 :: alone          !< Time of the steps alone, the slowest rank.
real(R8P)                 :: overlapped     !< Time of the copy, the writes started, the steps and the waits, the slowest rank.
real(R8P)                 :: queued_t = 0._R8P !< The same, the steps queued before the writes are started.
real(R8P)                 :: started        !< Of the last, the copy, the writes started (and the steps queued), the slowest rank.
real(R8P)                 :: started_s      !< Those of HOW_STARTED.
real(R8P)                 :: unused         !< A time not used.
integer                   :: steps          !< Steps as long as the writes at once.
integer                   :: status         !< Status of a read.
integer                   :: length         !< Length of an environment variable.
integer                   :: s              !< Counter.

call ieee_get_halting_mode(ieee_usual, halting) ! the MPI library may divide by zero while it starts (hwloc)
call ieee_set_halting_mode(ieee_usual, .false.)
call MPI_Init
call ieee_set_halting_mode(ieee_usual, halting)
call MPI_Comm_rank(MPI_COMM_WORLD, me)
call MPI_Comm_size(MPI_COMM_WORLD, ranks)
! set or not by the length: with -acc, nvfortran 26.9 gives `argument /= ''` the value of the first comparison to all of them
call get_environment_variable('HDFOR_TEST_OUTPUT', argument, length)
is_kept = length > 0
output = ''
if (is_kept) output = trim(argument)//'/'
call get_environment_variable('HDFOR_TEST_GPU_TIMING', argument, length)
is_timed = length > 0
call get_environment_variable('HDFOR_TEST_GPU_NX', argument, length)
if (length > 0) then
   read(argument, *, iostat=status) nx
   if (status /= 0 .or. nx < 1_I8P) error stop 'hdfor_test_mpi_gpu: HDFOR_TEST_GPU_NX is not a number of cells'
endif
call pick_device
allocate(q(0:nx+1,0:nx+1,0:nx+1,BLOCKS), w(0:nx+1,0:nx+1,0:nx+1,BLOCKS))
call fill(q)
w = q
!$acc enter data copyin(q, w)
do s = 1, 3 ! warm up
   call relax(q, w)
enddo
step = timed_steps(10) / 10._R8P

at_once = written(output//'hdfor_written_mpi_gpu_at_once.h5', HOW_AT_ONCE, 0)
steps = max(1, nint(at_once / max(step, 1.e-9_R8P)))
alone = timed_steps(steps)
!$acc update self(q)
kept = q(1:nx,1:nx,1:nx,:)
overlapped = written(output//'hdfor_written_mpi_gpu.h5', HOW_STARTED, steps)
started_s = started
if (on_gpu) then ! the steps change the field on the GPU only: they may be queued before the writes start
   !$acc update device(q)
   queued_t = written(output//'hdfor_written_mpi_gpu_queued.h5', HOW_QUEUED, steps)
endif
q(1:nx,1:nx,1:nx,:) = kept ! the values of the checkpoint, written again at once: the files must be the same
unused = written(output//'hdfor_written_mpi_gpu_reference.h5', HOW_REFERENCE, 0)
!$acc exit data delete(q, w)
call compare(output//'hdfor_written_mpi_gpu_reference.h5', output//'hdfor_written_mpi_gpu.h5', &
             'copied from the GPU, started, the steps queued, waited')
call read_back(output//'hdfor_written_mpi_gpu.h5')
if (on_gpu) call compare(output//'hdfor_written_mpi_gpu_reference.h5', output//'hdfor_written_mpi_gpu_queued.h5', &
                         'copied from the GPU, the steps queued, started, waited')
if (me == 0) then
   print '(A,A,A,I0,A,I0,A,ES10.3,A)', 'hdfor_test_mpi_gpu: field on the ', merge('GPU ', 'host', on_gpu), ', ', BLOCKS, &
         ' blocks of ', nx, '**3 cells per rank; a step ', step, ' s'
   print '(A,F9.4,A,I0,A,F9.4,A)', 'hdfor_test_mpi_gpu: copy and writes at once ', at_once, ' s; ', steps, ' steps alone ', &
         alone, ' s'
   print '(A,F9.4,A,F9.4,A,F6.3)', 'hdfor_test_mpi_gpu: started then queued: copy and writes started ', started_s, &
         ' s; with the steps and the waits ', overlapped, ' s; ratio ', overlapped / max(alone, 1.e-9_R8P)
   if (on_gpu) print '(A,F9.4,A,F9.4,A,F6.3)', 'hdfor_test_mpi_gpu: queued then started: copy, steps queued, writes started ', &
                     started, ' s; with the waits ', queued_t, ' s; ratio ', queued_t / max(alone, 1.e-9_R8P)
endif
if (is_timed) call check(min(overlapped, merge(queued_t, overlapped, on_gpu)) < 1.3_R8P * alone, &
                         'the checkpoint overlaps the steps on the GPU (ratio below 1.3)')
call delete(output//'hdfor_written_mpi_gpu_at_once.h5')
call delete(output//'hdfor_written_mpi_gpu.h5')
call delete(output//'hdfor_written_mpi_gpu_reference.h5')
if (on_gpu) call delete(output//'hdfor_written_mpi_gpu_queued.h5')
call MPI_Allreduce(failures, all_failures, 1, MPI_INTEGER, MPI_SUM, MPI_COMM_WORLD)
if (me == 0 .and. all_failures == 0) print '(A,I0,A,I0,A)', 'hdfor_test_mpi_gpu: ok (', checks, ' checks, ', ranks, ' ranks)'
call MPI_Finalize
if (all_failures > 0) error stop 'hdfor_test_mpi_gpu: failed'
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
   if (local < 0) error stop 'hdfor_test_mpi_gpu: no rank in the node' ! local is used either way
#endif
   endsubroutine pick_device

   subroutine fill(y)
   !< The field of this rank as it is first, ghost cells included: each cell its own value.
   real(R8P), intent(out) :: y(0:,0:,0:,:) !< The field.
   integer(I8P)           :: i, j, k       !< Counters.
   integer                :: d             !< Counter.

   do d = 1, BLOCKS
      do k = 0_I8P, nx + 1_I8P
         do j = 0_I8P, nx + 1_I8P
            do i = 0_I8P, nx + 1_I8P
               y(i,j,k,d) = real(me, R8P) * 100._R8P + real(d, R8P) + real(i * j + k, R8P) * 1.e-3_R8P
            enddo
         enddo
      enddo
   enddo
   endsubroutine fill

   subroutine relax(q, w)
   !< Relax the field once, on the GPU: each cell the mean of its six neighbours. Queued (async), the host goes on.
   real(R8P), intent(inout) :: q(0:,0:,0:,:) !< The field, on the GPU: its copy on the host is not touched.
   real(R8P), intent(inout) :: w(0:,0:,0:,:) !< The field relaxed.
   integer(I8P)             :: i, j, k      !< Counters.
   integer                  :: d            !< Counter.

   !$acc parallel loop collapse(4) present(q, w) async(1)
   do d = 1, size(q, 4)
      do k = 1_I8P, nx
         do j = 1_I8P, nx
            do i = 1_I8P, nx
               w(i,j,k,d) = (q(i-1,j,k,d) + q(i+1,j,k,d) + q(i,j-1,k,d) + q(i,j+1,k,d) + q(i,j,k-1,d) + q(i,j,k+1,d)) / 6._R8P
            enddo
         enddo
      enddo
   enddo
   !$acc parallel loop collapse(4) present(q, w) async(1)
   do d = 1, size(q, 4)
      do k = 1_I8P, nx
         do j = 1_I8P, nx
            do i = 1_I8P, nx
               q(i,j,k,d) = w(i,j,k,d)
            enddo
         enddo
      enddo
   enddo
   endsubroutine relax

   function timed_steps(n) result(t)
   !< Return the time of n steps on the GPU, waited for, the slowest rank.
   integer, intent(in) :: n    !< Steps.
   real(R8P)           :: t    !< The time.
   real(R8P)           :: mine !< The time of this rank.
   integer             :: k    !< Counter.

   !$acc wait(1)
   call MPI_Barrier(MPI_COMM_WORLD)
   mine = MPI_Wtime()
   do k = 1, n
      call relax(q, w)
   enddo
   !$acc wait(1)
   mine = MPI_Wtime() - mine
   call MPI_Allreduce(mine, t, 1, MPI_DOUBLE_PRECISION, MPI_MAX, MPI_COMM_WORLD)
   endfunction timed_steps

   function path_of(r, d) result(path)
   !< Return the path of a block of a rank.
   integer, intent(in) :: r, d !< The rank and the block.
   character(32)       :: path !< Its path.

   write(path, '(A,I4.4,A,I1)') '/rank', r, '/block', d
   endfunction path_of

   function written(filename, how, n) result(t)
   !< Write the file: every rank declares every block, copies its field from the GPU (but the HOW_REFERENCE, written from the host
   !< as it is) and writes the interiors of its blocks, at once or started; started, n steps are queued on the GPU after the
   !< writes start (HOW_STARTED) or before (HOW_QUEUED), then the writes and the steps are waited for. Return the time from the copy
   !< to the waits, the slowest rank.
   character(*), intent(in) :: filename   !< Name of the file.
   integer,      intent(in) :: how        !< HOW_AT_ONCE, HOW_REFERENCE, HOW_STARTED or HOW_QUEUED.
   integer,      intent(in) :: n          !< Steps queued meanwhile.
   real(R8P)                :: t          !< The time.
   type(hdf5_file)          :: f          !< The file.
   type(hdf5_error)         :: error      !< The error.
   real(R8P)                :: mine       !< The time of this rank.
   real(R8P)                :: start      !< Time to copy, start the writes and queue the steps, this rank.
   integer                  :: r, d, k    !< Counters.

   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call check(error%code == HDF5_OK, filename//': created')
   do r = 0, ranks - 1
      do d = 1, BLOCKS
         call f%declare(trim(path_of(r, d)), 0._R8P, [nx, nx, nx], error, owner=int(r, I4P))
      enddo
   enddo
   call check(error%code == HDF5_OK, filename//': declared')
   !$acc wait(1)
   call MPI_Barrier(MPI_COMM_WORLD)
   mine = MPI_Wtime()
   if (how /= HOW_REFERENCE) then
      !$acc update self(q)
   endif
   if (how == HOW_QUEUED) then
      do k = 1, n
         call relax(q, w)
      enddo
   endif
   do d = 1, BLOCKS
      if (how == HOW_STARTED .or. how == HOW_QUEUED) then
         call f%write(trim(path_of(me, d)), q(1:nx,1:nx,1:nx,d), error, nonblocking=.true.)
      else
         call f%write(trim(path_of(me, d)), q(1:nx,1:nx,1:nx,d), error)
      endif
      call check(error%code == HDF5_OK, filename//': '//trim(path_of(me, d))//' written')
   enddo
   if (how == HOW_STARTED .or. how == HOW_QUEUED) then
      start = MPI_Wtime() - mine
      if (how == HOW_STARTED) then
         do k = 1, n
            call relax(q, w)
         enddo
      endif
      call f%wait(error)
      call check(error%code == HDF5_OK, filename//': waited')
      !$acc wait(1)
      call MPI_Allreduce(start, started, 1, MPI_DOUBLE_PRECISION, MPI_MAX, MPI_COMM_WORLD)
   endif
   mine = MPI_Wtime() - mine
   call f%close(error)
   call check(error%code == HDF5_OK, filename//': closed')
   call MPI_Allreduce(mine, t, 1, MPI_DOUBLE_PRECISION, MPI_MAX, MPI_COMM_WORLD)
   endfunction written

   subroutine read_back(filename)
   !< Check that each rank reads its blocks back as they were copied for the checkpoint.
   character(*), intent(in) :: filename !< Name of the file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   real(R8P), allocatable   :: back(:,:,:) !< A block read back.
   logical                  :: same     !< The blocks are read back as copied.
   integer                  :: d        !< Counter.

   call MPI_Barrier(MPI_COMM_WORLD)
   allocate(back(nx,nx,nx))
   same = .true.
   call f%open(filename, error)
   do d = 1, BLOCKS
      call f%read(trim(path_of(me, d)), back, error)
      same = same .and. .not.error%failed() .and. all(back == kept(:,:,:,d))
   enddo
   call f%close(error)
   call check(same, filename//': the blocks of this rank read back as copied from the GPU')
   endsubroutine read_back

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
endprogram hdfor_test_mpi_gpu

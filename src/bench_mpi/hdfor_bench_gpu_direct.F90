!< HDFor benchmark: an array on the GPU written by MPI-IO from the GPU, against copied to the host first (szaghi/HDFor#4, D20).
program hdfor_bench_gpu_direct
!< HDFor benchmark: an array on the GPU written by MPI-IO from the GPU, against copied to the host first (szaghi/HDFor#4, D20).
!<
!< No HDFor here: the question is MPI's. Each rank holds N reals on the GPU (OpenACC) and writes them to its part of one file
!< with `MPI_File_write_at_all`, REPETITIONS times each way: from the host, after `!$acc update self`; and from the GPU, the
!< device address handed to MPI (`!$acc host_data use_device`), which an MPI built with CUDA (Open MPI's accelerator framework)
!< accepts. The file of each way is read back by its ranks and checked; the medians of the slowest rank are printed.
!<
!< Usage: mpirun -np P hdfor_bench_gpu_direct DIRECTORY [MB_PER_RANK [REPETITIONS]]   (defaults: 256 MB, 21)
use, intrinsic :: ieee_exceptions, only : ieee_get_halting_mode, ieee_set_halting_mode, ieee_usual
use mpi_f08
#ifdef _OPENACC
use openacc, only : acc_device_nvidia, acc_get_num_devices, acc_set_device_num
#endif
use penf, only : I8P, R8P
implicit none
character(512)            :: argument   !< A command-line argument.
character(:), allocatable :: directory  !< Where the files go.
integer(I8P)              :: n          !< Reals of each rank.
integer                   :: repetitions = 21 !< Writes of each way.
integer                   :: megabytes = 256  !< MB of each rank.
real(R8P), allocatable    :: q(:)       !< The array: on the GPU, and its copy here.
real(R8P), allocatable    :: t_host(:)  !< Times from the host, update included, the slowest rank.
real(R8P), allocatable    :: t_copy(:)  !< Of those, the update alone.
real(R8P), allocatable    :: t_gpu(:)   !< Times from the GPU, the slowest rank.
logical                   :: halting(3) !< The floating-point exceptions that stop the program (debug modes).
logical                   :: right(2)   !< Each file read back right, every rank.
integer                   :: me         !< This rank.
integer                   :: ranks      !< The ranks.
integer                   :: k          !< Counter.

call ieee_get_halting_mode(ieee_usual, halting) ! the MPI library may divide by zero while it starts (hwloc)
call ieee_set_halting_mode(ieee_usual, .false.)
call MPI_Init
call ieee_set_halting_mode(ieee_usual, halting)
call MPI_Comm_rank(MPI_COMM_WORLD, me)
call MPI_Comm_size(MPI_COMM_WORLD, ranks)
call get_command_argument(1, argument)
directory = trim(argument)
if (directory == '') directory = '.'
call get_command_argument(2, argument)
if (len_trim(argument) > 0) read(argument, *) megabytes
call get_command_argument(3, argument)
if (len_trim(argument) > 0) read(argument, *) repetitions
n = int(megabytes, I8P) * 131072_I8P
call pick_device
allocate(q(n), t_host(repetitions), t_copy(repetitions), t_gpu(repetitions))
!$acc enter data create(q)
call fill_on_gpu
do k = 1, repetitions
   call write_once(directory//'/gpu_direct_host.bin', .false., t_host(k), t_copy(k))
   call write_once(directory//'/gpu_direct_gpu.bin', .true., t_gpu(k))
enddo
right(1) = read_back(directory//'/gpu_direct_host.bin')
right(2) = read_back(directory//'/gpu_direct_gpu.bin')
!$acc exit data delete(q)
call MPI_Barrier(MPI_COMM_WORLD)
if (me == 0) then
   print '(A,I0,A,I0,A,I0,A)', 'hdfor_bench_gpu_direct: ', ranks, ' ranks, ', megabytes, ' MB each, medians of ', repetitions, &
                              ' writes, the slowest rank'
   print '(A,F9.4,A,F9.4,A,L1)', '  from the host: update self + write ', median(t_host), ' s (update ', median(t_copy), &
                                 ' s); file right ', right(1)
   print '(A,F9.4,A,L1)', '  from the GPU:  write                ', median(t_gpu), ' s; file right ', right(2)
   print '(A,F7.3)', '  GPU over host: ', median(t_gpu) / max(median(t_host), 1.e-9_R8P)
   open(newunit=k, file=directory//'/gpu_direct_host.bin', status='old')
   close(k, status='delete')
   open(newunit=k, file=directory//'/gpu_direct_gpu.bin', status='old')
   close(k, status='delete')
endif
call MPI_Finalize
if (.not.all(right)) error stop 'hdfor_bench_gpu_direct: a file is not read back as written'
contains
   subroutine pick_device
   !< Give each rank of a node one of its GPUs in turn.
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
   if (devices < 1) error stop 'hdfor_bench_gpu_direct: no GPU'
   call acc_set_device_num(mod(local, devices), acc_device_nvidia)
#else
   error stop 'hdfor_bench_gpu_direct: built without OpenACC'
#endif
   endsubroutine pick_device

   subroutine fill_on_gpu
   !< The values, set on the GPU: each element its own.
   integer(I8P) :: i !< Counter.

   !$acc parallel loop present(q)
   do i = 1_I8P, n
      q(i) = real(me, R8P) * 1.e9_R8P + real(i, R8P)
   enddo
   endsubroutine fill_on_gpu

   subroutine write_once(filename, from_gpu, t, t_update)
   !< Write the array of each rank to its part of the file, from the host (copied first) or from the GPU; the slowest rank's time.
   character(*), intent(in)            :: filename !< Name of the file.
   logical,      intent(in)            :: from_gpu !< The device address is handed to MPI.
   real(R8P),    intent(out)           :: t        !< The time, the slowest rank.
   real(R8P),    intent(out), optional :: t_update !< The time of the copy to the host, the slowest rank.
   type(MPI_File)                      :: fh       !< The file.
   integer(MPI_OFFSET_KIND)            :: offset   !< Where this rank writes.
   real(R8P)                           :: mine(2)  !< Times of this rank: all, update.
   real(R8P)                           :: most(2)  !< The slowest rank's.

   offset = int(me, MPI_OFFSET_KIND) * int(n, MPI_OFFSET_KIND) * 8_MPI_OFFSET_KIND
   call MPI_File_open(MPI_COMM_WORLD, filename, MPI_MODE_CREATE + MPI_MODE_WRONLY, MPI_INFO_NULL, fh)
   call MPI_Barrier(MPI_COMM_WORLD)
   mine = 0._R8P
   mine(1) = MPI_Wtime()
   if (from_gpu) then
      !$acc host_data use_device(q)
      call MPI_File_write_at_all(fh, offset, q, int(n), MPI_DOUBLE_PRECISION, MPI_STATUS_IGNORE)
      !$acc end host_data
   else
      !$acc update self(q)
      mine(2) = MPI_Wtime() - mine(1)
      call MPI_File_write_at_all(fh, offset, q, int(n), MPI_DOUBLE_PRECISION, MPI_STATUS_IGNORE)
   endif
   mine(1) = MPI_Wtime() - mine(1)
   call MPI_File_close(fh)
   call MPI_Allreduce(mine, most, 2, MPI_DOUBLE_PRECISION, MPI_MAX, MPI_COMM_WORLD)
   t = most(1)
   if (present(t_update)) t_update = most(2)
   endsubroutine write_once

   function read_back(filename) result(is_right)
   !< Return true if every rank reads its part of the file back as the values set on the GPU.
   character(*), intent(in) :: filename !< Name of the file.
   logical                  :: is_right !< Every rank's part is right.
   type(MPI_File)           :: fh       !< The file.
   real(R8P), allocatable   :: back(:)  !< This rank's part.
   integer(I8P)             :: i        !< Counter.
   logical                  :: mine     !< This rank's part is right.

   allocate(back(n))
   back = -1._R8P
   call MPI_File_open(MPI_COMM_WORLD, filename, MPI_MODE_RDONLY, MPI_INFO_NULL, fh)
   call MPI_File_read_at_all(fh, int(me, MPI_OFFSET_KIND) * int(n, MPI_OFFSET_KIND) * 8_MPI_OFFSET_KIND, back, int(n), &
                             MPI_DOUBLE_PRECISION, MPI_STATUS_IGNORE)
   call MPI_File_close(fh)
   mine = .true.
   do i = 1_I8P, n
      mine = mine .and. back(i) == real(me, R8P) * 1.e9_R8P + real(i, R8P)
   enddo
   call MPI_Allreduce(mine, is_right, 1, MPI_LOGICAL, MPI_LAND, MPI_COMM_WORLD)
   endfunction read_back

   function median(x) result(m)
   !< Return the median of the times.
   real(R8P), intent(in) :: x(:) !< The times.
   real(R8P)             :: m    !< Their median.
   real(R8P)             :: y(size(x)) !< Sorted.
   real(R8P)             :: swap !< Swap.
   integer               :: i, j !< Counters.

   y = x
   do i = 2, size(y)
      swap = y(i)
      j = i - 1
      do while (j >= 1)
         if (y(j) <= swap) exit
         y(j+1) = y(j)
         j = j - 1
      enddo
      y(j+1) = swap
   enddo
   m = y((size(y) + 1) / 2)
   if (mod(size(y), 2) == 0) m = 0.5_R8P * (y(size(y) / 2) + y(size(y) / 2 + 1))
   endfunction median
endprogram hdfor_bench_gpu_direct

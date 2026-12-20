!< HDFor test: a file of all the ranks, written from the nodes they run on and read back by each rank, bit by bit (szaghi/HDFor#6).
program hdfor_test_mpi_nodes
!< HDFor test: a file of all the ranks, written from the nodes they run on and read back by each rank, bit by bit (szaghi/HDFor#6).
!<
!< Every rank declares the blocks of every rank in MOTIOn's names and order (`block_<b>-proc<r>-origin`, `-dxdydz`, then 6 fields
!< `-q<v>` of 24^3 reals in one chunk) and writes its own, in four files: plain and compressed, each without alignment and with
!< `mpi_store(comm, align=4096, threshold=1)`. Then every rank opens each file alone and reads its datasets back: each one must
!< be what it wrote, bit by bit. The values depend only on the rank, the block and the field, so a file is the same wherever the
!< ranks run, and scripts/map_damage.py can compare it with one written on one node.
!<
!< On one node every file is right. On several nodes of an NFS file system without OMPIO's lock (`lock_algorithm=1`) the files
!< not aligned are damaged where a page holds the bytes of ranks of two nodes (szaghi/HDFor#6): this test is how that is seen.
!< It prints the nodes it ran on. HDFOR_TEST_NODES_BLOCKS sets the blocks of a rank (2 unless told); with HDFOR_TEST_OUTPUT the
!< files go to that directory and stay there; HDFOR_TEST_NODES_ALIGNED=1 writes only the aligned files.
use hdfor
use hdfor_mpi, only : mpi_store
use, intrinsic :: ieee_exceptions, only : ieee_get_halting_mode, ieee_set_halting_mode, ieee_usual
use mpi_f08
use penf, only : I4P, I8P, R8P
implicit none
integer(I4P), parameter   :: N = 24_I4P      !< Cells of a block, each way.
integer(I4P), parameter   :: FIELDS = 6_I4P  !< Fields of a block.
integer,      parameter   :: PAGE = 4096     !< The alignment of the aligned files, bytes: a page.
character(512)            :: argument        !< Value of an environment variable.
character(:), allocatable :: output          !< Directory of the files.
logical                   :: is_kept         !< The files stay.
logical                   :: only_aligned    !< Only the aligned files are written.
integer(I4P)              :: blocks = 2_I4P  !< Blocks of each rank.
integer                   :: me              !< This rank.
integer                   :: ranks           !< The ranks.
integer                   :: nodes           !< The nodes they run on.
integer                   :: node            !< The node of this rank, from 0.
integer(I4P)              :: checks = 0      !< Datasets checked.
integer(I4P)              :: failures = 0    !< Datasets wrong.
integer(I4P)              :: all_failures    !< Datasets wrong, on every rank.
logical                   :: halting(3)      !< The floating-point exceptions that stop the program (debug modes).

call ieee_get_halting_mode(ieee_usual, halting) ! the MPI library may divide by zero while it starts (hwloc)
call ieee_set_halting_mode(ieee_usual, .false.)
call MPI_Init
call ieee_set_halting_mode(ieee_usual, halting)
call MPI_Comm_rank(MPI_COMM_WORLD, me)
call MPI_Comm_size(MPI_COMM_WORLD, ranks)
call count_nodes
call get_environment_variable('HDFOR_TEST_NODES_BLOCKS', argument)
if (argument /= '') read(argument, *) blocks
call get_environment_variable('HDFOR_TEST_NODES_ALIGNED', argument)
only_aligned = argument == '1'
call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
is_kept = argument /= ''
output = ''
if (is_kept) output = trim(argument)//'/'
if (.not.only_aligned) then
   call test_file(output//'hdfor_written_mpi_nodes_plain.h5', 0, 0_I4P)
   call test_file(output//'hdfor_written_mpi_nodes_deflate.h5', 0, 1_I4P)
endif
call test_file(output//'hdfor_written_mpi_nodes_plain_aligned.h5', PAGE, 0_I4P)
call test_file(output//'hdfor_written_mpi_nodes_deflate_aligned.h5', PAGE, 1_I4P)
call MPI_Allreduce(failures, all_failures, 1, MPI_INTEGER, MPI_SUM, MPI_COMM_WORLD)
if (me == 0) then
   if (all_failures == 0) then
      print '(A,I0,A,I0,A,I0,A)', 'hdfor_test_mpi_nodes: ok (', checks, ' checks, ', ranks, ' ranks on ', nodes, &
                                  trim(merge(' node) ', ' nodes)', nodes == 1))
   else
      print '(A,I0,A,I0,A,I0,A)', 'hdfor_test_mpi_nodes: ', all_failures, ' datasets wrong (', ranks, ' ranks on ', nodes, &
                                  trim(merge(' node) ', ' nodes)', nodes == 1))
   endif
endif
call MPI_Finalize
if (all_failures > 0) error stop 'hdfor_test_mpi_nodes: failed'
contains
   subroutine count_nodes
   !< Count the nodes of the ranks, and number them in the order of their first rank.
   type(MPI_Comm) :: local  !< The ranks of this node.
   integer        :: here   !< This rank on its node.
   integer        :: lead   !< 1 on the first rank of a node.

   call MPI_Comm_split_type(MPI_COMM_WORLD, MPI_COMM_TYPE_SHARED, me, MPI_INFO_NULL, local)
   call MPI_Comm_rank(local, here)
   call MPI_Comm_free(local)
   lead = merge(1, 0, here == 0)
   call MPI_Allreduce(lead, nodes, 1, MPI_INTEGER, MPI_SUM, MPI_COMM_WORLD)
   call MPI_Scan(lead, node, 1, MPI_INTEGER, MPI_SUM, MPI_COMM_WORLD)
   node = node - 1
   endsubroutine count_nodes

   subroutine test_file(filename, align, level)
   !< Write a file of all the ranks, then read back, alone, what this rank wrote.
   character(*), intent(in) :: filename !< The file.
   integer,      intent(in) :: align    !< Alignment, bytes; 0 for none.
   integer(I4P), intent(in) :: level    !< Level of compression of the fields; 0 for none.

   call write_file(filename, align, level)
   call MPI_Barrier(MPI_COMM_WORLD) ! the file is closed on every rank before any reads it
   call read_back(filename)
   call MPI_Barrier(MPI_COMM_WORLD)
   if (.not.is_kept .and. me == 0) call delete(filename)
   endsubroutine test_file

   function name_of(r, b, what) result(name)
   !< Return the name of a dataset of a block, as MOTIOn names it.
   integer,      intent(in)  :: r      !< The rank.
   integer(I4P), intent(in)  :: b      !< The block.
   character(*), intent(in)  :: what   !< `origin`, `dxdydz` or `q<v>`.
   character(:), allocatable :: name   !< Its name.
   character(64)             :: buffer !< Room for it.

   write(buffer, '(A,I9.9,A,I6.6,A)') 'block_', b, '-proc', r, '-'//what
   name = trim(buffer)
   endfunction name_of

   pure function field_name(v) result(name)
   !< Return the name of a field.
   integer(I4P), intent(in) :: v    !< The field.
   character(2)             :: name !< Its name.

   name = 'q'//achar(iachar('0') + v)
   endfunction field_name

   pure subroutine field(r, b, v, q)
   !< Return the values of a field of a block: smooth, as a solution, and different for each rank, block and field.
   integer,      intent(in)  :: r        !< The rank.
   integer(I4P), intent(in)  :: b, v     !< The block, the field.
   real(R8P),    intent(out) :: q(N,N,N) !< The values.
   integer(I4P)              :: i, j, k  !< Counters.

   do k = 1_I4P, N
      do j = 1_I4P, N
         do i = 1_I4P, N
            q(i,j,k) = sin(0.1_R8P * real(i + 2 * j + 3 * k, R8P) + real(b, R8P) + 0.37_R8P * real(r, R8P) + real(v, R8P))
         enddo
      enddo
   enddo
   endsubroutine field

   subroutine write_file(filename, align, level)
   !< Every rank declares every block, in MOTIOn's order, and writes its own.
   character(*), intent(in) :: filename  !< The file.
   integer,      intent(in) :: align     !< Alignment, bytes; 0 for none.
   integer(I4P), intent(in) :: level     !< Level of compression of the fields; 0 for none.
   type(hdf5_file)          :: f         !< The file.
   type(hdf5_error)         :: error     !< The error.
   real(R8P)                :: q(N,N,N)  !< A field.
   integer                  :: r         !< Counter.
   integer(I4P)             :: b, v      !< Counters.

   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL, align=align, threshold=1))
   do r = 0, ranks - 1
      do b = 1_I4P, blocks
         call f%declare(name_of(r, b, 'origin'), 0._R8P, [3_I8P], error, owner=int(r, I4P))
         call f%declare(name_of(r, b, 'dxdydz'), 0._R8P, [3_I8P], error, owner=int(r, I4P))
      enddo
   enddo
   do v = 1_I4P, FIELDS
      do r = 0, ranks - 1
         do b = 1_I4P, blocks
            call f%declare(name_of(r, b, field_name(v)), 0._R8P, [int(N, I8P), int(N, I8P), int(N, I8P)], error, &
                           owner=int(r, I4P), compression=level)
         enddo
      enddo
   enddo
   if (error%failed()) error stop 'hdfor_test_mpi_nodes: a declaration failed: '//trim(error%message)
   do b = 1_I4P, blocks
      call f%write(name_of(me, b, 'origin'), [real(me, R8P), real(b, R8P), 0.5_R8P], error)
      call f%write(name_of(me, b, 'dxdydz'), [0.1_R8P, 0.2_R8P, real(b, R8P)], error)
      do v = 1_I4P, FIELDS
         call field(me, b, v, q)
         call f%write(name_of(me, b, field_name(v)), q, error)
      enddo
   enddo
   call f%close(error)
   if (error%failed()) error stop 'hdfor_test_mpi_nodes: '//filename//' was not written: '//trim(error%message)
   endsubroutine write_file

   subroutine read_back(filename)
   !< Read the datasets of this rank back, alone, bit by bit; count and print each that differs.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   real(R8P)                :: q(N,N,N) !< A field, as written.
   real(R8P), allocatable   :: x(:)     !< A small dataset, read.
   real(R8P), allocatable   :: y(:,:,:) !< A field, read.
   integer(I4P)             :: b, v     !< Counters.

   call f%open(filename, error)
   if (error%failed()) then
      checks = checks + 1
      failures = failures + 1
      print '(A,I0,A,I0,A)', 'rank ', me, ' (node ', node, ') cannot open '//filename//': '//trim(error%message)
      return
   endif
   do b = 1_I4P, blocks
      call f%read_allocatable(name_of(me, b, 'origin'), x, error)
      call verdict(filename, name_of(me, b, 'origin'), same(x, [real(me, R8P), real(b, R8P), 0.5_R8P], error), error)
      call f%read_allocatable(name_of(me, b, 'dxdydz'), x, error)
      call verdict(filename, name_of(me, b, 'dxdydz'), same(x, [0.1_R8P, 0.2_R8P, real(b, R8P)], error), error)
      do v = 1_I4P, FIELDS
         call field(me, b, v, q)
         call f%read_allocatable(name_of(me, b, field_name(v)), y, error)
         call verdict(filename, name_of(me, b, field_name(v)), same_field(y, q, error), error)
      enddo
   enddo
   call f%close(error)
   endsubroutine read_back

   subroutine verdict(filename, name, is_right, error)
   !< Count a dataset; print it if it is read back wrong, and forget its error, if any, for the next read.
   character(*),     intent(in)    :: filename !< The file.
   character(*),     intent(in)    :: name     !< Its name.
   logical,          intent(in)    :: is_right !< It is right.
   type(hdf5_error), intent(inout) :: error    !< The error of its read.
   type(hdf5_error)                :: none     !< No error.

   checks = checks + 1
   if (is_right) return
   failures = failures + 1
   print '(A,I0,A,I0,A)', 'rank ', me, ' (node ', node, '), '//filename//': '//name//' is not what was written '// &
                          trim(error%message)
   error = none
   endsubroutine verdict

   logical function same(a, b, error)
   !< Return true if an array read is there, with no error, and equal to another, bit by bit.
   real(R8P), allocatable, intent(in) :: a(:)  !< The array read.
   real(R8P),              intent(in) :: b(:)  !< The array written.
   type(hdf5_error),       intent(in) :: error !< The error of the read.

   same = .false.
   if (error%failed() .or. .not.allocated(a)) return
   if (size(a) /= size(b)) return
   same = all(transfer(a, 0_I8P, size(a)) == transfer(b, 0_I8P, size(b)))
   endfunction same

   logical function same_field(a, b, error)
   !< Return true if a field read is there, with no error, of the shape written and equal to it, bit by bit.
   real(R8P), allocatable, intent(in) :: a(:,:,:) !< The field read.
   real(R8P),              intent(in) :: b(:,:,:) !< The field written.
   type(hdf5_error),       intent(in) :: error    !< The error of the read.

   same_field = .false.
   if (error%failed() .or. .not.allocated(a)) return
   if (any(shape(a) /= shape(b))) return
   same_field = all(transfer(a, 0_I8P, size(a)) == transfer(b, 0_I8P, size(b)))
   endfunction same_field

   subroutine delete(filename)
   !< Delete a file.
   character(*), intent(in) :: filename !< Its name.
   integer(I4P)             :: unit     !< Logical unit.
   integer(I4P)             :: stat     !< Status of the open.

   open(newunit=unit, file=filename, status='old', iostat=stat)
   if (stat == 0) close(unit, status='delete')
   endsubroutine delete
endprogram hdfor_test_mpi_nodes

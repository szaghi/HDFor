!< HDFor test: a restart, one file written by some ranks read by all the ranks, each its own blocks.
program hdfor_test_mpi_restart
!< HDFor test: a restart, one file written by some ranks read by all the ranks, each its own blocks.
!<
!< Three ranks (fewer if there are fewer) write a file: blocks owned by them, some compressed, attributes, a group of many
!< links, and a dataset shared by them. Then every rank opens it with the store of all the ranks (`mpi_store`) and reads its
!< own blocks, distributed again, and its own box of the shared dataset: the values must be those written. Rank 0 alone reads
!< the metadata of the file: the bytes each rank reads from the system (`rchar` of /proc/self/io, Linux) while it opens the file
!< and reads its uncompressed blocks are the data of these blocks, and not 512 bytes more, on every rank but 0; rank 0 reads
!< the metadata too, 4 KiB at least. A file that is not an HDF5 one, or none, is an error on every rank.
!<
!< With HDFOR_TEST_OUTPUT the file goes to that directory and stays there.
use hdfor
use hdfor_mpi, only : mpi_store
use, intrinsic :: ieee_exceptions, only : ieee_get_halting_mode, ieee_set_halting_mode, ieee_usual
use mpi_f08
use penf, only : I1P, I4P, I8P, R8P
implicit none
integer,      parameter   :: BLOCKS = 21   !< Blocks of the file.
integer(I8P), parameter   :: EACH = 3_I8P   !< Planes of the shared dataset written by each writer.
character(:), allocatable :: output        !< Directory of the files.
character(512)            :: argument      !< Value of an environment variable.
logical                   :: is_kept       !< The files stay.
integer                   :: me            !< This rank.
integer                   :: ranks         !< The ranks.
integer                   :: writers       !< The ranks that write the file.
integer(I4P)              :: checks = 0    !< Checks done.
integer(I4P)              :: failures = 0  !< Checks failed.
integer(I4P)              :: all_failures  !< Checks failed, on every rank.
logical                   :: halting(3)    !< The floating-point exceptions that stop the program (debug modes).

call ieee_get_halting_mode(ieee_usual, halting) ! the MPI library may divide by zero while it starts (hwloc)
call ieee_set_halting_mode(ieee_usual, .false.)
call MPI_Init
call ieee_set_halting_mode(ieee_usual, halting)
call MPI_Comm_rank(MPI_COMM_WORLD, me)
call MPI_Comm_size(MPI_COMM_WORLD, ranks)
writers = min(3, ranks)
call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
is_kept = argument /= ''
output = ''
if (is_kept) output = trim(argument)//'/'
call write_file(output//'hdfor_written_mpi_restart.h5')
call test_restart(output//'hdfor_written_mpi_restart.h5')
call test_refused(output//'hdfor_written_mpi_restart.txt')
call delete(output//'hdfor_written_mpi_restart.h5')
call MPI_Allreduce(failures, all_failures, 1, MPI_INTEGER, MPI_SUM, MPI_COMM_WORLD)
if (me == 0 .and. all_failures == 0) print '(A,I0,A,I0,A)', 'hdfor_test_mpi_restart: ok (', checks, ' checks, ', ranks, ' ranks)'
call MPI_Finalize
if (all_failures > 0) error stop 'hdfor_test_mpi_restart: failed'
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
   integer(I4P)             :: stat     !< Status of the open.

   call MPI_Barrier(MPI_COMM_WORLD)
   if (is_kept .or. me /= 0) return
   open(newunit=unit, file=filename, status='old', iostat=stat)
   if (stat == 0) close(unit, status='delete')
   endsubroutine delete

   function block_path(b, field) result(path)
   !< Return the path of a field of a block.
   integer,      intent(in)  :: b      !< The block.
   character(*), intent(in)  :: field  !< The field.
   character(:), allocatable :: path   !< Its path.
   character(48)             :: buffer !< Room for the path.

   write(buffer, '(A,I0,A)') '/blocks/block_', b, '/'
   path = trim(buffer)//field
   endfunction block_path

   pure logical function is_packed(b)
   !< Return true if the fields of a block are compressed.
   integer, intent(in) :: b !< The block.

   is_packed = mod(b, 3) == 0
   endfunction is_packed

   subroutine block_data(b, q, id)
   !< Return the fields of a block: their shapes differ from block to block. The reals are 256 KiB or more: much more data
   !< than metadata.
   integer,                   intent(in)  :: b        !< The block.
   real(R8P),    allocatable, intent(out) :: q(:,:,:) !< A field of reals.
   integer(I4P), allocatable, intent(out) :: id(:,:)  !< A field of integers.
   integer                                :: i        !< Counter.

   allocate(q(64, 64, 8 + mod(b, 3)), id(16 + b, 9))
   q = reshape([(sin(real(b * 100000 + i, R8P)), i=1, size(q))], shape(q))
   id = reshape([(b * 1000 + i, i=1, size(id))], shape(id))
   endsubroutine block_data

   pure function shared_value(i, j, k) result(v)
   !< Return the value of an element of the shared dataset.
   integer(I8P), intent(in) :: i, j, k !< Its indexes.
   real(R8P)                :: v       !< Its value.

   v = real(i, R8P) + 100._R8P * real(j, R8P) + 10000._R8P * real(k, R8P)
   endfunction shared_value

   subroutine write_file(filename)
   !< The writers write the file: blocks owned in turn, some compressed, a dataset shared by them, attributes.
   character(*), intent(in)  :: filename !< Name of the file.
   type(MPI_Comm)            :: comm     !< The writers.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_dataset)        :: d        !< The shared dataset.
   type(hdf5_error)          :: error    !< The error.
   real(R8P),    allocatable :: q(:,:,:) !< A field of reals.
   integer(I4P), allocatable :: id(:,:)  !< A field of integers.
   real(R8P),    allocatable :: slab(:,:,:) !< The part of a writer of the shared dataset.
   integer(I8P)              :: i, j, k  !< Counters.
   integer                   :: b        !< Counter.
   integer                   :: level    !< Compression of a block.

   call MPI_Comm_split(MPI_COMM_WORLD, merge(0, MPI_UNDEFINED, me < writers), me, comm)
   if (me < writers) then
      call f%create(filename, error, store=mpi_store(comm%MPI_VAL))
      call check(.not.error%failed(), filename//': created by the writers '//trim(error%message))
      call f%create_group('/run', error)
      call f%write('/run', [42_I4P, writers], error, attribute='step')
      call f%write('/run', [0.125_R8P], error, attribute='time')
      do b = 1, BLOCKS
         call block_data(b, q, id)
         level = merge(4, 0, is_packed(b))
         call f%declare(block_path(b, 'q'), 0._R8P, shape(q, kind=I8P), error, owner=int(mod(b, writers), I4P), &
                        compression=level)
         call f%declare(block_path(b, 'id'), 0_I4P, shape(id, kind=I8P), error, owner=int(mod(b, writers), I4P), &
                        compression=level)
         call f%write(block_path(b, 'q'), [b], error, attribute='block')
      enddo
      call f%declare('/field', 0._R8P, [12_I8P, 10_I8P, EACH * writers], error, shared=.true.)
      call check(.not.error%failed(), filename//': every dataset declared '//trim(error%message))
      do b = 1, BLOCKS
         if (mod(b, writers) /= me) cycle
         call block_data(b, q, id)
         call f%write(block_path(b, 'q'), q, error)
         call f%write(block_path(b, 'id'), id, error)
      enddo
      allocate(slab(12, 10, EACH))
      do k = 1_I8P, EACH
         do j = 1_I8P, 10_I8P
            do i = 1_I8P, 12_I8P
               slab(i, j, k) = shared_value(i, j, EACH * me + k)
            enddo
         enddo
      enddo
      d = f%dataset('/field', error)
      call f%write(d, slab, error, start=[1_I8P, 1_I8P, EACH * me + 1_I8P])
      call f%close(error)
      call check(.not.error%failed(), filename//': written by the writers '//trim(error%message))
      call MPI_Comm_free(comm)
   endif
   call MPI_Barrier(MPI_COMM_WORLD)
   endsubroutine write_file

   subroutine test_restart(filename)
   !< Every rank opens the file, reads its own blocks and its own box of the shared dataset; rank 0 alone reads the metadata.
   character(*), intent(in)  :: filename  !< Name of the file.
   type(hdf5_file)           :: f         !< The file.
   type(hdf5_dataset)        :: d         !< The shared dataset.
   type(hdf5_error)          :: error     !< The error.
   real(R8P),    allocatable :: q(:,:,:), q_(:,:,:) !< A field of reals: written, read.
   integer(I4P), allocatable :: id(:,:), id_(:,:)   !< A field of integers: written, read.
   real(R8P),    allocatable :: box(:,:,:)          !< The box of this rank of the shared dataset.
   real(R8P),    allocatable :: time(:)   !< An attribute.
   integer(I4P), allocatable :: step(:)   !< An attribute.
   integer(I4P), allocatable :: tag(:)    !< An attribute of a block.
   integer(I8P)              :: before    !< Bytes read from the system before the file is opened.
   integer(I8P)              :: read_     !< Bytes read from the system while it is opened and the blocks are read.
   integer(I8P)              :: data_     !< Bytes of the data of the uncompressed blocks of this rank.
   integer(I8P)              :: first, count, planes !< The box of this rank, along the last dimension.
   integer(I8P)              :: i, j, k   !< Counters.
   integer                   :: b         !< Counter.
   logical                   :: is_equal  !< Values are equal.
   character(16)             :: rank_text !< This rank, as text.
   type(MPI_File)            :: warm      !< The file, opened once before the bytes are counted.
   integer(I1P)              :: signature(1) !< Its first byte, read then.

   write(rank_text, '(I0)') me
   data_ = 0_I8P
   ! the first MPI-IO read of a process may read files of its own: Intel MPI loads a library there (the 832 bytes of the head of
   ! libgfortran.so.5). Done once before the bytes are counted, the reads counted are those of the file
   call MPI_File_open(MPI_COMM_WORLD, filename, MPI_MODE_RDONLY, MPI_INFO_NULL, warm)
   call MPI_File_read_at(warm, 0_MPI_OFFSET_KIND, signature, 1, MPI_BYTE, MPI_STATUS_IGNORE)
   call MPI_File_close(warm)
   before = bytes_read()
   call f%open(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call check(.not.error%failed(), filename//': opened by every rank '//trim(error%message))
   do b = 1, BLOCKS ! the blocks of this rank, distributed again over all the ranks
      if (mod(b, ranks) /= me .or. is_packed(b)) cycle
      call block_data(b, q, id)
      call f%read_allocatable(block_path(b, 'q'), q_, error)
      call f%read_allocatable(block_path(b, 'id'), id_, error)
      call check(.not.error%failed() .and. same_reals(q, q_) .and. all(shape(id_) == shape(id)), &
                 filename//': '//block_path(b, 'q')//' read by rank '//trim(rank_text)//' '//trim(error%message))
      if (allocated(id_)) call check(all(id_ == id), filename//': '//block_path(b, 'id')//' read by rank '//trim(rank_text))
      data_ = data_ + size(q, kind=I8P) * 8_I8P + size(id, kind=I8P) * 4_I8P
   enddo
   read_ = bytes_read() - before
   if (before >= 0_I8P) then
      if (me == 0) then
         call check(read_ - data_ >= 4096_I8P, filename//': rank 0 reads the metadata, 4 KiB at least: '// &
                    trim(text(read_ - data_))//' bytes')
      else
         call check(read_ <= data_ + 512_I8P, filename//': rank '//trim(rank_text)//' reads its data and no metadata: '// &
                    trim(text(read_))//' bytes for '//trim(text(data_))//' of data')
      endif
   endif
   do b = 1, BLOCKS ! its compressed blocks
      if (mod(b, ranks) /= me .or. .not.is_packed(b)) cycle
      call block_data(b, q, id)
      call f%read_allocatable(block_path(b, 'q'), q_, error)
      call f%read_allocatable(block_path(b, 'id'), id_, error)
      call check(.not.error%failed() .and. same_reals(q, q_), filename//': '//block_path(b, 'q')//', compressed, read by rank '//&
                 trim(rank_text)//' '//trim(error%message))
      if (allocated(id_)) call check(all(shape(id_) == shape(id)) .and. all(id_ == id), &
                                     filename//': '//block_path(b, 'id')//', compressed, read by rank '//trim(rank_text))
      call f%read_allocatable(block_path(b, 'q'), tag, error, attribute='block')
      call check(.not.error%failed() .and. size(tag) == 1 .and. tag(1) == b, filename//': the attribute of a block')
   enddo
   call f%read_allocatable('/run', step, error, attribute='step')
   call f%read_allocatable('/run', time, error, attribute='time')
   call check(.not.error%failed() .and. all(step == [42_I4P, writers]) .and. size(time) == 1, &
              filename//': the attributes of the run '//trim(error%message))
   if (allocated(time)) call check(transfer(time(1), 0_I8P) == transfer(0.125_R8P, 0_I8P), filename//': the time of the run')
   planes = EACH * writers ! the box of this rank: planes of the shared dataset, cut among all the ranks
   first = int(me, I8P) * planes / int(ranks, I8P) + 1_I8P
   count = int(me + 1, I8P) * planes / int(ranks, I8P) - first + 1_I8P
   if (count > 0_I8P) then
      allocate(box(12, 10, count))
      d = f%dataset('/field', error)
      call f%read(d, box, error, start=[1_I8P, 1_I8P, first])
      is_equal = .not.error%failed()
      do k = 1_I8P, count
         do j = 1_I8P, 10_I8P
            do i = 1_I8P, 12_I8P
               is_equal = is_equal .and. box(i, j, k) == shared_value(i, j, first + k - 1_I8P)
            enddo
         enddo
      enddo
      call check(is_equal, filename//': the box of rank '//trim(rank_text)//' of the shared dataset '//trim(error%message))
   endif
   call f%close(error)
   call check(.not.error%failed(), filename//': closed by every rank '//trim(error%message))
   endsubroutine test_restart

   subroutine test_refused(filename)
   !< A file that is not an HDF5 one, then no file: an error on every rank.
   character(*), intent(in) :: filename !< Name of the file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   integer(I4P)             :: unit     !< Logical unit.

   if (me == 0) then
      open(newunit=unit, file=filename, status='replace', action='write')
      write(unit, '(A)') 'not an HDF5 file, but long enough to hold a superblock: 0123456789 0123456789 0123456789'
      close(unit)
   endif
   call MPI_Barrier(MPI_COMM_WORLD)
   call f%open(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call check(error%code == HDF5_ERROR_SIGNATURE, filename//': not an HDF5 file, on every rank: '//trim(error%message))
   call delete(filename)
   call f%open(filename//'.none', error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call check(error%code == HDF5_ERROR_OPEN, filename//'.none: no file, on every rank: '//trim(error%message))
   endsubroutine test_refused

   pure logical function same_reals(a, b)
   !< Return true if two arrays of reals have the same shape and are equal bit by bit.
   real(R8P), intent(in) :: a(:,:,:) !< One.
   real(R8P), intent(in) :: b(:,:,:) !< The other.

   same_reals = all(shape(a) == shape(b))
   if (same_reals) same_reals = all(transfer(a, 0_I8P, size(a)) == transfer(b, 0_I8P, size(b)))
   endfunction same_reals

   function text(i) result(t)
   !< Return an integer as text.
   integer(I8P), intent(in) :: i !< The integer.
   character(24)            :: t !< Its text.

   write(t, '(I0)') i
   endfunction text

   function bytes_read() result(bytes)
   !< Return the bytes this process has read from the system so far (`rchar` of /proc/self/io, Linux); -1 where it is not known.
   integer(I8P)   :: bytes  !< The bytes.
   character(256) :: line   !< A line of /proc/self/io.
   integer        :: unit   !< Logical unit.
   integer        :: status !< Status of a read.

   bytes = -1_I8P
   open(newunit=unit, file='/proc/self/io', status='old', action='read', iostat=status)
   if (status /= 0) return
   do
      read(unit, '(A)', iostat=status) line
      if (status /= 0) exit
      if (line(1:6) == 'rchar:') then
         read(line(7:), *) bytes
         exit
      endif
   enddo
   close(unit)
   endfunction bytes_read
endprogram hdfor_test_mpi_restart

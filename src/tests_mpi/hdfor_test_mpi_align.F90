!< HDFor test: the file system's options of a file written by all the ranks: hints, alignment, gathering (szaghi/HDFor#4, 5.3).
program hdfor_test_mpi_align
!< HDFor test: the file system's options of a file written by all the ranks: hints, alignment, gathering (szaghi/HDFor#4, 5.3).
!<
!< Every rank declares a small dataset, a block for each rank, a grid shared by all, a shared series that grows (3 steps) and a
!< compressed block, with `mpi_store(comm, info=, align=4096, threshold=1024)`, and writes its part. Read back, every value is
!< the one written; the data of every dataset of one piece of at least 1024 bytes start at a multiple of 4096, the small one
!< where it falls; so do the chunk index of the compressed block, which rank 0 writes after the chunk of its owner, and the
!< metadata after the data (szaghi/HDFor#6). Hints alone change no byte: the file is that of `mpi_store(comm)`, byte for
!< byte. An alignment below 0, or one that differs on one rank, is an error on every rank, and no file is left half made.
!<
!< Gathering (`gather=`) changes no byte either: the same datasets, and three fields of a block for each rank (writes that follow
!< one another), give the file of `mpi_store(comm)`, and aligned the file aligned without gathering, byte for byte; a block
!< read back by its rank before the file is flushed is the one it wrote (what is held is written before a read).
!<
!< The size set before the close (`size_at_close`, on by default) changes no byte either: without it, the same file; a value
!< that differs on one rank is an error on every rank (the size set is collective).
!<
!< With HDFOR_TEST_OUTPUT the files go to that directory and stay there, for scripts/judge.py.
use hdfor
use hdfor_context, only : hdf5_context
use hdfor_dataset, only : data_source, dataset_source
use hdfor_group, only : resolve
use hdfor_header, only : object_header, read_header
use hdfor_mpi, only : mpi_store
use hdfor_store, only : stream_store
use hdfor_superblock, only : read_superblock
use, intrinsic :: ieee_exceptions, only : ieee_get_halting_mode, ieee_set_halting_mode, ieee_usual
use mpi_f08
use penf, only : I1P, I4P, I8P, R8P
implicit none
integer(I8P), parameter   :: N(3) = [13_I8P, 11_I8P, 13_I8P] !< The shared grid.
integer,      parameter   :: ALIGN = 4096       !< Alignment of the data, bytes.
integer,      parameter   :: THRESHOLD = 1024   !< Smallest data aligned, bytes.
character(:), allocatable :: output             !< Directory of the files.
character(512)            :: argument           !< Value of an environment variable.
logical                   :: is_kept            !< The files stay.
type(MPI_Info)            :: info               !< Hints.
integer                   :: me                 !< This rank.
integer                   :: ranks              !< The ranks.
integer(I4P)              :: checks = 0         !< Checks done.
integer(I4P)              :: failures = 0       !< Checks failed.
integer(I4P)              :: all_failures       !< Checks failed, on every rank.
logical                   :: halting(3)         !< The floating-point exceptions that stop the program (debug modes).

call ieee_get_halting_mode(ieee_usual, halting) ! the MPI library may divide by zero while it starts (hwloc)
call ieee_set_halting_mode(ieee_usual, .false.)
call MPI_Init
call ieee_set_halting_mode(ieee_usual, halting)
call MPI_Comm_rank(MPI_COMM_WORLD, me)
call MPI_Comm_size(MPI_COMM_WORLD, ranks)
call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
is_kept = argument /= ''
output = ''
if (is_kept) output = trim(argument)//'/'
call MPI_Info_create(info)
call MPI_Info_set(info, 'cb_buffer_size', '1048576')
call MPI_Info_set(info, 'romio_cb_write', 'enable')
call test_aligned(output//'hdfor_written_mpi_align.h5')
call test_hints(output//'hdfor_written_mpi_hints.h5', output//'hdfor_written_mpi_plain.h5')
call test_refused(output//'hdfor_written_mpi_align_refused.h5')
call test_same(mpi_store(MPI_COMM_WORLD%MPI_VAL, gather=65536), mpi_store(MPI_COMM_WORLD%MPI_VAL), &
               output//'hdfor_written_mpi_gather.h5', output//'hdfor_written_mpi_gather_plain.h5', 'gathered')
call test_same(mpi_store(MPI_COMM_WORLD%MPI_VAL, gather=1000), mpi_store(MPI_COMM_WORLD%MPI_VAL), &
               output//'hdfor_written_mpi_gather_small.h5', output//'hdfor_written_mpi_gather_small_plain.h5', &
               'gathered by less than a block')
call test_same(mpi_store(MPI_COMM_WORLD%MPI_VAL, align=ALIGN, threshold=THRESHOLD, gather=1048576), &
               mpi_store(MPI_COMM_WORLD%MPI_VAL, align=ALIGN, threshold=THRESHOLD), &
               output//'hdfor_written_mpi_gather_align.h5', output//'hdfor_written_mpi_gather_align_plain.h5', &
               'gathered and aligned')
call test_same(mpi_store(MPI_COMM_WORLD%MPI_VAL, size_at_close=.false.), mpi_store(MPI_COMM_WORLD%MPI_VAL), &
               output//'hdfor_written_mpi_no_size.h5', output//'hdfor_written_mpi_size.h5', 'without the size set at close')
call MPI_Info_free(info)
call MPI_Allreduce(failures, all_failures, 1, MPI_INTEGER, MPI_SUM, MPI_COMM_WORLD)
if (me == 0 .and. all_failures == 0) print '(A,I0,A,I0,A)', 'hdfor_test_mpi_align: ok (', checks, ' checks, ', ranks, &
                                              ' ranks)'
call MPI_Finalize
if (all_failures > 0) error stop 'hdfor_test_mpi_align: failed'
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

   pure function cut(r, of, along) result(c)
   !< Return the first element (from 0) of the part of a rank, along a dimension: the cuts at along r**2 / of**2.
   integer,      intent(in) :: r     !< The rank, or the ranks for the end.
   integer,      intent(in) :: of    !< The ranks.
   integer(I8P), intent(in) :: along !< Elements of the dimension.
   integer(I8P)             :: c     !< Its first element.

   c = along * int(r, I8P)**2 / int(of, I8P)**2
   endfunction cut

   elemental function value_of(i, j, k) result(v)
   !< Return the value of a point, from 1.
   integer(I8P), intent(in) :: i, j, k !< The point.
   real(R8P)                :: v       !< Its value.

   v = real(i, R8P) + 100._R8P * real(j, R8P) + 10000._R8P * real(k, R8P) + 0.25_R8P
   endfunction value_of

   function block_of(r) result(x)
   !< Return the block of a rank: 7 x 6 x 5 reals, 1680 bytes.
   integer, intent(in) :: r          !< The rank.
   real(R8P)           :: x(7,6,5)   !< Its values.
   integer(I8P)        :: i, j, k    !< Counters.

   do concurrent(i=1:7, j=1:6, k=1:5)
      x(i,j,k) = value_of(i, j, k) + 1.e6_R8P * real(r, R8P)
   enddo
   endfunction block_of

   function name_of(r) result(name)
   !< Return the name of the block of a rank.
   integer, intent(in) :: r    !< The rank.
   character(16)       :: name !< Its name.

   write(name, '(A,I0)') '/block_', r
   endfunction name_of

   subroutine write_all(f)
   !< Declare and write every dataset, every rank its part.
   type(hdf5_file), intent(inout) :: f          !< The file.
   type(hdf5_dataset)             :: d          !< A handle.
   type(hdf5_error)               :: error      !< The error.
   real(R8P), allocatable         :: x(:,:,:)   !< A slab.
   real(R8P)                      :: packed(64,64) !< The compressed block.
   integer(I8P)                   :: first(3), count(3) !< A slab.
   integer(I8P)                   :: i, j, k    !< Counters.
   integer                        :: r, s       !< Counters.

   call f%declare('/small', 0._R8P, [10_I8P], error, owner=0_I4P)
   do r = 0, ranks - 1
      call f%declare(trim(name_of(r)), 0._R8P, [7_I8P, 6_I8P, 5_I8P], error, owner=int(r, I4P))
   enddo
   call f%declare('/grid', 0._R8P, N, error, shared=.true.)
   call f%declare('/series', 0._R8P, [N(1), N(2), N(3), 0_I8P], error, shared=.true., &
                  max_dims=[N(1), N(2), N(3), HDF5_UNLIMITED])
   call f%declare('/packed', 0._R8P, [64_I8P, 64_I8P], error, owner=int(ranks - 1, I4P), compression=6_I4P)
   call check(.not.error%failed(), 'declare: '//trim(error%message))
   if (me == 0) call f%write('/small', [(real(i, R8P), i=1, 10)], error)
   call f%write(trim(name_of(me)), block_of(me), error)
   first = [1_I8P, 1_I8P, cut(me, ranks, N(3)) + 1_I8P]
   count = [N(1), N(2), cut(me + 1, ranks, N(3)) - cut(me, ranks, N(3))]
   allocate(x(count(1),count(2),count(3)))
   do concurrent(i=1:count(1), j=1:count(2), k=1:count(3))
      x(i,j,k) = value_of(first(1) + i - 1, first(2) + j - 1, first(3) + k - 1)
   enddo
   d = f%dataset('/grid', error)
   call f%write(d, x, error, start=first)
   if (me == ranks - 1) then
      do concurrent(i=1:64, j=1:64)
         packed(i,j) = real(mod(i * j, 7_I8P), R8P)
      enddo
      call f%write('/packed', packed, error)
   endif ! compressed: written before the first flush
   d = f%dataset('/series', error)
   do s = 1, 3
      call f%append(d, x + real(s, R8P) * 1.e6_R8P, error, start=first)
      call f%flush(error)
   enddo
   call check(.not.error%failed(), 'write: '//trim(error%message))
   endsubroutine write_all

   subroutine test_aligned(filename)
   !< Write the file aligned, with hints; read it back, every rank; rank 0 looks where the data are.
   character(*), intent(in) :: filename !< Name of the file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   real(R8P), allocatable   :: grid(:,:,:), series(:,:,:,:), small(:), block(:,:,:), packed(:,:) !< Read back.
   integer(I8P)             :: i, j, k  !< Counters.
   integer                  :: r, s     !< Counters.
   logical                  :: same     !< Values equal.
   integer(I8P)             :: first    !< The first header of the file.

   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL, info=info%MPI_VAL, align=ALIGN, &
                                                  threshold=THRESHOLD))
   call check(.not.error%failed(), 'create aligned: '//trim(error%message))
   call write_all(f)
   call f%close(error)
   call check(.not.error%failed(), 'close aligned: '//trim(error%message))
   call MPI_Barrier(MPI_COMM_WORLD)
   call f%open(filename, error)
   call f%read_allocatable('/small', small, error)
   call check(all(small == [(real(i, R8P), i=1, 10)]), 'the small dataset read back')
   do r = 0, ranks - 1
      call f%read_allocatable(trim(name_of(r)), block, error)
      call check(all(block == block_of(r)), 'the block of rank read back: '//trim(name_of(r)))
   enddo
   call f%read_allocatable('/grid', grid, error)
   call f%read_allocatable('/series', series, error)
   same = .true.
   do k = 1, N(3)
      do j = 1, N(2)
         do i = 1, N(1)
            same = same .and. grid(i,j,k) == value_of(i, j, k)
            do s = 1, 3
               same = same .and. series(i,j,k,s) == value_of(i, j, k) + real(s, R8P) * 1.e6_R8P
            enddo
         enddo
      enddo
   enddo
   call check(same .and. size(series, 4) == 3, 'the shared grid and its 3 steps read back')
   call f%read_allocatable('/packed', packed, error)
   same = .true.
   do j = 1, 64
      do i = 1, 64
         same = same .and. packed(i,j) == real(mod(i * j, 7_I8P), R8P)
      enddo
   enddo
   call check(same, 'the compressed block read back')
   call check(.not.error%failed(), 'read back: '//trim(error%message))
   call f%close(error)
   if (me == 0) then
      call check(modulo(address_of(filename, '/grid'), int(ALIGN, I8P)) == 0_I8P, 'the shared grid aligned')
      call check(modulo(address_of(filename, '/block_0'), int(ALIGN, I8P)) == 0_I8P, 'the block of rank 0 aligned')
      call check(modulo(address_of(filename, '/small'), int(ALIGN, I8P)) /= 0_I8P, 'the small dataset where it falls')
   endif
   if (me == ranks - 1) call check(modulo(address_of(filename, trim(name_of(me))), int(ALIGN, I8P)) == 0_I8P, &
                                   'the block of the last rank aligned')
   if (me == 0) then ! what rank 0 writes after the data of others starts on a page of its own (szaghi/HDFor#6)
      call check(modulo(address_of(filename, '/packed', is_index=.true.), int(ALIGN, I8P)) == 0_I8P, &
                 'the chunk index of the compressed block, written after its chunk, aligned')
      first = address_of(filename, '/', is_header=.true.)
      first = min(first, address_of(filename, '/small', is_header=.true.), address_of(filename, '/grid', is_header=.true.), &
                  address_of(filename, '/series', is_header=.true.), address_of(filename, '/packed', is_header=.true.))
      do r = 0, ranks - 1
         first = min(first, address_of(filename, trim(name_of(r)), is_header=.true.))
      enddo
      call check(modulo(first, int(ALIGN, I8P)) == 0_I8P, 'the metadata, after the data, start aligned')
   endif
   call delete(filename)
   endsubroutine test_aligned

   function address_of(filename, path, is_header, is_index) result(address)
   !< Return the address of the data of a dataset of one piece; of its header, or of the root of its chunk index, if asked.
   character(*), intent(in)       :: filename  !< Name of the file.
   character(*), intent(in)       :: path      !< Path of the dataset.
   logical, intent(in), optional  :: is_header !< The address of its header (of a group too).
   logical, intent(in), optional  :: is_index  !< The address of the root of its chunk index.
   integer(I8P)                   :: address   !< Its address.
   type(hdf5_context)             :: context   !< The file.
   type(object_header), target    :: header    !< Header of the dataset.
   type(data_source)              :: source    !< Its data.
   type(hdf5_error)               :: error     !< The error.

   allocate(stream_store :: context%store)
   call context%store%open(filename, error)
   if (.not.error%failed()) call read_superblock(context, error)
   if (.not.error%failed()) call resolve(context, path, address, error)
   if (present(is_header)) then
      if (is_header) then
         call check(.not.error%failed(), 'the header of '//path//': '//trim(error%message))
         call context%store%close(error)
         return
      endif
   endif
   if (.not.error%failed()) call read_header(context, address, header, error)
   if (.not.error%failed()) call dataset_source(context, header, source, error)
   address = source%address
   if (present(is_index)) then
      if (is_index) address = source%chunks%address
   endif
   call check(.not.error%failed(), 'the data of '//path//': '//trim(error%message))
   call context%store%close(error)
   endfunction address_of

   subroutine test_hints(hinted, plain)
   !< Write the file with hints, and without: the two are the same, byte by byte.
   character(*), intent(in)  :: hinted     !< The file with hints.
   character(*), intent(in)  :: plain      !< The file without.
   type(hdf5_file)           :: f          !< A file.
   type(hdf5_error)          :: error      !< The error.
   integer(I1P), allocatable :: a(:), b(:) !< Their bytes.

   call f%create(hinted, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL, info=info%MPI_VAL))
   call write_all(f)
   call f%close(error)
   call f%create(plain, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call write_all(f)
   call f%close(error)
   call check(.not.error%failed(), 'hints: '//trim(error%message))
   call MPI_Barrier(MPI_COMM_WORLD)
   if (me == 0) then
      call bytes_of(hinted, a)
      call bytes_of(plain, b)
      call check(size(a) == size(b), 'the file with hints as large as the one without')
      if (size(a) == size(b)) call check(all(a == b), 'the file with hints that without, byte by byte')
   endif
   call delete(hinted)
   call delete(plain)
   endsubroutine test_hints

   subroutine bytes_of(filename, bytes)
   !< Read the bytes of a file.
   character(*),              intent(in)  :: filename !< Name of the file.
   integer(I1P), allocatable, intent(out) :: bytes(:) !< Its bytes.
   integer(I4P)                           :: unit     !< Logical unit.
   integer(I8P)                           :: n        !< Its size.

   inquire(file=filename, size=n)
   allocate(bytes(max(0_I8P, n)))
   open(newunit=unit, file=filename, access='stream', form='unformatted', status='old', action='read')
   read(unit) bytes
   close(unit)
   endsubroutine bytes_of

   subroutine test_same(one, other, first, second, what)
   !< Write the same datasets, and three fields of a block for each rank, with two stores: the files are the same, byte by byte.
   type(mpi_store), intent(in) :: one        !< A store.
   type(mpi_store), intent(in) :: other      !< The other.
   character(*),    intent(in) :: first      !< The file of the one.
   character(*),    intent(in) :: second     !< The file of the other.
   character(*),    intent(in) :: what       !< What is compared.
   type(hdf5_file)             :: f          !< A file.
   type(hdf5_error)            :: error      !< The error.
   integer(I1P), allocatable   :: a(:), b(:) !< Their bytes.

   call f%create(first, error, store=one)
   call write_fields(f)
   call write_all(f)
   call f%close(error)
   call check(.not.error%failed(), what//': '//trim(error%message))
   call f%create(second, error, store=other)
   call write_fields(f)
   call write_all(f)
   call f%close(error)
   call check(.not.error%failed(), what//', the other: '//trim(error%message))
   call MPI_Barrier(MPI_COMM_WORLD)
   if (me == 0) then
      call bytes_of(first, a)
      call bytes_of(second, b)
      call check(size(a) == size(b), what//': as large as the other')
      if (size(a) == size(b)) call check(all(a == b), what//': the other, byte by byte')
   endif
   call delete(first)
   call delete(second)
   endsubroutine test_same

   subroutine write_fields(f)
   !< Declare three fields of a block for each rank, one after the other; each rank writes its own, then reads the first back.
   type(hdf5_file), intent(inout) :: f         !< The file.
   type(hdf5_error)               :: error     !< The error.
   real(R8P), allocatable         :: x(:,:,:)  !< A field read back.
   character(24)                  :: name      !< Name of a field.
   integer                        :: r, q      !< Counters.

   do r = 0, ranks - 1
      do q = 1, 3
         write(name, '(A,I0,A,I0)') '/fields_', r, '_q', q
         call f%declare(trim(name), 0._R8P, [7_I8P, 6_I8P, 5_I8P], error, owner=int(r, I4P))
      enddo
   enddo
   do q = 1, 3
      write(name, '(A,I0,A,I0)') '/fields_', me, '_q', q
      call f%write(trim(name), block_of(me) + real(q, R8P), error)
   enddo
   write(name, '(A,I0,A)') '/fields_', me, '_q1'
   call f%read_allocatable(trim(name), x, error)
   call check(.not.error%failed(), 'a field read back while it is written: '//trim(error%message))
   if (allocated(x)) call check(all(x == block_of(me) + 1._R8P), 'a field read back while it is written, its values')
   endsubroutine write_fields

   subroutine test_refused(filename)
   !< An alignment below 0, and one that differs on a rank, are errors on every rank.
   character(*), intent(in) :: filename !< Name of the file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.

   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL, align=-1))
   call check(error%failed(), 'an alignment below 0 refused')
   if (ranks > 1) then
      call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL, align=ALIGN * (1 + merge(1, 0, me == 1))))
      call check(error%failed(), 'an alignment that differs on rank 1 refused, on every rank')
      call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL, size_at_close=me /= 1))
      call check(error%failed(), 'size_at_close that differs on rank 1 refused, on every rank')
   endif
   call delete(filename)
   endsubroutine test_refused
endprogram hdfor_test_mpi_align

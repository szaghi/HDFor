!< HDFor test: the bytes no rank writes in the chunks of a shared dataset are zeros (szaghi/HDFor#7).
program hdfor_test_mpi_holes
!< HDFor test: the bytes no rank writes in the chunks of a shared dataset are zeros (szaghi/HDFor#7).
!<
!< Two shared datasets in chunks, not compressed, written by every rank together through one collective write each, after a
!< first one (`/warm`, every element written) and as the last data of the file, so that what no rank writes in them lies past
!< its end when the write is made:
!<
!< - `/edges`, 8 x (4 ranks + 1) x 3, chunks of 8 x 4 x 1: each rank writes 4 rows, the last rank 5; the chunks of the last
!<   row along the second dimension hold 3 rows past the end of the dataset, which no rank writes;
!< - `/gaps`, 8 x 4 ranks x 2, chunks of 8 x 4 x 1: each rank writes the first 2 of its 4 rows, the other 2 are never written.
!<
!< Rank 0 then reads every chunk of each, raw, from the file: every byte past the end of the dataset, and every byte of an
!< element never written, must be zero, and every element written its value. Open MPI's data sieving on writes (under
!< `fcoll=vulcan`) filled such bytes past the end of the file with uninitialised memory (open-mpi/ompi#15039): the file was
!< not the same from run to run, and the elements never written read back wrong. Every rank reads its box back, and the
!< elements never written read as zeros.
!<
!< With HDFOR_TEST_OUTPUT the file goes to that directory and stays there.
use hdfor
use hdfor_chunk, only : chunk_list, list_chunks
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
integer(I8P), parameter   :: NX = 8_I8P   !< The fastest dimension of both datasets.
integer(I8P), parameter   :: ROWS = 4_I8P !< Rows of a chunk, and of a rank.
character(:), allocatable :: output       !< Directory of the file.
character(:), allocatable :: filename     !< The file.
character(512)            :: argument     !< Value of an environment variable.
logical                   :: is_kept      !< The file stays.
integer                   :: me           !< This rank.
integer                   :: ranks        !< The ranks.
integer(I4P)              :: checks = 0   !< Checks done.
integer(I4P)              :: failures = 0 !< Checks failed.
integer(I4P)              :: all_failures !< Checks failed, on every rank.
logical                   :: halting(3)   !< The floating-point exceptions that stop the program (debug modes).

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
filename = output//'hdfor_written_mpi_holes.h5'
call write_file
call read_back
if (me == 0) then
   call check_raw('/edges', [NX, ROWS * ranks + 1_I8P, 3_I8P], .false.)
   call check_raw('/gaps', [NX, ROWS * ranks, 2_I8P], .true.)
endif
call MPI_Barrier(MPI_COMM_WORLD)
if (me == 0 .and. .not.is_kept) call delete(filename)
call MPI_Allreduce(failures, all_failures, 1, MPI_INTEGER, MPI_SUM, MPI_COMM_WORLD)
if (me == 0 .and. all_failures == 0) print '(A,I0,A,I0,A)', 'hdfor_test_mpi_holes: ok (', checks, ' checks, ', ranks, &
                                              ' ranks)'
call MPI_Finalize
if (all_failures > 0) error stop 'hdfor_test_mpi_holes: failed'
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

   subroutine delete(name)
   !< Delete a file.
   character(*), intent(in) :: name !< The file.
   integer                  :: unit !< Its unit.

   open(newunit=unit, file=name, status='old', action='read')
   close(unit, status='delete')
   endsubroutine delete

   pure function value_of(i, j, k) result(x)
   !< Return the value written at an element: never zero.
   integer(I8P), intent(in) :: i, j, k !< The element, from 1.
   real(R8P)                :: x       !< Its value.

   x = 1._R8P + real(i, R8P) + 100._R8P * real(j, R8P) + 10000._R8P * real(k, R8P)
   endfunction value_of

   pure logical function is_written(j, is_gaps)
   !< Return true if a rank writes the elements of a row.
   integer(I8P), intent(in) :: j       !< The row, from 1.
   logical,      intent(in) :: is_gaps !< Of `/gaps`: the first 2 rows of each rank's 4 only.

   is_written = .true.
   if (is_gaps) is_written = mod(j - 1_I8P, ROWS) < 2_I8P
   endfunction is_written

   subroutine box_of(is_gaps, first, count)
   !< Return the box this rank writes: its first row and its rows.
   logical,      intent(in)  :: is_gaps !< Of `/gaps`.
   integer(I8P), intent(out) :: first   !< Its first row, from 1.
   integer(I8P), intent(out) :: count   !< Its rows.

   first = int(me, I8P) * ROWS + 1_I8P
   count = ROWS
   if (is_gaps) then
      count = 2_I8P
   elseif (me == ranks - 1) then
      count = ROWS + 1_I8P
   endif
   endsubroutine box_of

   subroutine write_file
   !< Every rank declares both datasets, then writes its boxes, together: the last data of the file.
   type(hdf5_file)        :: f        !< The file.
   type(hdf5_error)       :: error    !< The error.
   type(hdf5_dataset)     :: d        !< A dataset.
   real(R8P), allocatable :: x(:,:,:) !< A box.
   integer(I8P)           :: first    !< First row of the box.
   integer(I8P)           :: count    !< Its rows.
   integer(I8P)           :: i, j, k  !< Counters.
   integer(I8P)           :: nz       !< The slowest dimension.
   integer(I4P)           :: t        !< The dataset.

   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call check(.not.error%failed(), filename//': created '//trim(error%message))
   call f%declare('/warm', 0._R8P, [NX, ROWS * ranks, 2_I8P], error, shared=.true., chunk_dims=[NX, ROWS, 1_I8P])
   call f%declare('/edges', 0._R8P, [NX, ROWS * ranks + 1_I8P, 3_I8P], error, shared=.true., chunk_dims=[NX, ROWS, 1_I8P])
   call f%declare('/gaps', 0._R8P, [NX, ROWS * ranks, 2_I8P], error, shared=.true., chunk_dims=[NX, ROWS, 1_I8P])
   call check(.not.error%failed(), 'declared '//trim(error%message))
   allocate(x(NX, ROWS, 2)) ! a first collective write, every element written: MPI-IO's buffers are used before the others
   x = 1._R8P
   d = f%dataset('/warm', error)
   call f%write(d, x, error, start=[1_I8P, int(me, I8P) * ROWS + 1_I8P, 1_I8P])
   call check(.not.error%failed(), '/warm written '//trim(error%message))
   deallocate(x)
   do t = 1_I4P, 2_I4P
      call box_of(t == 2_I4P, first, count)
      nz = merge(3_I8P, 2_I8P, t == 1_I4P)
      allocate(x(NX, count, nz))
      do k = 1_I8P, nz
         do j = 1_I8P, count
            do i = 1_I8P, NX
               x(i,j,k) = value_of(i, first + j - 1_I8P, k)
            enddo
         enddo
      enddo
      d = f%dataset(trim(merge('/edges', '/gaps ', t == 1_I4P)), error)
      call f%write(d, x, error, start=[1_I8P, first, 1_I8P])
      call check(.not.error%failed(), 'a box written '//trim(error%message))
      deallocate(x)
   enddo
   call f%close(error)
   call check(.not.error%failed(), filename//': closed '//trim(error%message))
   call MPI_Barrier(MPI_COMM_WORLD)
   endsubroutine write_file

   subroutine read_back
   !< Every rank reads the rows of the next rank's box of `/gaps` (its own, alone): the rows never written read as zeros.
   type(hdf5_file)        :: f        !< The file.
   type(hdf5_error)       :: error    !< The error.
   type(hdf5_dataset)     :: d        !< The dataset.
   real(R8P)              :: x(NX, ROWS, 2) !< A rank's 4 rows.
   integer(I8P)           :: first    !< Their first row.
   integer(I8P)           :: i, j, k  !< Counters.
   logical                :: is_right !< Every value as expected.

   call f%open(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   d = f%dataset('/gaps', error)
   first = int(mod(me + 1, ranks), I8P) * ROWS + 1_I8P
   call f%read(d, x, error, start=[1_I8P, first, 1_I8P])
   call check(.not.error%failed(), '/gaps read '//trim(error%message))
   is_right = .true.
   do k = 1_I8P, 2_I8P
      do j = 1_I8P, ROWS
         do i = 1_I8P, NX
            if (is_written(first + j - 1_I8P, .true.)) then
               is_right = is_right .and. x(i,j,k) == value_of(i, first + j - 1_I8P, k)
            else
               is_right = is_right .and. x(i,j,k) == 0._R8P
            endif
         enddo
      enddo
   enddo
   call check(is_right, '/gaps: the rows written read as written, the others as zeros')
   call f%close(error)
   endsubroutine read_back

   subroutine check_raw(path, dims, is_gaps)
   !< Read every chunk of a dataset raw, from the file: the bytes of no element written are zeros, the others the values.
   character(*), intent(in)       :: path     !< The dataset.
   integer(I8P), intent(in)       :: dims(3)  !< Its dimensions.
   logical,      intent(in)       :: is_gaps  !< Some rows are never written.
   type(hdf5_context)             :: context  !< The file.
   type(object_header), target    :: header   !< Header of the dataset.
   type(data_source)              :: source   !< Its data.
   type(chunk_list)               :: list     !< Its chunks.
   type(hdf5_error)               :: error    !< The error.
   integer(I8P)                   :: address  !< Address of its header.
   integer(I1P), allocatable      :: raw(:)   !< A chunk, as in the file.
   integer(I8P)                   :: c, e     !< Counters.
   integer(I8P)                   :: i, j, k  !< An element of the dataset, from 1.
   integer(I8P)                   :: nonzero  !< Bytes of no element written that are not zero.
   integer(I8P)                   :: wrong    !< Elements written that are not their value.
   real(R8P)                      :: y(1)     !< An element read.

   allocate(stream_store :: context%store)
   call context%store%open(filename, error)
   if (.not.error%failed()) call read_superblock(context, error)
   if (.not.error%failed()) call resolve(context, path, address, error)
   if (.not.error%failed()) call read_header(context, address, header, error)
   if (.not.error%failed()) call dataset_source(context, header, source, error)
   if (.not.error%failed()) call list_chunks(context, source%chunks, dims, 8_I8P, list, error)
   call check(.not.error%failed(), path//': its chunks listed '//trim(error%message))
   if (error%failed()) return
   nonzero = 0_I8P
   wrong = 0_I8P
   do c = 1_I8P, list%n
      allocate(raw(list%bytes(c)))
      call context%store%read_I1P(list%address(c), raw, list%bytes(c), error)
      do e = 0_I8P, list%bytes(c) / 8_I8P - 1_I8P ! the elements of the chunk, the fastest first
         i = list%first(1, c) + mod(e, NX) + 1_I8P
         j = list%first(2, c) + mod(e / NX, ROWS) + 1_I8P
         k = list%first(3, c) + e / (NX * ROWS) + 1_I8P
         if (j > dims(2) .or. .not.is_written(j, is_gaps)) then
            nonzero = nonzero + count(raw(8_I8P*e+1_I8P:8_I8P*e+8_I8P) /= 0_I1P)
         else
            y = transfer(raw(8_I8P*e+1_I8P:8_I8P*e+8_I8P), y)
            if (y(1) /= value_of(i, j, k)) wrong = wrong + 1_I8P
         endif
      enddo
      deallocate(raw)
   enddo
   call check(nonzero == 0_I8P, path//': the bytes of no element written are zeros')
   if (nonzero > 0_I8P) print '(A,I0,A)', '   ', nonzero, ' of them are not'
   call check(wrong == 0_I8P, path//': every element written holds its value')
   call context%store%close(error)
   endsubroutine check_raw
endprogram hdfor_test_mpi_holes

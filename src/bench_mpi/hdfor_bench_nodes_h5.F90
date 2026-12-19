!< HDFor benchmark: the file of hdfor_bench_nodes written by parallel HDF5, kept, then read back by each rank.
program hdfor_bench_nodes_h5
!< HDFor benchmark: the file of hdfor_bench_nodes written by parallel HDF5, kept, then read back by each rank.
!<
!< Usage: mpirun -np RANKS hdfor_bench_nodes_h5 FILE BLOCKS [ALIGN [LEVEL]]
!<
!< The same datasets as src/bench_mpi/hdfor_bench_nodes.F90, in the same names, order and values (MOTIOn's checkpoint,
!< szaghi/HDFor#6), written by the HDF5 library over MPI-IO: every rank creates every dataset (collective in the library), its
!< rank writes it at once. ALIGN bytes (0 unless told) go to `h5pset_alignment_f` (threshold 1). LEVEL (1 unless told): the
!< fields in one chunk each, deflated; the library writes filtered datasets only collectively, so every rank joins each
!< write, the others with nothing; with LEVEL 0 they are contiguous, written by their rank alone (independent). Times of
!< modification are not kept, of the datasets and of the root group: the file is the same wherever the ranks run, for scripts/map_damage.py. Then every rank opens the
!< file alone and reads its datasets back, bit by bit; each that differs, or fails to read, is printed with its rank.
!< Built by the HDF5 library's parallel build, as hdfor_bench_mpi.
use hdf5
use, intrinsic :: ieee_exceptions, only : ieee_get_halting_mode, ieee_set_halting_mode, ieee_usual
use mpi_f08
use penf, only : I4P, I8P, R8P
implicit none
integer(I4P), parameter   :: N = 24_I4P      !< Cells of a block, each way.
integer(I4P), parameter   :: FIELDS = 6_I4P  !< Fields of a block.
character(512)            :: argument        !< An argument.
character(:), allocatable :: filename        !< The file.
integer(I4P)              :: blocks          !< Blocks of each rank.
integer                   :: align = 0       !< Alignment, bytes.
integer                   :: level = 1       !< Level of compression of the fields.
integer                   :: me              !< This rank.
integer                   :: ranks           !< The ranks.
integer                   :: wrong           !< Datasets read back wrong on this rank; then on all.
integer                   :: error           !< Status of the library.
real(R8P)                 :: t(3)            !< Times.
integer(HID_T)            :: file            !< The file, open.
integer(HID_T)            :: small           !< Creation of the small datasets.
integer(HID_T)            :: dxpl            !< Transfer of the writes.
integer(HID_T)            :: space           !< A dataspace.
integer(HSIZE_T)          :: dims(3)         !< Dimensions of a field.
integer(HSIZE_T)          :: three(1)        !< Dimensions of a small dataset.
logical                   :: halting(3)      !< The floating-point exceptions that stop the program.

call ieee_get_halting_mode(ieee_usual, halting)
call ieee_set_halting_mode(ieee_usual, .false.)
call MPI_Init
call ieee_set_halting_mode(ieee_usual, halting)
call MPI_Comm_rank(MPI_COMM_WORLD, me)
call MPI_Comm_size(MPI_COMM_WORLD, ranks)
call get_command_argument(1, argument)
filename = trim(argument)
call get_command_argument(2, argument)
read(argument, *) blocks
call get_command_argument(3, argument)
if (argument /= '') read(argument, *) align
call get_command_argument(4, argument)
if (argument /= '') read(argument, *) level
call h5open_f(error)
call h5eset_auto_f(0, error) ! the failures are counted here, not printed by the library rank by rank
call MPI_Barrier(MPI_COMM_WORLD)
t(1) = MPI_Wtime()
call write_file
call MPI_Barrier(MPI_COMM_WORLD)
t(2) = MPI_Wtime()
wrong = read_back()
call MPI_Allreduce(MPI_IN_PLACE, wrong, 1, MPI_INTEGER, MPI_SUM, MPI_COMM_WORLD)
t(3) = MPI_Wtime()
if (me == 0) print '(A,I0,A,I0,A,I0,A,I0,A,F9.3,A,F9.3,A,I0)', 'library: ', ranks, ' ranks, ', blocks, ' blocks a rank, align ', &
                   align, ', level ', level, '; write ', t(2) - t(1), ' s, read ', t(3) - t(2), ' s; datasets wrong ', wrong
call h5close_f(error)
call MPI_Finalize
contains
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

   subroutine field(r, b, v, q)
   !< Return the values of a field of a block, as hdfor_bench_nodes does.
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

   subroutine write_file
   !< Every rank creates every dataset, in hdfor_bench_nodes' order; the rank of a block writes it.
   integer(HID_T)   :: fapl, fcpl, dcpl, dset !< Identifiers.
   real(R8P)        :: q(N,N,N)         !< A field.
   integer          :: r                !< Counter.
   integer(I4P)     :: b, v             !< Counters.

   dims = int(N, HSIZE_T)
   three = 3_HSIZE_T
   if (me == 0) call MPI_File_delete(filename, MPI_INFO_NULL) ! no file before, as HDFor's create leaves it
   call MPI_Barrier(MPI_COMM_WORLD)
   call h5pcreate_f(H5P_FILE_ACCESS_F, fapl, error)
   call h5pset_fapl_mpio_f(fapl, MPI_COMM_WORLD%MPI_VAL, MPI_INFO_NULL%MPI_VAL, error)
   if (align > 0) call h5pset_alignment_f(fapl, 1_HSIZE_T, int(align, HSIZE_T), error)
   call h5pcreate_f(H5P_FILE_CREATE_F, fcpl, error)
   call h5pset_obj_track_times_f(fcpl, .false., error) ! the root group's times too: the same bytes at every run
   call h5fcreate_f(filename, H5F_ACC_TRUNC_F, file, error, creation_prp=fcpl, access_prp=fapl)
   if (error /= 0) error stop 'hdfor_bench_nodes_h5: the file is not created'
   call h5pclose_f(fcpl, error)
   call h5pclose_f(fapl, error)
   call h5pcreate_f(H5P_DATASET_CREATE_F, small, error)
   call h5pset_obj_track_times_f(small, .false., error)
   call h5pcreate_f(H5P_DATASET_CREATE_F, dcpl, error)
   call h5pset_obj_track_times_f(dcpl, .false., error)
   if (level > 0) then
      call h5pset_chunk_f(dcpl, 3, dims, error)
      call h5pset_deflate_f(dcpl, level, error)
   endif
   call h5pcreate_f(H5P_DATASET_XFER_F, dxpl, error)
   if (level > 0) call h5pset_dxpl_mpio_f(dxpl, H5FD_MPIO_COLLECTIVE_F, error)
   call h5screate_simple_f(1, three, space, error)
   do r = 0, ranks - 1
      do b = 1_I4P, blocks
         call put_small(name_of(r, b, 'origin'), r, [real(r, R8P), real(b, R8P), 0.5_R8P])
         call put_small(name_of(r, b, 'dxdydz'), r, [0.1_R8P, 0.2_R8P, real(b, R8P)])
      enddo
   enddo
   call h5sclose_f(space, error)
   call h5screate_simple_f(3, dims, space, error)
   do v = 1_I4P, FIELDS
      do r = 0, ranks - 1
         do b = 1_I4P, blocks
            call h5dcreate_f(file, name_of(r, b, field_name(v)), H5T_NATIVE_DOUBLE, space, dset, error, dcpl_id=dcpl)
            if (error /= 0) error stop 'hdfor_bench_nodes_h5: a dataset is not created'
            if (r == me) then
               call field(me, b, v, q)
               call h5dwrite_f(dset, H5T_NATIVE_DOUBLE, q, dims, error, xfer_prp=dxpl)
            elseif (level > 0) then ! a filtered dataset is written collectively: this rank joins with nothing
               call write_nothing(dset)
            endif
            call h5dclose_f(dset, error)
         enddo
      enddo
   enddo
   call h5sclose_f(space, error)
   call h5pclose_f(dxpl, error)
   call h5pclose_f(dcpl, error)
   call h5pclose_f(small, error)
   call h5fclose_f(file, error)
   if (error /= 0) error stop 'hdfor_bench_nodes_h5: the file is not closed'
   endsubroutine write_file

   function read_back() result(wrong)
   !< Read the datasets of this rank back, alone (the library's default driver), bit by bit; print each that differs.
   integer      :: wrong    !< Datasets wrong.
   real(R8P)    :: q(N,N,N) !< A field, as written.
   integer(I4P) :: b, v     !< Counters.

   wrong = 0
   call h5fopen_f(filename, H5F_ACC_RDONLY_F, file, error)
   if (error /= 0) then
      print '(A,I0,A)', 'rank ', me, ' cannot open the file'
      wrong = 1
      return
   endif
   do b = 1_I4P, blocks
      call read_small(name_of(me, b, 'origin'), [real(me, R8P), real(b, R8P), 0.5_R8P], wrong)
      call read_small(name_of(me, b, 'dxdydz'), [0.1_R8P, 0.2_R8P, real(b, R8P)], wrong)
      do v = 1_I4P, FIELDS
         call field(me, b, v, q)
         call read_field(name_of(me, b, field_name(v)), q, wrong)
      enddo
   enddo
   call h5fclose_f(file, error)
   endfunction read_back

   subroutine put_small(name, owner, x)
   !< Create a dataset of 3 reals, every rank; its owner writes it.
   character(*), intent(in) :: name  !< Its name.
   integer,      intent(in) :: owner !< Its rank.
   real(R8P),    intent(in) :: x(3)  !< Its values.
   integer(HID_T)           :: d     !< The dataset.

   call h5dcreate_f(file, name, H5T_NATIVE_DOUBLE, space, d, error, dcpl_id=small)
   if (owner == me) call h5dwrite_f(d, H5T_NATIVE_DOUBLE, x, three, error)
   call h5dclose_f(d, error)
   endsubroutine put_small

   subroutine write_nothing(d)
   !< Join a collective write of a dataset with an empty selection.
   integer(HID_T), intent(in) :: d         !< The dataset.
   integer(HID_T)             :: mem, disk !< Selections.
   real(R8P)                  :: none(1)   !< No value.

   none = 0._R8P
   call h5screate_simple_f(3, dims, mem, error)
   call h5sselect_none_f(mem, error)
   call h5dget_space_f(d, disk, error)
   call h5sselect_none_f(disk, error)
   call h5dwrite_f(d, H5T_NATIVE_DOUBLE, none, dims, error, mem_space_id=mem, file_space_id=disk, xfer_prp=dxpl)
   call h5sclose_f(disk, error)
   call h5sclose_f(mem, error)
   endsubroutine write_nothing

   subroutine read_small(name, expected, wrong)
   !< Read a dataset of 3 reals and compare it.
   character(*), intent(in)    :: name        !< Its name.
   real(R8P),    intent(in)    :: expected(3) !< Its values.
   integer,      intent(inout) :: wrong       !< Datasets wrong so far.
   real(R8P)                   :: x(3)        !< Its values, read.
   integer(HID_T)              :: d           !< The dataset.
   integer                     :: status      !< Status of the reads.

   x = -1._R8P
   call h5dopen_f(file, name, d, status)
   if (status == 0) then
      call h5dread_f(d, H5T_NATIVE_DOUBLE, x, [3_HSIZE_T], status)
      call h5dclose_f(d, error)
   endif
   call verdict(name, status == 0 .and. all(transfer(x, 0_I8P, 3) == transfer(expected, 0_I8P, 3)), status, wrong)
   endsubroutine read_small

   subroutine read_field(name, q, wrong)
   !< Read a field and compare it, bit by bit.
   character(*), intent(in)    :: name     !< Its name.
   real(R8P),    intent(in)    :: q(N,N,N) !< Its values.
   integer,      intent(inout) :: wrong    !< Datasets wrong so far.
   real(R8P)                   :: y(N,N,N) !< Its values, read.
   integer(HID_T)              :: d        !< The dataset.
   integer                     :: status   !< Status of the reads.

   y = -1._R8P
   call h5dopen_f(file, name, d, status)
   if (status == 0) then
      call h5dread_f(d, H5T_NATIVE_DOUBLE, y, [int(N, HSIZE_T), int(N, HSIZE_T), int(N, HSIZE_T)], status)
      call h5dclose_f(d, error)
   endif
   call verdict(name, status == 0 .and. all(transfer(y, 0_I8P, size(y)) == transfer(q, 0_I8P, size(q))), status, wrong)
   endsubroutine read_field

   subroutine verdict(name, is_right, status, wrong)
   !< Count and print a dataset read back wrong.
   character(*), intent(in)    :: name     !< Its name.
   logical,      intent(in)    :: is_right !< It is right.
   integer,      intent(in)    :: status   !< Status of the library.
   integer,      intent(inout) :: wrong    !< Datasets wrong so far.

   if (is_right) return
   wrong = wrong + 1
   if (status /= 0) then
      print '(A,I0,A)', 'rank ', me, ': '//name//' is not what was written: the library fails to read it'
   else
      print '(A,I0,A)', 'rank ', me, ': '//name//' is not what was written: values differ'
   endif
   endsubroutine verdict
endprogram hdfor_bench_nodes_h5

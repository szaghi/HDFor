!< HDFor benchmark: contiguous datasets read and written by HDFor and by the HDF5 library, in turn.
program hdfor_bench
!< HDFor benchmark: contiguous datasets read and written by HDFor and by the HDF5 library, in turn.
!<
!< Usage: hdfor_bench read|write DIRECTORY BLOCKS REPETITIONS [CELLS]
!<
!< A block is 5 datasets of CELLS^3 reals of 8 bytes: 38 unless told, as a block of a flow solver with its ghost cells. The files are read
!< from the page cache, and written without waiting for the disk, which is given the time to finish before each one. It prints the medians and the smallest times, seconds. Built by
!< scripts/bench.sh: it is the only source of HDFor that uses the HDF5 library.
use hdf5
use hdfor, only : hdf5_file
use penf, only : I4P, I8P, R8P
implicit none
integer(I4P), parameter :: FIELDS = 5_I4P       !< Datasets of a block.
real(R8P), allocatable  :: x(:,:,:,:,:)         !< Values.
real(R8P), allocatable  :: seconds(:,:)         !< Times of HDFor and of the library.
character(512)          :: argument             !< An argument.
character(8)            :: what                 !< What to do.
character(:), allocatable :: directory          !< Where the files are.
integer(I4P)            :: N                    !< Cells of a block, each way.
integer(I4P)            :: blocks               !< Blocks of a file.
integer(I4P)            :: repetitions          !< Repetitions.
integer(I4P)            :: r                    !< Counter.
integer(I4P)            :: error                !< Status of the library.
real(R8P)               :: megabytes            !< Size of the data.

call get_command_argument(1, what)
call get_command_argument(2, argument)
directory = trim(argument)
call get_command_argument(3, argument)
read(argument, *) blocks
call get_command_argument(4, argument)
read(argument, *) repetitions
call get_command_argument(5, argument)
N = 38_I4P
if (argument /= '') read(argument, *) N
allocate(x(N,N,N,FIELDS,blocks), seconds(repetitions,2))
call random_number(x)
call h5open_f(error)
if (what == 'read') then
   call library_write(directory//'/bench.h5')
   do r = 1, repetitions
      seconds(r,1) = timed_hdfor_read(directory//'/bench.h5')
      seconds(r,2) = timed_library_read(directory//'/bench.h5')
   enddo
endif
if (what == 'write') then
   ! once, not timed: the first writer finds the memory of the page cache still to be allocated
   call library_write(directory//'/bench_library.h5')
   seconds(1,1) = timed_hdfor_write(directory//'/bench.h5')
   do r = 1, repetitions
      ! both start when the disk has nothing left to write: otherwise one pays for the file of the other
      call execute_command_line('sync '//directory)
      seconds(r,1) = timed_hdfor_write(directory//'/bench.h5')
      call execute_command_line('sync '//directory)
      seconds(r,2) = clock()
      call library_write(directory//'/bench_library.h5')
      seconds(r,2) = clock() - seconds(r,2)
   enddo
endif
call h5close_f(error)
megabytes = real(size(x, kind=I8P), R8P) * 8.e-6_R8P
print '(A,F8.1,A,2F10.4,A,2F10.4,A,F7.1,A)', trim(what), megabytes, ' MB; HDFor median, min', median(seconds(:,1)), &
      minval(seconds(:,1)), '; library', median(seconds(:,2)), minval(seconds(:,2)), '; median ', &
      100._R8P * (median(seconds(:,1)) / median(seconds(:,2)) - 1._R8P), ' %'
contains
   function name_of(b, v) result(name)
   !< Return the name of a dataset.
   integer(I4P), intent(in) :: b    !< Block.
   integer(I4P), intent(in) :: v    !< Field.
   character(29)            :: name !< Its name.

   write(name, '(A,I9.9,A,I1)') 'block_', b, '-proc000000-q', v
   endfunction name_of

   function clock() result(t)
   !< Return the time, seconds.
   real(R8P)    :: t           !< The time.
   integer(I8P) :: count, rate !< Clock.

   call system_clock(count, rate)
   t = real(count, R8P) / real(rate, R8P)
   endfunction clock

   function median(t) result(m)
   !< Return the median of some times.
   real(R8P), intent(in) :: t(:)      !< The times.
   real(R8P)             :: m         !< Their median.
   integer(I4P)          :: i         !< Counter.

   m = t(1)
   do i = 1, size(t)
      if (count(t < t(i)) <= size(t) / 2 .and. count(t <= t(i)) > size(t) / 2) m = t(i)
   enddo
   endfunction median

   subroutine library_write(filename)
   !< Write the file with the library.
   character(*), intent(in) :: filename          !< Its name.
   integer(HID_T)           :: file, space, dset !< Identifiers.
   integer(HSIZE_T)         :: dims(3)           !< Dimensions.
   integer(I4P)             :: b, v              !< Counters.

   dims = int(N, HSIZE_T)
   call h5fcreate_f(filename, H5F_ACC_TRUNC_F, file, error)
   do b = 1, blocks
      do v = 1, FIELDS
         call h5screate_simple_f(3, dims, space, error)
         call h5dcreate_f(file, name_of(b, v), H5T_NATIVE_DOUBLE, space, dset, error)
         call h5dwrite_f(dset, H5T_NATIVE_DOUBLE, x(:,:,:,v,b), dims, error)
         call h5dclose_f(dset, error)
         call h5sclose_f(space, error)
      enddo
   enddo
   call h5fclose_f(file, error)
   endsubroutine library_write

   function timed_library_read(filename) result(t)
   !< Read the file with the library; return the time.
   character(*), intent(in) :: filename   !< Its name.
   real(R8P)                :: t          !< Seconds.
   integer(HID_T)           :: file, dset !< Identifiers.
   integer(HSIZE_T)         :: dims(3)    !< Dimensions.
   integer(I4P)             :: b, v       !< Counters.

   dims = int(N, HSIZE_T)
   t = clock()
   call h5fopen_f(filename, H5F_ACC_RDONLY_F, file, error)
   do b = 1, blocks
      do v = 1, FIELDS
         call h5dopen_f(file, name_of(b, v), dset, error)
         call h5dread_f(dset, H5T_NATIVE_DOUBLE, x(:,:,:,v,b), dims, error)
         call h5dclose_f(dset, error)
      enddo
   enddo
   call h5fclose_f(file, error)
   t = clock() - t
   endfunction timed_library_read

   function timed_hdfor_read(filename) result(t)
   !< Read the file with HDFor; return the time.
   character(*), intent(in) :: filename !< Its name.
   real(R8P)                :: t        !< Seconds.
   type(hdf5_file)          :: file     !< The file.
   integer(I4P)             :: b, v     !< Counters.

   t = clock()
   call file%open(filename)
   do b = 1, blocks
      do v = 1, FIELDS
         call file%read(name_of(b, v), x(:,:,:,v,b))
      enddo
   enddo
   call file%close
   t = clock() - t
   endfunction timed_hdfor_read

   function timed_hdfor_write(filename) result(t)
   !< Write the file with HDFor; return the time.
   character(*), intent(in) :: filename !< Its name.
   real(R8P)                :: t        !< Seconds.
   type(hdf5_file)          :: file     !< The file.
   integer(I4P)             :: b, v     !< Counters.

   t = clock()
   call file%create(filename)
   do b = 1, blocks
      do v = 1, FIELDS
         call file%write(name_of(b, v), x(:,:,:,v,b))
      enddo
   enddo
   call file%close
   t = clock() - t
   endfunction timed_hdfor_write
endprogram hdfor_bench

!< HDFor tutorial, chapter 8: the temperature of the plate, step after step, in one dataset that grows.
program t08_series
use hdfor, only : hdf5_dataset, hdf5_error, hdf5_file, HDF5_UNLIMITED
use penf, only : I4P, I8P, R8P
implicit none
integer(I8P), parameter   :: NX = 40, NY = 20        !< Cells of the plate.
type(hdf5_file)           :: file                    !< The file.
type(hdf5_dataset)        :: series, times           !< The datasets that grow.
type(hdf5_error)          :: error                   !< The error.
real(R8P)                 :: t(NX,NY)                !< The temperature of a step, K.
real(R8P), allocatable    :: field(:,:,:)            !< The series, read back.
real(R8P), allocatable    :: time(:)                 !< The times, read back.
integer(I8P), allocatable :: dims(:)                 !< Dimensions of the series.
character(8)              :: what                    !< What to do.
integer(I4P)              :: step                    !< Counter.

call get_command_argument(1, what)
select case (trim(what))
case ('run')
   !region declare
   call file%create('series.h5')
   call file%declare('/temperature', 0._R8P, [NX, NY, 0_I8P], error, max_dims=[NX, NY, HDF5_UNLIMITED])
   call file%declare('/time', 0._R8P, [0_I8P], error, max_dims=[HDF5_UNLIMITED])
   call file%write('/temperature', 'K', error, attribute='units')
   series = file%dataset('/temperature')
   times = file%dataset('/time')
   !endregion declare
   !region run
   do step = 1, 30
      t = 300._R8P + step                             ! the field of the step, as a solver gives it
      call file%append(series, t, error)              ! one slice more: the dataset is [40, 20, step]
      call file%append(times, [0.5_R8P * step], error)
      if (mod(step, 10) == 0) call file%flush(error)  ! readable up to here, even if the job is killed
      if (step == 25) error stop 'the time of the job is over'
   enddo
   call file%close
   !endregion run
case ('restart')
   !region restart
   call file%open('series.h5', error, action='readwrite')
   call file%dims('/temperature', dims, error)
   print '(A,I0,A)', 'the file holds ', dims(3), ' steps'
   series = file%dataset('/temperature')
   times = file%dataset('/time')
   do step = int(dims(3), I4P) + 1, 30                ! the run goes on from the last step written
      t = 300._R8P + step
      call file%append(series, t, error)
      call file%append(times, [0.5_R8P * step], error)
   enddo
   call file%close(error)
   if (error%failed()) error stop error%message
   !endregion restart
case ('read')
   !region read
   call file%open('series.h5')
   call file%read_allocatable('/temperature', field)
   call file%read_allocatable('/time', time)
   print '(A,3(I0,1X))', 'temperature: ', shape(field)
   print '(A,F5.1,A,F7.2,A)', 'at t = ', time(size(time)), ' s, the plate is at ', field(1, 1, size(field, 3)), ' K'
   call file%close
   !endregion read
endselect
endprogram t08_series
!run -s t08_run t08_series run
!run t08_restart t08_series restart
!run t08_read t08_series read

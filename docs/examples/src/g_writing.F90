!< HDFor guide, Writing a file: a dataset declared before its data, chunks, a series that grows, the order of creation,
!< a file in memory.
program g_writing
use hdfor, only : hdf5_dataset, hdf5_error, hdf5_file, memory_store, HDF5_UNLIMITED
use iso_fortran_env, only : int8
use penf, only : I4P, I8P, R8P
implicit none
integer(I8P), parameter    :: NX = 4, NY = 3, NZ = 2 !< Cells of the field.
type(hdf5_file)            :: f                      !< The file.
type(hdf5_dataset)         :: d                      !< A dataset, by its handle.
type(hdf5_error)           :: error                  !< The error.
real(R8P)                  :: p(NX,NY,NZ)            !< A field.
real(R8P)                  :: t(NX,NY)               !< The field of a step.
real(R8P), allocatable     :: back(:,:,:)            !< A field read back.
integer(I8P), allocatable  :: chunks(:)              !< Dimensions of a chunk.
integer(I8P), allocatable  :: dims(:)                !< Dimensions of a dataset.
character(:), allocatable  :: list(:)                !< Names.
integer(int8), allocatable :: bytes(:)               !< A file in memory.
real(R8P)                  :: field(NX,NY,NZ)        !< The field of the file in memory.
integer(I4P), parameter    :: STEPS = 300            !< Steps of the series.
integer(I8P), parameter    :: STEPS_KEPT = 250       !< Steps kept when the run starts again from an earlier one.
integer(I4P)               :: step                   !< Counter.

call f%create('declared.h5', error)
!region declare
call f%declare('/pressure', 0._R8P, [NX, NY, NZ], error)
p = 101325._R8P                                        ! the data are computed
call f%write('/pressure', p, error)
!endregion declare
!region chunks
call f%declare('/Points', 0._R8P, [3_I8P, 0_I8P], error, max_dims=[3_I8P, HDF5_UNLIMITED], chunk_dims=[3_I8P, 4096_I8P])
call f%chunk_dims('/Points', chunks, error)
!endregion chunks
print '(A,2(I0,1X))', 'the chunks of /Points: ', chunks
call f%close(error)

call f%create('series.h5', error)
!region grow
call f%declare('/temperature', 0._R8P, [NX, NY, 0_I8P], error, max_dims=[NX, NY, HDF5_UNLIMITED])
d = f%dataset('/temperature')
do step = 1, STEPS
   t = 300._R8P + step                                 ! the field t(nx,ny) of the step
   call f%append(d, t, error)
   if (mod(step, 100) == 0) call f%flush(error)        ! readable up to here, even if the program is killed
enddo
!endregion grow
!region extend
call f%extend(d, [NX, NY, STEPS_KEPT], error)          ! the steps after STEPS_KEPT dropped
call f%append(d, t, error)                             ! the next one written in their place
!endregion extend
call f%close(error)
call f%open('series.h5', error)
call f%dims('/temperature', dims, error)
print '(A,3(I0,1X))', 'the series, run again from step 250: ', dims
call f%close(error)

!region order
call f%create('ordered.h5', error, track_order=.true.)
call f%write('/steps/step_9/t', t, error)
call f%write('/steps/step_10/t', t, error)
call f%write('/steps/step_100/t', t, error)
call f%names('/steps', list, error, order='creation')  ! the steps in the order they were written

call f%create_group('/VTKHDF/Assembly', error, track_order=.true.) ! this group only, in any file
!endregion order
print '(A,3(A,1X))', 'in the order of creation: ', (trim(list(step)), step=1, size(list))
call f%close(error)

field = 1._R8P
!region memory
call f%create('', error, store=memory_store())         ! the name is not used
call f%write('/field', field, error)
call f%close(error, image=bytes)                       ! the file, byte for byte as it would be on disk
!endregion memory
!region memory-read
call f%open('', error, store=memory_store(bytes))
call f%read_allocatable('/field', back, error)
call f%close(error)
!endregion memory-read
print '(A,I0,A,L1)', 'the file in memory: ', size(bytes), ' bytes; read back the same: ', all(back == field)
if (error%failed()) error stop error%message
endprogram g_writing
!run g_writing g_writing

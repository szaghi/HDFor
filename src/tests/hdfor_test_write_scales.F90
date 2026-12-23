!< HDFor test: dimension scales written and read, as netCDF-4 and h5py's `dims` read them (szaghi/HDFor#4 4.2).
program hdfor_test_write_scales
!< HDFor test: dimension scales written and read, as netCDF-4 and h5py's `dims` read them (szaghi/HDFor#4 4.2).
!<
!< A file in the layout of netCDF-4: coordinates /time (3), /lat (4), /lon (5), each a scale; /temperature (lon, lat, time:
!< the fastest first) and /mask (lon, lat), whose dimensions are given their scales; /station, with a dimension without one;
!< a group /forecast with its own scale /forecast/step. Read back: the scales of each dimension, CLASS and NAME, the values.
!< Then the scales of src/tests/files/scales.h5, which h5py wrote (scripts/make_files.py scales). Errors: scales for too many
!< dimensions, a scale that is not one, a scale that is not of rank 1. scripts/check_scales.py reads the file with h5py and
!< netCDF4-python (HDFOR_TEST_OUTPUT keeps it).
use hdfor
use penf, only : I4P, I8P, R4P, R8P
implicit none
character(:), allocatable :: output       !< Directory of the file.
character(512)            :: argument     !< An environment variable.
integer(I4P)              :: checks = 0   !< Checks done.
integer(I4P)              :: failures = 0 !< Checks failed.

call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
output = ''
if (len_trim(argument) > 0) output = trim(argument)//'/'
call test_written(output//'hdfor_written_scales.h5')
call test_library('src/tests/files/scales.h5')
call test_errors(output//'hdfor_written_scales_errors.h5')
if (len_trim(argument) == 0) call delete('hdfor_written_scales.h5')
call delete(output//'hdfor_written_scales_errors.h5')
if (failures > 0) error stop 'hdfor_test_write_scales: failed'
print '(A,I0,A)', 'hdfor_test_write_scales: ok (', checks, ' checks)'
contains
   subroutine check(passed, what)
   !< Count a check, and tell which one failed.
   logical,      intent(in) :: passed !< The check holds.
   character(*), intent(in) :: what   !< What is checked.

   checks = checks + 1
   if (passed) return
   failures = failures + 1
   print '(A)', 'failed: '//what
   endsubroutine check

   subroutine delete(filename)
   !< Delete a file.
   character(*), intent(in) :: filename !< Its name.
   integer(I4P)             :: unit     !< Logical unit.
   logical                  :: is_there !< It exists.

   inquire(file=filename, exist=is_there)
   if (.not.is_there) return
   open(newunit=unit, file=filename, status='old')
   close(unit, status='delete')
   endsubroutine delete

   subroutine test_written(filename)
   !< Write a file in the layout of netCDF-4, then read its scales back.
   character(*), intent(in)  :: filename      !< The file.
   type(hdf5_file)           :: f             !< The file.
   type(hdf5_error)          :: error         !< The error.
   character(:), allocatable :: list(:)       !< Scales of a dataset.
   character(:), allocatable :: text          !< An attribute.
   real(R8P)                 :: time(3)       !< Coordinates.
   real(R4P)                 :: lat(4), lon(5) !< Coordinates.
   real(R4P)                 :: temperature(5,4,3) !< A field.
   real(R4P), allocatable    :: back(:,:,:)   !< It, read back.
   integer(I4P)              :: mask(5,4)     !< Another.
   integer(I4P)              :: i             !< Counter.

   time = [0._R8P, 1._R8P, 2._R8P]
   lat = [-45._R4P, -15._R4P, 15._R4P, 45._R4P]
   lon = [(20._R4P * i, i=0, 4)]
   temperature = reshape([(273.15_R4P + 0.1_R4P * i, i=1, 60)], [5, 4, 3])
   mask = reshape([(mod(i, 2), i=1, 20)], [5, 4])
   call f%create(filename, error, track_order=.true.)
   call f%write('/time', time, error)
   call f%write('/lat', lat, error)
   call f%write('/lon', lon, error)
   call f%write('/time', 'days since 2000-01-01', error, attribute='units')
   call f%set_scale('/time', error)
   call f%set_scale('/lat', error)
   call f%set_scale('/lon', error, name='longitude')
   call check(.not.error%failed(), 'scales set '//trim(error%message))
   call f%write('/temperature', temperature, error)
   call f%write('/temperature', 'K', error, attribute='units')
   call f%attach_scales('/temperature', ['/lon ', '/lat ', '/time'], error)
   call check(.not.error%failed(), 'scales of /temperature attached '//trim(error%message))
   call f%flush(error) ! the REFERENCE_LIST of /lat, /lon, /time written now; written again at close, with more datasets
   call check(.not.error%failed(), 'flushed '//trim(error%message))
   call f%write('/mask', mask, error)
   call f%attach_scales('/mask', ['/lon', '/lat'], error)
   call f%write('/station', [1._R8P, 2._R8P, 3._R8P, 4._R8P, 5._R8P], error)
   call f%attach_scales('/station', [''], error) ! a dimension without a scale
   call f%write('/nz', [0_I4P, 0_I4P, 0_I4P], error) ! a dimension of netCDF without coordinates
   call f%set_scale('/nz', error, name='This is a netCDF dimension but not a netCDF variable.')
   call f%write('/profile', [10._R8P, 20._R8P, 30._R8P], error)
   call f%attach_scales('/profile', ['/nz'], error)
   call f%write('/forecast/step', [6_I4P, 12_I4P], error)
   call f%set_scale('/forecast/step', error)
   call f%write('/forecast/wind', reshape([(real(i, R8P), i=1, 8)], [4, 2]), error)
   call f%attach_scales('/forecast/wind', ['/lat          ', '/forecast/step'], error)
   call check(.not.error%failed(), 'written '//trim(error%message))
   call f%scales('/temperature', list, error) ! while writing
   call check(.not.error%failed() .and. size(list) == 3, 'scales read while writing '//trim(error%message))
   if (size(list) == 3) call check(list(1) == '/lon' .and. list(2) == '/lat' .and. list(3) == '/time', &
                                   'scales read while writing, in order')
   call f%close(error)
   call check(.not.error%failed(), 'closed '//trim(error%message))

   call f%open(filename, error)
   call f%scales('/temperature', list, error)
   call check(.not.error%failed() .and. size(list) == 3, '/temperature: 3 scales '//trim(error%message))
   if (size(list) == 3) call check(list(1) == '/lon' .and. list(2) == '/lat' .and. list(3) == '/time', &
                                   '/temperature: lon, lat, time')
   call f%scales('/mask', list, error)
   call check(size(list) == 2, '/mask: 2 scales')
   if (size(list) == 2) call check(list(1) == '/lon' .and. list(2) == '/lat', '/mask: lon, lat')
   call f%scales('/station', list, error)
   call check(.not.error%failed() .and. size(list) == 1, '/station: 1 dimension '//trim(error%message))
   if (size(list) == 1) call check(len_trim(list(1)) == 0, '/station: no scale')
   call f%scales('/forecast/wind', list, error)
   if (size(list) == 2) call check(list(1) == '/lat' .and. list(2) == '/forecast/step', '/forecast/wind: lat, step')
   call f%scales('/profile', list, error)
   if (size(list) == 1) call check(list(1) == '/nz', '/profile: nz')
   call f%scales('/lat', list, error) ! a scale has none itself
   call check(.not.error%failed() .and. size(list) == 1 .and. len_trim(list(1)) == 0, '/lat: no scale of its own')
   call f%read_allocatable('/lon', text, error, attribute='NAME')
   call check(.not.error%failed() .and. text == 'longitude', '/lon is named longitude: ['//text//'] '//trim(error%message))
   call f%read_allocatable('/time', text, error, attribute='CLASS')
   call check(.not.error%failed() .and. text == 'DIMENSION_SCALE', '/time is a scale: ['//text//']')
   call f%read_allocatable('/temperature', back, error)
   call check(.not.error%failed() .and. all(back == temperature), '/temperature read back')
   call f%close

   ! changed: a dataset attached to a scale there before (its REFERENCE_LIST keeps the datasets it had), a dataset and a scale
   ! with an attribute more (they get new headers: the references to them follow)
   call f%open(filename, error, action='readwrite')
   call f%write('/humidity', [0.1_R4P, 0.2_R4P, 0.3_R4P, 0.4_R4P], error)
   call f%attach_scales('/humidity', ['/lat'], error)
   call f%write('/mask', 'none', error, attribute='units')
   call f%write('/lon', 'degrees_east', error, attribute='units')
   call f%close(error)
   call check(.not.error%failed(), 'changed '//trim(error%message))
   call f%open(filename, error)
   call f%scales('/humidity', list, error)
   call check(.not.error%failed() .and. size(list) == 1, '/humidity: 1 scale '//trim(error%message))
   if (size(list) == 1) call check(list(1) == '/lat', '/humidity: lat')
   call f%scales('/mask', list, error)
   if (size(list) == 2) call check(list(1) == '/lon' .and. list(2) == '/lat', '/mask, changed: lon, lat')
   call f%close
   endsubroutine test_written

   subroutine test_library(filename)
   !< Read the scales that h5py attached (scripts/make_files.py scales).
   character(*), intent(in)  :: filename !< The file.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   character(:), allocatable :: list(:)  !< Scales of a dataset.

   call f%open(filename, error)
   call check(.not.error%failed(), filename//' opened '//trim(error%message))
   call f%scales('/field', list, error)
   call check(.not.error%failed() .and. size(list) == 2, filename//' /field: 2 scales '//trim(error%message))
   if (size(list) == 2) call check(list(1) == '/x' .and. list(2) == '/y', filename//' /field: x, y')
   call f%scales('/partly', list, error)
   if (size(list) == 3) call check(list(1) == '/x' .and. len_trim(list(2)) == 0 .and. list(3) == '/group/z', &
                                   filename//' /partly: x, none, z')
   call f%scales('/two_on_one', list, error) ! two scales on its dimension: the first
   if (size(list) == 1) call check(list(1) == '/x', filename//' /two_on_one: the first of two')
   call f%scales('/plain', list, error)
   call check(.not.error%failed() .and. all(len_trim(list) == 0), filename//' /plain: no scale')
   call f%close
   endsubroutine test_library

   subroutine test_errors(filename)
   !< Scales asked wrongly: an error each, the file sound.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.

   call f%create(filename, error)
   call f%write('/x', [1._R8P, 2._R8P], error)
   call f%write('/grid', reshape([1._R8P, 2._R8P, 3._R8P, 4._R8P], [2, 2]), error)
   call f%write('/field', [5._R8P, 6._R8P], error)
   call f%attach_scales('/field', ['/x', '/x'], error)
   call check(error%failed(), 'two scales for one dimension refused')
   call f%attach_scales('/field', ['/x'], error)
   call check(error%failed(), 'a dataset that is not a scale refused')
   call f%set_scale('/grid', error)
   call check(error%failed(), 'a scale of rank 2 refused')
   call f%attach_scales('/field', ['/nothing'], error)
   call check(error%failed(), 'a scale that is not there refused')
   call f%set_scale('/x', error)
   call f%attach_scales('/field', ['/x'], error)
   call check(.not.error%failed(), 'then attached '//trim(error%message))
   call f%close(error)
   call check(.not.error%failed(), 'the file closed '//trim(error%message))
   endsubroutine test_errors
endprogram hdfor_test_write_scales

!< HDFor test, expected to fail: without `error`, a failure stops the program with its message.
program hdfor_test_xfail_stop
!< HDFor test, expected to fail: without `error`, a failure stops the program with its message.
use hdfor_error, only : conclude, hdf5_error, HDF5_ERROR_FORMAT
implicit none
type(hdf5_error) :: failure !< The error of a procedure.

call conclude(failure) ! no error: nothing happens
call failure%set(HDF5_ERROR_FORMAT, 'this message is expected')
call conclude(failure)
print '(A)', 'hdfor_test_xfail_stop: a failure did not stop the program'
endprogram hdfor_test_xfail_stop

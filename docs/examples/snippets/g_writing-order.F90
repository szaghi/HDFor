call f%create('ordered.h5', error, track_order=.true.)
call f%write('/steps/step_9/t', t, error)
call f%write('/steps/step_10/t', t, error)
call f%write('/steps/step_100/t', t, error)
call f%names('/steps', list, error, order='creation')  ! the steps in the order they were written

call f%create_group('/VTKHDF/Assembly', error, track_order=.true.) ! this group only, in any file

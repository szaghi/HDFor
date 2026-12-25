call reader%refresh(error)                     ! what was flushed since the last look
call reader%read_allocatable('/residual', residual, error)
if (.not.error%failed()) print '(A,I0,A,ES8.1)', 'the monitor sees ', size(residual), &
                                                ' steps, the last residual ', residual(size(residual))

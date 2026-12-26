call f%write(path_of(me, b), q(:,:,b), error, nonblocking=.true., copy=.true.) ! q may change at once
q = q + 0.1_R8P * flux
call f%wait(error)

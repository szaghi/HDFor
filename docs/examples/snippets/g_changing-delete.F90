call f%delete('/results/step_100', error)                    ! a group, with all it holds
call f%move('/results/step_200', '/archive/step_200', error)  ! the groups above it made
call f%move('/results', 'final', error, attribute='last_step') ! an attribute renamed

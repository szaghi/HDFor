if (failed) call f%abandon(error)  ! this rank only
call f%close(error)                ! every rank: an error on every rank

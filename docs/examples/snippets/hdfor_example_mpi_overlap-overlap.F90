do b = 1, BLOCKS
   call f%write(path_of(me, b), q(:,:,b), error, nonblocking=.true.) ! returns at once: MPI reads q(:,:,b) where it is
enddo
call fluxes(q, flux)   ! q is read, not changed: the writes go on
call f%wait(error)     ! every block is in the file: q is the program's again
q = q + 0.1_R8P * flux ! now q may change
call f%close(error)

!$acc update self(q)      ! the field of this step, copied to the host: the GPU waits for this copy only
if (on_gpu) then          ! the next steps queued first (async): they change the field on the GPU, not its copy here
   do s = 1, STEPS
      call relax(q, w)
   enddo
endif
do b = 1, BLOCKS          ! the interior of a block is not contiguous: HDFor copies it, and the call returns
   call f%write(path_of(me, b), q(1:NX,1:NX,1:NX,b), error, nonblocking=.true.)
enddo
if (.not.on_gpu) then     ! on the host there is one field: the steps change it once HDFor has copied the blocks
   do s = 1, STEPS
      call relax(q, w)
   enddo
endif
call f%wait(error)        ! the blocks are in the file
!$acc wait(1)
call f%close(error)

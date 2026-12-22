subroutine relax(q, w)
!< Relax the field once, on the GPU: each cell the mean of its six neighbours. Queued (async), the host goes on.
real(R8P), intent(inout) :: q(0:,0:,0:,:) !< The field, on the GPU: its copy on the host is not touched.
real(R8P), intent(inout) :: w(0:,0:,0:,:) !< The field relaxed.
integer(I8P)             :: i, j, k      !< Counters.
integer                  :: b            !< Counter.

!$acc parallel loop collapse(4) present(q, w) async(1)
do b = 1, size(q, 4)
   do k = 1_I8P, NX
      do j = 1_I8P, NX
         do i = 1_I8P, NX
            w(i,j,k,b) = (q(i-1,j,k,b) + q(i+1,j,k,b) + q(i,j-1,k,b) + q(i,j+1,k,b) + q(i,j,k-1,b) + q(i,j,k+1,b)) / 6._R8P
         enddo
      enddo
   enddo
enddo
!$acc parallel loop collapse(4) present(q, w) async(1)
do b = 1, size(q, 4)
   do k = 1_I8P, NX
      do j = 1_I8P, NX
         do i = 1_I8P, NX
            q(i,j,k,b) = w(i,j,k,b)
         enddo
      enddo
   enddo
enddo
endsubroutine relax

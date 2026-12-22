subroutine fluxes(q, flux)
!< The fluxes of the field: differences along the first dimension.
real(R8P), intent(in), asynchronous :: q(:,:,:)    !< The field, read by MPI meanwhile: asynchronous here too.
real(R8P), intent(out)              :: flux(:,:,:) !< The fluxes.

flux = 0._R8P
flux(2:,:,:) = q(2:,:,:) - q(:size(q,1)-1,:,:)
endsubroutine fluxes

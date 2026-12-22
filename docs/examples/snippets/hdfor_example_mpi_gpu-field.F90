real(R8P), allocatable, asynchronous, target :: q(:,:,:,:) !< The field, ghost cells included: on the GPU, its copy here.
real(R8P), allocatable  :: w(:,:,:,:)    !< The field relaxed, on the GPU only.

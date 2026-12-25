call f%open('plate_mpi.h5', error)                                             ! rank 0 alone, as any reader
call f%read_allocatable('/temperature', plate, error)
print '(A,2(I0,1X),A,I0,A)', 'the plate: ', shape(plate), 'from ', ranks, ' ranks'

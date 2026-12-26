type(hdf5_region) :: probe(1)
probe(1)%path = '/fields/pressure'
probe(1)%start = reshape([10_I8P, 20_I8P], [2, 1])
probe(1)%count = reshape([5_I8P, 5_I8P], [2, 1])
call f%write_references('/selected', ['/fields/pressure', '/fields/density '], error)
call f%write_regions('/probes', probe, error)

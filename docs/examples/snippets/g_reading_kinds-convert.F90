real(R8P) :: p(100)
integer(I2P) :: n(3)
call f%read('/pressure_single', p, error)                   ! R4P in the file: widened, nothing asked
call f%read('/counts', n, error, convert=.true.)           ! I8P in the file: each value must fit in I2P

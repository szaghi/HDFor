integer(I2P) :: types(1000)
call f%read('/cells/types', types, error)                  ! uint8 in the file (VTKHDF): widened, nothing asked

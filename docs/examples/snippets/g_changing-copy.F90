call f%copy('/archive/step_200/pressure', '/initial/pressure', error)

call g%open('part_1.vtkhdf', error)
call f%copy('/VTKHDF', '/VTKHDF/Block_1', error, source=g)
call g%close(error)

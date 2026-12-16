call file%read('/fields/cell', cell)                         ! a variable of the shape of the dataset
call file%read_allocatable('/fields/pressure', pressure)     ! one that takes it
print '(A,2I3,A,F9.1)', 'shape', shape(pressure), ', last value', pressure(5,3)

call file%read('/', time, attribute='time')
call file%read_allocatable('/', name, attribute='case')
call file%read('/fields/pressure', unit, attribute='unit')
print '(3A,F5.2)', name, ', pressure in ', trim(unit)//', time', time

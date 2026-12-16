call file%read_allocatable('/temperature', temperature)
print '(A,*(1X,I0))', 'shape:', shape(temperature)
print '(A,2F9.3)', 'from coldest to hottest:', minval(temperature), maxval(temperature)

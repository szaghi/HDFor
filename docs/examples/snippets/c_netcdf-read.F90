call file%open('climate.nc')
call file%scales('/temperature', list)
print '(A,*(1X,A))', 'the dimensions of temperature:', (trim(list(i)), i=1, size(list))
call file%close

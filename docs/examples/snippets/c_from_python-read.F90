call file%open('from_python.h5')
call file%names('/', names)
do i = 1, size(names)
   print '(A)', names(i)//' '//trim(file%kind_of(names(i)))
enddo
call file%read_allocatable('temperature', temperature)
print '(A,*(1X,I0))', 'shape of temperature:', shape(temperature)
call file%read('temperature', text, attribute='unit')
print '(A)', 'unit: '//trim(text)
call file%read('temperature', text, attribute='note')
print '(A)', 'note: '//trim(text)
call file%read_allocatable('count', counts)   ! uint32 in the file: widened into I8P
print '(A,*(1X,I0))', 'count:', counts
call file%read_allocatable('mask', mask)      ! NumPy's bool: an enumeration, read into logicals
print '(A,*(1X,L1))', 'mask:', mask
call file%close

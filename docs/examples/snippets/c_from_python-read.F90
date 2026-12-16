call file%open('from_python.h5')
call file%names('/', names)
do i = 1, size(names)
   print '(A)', names(i)//' '//trim(file%kind_of(names(i)))
enddo
call file%read_allocatable('temperature', temperature)
print '(A,*(1X,I0))', 'shape of temperature:', shape(temperature)
call file%read('temperature', text, attribute='unit')
print '(A)', 'unit: '//trim(text)
call file%read('temperature', text, attribute='note', error=error)
print '(A)', 'note: '//trim(error%message)
call file%read_allocatable('count', counts, error)
print '(A)', 'count: '//trim(error%message)
call file%close

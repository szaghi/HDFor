print '(A)', 'kind: '//trim(file%kind_of('/temperature'))
call file%dims('/temperature', n)
print '(A,*(1X,I0))', 'dimensions:', n

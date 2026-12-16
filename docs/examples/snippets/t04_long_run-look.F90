call file%open('long.h5', error)
if (error%failed()) error stop 'nothing to recover'
call file%names('/', names)
print '(I0,A)', size(names), ' steps, the last is '//trim(names(size(names)))
call file%close

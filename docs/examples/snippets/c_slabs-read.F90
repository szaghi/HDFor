call file%open('slabs.h5')
field = file%dataset('/temperature')
call file%read(field, corner, start=[1_I8P, 1_I8P])                  ! the first 3 x 2 points
print '(A,6F8.1)', 'corner:', corner
call file%read(field, row, start=[1_I8P, 200_I8P], stride=[100_I8P, 1_I8P], error=error)
print '(A,6F8.1)', 'row 200, every hundredth point:', row
call file%read(field, row, start=[1_I8P, 500_I8P], error=error)    ! beyond the field
print '(A)', trim(error%message)
call file%close

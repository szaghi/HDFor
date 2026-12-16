call file%read('/fields/pressure', cell, error)
if (error%failed()) print '(A)', trim(error%message)

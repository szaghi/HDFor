call file%dims('/fields/pressure', n)
print '(2A,2I3)', trim(file%kind_of('/fields/pressure')), ' of dimensions', n

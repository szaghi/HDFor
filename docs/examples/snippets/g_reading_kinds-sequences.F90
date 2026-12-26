integer(I4P), allocatable :: nodes(:)
integer(I8P), allocatable :: starts(:)
call f%read_sequences('/cells/nodes', nodes, starts, error)     ! cell i: nodes(starts(i):starts(i+1)-1)

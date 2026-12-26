character(:), allocatable :: names(:)
integer(I8P), allocatable :: values(:)
logical :: is_wet(500)
call f%enumeration('/cells/material', names, values, error)  ! its names and their values
call f%read('/cells/is_wet', is_wet, error)                  ! numpy bool in the file

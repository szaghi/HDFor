type(hdf5_table) :: t
call t%add('id', ids)                  ! integer(I4P) :: ids(n): a number a row
call t%add('place', places)            ! character(8) :: places(n): a text a row
call t%add('xy', xy)                   ! real(R8P) :: xy(2,n): an array of 2 a row
call t%add('types', types(1:3), unsigned=.true.)
call f%write('/sensors', t, error)     ! compression= as for any dataset

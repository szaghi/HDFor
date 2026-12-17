call file%create('slabs.h5')
call file%declare('/temperature', 0._R8P, [nx, ny], compression=6)
field = file%dataset('/temperature')
allocate(columns(nx, slab))
do first = 1, ny, slab                        ! one slab at a time: the field is never whole in memory
   do j = 1, slab
      do i = 1, nx
         columns(i,j) = 300._R8P + real(i, R8P) / 10._R8P + real(first + j - 1, R8P)
      enddo
   enddo
   call file%write(field, columns, start=[1_I8P, first])
enddo
call file%close

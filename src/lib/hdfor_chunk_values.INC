
   ! HDFor, the chunks of a dataset into an array, for one kind (VARTYPE)
   subroutine CHUNK_VALUES(context, layout, dims, x, n, fill, error)
   !< Read a dataset in chunks into an array of its kind, the bytes in the order of the file.
   type(hdf5_context), intent(inout) :: context  !< The file.
   type(chunk_layout), intent(in)    :: layout   !< How the dataset is divided.
   integer(I8P),       intent(in)    :: dims(:)  !< Its dimensions, the fastest first.
   integer(I8P),       intent(in)    :: n        !< Its elements.
   VARTYPE,            intent(inout) :: x(n)     !< The array.
   VARTYPE,            intent(in)    :: fill     !< The elements never written.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   type(chunk_list)                  :: list     !< The chunks.
   integer(I1P), allocatable         :: bytes(:) !< Data of a chunk.
   VARTYPE                           :: one(1)   !< An element.
   integer(I8P)                      :: width    !< Bytes of an element.
   integer(I8P)                      :: wanted   !< Bytes of a chunk.
   integer(I8P)                      :: held(CHUNK_RANK_MAX)   !< Elements of a chunk in the dataset, each way.
   integer(I8P)                      :: row(CHUNK_RANK_MAX)    !< Place of a row in the chunk.
   integer(I8P)                      :: step_x(CHUNK_RANK_MAX) !< Elements of the array between two of a dimension.
   integer(I8P)                      :: step_c(CHUNK_RANK_MAX) !< The same in the chunk.
   integer(I8P)                      :: to       !< Elements of the array before a row.
   integer(I8P)                      :: from     !< Elements of the chunk before it.
   integer(I8P)                      :: filled   !< Elements found in the chunks.
   integer(I8P)                      :: i, j     !< Counters.
   integer(I4P)                      :: r        !< Rank.
   integer(I4P)                      :: k        !< Counter.

   r = layout%rank
   width = storage_size(x, kind=I8P) / 8_I8P
   call list_chunks(context, layout, dims, width, list, error)
   if (error%failed()) return
   step_x(1) = 1_I8P
   step_c(1) = 1_I8P
   do k = 2_I4P, r
      step_x(k) = step_x(k-1) * dims(k-1)
      step_c(k) = step_c(k-1) * layout%dims(k-1)
   enddo
   wanted = step_c(r) * layout%dims(r) * width
   filled = 0_I8P
   do i = 1_I8P, list%n ! are all the elements in some chunk?
      if (list%address(i) == UNDEFINED_ADDRESS) cycle
      held(1) = 1_I8P
      do k = 1_I4P, r
         if (list%first(k,i) < 0_I8P .or. list%first(k,i) >= dims(k) .or. mod(list%first(k,i), layout%dims(k)) /= 0_I8P) then
            call error%set(HDF5_ERROR_FORMAT, 'damaged file: a chunk out of its dataset', layout%address)
            return
         endif
         held(1) = held(1) * min(layout%dims(k), dims(k) - list%first(k,i))
      enddo
      filled = filled + held(1)
   enddo
   if (filled < n) then
      do i = 1_I8P, n
         x(i) = fill
      enddo
   endif
   do i = 1_I8P, list%n
      if (list%address(i) == UNDEFINED_ADDRESS) cycle
      call read_chunk(context, layout, list, i, wanted, bytes, error)
      if (error%failed()) return
      to = 0_I8P
      do k = 1_I4P, r
         held(k) = min(layout%dims(k), dims(k) - list%first(k,i))
         to = to + list%first(k,i) * step_x(k)
      enddo
      from = 0_I8P
      row = 0_I8P
      rows: do
         do j = 1_I8P, held(1)
            one = transfer(bytes((from+j-1)*width+1:(from+j)*width), one)
            x(to+j) = one(1)
         enddo
         k = 2_I4P
         do ! the next row: the dimensions turn like the wheels of a counter
            if (k > r) exit rows
            row(k) = row(k) + 1_I8P
            to = to + step_x(k)
            from = from + step_c(k)
            if (row(k) < held(k)) exit
            to = to - held(k) * step_x(k)
            from = from - held(k) * step_c(k)
            row(k) = 0_I8P
            k = k + 1_I4P
         enddo
      enddo rows
   enddo
   endsubroutine CHUNK_VALUES
#undef VARTYPE
#undef CHUNK_VALUES

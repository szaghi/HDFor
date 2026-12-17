   ! HDFor, a box of a dataset in chunks into an array, for one kind (VARTYPE)
   subroutine CHUNK_BOX(context, layout, dims, box, x, fill, error)
   !< Read a box of a dataset in chunks into an array of its kind, the bytes in the order of the file. Only the chunks that the box
   !< reaches are read.
   type(hdf5_context), intent(inout) :: context  !< The file.
   type(chunk_layout), intent(in)    :: layout   !< How the dataset is divided.
   integer(I8P),       intent(in)    :: dims(:)  !< Its dimensions, the fastest first.
   type(data_box),     intent(in)    :: box      !< The box.
   VARTYPE,            intent(inout) :: x(box%n) !< The array.
   VARTYPE,            intent(in)    :: fill     !< The elements never written.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   type(chunk_list)                  :: list     !< The chunks.
   integer(I1P), allocatable         :: bytes(:) !< Data of a chunk.
   VARTYPE                           :: one(1)   !< An element.
   integer(I8P)                      :: width    !< Bytes of an element.
   integer(I8P)                      :: wanted   !< Bytes of a chunk.
   integer(I8P)                      :: low(CHUNK_RANK_MAX)    !< First element of the box in the chunk, each way.
   integer(I8P)                      :: high(CHUNK_RANK_MAX)   !< Last one.
   integer(I8P)                      :: j(CHUNK_RANK_MAX)      !< Element of the box, each way.
   integer(I8P)                      :: step_x(CHUNK_RANK_MAX) !< Elements of the array between two of a dimension.
   integer(I8P)                      :: step_c(CHUNK_RANK_MAX) !< The same in the chunk.
   integer(I8P)                      :: to       !< Elements of the array before one.
   integer(I8P)                      :: from     !< Elements of the chunk before it.
   integer(I8P)                      :: first    !< Elements before a chunk, one way.
   integer(I8P)                      :: last     !< Its last element in the dataset, that way.
   integer(I8P)                      :: at       !< Elements of the chunk before one.
   integer(I8P)                      :: i, e     !< Counters.
   integer(I4P)                      :: r        !< Rank.
   integer(I4P)                      :: k        !< Counter.

   r = layout%rank
   do i = 1_I8P, box%n
      x(i) = fill
   enddo
   if (box%n == 0_I8P) return
   width = storage_size(x, kind=I8P) / 8_I8P
   call list_chunks(context, layout, dims, width, list, error)
   if (error%failed()) return
   step_x(1) = 1_I8P
   step_c(1) = 1_I8P
   do k = 2_I4P, r
      step_x(k) = step_x(k-1) * box%count(k-1)
      step_c(k) = step_c(k-1) * layout%dims(k-1)
   enddo
   wanted = step_c(r) * layout%dims(r) * width
   chunks: do i = 1_I8P, list%n
      if (list%address(i) == UNDEFINED_ADDRESS) cycle
      do k = 1_I4P, r ! the elements of the box in the chunk, each way: none, and the chunk is not read
         first = list%first(k,i)
         if (first < 0_I8P .or. first >= dims(k) .or. mod(first, layout%dims(k)) /= 0_I8P) then
            call error%set(HDF5_ERROR_FORMAT, 'damaged file: a chunk out of its dataset', layout%address)
            return
         endif
         last = min(first + layout%dims(k), dims(k)) - 1_I8P
         if (last < box%start(k)) cycle chunks
         low(k) = 0_I8P
         if (first > box%start(k)) low(k) = (first - box%start(k) + box%stride(k) - 1_I8P) / box%stride(k)
         high(k) = min(box%count(k) - 1_I8P, (last - box%start(k)) / box%stride(k))
         if (low(k) > high(k)) cycle chunks
      enddo
      call read_chunk(context, layout, list, i, wanted, bytes, error)
      if (error%failed()) return
      j(1:r) = low(1:r)
      rows: do
         to = 0_I8P
         from = 0_I8P
         do k = 2_I4P, r
            to = to + j(k) * step_x(k)
            from = from + (box%start(k) + j(k) * box%stride(k) - list%first(k,i)) * step_c(k)
         enddo
         do e = low(1), high(1)
            at = from + box%start(1) + e * box%stride(1) - list%first(1,i)
            one = transfer(bytes(at*width+1:(at+1)*width), one)
            x(to+e+1) = one(1)
         enddo
         k = 2_I4P
         do ! the next row: the dimensions turn like the wheels of a counter
            if (k > r) exit rows
            j(k) = j(k) + 1_I8P
            if (j(k) <= high(k)) exit
            j(k) = low(k)
            k = k + 1_I4P
         enddo
      enddo rows
   enddo chunks
   endsubroutine CHUNK_BOX
#undef VARTYPE
#undef CHUNK_BOX

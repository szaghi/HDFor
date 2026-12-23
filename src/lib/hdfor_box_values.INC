   ! HDFor, a box of the data of a source into an array, for one kind (VARTYPE)
   subroutine BOX_VALUES(context, source, box, x, error)
   !< Read a box of the data of a source into an array of the same kind, as many elements as the box, in the order of Fortran.
   type(hdf5_context), intent(inout) :: context  !< The file.
   type(data_source),  intent(in)    :: source   !< The data.
   type(data_box),     intent(in)    :: box      !< The box.
   VARTYPE,            intent(inout) :: x(box%n) !< The array.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   VARTYPE                           :: one(1)   !< An element: an array, for LFortran (lfortran/lfortran#16259).
   VARTYPE, allocatable              :: span(:)  !< A row of the dataset with the elements between those of the box.
   integer(I8P)                      :: width    !< Bytes of an element.
   integer(I8P)                      :: j(BOX_RANK_MAX)    !< Element of the box, each way.
   integer(I8P)                      :: step(BOX_RANK_MAX) !< Elements of the dataset between two of a dimension.
   integer(I8P)                      :: to       !< Elements of the array before a row.
   integer(I8P)                      :: from     !< Elements of the dataset before it.
   integer(I8P)                      :: m        !< Elements of a row of the box.
   integer(I8P)                      :: at       !< Elements of the dataset before one.
   integer(I8P)                      :: e        !< Counter.
   integer(I4P)                      :: r        !< Rank.
   integer(I4P)                      :: k        !< Counter.

   if (box%n == 0_I8P .or. error%failed()) return
   width = source%element%n
   r = box%rank
   one = 0
   if (allocated(source%fill)) one = transfer(source%fill, one)
   if (source%layout == CHUNKED) then
      call CHUNK_BOX(context, source%chunks, source%shape%dims(1:r), box, x, one(1), error)
      if (error%failed()) return
   elseif (source%layout /= IN_MEMORY .and. source%address == UNDEFINED_ADDRESS) then
      do e = 1_I8P, box%n
         x(e) = one(1)
      enddo
   else
      if (source%layout == IN_MEMORY) then
         if (size(source%bytes, kind=I8P) / width < source%shape%n) then
            call error%set(HDF5_ERROR_FORMAT, 'damaged file: fewer data than the shape tells')
            return
         endif
      endif
      step(1) = 1_I8P
      do k = 2_I4P, r
         step(k) = step(k-1) * source%shape%dims(k-1)
      enddo
      m = box%count(1)
      if (source%layout /= IN_MEMORY .and. box%stride(1) > 1_I8P) allocate(span((m - 1_I8P) * box%stride(1) + 1_I8P))
      j = 0_I8P
      to = 0_I8P
      rows: do
         from = box%start(1)
         do k = 2_I4P, r
            from = from + (box%start(k) + j(k) * box%stride(k)) * step(k)
         enddo
         if (source%layout == IN_MEMORY) then
            do e = 1_I8P, m
               at = from + (e - 1_I8P) * box%stride(1)
               one = transfer(source%bytes(at*width+1:(at+1)*width), one)
               x(to+e) = one(1)
            enddo
         elseif (box%stride(1) == 1_I8P) then
            call context%store%STORE_READ(context%base + source%address + from * width, x(to+1:to+m), m, error)
            if (error%failed()) return
         else
            call context%store%STORE_READ(context%base + source%address + from * width, span, size(span, kind=I8P), error)
            if (error%failed()) return
            do e = 1_I8P, m
               x(to+e) = span(1_I8P + (e - 1_I8P) * box%stride(1))
            enddo
         endif
         to = to + m
         k = 2_I4P
         do ! the next row: the dimensions turn like the wheels of a counter
            if (k > r) exit rows
            j(k) = j(k) + 1_I8P
            if (j(k) < box%count(k)) exit
            j(k) = 0_I8P
            k = k + 1_I4P
         enddo
      enddo rows
   endif
   if (source%element%is_big .eqv. is_host_little()) call swap_bytes(x, box%n)
#ifdef NARROWED
   if (source%element%used > 0_I8P) call narrow(x, box%n, source%element)
#endif
   endsubroutine BOX_VALUES
#undef VARTYPE
#undef NARROWED
#undef BOX_VALUES
#undef STORE_READ
#undef CHUNK_BOX

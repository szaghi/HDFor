   ! HDFor, a box of a declared dataset written, for one kind (VARTYPE, KIND_NAME)
   subroutine WRITER_BOX(self, i, path, box, x, error)
   !< Write a box of a declared dataset, little-endian. In one piece, its elements go to their place in the file. In chunks, they go
   !< to the chunks they belong to, kept as they are; a chunk is compressed when its last element is written, and is then final.
   class(hdf5_writer), intent(inout) :: self      !< The file.
   integer(I4P),       intent(in)    :: i         !< The dataset.
   character(*),       intent(in)    :: path      !< Its path.
   type(data_box),     intent(in)    :: box       !< The box.
   VARTYPE,            intent(in)    :: x(box%n)  !< The elements of the box, in the order of Fortran.
   type(hdf5_error),   intent(inout) :: error     !< The error.
   VARTYPE                           :: y(1)      !< An element, little-endian.
   VARTYPE, allocatable              :: row(:)    !< A row of the box, little-endian.
   integer(I1P), allocatable         :: raw(:)    !< A chunk complete, to compress.
   integer(I1P), allocatable         :: packed(:) !< Room for it compressed.
   integer(I8P)                      :: width     !< Bytes of an element.
   integer(I8P)                      :: j(BOX_RANK_MAX)    !< Element of the box, each way.
   integer(I8P)                      :: step(BOX_RANK_MAX) !< Elements of the dataset between two of a dimension.
   integer(I8P)                      :: to        !< Elements of the box before a row.
   integer(I8P)                      :: from      !< Elements of the dataset before it.
   integer(I8P)                      :: at        !< Elements of the dataset before an element.
   integer(I8P)                      :: m         !< Elements of a row of the box.
   integer(I8P)                      :: q         !< Rows of the chunks before an element.
   integer(I8P)                      :: s         !< Its place in the dimension divided.
   integer(I8P)                      :: part      !< Part of that dimension where it is.
   integer(I8P)                      :: c         !< Its chunk.
   integer(I8P)                      :: p         !< Elements of the chunk before it.
   integer(I8P)                      :: first     !< Elements of the dataset before a chunk.
   integer(I8P)                      :: row_      !< Elements of the dimensions before the one divided in chunks.
   integer(I8P)                      :: along     !< Elements of the dimension divided.
   integer(I8P)                      :: long      !< Elements of a chunk along it.
   integer(I8P)                      :: parts     !< Chunks along it.
   integer(I8P)                      :: elements  !< Elements of a chunk.
   integer(I8P)                      :: done      !< Elements written so far.
   integer(I8P)                      :: e         !< Counter.
   integer(I4P)                      :: r         !< Rank.
   integer(I4P)                      :: k         !< Counter.

   width = storage_size(x, kind=I8P) / 8_I8P
   call self%check_box(i, path, KIND_NAME, width, error)
   if (error%failed()) return ! refused before any byte: the file stays sound, the caller has the error
   self%nodes(i)%is_boxed = .true.
   if (box%n == 0_I8P) return
   r = box%rank
   step(1) = 1_I8P
   do k = 2_I4P, r
      step(k) = step(k-1) * self%nodes(i)%shape%dims(k-1)
   enddo
   m = box%count(1)
   if (self%nodes(i)%level == 0_I4P) then
      allocate(row(m))
      call self%store%select_writer(self%store%rank())
   else
      if (.not.allocated(self%nodes(i)%held)) allocate(self%nodes(i)%held(self%nodes(i)%plan%n))
      row_ = self%nodes(i)%plan%row
      along = self%nodes(i)%shape%dims(self%nodes(i)%plan%split)
      long = self%nodes(i)%plan%dims(self%nodes(i)%plan%split)
      parts = self%nodes(i)%plan%parts
      elements = self%nodes(i)%plan%elements
   endif
   j = 0_I8P
   to = 0_I8P
   done = 0_I8P
   rows: do
      from = box%start(1)
      do k = 2_I4P, r
         from = from + (box%start(k) + j(k) * box%stride(k)) * step(k)
      enddo
      if (self%nodes(i)%level == 0_I4P) then ! in one piece: a row at once, or an element at once with a stride
         row = x(to+1:to+m)
         if (.not.is_host_little()) call swap_bytes(row, m)
         if (box%stride(1) == 1_I8P) then
            call self%store%STORE_WRITE(self%nodes(i)%data + from * width, row, m, error)
         else
            do e = 1_I8P, m
               call self%store%STORE_WRITE(self%nodes(i)%data + (from + (e - 1_I8P) * box%stride(1)) * width, row(e:e), &
                                           1_I8P, error)
               if (error%failed()) exit
            enddo
         endif
         if (error%failed()) exit rows
         done = done + m
      else ! in chunks: each element to its chunk
         do e = 1_I8P, m
            at = from + (e - 1_I8P) * box%stride(1)
            q = at / row_
            s = mod(q, along)
            part = s / long
            c = (q / along) * parts + part + 1_I8P
            p = (s - part * long) * row_ + mod(at, row_)
            if (allocated(self%nodes(i)%held(c)%b)) then
               call error%set(HDF5_ERROR_EXISTS, 'a box of '//trim(path)//' reaches a chunk that is complete and '// &
                              'compressed already')
               exit rows
            endif
            if (.not.allocated(self%nodes(i)%held(c)%raw)) then
               allocate(self%nodes(i)%held(c)%raw(elements * width), self%nodes(i)%held(c)%got(elements))
               self%nodes(i)%held(c)%raw = 0_I1P
               self%nodes(i)%held(c)%got = 0_I1P
               self%nodes(i)%held(c)%filled = 0_I8P
               call chunk_place(self%nodes(i)%plan, self%nodes(i)%shape%dims(1:r), c, first, self%nodes(i)%held(c)%need)
            endif
            y(1) = x(to+e)
            if (.not.is_host_little()) call swap_bytes(y, 1_I8P)
            self%nodes(i)%held(c)%raw(p*width+1:(p+1)*width) = transfer(y, self%nodes(i)%held(c)%raw(1:0), int(width, I4P))
            done = done + 1_I8P
            if (self%nodes(i)%held(c)%got(p+1) == 0_I1P) then
               self%nodes(i)%held(c)%got(p+1) = 1_I1P
               self%nodes(i)%held(c)%filled = self%nodes(i)%held(c)%filled + 1_I8P
            endif
            if (self%nodes(i)%held(c)%filled == self%nodes(i)%held(c)%need) then ! complete: compressed now, then final
               if (.not.allocated(packed)) allocate(packed(elements * width + 4_I8P))
               call move_alloc(from=self%nodes(i)%held(c)%raw, to=raw)
               deallocate(self%nodes(i)%held(c)%got)
               call self%hold_chunk(i, c, raw, packed)
            endif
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
   if (self%nodes(i)%level == 0_I4P) call self%store%select_writer(0_I4P)
   if (error%failed() .and. (done > 0_I8P .or. error%code == HDF5_ERROR_IO)) self%is_broken = .true. ! written in part
   endsubroutine WRITER_BOX
#undef KIND_NAME
#undef VARTYPE
#undef WRITER_BOX
#undef STORE_WRITE

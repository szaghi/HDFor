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
   integer(I8P)                      :: row_      !< Elements of the dimensions before the one divided in chunks.
   integer(I8P)                      :: along     !< Elements of the dimension divided.
   integer(I8P)                      :: long      !< Elements of a chunk along it.
   integer(I8P)                      :: parts     !< Chunks along it.
   integer(I8P)                      :: elements  !< Elements of a chunk.
   integer(I8P)                      :: done      !< Elements written so far.
   integer(I8P)                      :: e         !< Counter.
   integer(I4P)                      :: ck        !< The part of its chunks in the file, 0 if it is in one piece.
   integer(I4P)                      :: r         !< Rank.
   integer(I4P)                      :: k         !< Counter.

   width = storage_size(x, kind=I8P) / 8_I8P
   call self%check_box(i, path, KIND_NAME, width, error)
   ck = 0_I4P
   if (i >= 1_I4P .and. i <= self%nodes_number) ck = self%nodes(i)%chunked
   if (self%is_shared(i)) then ! every rank together, each its box
      if (error%failed()) then
         call self%shared_idle(error)
      else
         call write_shared
      endif
      return
   endif
   if (error%failed()) return ! refused before any byte: the file stays sound, the caller has the error
   self%nodes(i)%is_boxed = .true.
   if (box%n == 0_I8P) return
   r = box%rank
   step(1) = 1_I8P
   do k = 2_I4P, r
      step(k) = step(k-1) * self%nodes(i)%shape%dims(k-1)
   enddo
   m = box%count(1)
   if (.not.holds(self, i)) then ! in one piece
      allocate(row(m))
      call self%store%select_writer(self%store%rank())
   else
      row_ = self%chunks(ck)%plan%row
      along = self%nodes(i)%shape%dims(self%chunks(ck)%plan%split)
      long = self%chunks(ck)%plan%dims(self%chunks(ck)%plan%split)
      parts = self%chunks(ck)%plan%parts
      elements = self%chunks(ck)%plan%elements
   endif
   j = 0_I8P
   to = 0_I8P
   done = 0_I8P
   rows: do
      from = box%start(1)
      do k = 2_I4P, r
         from = from + (box%start(k) + j(k) * box%stride(k)) * step(k)
      enddo
      if (.not.holds(self, i)) then ! in one piece: a row at once, or an element at once with a stride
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
            if (self%chunks(ck)%held(c)%is_final) then
               call error%set(HDF5_ERROR_EXISTS, 'a box of '//trim(path)//' reaches a chunk that is complete and '// &
                              'compressed already')
               exit rows
            endif
            if (.not.allocated(self%chunks(ck)%held(c)%raw)) then
               allocate(self%chunks(ck)%held(c)%raw(elements * width), self%chunks(ck)%held(c)%got(elements))
               self%chunks(ck)%held(c)%raw = 0_I1P
               self%chunks(ck)%held(c)%got = 0_I1P
               self%chunks(ck)%held(c)%filled = 0_I8P
               call self%chunk_need(i, c, self%chunks(ck)%held(c)%need)
            endif
            y(1) = x(to+e)
            if (.not.is_host_little()) call swap_bytes(y, 1_I8P)
            self%chunks(ck)%held(c)%raw(p*width+1:(p+1)*width) = transfer(y, self%chunks(ck)%held(c)%raw(1:0), int(width, I4P))
            done = done + 1_I8P
            self%chunks(ck)%held(c)%is_dirty = .true.
            if (self%chunks(ck)%held(c)%got(p+1) == 0_I1P) then
               self%chunks(ck)%held(c)%got(p+1) = 1_I1P
               self%chunks(ck)%held(c)%filled = self%chunks(ck)%held(c)%filled + 1_I8P
            endif
            if (self%chunks(ck)%held(c)%filled == self%chunks(ck)%held(c)%need) then ! complete: compressed now, then final
               if (.not.allocated(packed)) allocate(packed(elements * width + 4_I8P))
               call move_alloc(from=self%chunks(ck)%held(c)%raw, to=raw)
               deallocate(self%chunks(ck)%held(c)%got)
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
   if (.not.holds(self, i)) call self%store%select_writer(0_I4P)
   if (error%failed() .and. (done > 0_I8P .or. error%code == HDF5_ERROR_IO)) self%is_broken = .true. ! written in part
   contains
      subroutine write_shared()
      !< Write the box of this rank of a shared dataset, together with the other ranks: its elements as runs of the file, each
      !< where it goes, in one piece or in the chunks placed when the dataset was declared or grew.
      integer(I8P), allocatable :: position(:) !< Where each run goes.
      integer(I8P), allocatable :: length(:)   !< Bytes of each.
      integer(I1P), allocatable :: bytes(:)    !< The runs, one after the other.
      integer(I8P)              :: runs        !< Runs.
      integer(I8P)              :: place       !< Byte of the file of an element.
      VARTYPE                   :: z(1)        !< An element, little-endian.
      logical                   :: in_chunks   !< The dataset is in chunks.

      self%nodes(i)%is_boxed = .true.
      in_chunks = .false.
      if (self%nodes(i)%chunked > 0_I4P) in_chunks = allocated(self%chunks(ck)%plan%address)
      allocate(position(max(1_I8P, box%n)), length(max(1_I8P, box%n)), bytes(box%n * width))
      runs = 0_I8P
      r = box%rank
      step(1) = 1_I8P
      do k = 2_I4P, r
         step(k) = step(k-1) * self%nodes(i)%shape%dims(k-1)
      enddo
      j = 0_I8P
      to = 0_I8P
      if (box%n > 0_I8P) then
         m = box%count(1)
         elements_: do
            from = box%start(1)
            do k = 2_I4P, r
               from = from + (box%start(k) + j(k) * box%stride(k)) * step(k)
            enddo
            do e = 1_I8P, m
               at = from + (e - 1_I8P) * box%stride(1)
               if (in_chunks) then ! to its chunk
                  q = at / self%chunks(ck)%plan%row
                  s = mod(q, self%nodes(i)%shape%dims(self%chunks(ck)%plan%split))
                  part = s / self%chunks(ck)%plan%dims(self%chunks(ck)%plan%split)
                  c = (q / self%nodes(i)%shape%dims(self%chunks(ck)%plan%split)) * self%chunks(ck)%plan%parts + part + 1_I8P
                  p = (s - part * self%chunks(ck)%plan%dims(self%chunks(ck)%plan%split)) * self%chunks(ck)%plan%row + &
                      mod(at, self%chunks(ck)%plan%row)
                  place = self%chunks(ck)%plan%address(c) + p * width
               else
                  place = self%nodes(i)%data + at * width
               endif
               z(1) = x(to+e)
               if (.not.is_host_little()) call swap_bytes(z, 1_I8P)
               bytes((to+e-1)*width+1:(to+e)*width) = transfer(z, bytes(1:0), int(width, I4P))
               if (runs > 0_I8P) then
                  if (position(runs) + length(runs) == place) then ! next to the run before: one run
                     length(runs) = length(runs) + width
                     cycle
                  endif
               endif
               runs = runs + 1_I8P
               position(runs) = place
               length(runs) = width
            enddo
            to = to + m
            k = 2_I4P
            do
               if (k > r) exit elements_
               j(k) = j(k) + 1_I8P
               if (j(k) < box%count(k)) exit
               j(k) = 0_I8P
               k = k + 1_I4P
            enddo
         enddo elements_
      endif
      call sort_runs(position, length, bytes, runs)
      call self%store%write_runs(position(1:runs), length(1:runs), bytes, error)
      if (error%failed()) self%is_broken = .true. ! failed while writing
      endsubroutine write_shared

      subroutine sort_runs(position, length, bytes, runs)
      !< Put the runs in the order of the file, their bytes with them, if they are not: MPI-IO wants them so.
      integer(I8P),              intent(inout) :: position(:) !< Where each run goes.
      integer(I8P),              intent(inout) :: length(:)   !< Bytes of each.
      integer(I1P), allocatable, intent(inout) :: bytes(:)    !< The runs, one after the other.
      integer(I8P),              intent(in)    :: runs        !< Runs.
      integer(I8P), allocatable :: by(:)     !< The runs, sorted.
      integer(I8P), allocatable :: first(:)  !< Bytes before each run in `bytes`.
      integer(I1P), allocatable :: sorted(:) !< The bytes, sorted.
      integer(I8P)              :: a, b, one !< Counters, a run.

      if (runs < 2_I8P) return
      if (all(position(2:runs) > position(1:runs-1))) return
      allocate(by(runs), first(runs))
      first(1) = 0_I8P
      do a = 2_I8P, runs
         first(a) = first(a-1) + length(a-1)
      enddo
      do a = 1_I8P, runs ! insertion: the runs come almost in order
         one = a
         b = a - 1_I8P
         do while (b >= 1_I8P)
            if (position(by(b)) <= position(one)) exit
            by(b+1) = by(b)
            b = b - 1_I8P
         enddo
         by(b+1) = one
      enddo
      allocate(sorted(size(bytes)))
      b = 0_I8P
      do a = 1_I8P, runs
         sorted(b+1:b+length(by(a))) = bytes(first(by(a))+1:first(by(a))+length(by(a)))
         b = b + length(by(a))
      enddo
      position(1:runs) = position(by(1:runs))
      length(1:runs) = length(by(1:runs))
      call move_alloc(from=sorted, to=bytes)
      endsubroutine sort_runs
   endsubroutine WRITER_BOX
#undef KIND_NAME
#undef VARTYPE
#undef WRITER_BOX
#undef STORE_WRITE

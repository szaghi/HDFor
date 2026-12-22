
   ! HDFor, the writes of a file, for one kind (VARTYPE, KIND_NAME)
   subroutine WRITER_WRITE(self, path, shape_, x, n, error, attribute, compression, unsigned, nonblocking, origin)
   !< Write a dataset, or an attribute, little-endian. With `nonblocking`, the write of the data of a declared dataset of one rank
   !< in one piece is started, completed by `wait`, `flush` or `close` (D17, D18): read in place from `origin`, the caller's
   !< array, if it is given on a little-endian host; else from a copy. Any other write is done here.
   class(hdf5_writer), intent(inout)        :: self      !< The file.
   character(*),       intent(in)           :: path      !< Path of the object.
   type(data_shape),   intent(in)           :: shape_    !< Shape of the array.
   integer(I8P),       intent(in)           :: n         !< Its elements.
   VARTYPE,            intent(in), target   :: x(n)      !< The array.
   type(hdf5_error),   intent(inout)        :: error     !< The error.
   character(*),       intent(in), optional :: attribute !< Name of the attribute.
   integer(I4P),       intent(in), optional :: compression !< Level of compression, 0 (none) to 9.
   logical,            intent(in), optional :: unsigned  !< An integer written unsigned, its bits as they are.
   logical,            intent(in), optional :: nonblocking !< Start the write, and return.
   type(c_ptr),        intent(in), optional :: origin    !< Where the caller's array is: written in place, not copied.
   type(chunk_plan)                         :: plan      !< How the dataset is divided.
   type(data_box)                           :: whole     !< The whole of a dataset that grows, as a box.
   integer(I1P), allocatable                :: packed(:) !< A chunk as it goes to the file.
   integer(I8P)                             :: first     !< Elements before a chunk.
   integer(I8P)                             :: held      !< Its elements.
   integer(I8P)                             :: c         !< Counter.
   integer(I4P)                             :: node      !< The dataset.
   type(element_type)                       :: element   !< What an element is.
   integer(I1P), allocatable                :: bytes(:)  !< The bytes of an attribute, or of a chunk.
   VARTYPE, allocatable, target             :: y(:)      !< The elements, little-endian.
   integer(I1P), pointer                    :: view(:)   !< The bytes of the elements, where they are.
   integer(I8P)                             :: address   !< Address of the data.
   integer(I8P)                             :: i         !< Counter.

   call check_compression(compression, present(attribute), error)
   if (error%failed()) return
   element%name = KIND_NAME
   element%n = storage_size(x, kind=I8P) / 8_I8P
   if (present(unsigned)) element%is_unsigned = unsigned
   if (element%is_unsigned .and. KIND_NAME(1:1) /= 'I') then
      call error%set(HDF5_ERROR_ARGUMENT, 'unsigned applies to integers, not to '//KIND_NAME//': '//trim(path))
      return
   endif
   if (present(attribute)) then
      if (n > MESSAGE_MAX) then ! refused before its bytes are copied
         call error%set(HDF5_ERROR_ARGUMENT, 'the attribute '//trim(attribute)//' takes more than '// &
                        text_of(MESSAGE_MAX)//' bytes')
         return
      endif
      allocate(y(n), bytes(n*element%n))
      y = x
      if (.not.is_host_little()) call swap_bytes(y, n)
      do i = 1_I8P, n
         bytes((i-1)*element%n+1:i*element%n) = transfer(y(i:i), bytes(1:0), int(element%n, I4P))
      enddo
      call self%add_attribute(path, attribute, element, shape_, bytes, error)
      return
   endif
   node = self%find(path)
   if (node > 0_I4P) then
      if (self%nodes(node)%is_declared) then ! its place is known: the data go there, or wait compressed
         if (self%nodes(node)%grows) then ! a dataset that grows takes its whole as a box: it may grow, and take more
            if (shape_%rank /= self%nodes(node)%shape%rank .or. &
                any(shape_%dims(1:shape_%rank) /= self%nodes(node)%shape%dims(1:shape_%rank))) then
               call error%set(HDF5_ERROR_SHAPE, trim(path)//' is written with another shape than it has')
               return
            endif
            whole%rank = shape_%rank
            whole%count(1:shape_%rank) = shape_%dims(1:shape_%rank)
            whole%n = n
            call WRITER_BOX(self, node, path, whole, x, error)
            return
         endif
         call self%check_declared(node, path, element, shape_, error, compression)
         if (error%failed()) return ! refused before any byte: the file stays sound, the caller has the error
         if (holds(self, node)) then
            plan = self%chunks(self%nodes(node)%chunked)%plan
            allocate(y(plan%elements), bytes(plan%elements*element%n), packed(plan%elements*element%n+4))
            do c = 1_I8P, plan%n
               call chunk_place(plan, shape_%dims, c, first, held)
               y(1:held) = x(first+1:first+held)
               y(held+1:) = 0
               if (.not.is_host_little()) call swap_bytes(y, plan%elements)
               do i = 1_I8P, plan%elements
                  bytes((i-1)*element%n+1:i*element%n) = transfer(y(i:i), bytes(1:0), int(element%n, I4P))
               enddo
               call self%hold_chunk(node, c, bytes, packed)
            enddo
         elseif (n > 0_I8P .and. is_nonblocking()) then ! the write started
            call self%store%select_writer(self%store%rank())
            if (is_in_place()) then ! the caller's array, read where it is until `wait`
               call self%store%start_write_from(self%nodes(node)%data, origin, n*element%n, error)
            else ! its bytes copied: the caller may change x at once
               allocate(bytes(n*element%n))
               if (is_host_little()) then ! one copy, the caller's array as it is
                  call c_f_pointer(c_loc(x), view, [n*element%n])
               else
                  allocate(y(n))
                  y = x
                  call swap_bytes(y, n)
                  call c_f_pointer(c_loc(y), view, [n*element%n])
               endif
               do i = 1_I8P, n*element%n ! element by element: transfer() of the whole may be a temporary on the stack (ifx)
                  bytes(i) = view(i)
               enddo
               call self%store%start_write(self%nodes(node)%data, bytes, error)
            endif
            call self%store%select_writer(0_I4P)
         elseif (n > 0_I8P) then
            call self%store%select_writer(self%store%rank())
            if (is_host_little()) then
               call self%store%STORE_WRITE(self%nodes(node)%data, x, n, error)
            else
               allocate(y(n))
               y = x
               call swap_bytes(y, n)
               call self%store%STORE_WRITE(self%nodes(node)%data, y, n, error)
            endif
            call self%store%select_writer(0_I4P)
         endif
         self%nodes(node)%is_written = .not.error%failed()
         if (error%failed()) self%is_broken = .true.
         return
      endif
   endif
   if (self%store%ranks() > 1_I4P) then
      call error%set(HDF5_ERROR_STATE, 'declare '//trim(path)//' on every rank before its data are written: '// &
                     'the file is written by several ranks')
      return
   endif
   if (is_chunked(shape_, compression)) then
      call self%start_chunks(path, element, shape_, compression, node, plan, error)
      if (error%failed()) return
      allocate(y(plan%elements), bytes(plan%elements*element%n), packed(plan%elements*element%n+4))
      do c = 1_I8P, plan%n
         call chunk_place(plan, shape_%dims, c, first, held)
         y(1:held) = x(first+1:first+held)
         y(held+1:) = 0
         if (.not.is_host_little()) call swap_bytes(y, plan%elements)
         do i = 1_I8P, plan%elements
            bytes((i-1)*element%n+1:i*element%n) = transfer(y(i:i), bytes(1:0), int(element%n, I4P))
         enddo
         call self%put_chunk(plan, c, bytes, element%n, compression, packed, error)
         if (error%failed()) exit
      enddo
      if (.not.error%failed()) call self%end_chunks(node, plan, error)
      if (error%failed()) self%is_broken = .true. ! failed while writing: the dataset is in the file, its data are not
      return
   endif
   call add_piece(self, path, element, shape_, address, error)
   if (error%failed() .or. n == 0_I8P) return
   if (is_host_little()) then
      call self%store%STORE_WRITE(address, x, n, error)
   else
      allocate(y(n))
      y = x
      call swap_bytes(y, n)
      call self%store%STORE_WRITE(address, y, n, error)
   endif
   if (error%failed()) self%is_broken = .true. ! failed while writing: the dataset is in the file, its data are not
   contains
      pure function is_nonblocking()
      !< Return true if the write is to be started only.
      logical :: is_nonblocking !< It is.

      is_nonblocking = .false.
      if (present(nonblocking)) is_nonblocking = nonblocking
      endfunction is_nonblocking

      function is_in_place()
      !< Return true if the caller's array is written where it is: given, and its bytes those of the file (little-endian).
      logical :: is_in_place !< It is.

      is_in_place = .false.
      if (present(origin)) is_in_place = c_associated(origin) .and. is_host_little()
      endfunction is_in_place
   endsubroutine WRITER_WRITE
#undef KIND_NAME
#undef VARTYPE
#undef WRITER_WRITE
#undef WRITER_BOX
#undef STORE_WRITE

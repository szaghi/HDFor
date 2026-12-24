   ! HDFor, the attribute REFERENCE_LIST of a dimension scale: the datasets it is attached to, each with the dimension (as the
   ! library counts them, the slowest first, from 0), as HDF5's H5DSattach_scale writes it: a compound of 16 bytes, a reference to
   ! the dataset (8 bytes) and the dimension (an unsigned integer of 4 bytes, at 8). Its references are in the header of the scale,
   ! whose checksum covers them: the attribute is written again before the headers are laid out, with no addresses, and the
   ! addresses are put in the laid-out headers, their checksums made again, before they are written. In a file of one rank.
   subroutine add_scale_entry(self, scale, dataset, dim, address)
   !< Keep that a dataset is attached to a scale, by one of its dimensions: written in the REFERENCE_LIST of the scale at the next
   !< commit. A dataset there before that no path names is kept by its address (`dataset` blank).
   class(hdf5_writer), intent(inout)        :: self    !< The file.
   character(*),       intent(in)           :: scale   !< Path of the scale.
   character(*),       intent(in)           :: dataset !< Path of the dataset.
   integer(I8P),       intent(in)           :: dim     !< Its dimension, the slowest 0.
   integer(I8P),       intent(in), optional :: address !< Address of the dataset, if no path names it.
   type(scale_entry), allocatable           :: grown(:) !< More entries.
   integer(I4P)                             :: k        !< Counter.

   do k = 1_I4P, self%entries_number ! the same pair twice is kept once
      associate(e => self%entries(k))
         if (e%scale == trim(scale) .and. e%dataset == trim(dataset) .and. e%dim == dim) then
            if (len_trim(dataset) > 0) return
            if (present(address)) then
               if (e%address == address) return
            endif
         endif
      endassociate
   enddo
   if (.not.allocated(self%entries)) allocate(self%entries(8))
   if (self%entries_number == size(self%entries)) then
      allocate(grown(2 * size(self%entries)))
      grown(1:self%entries_number) = self%entries(1:self%entries_number)
      call move_alloc(from=grown, to=self%entries)
   endif
   self%entries_number = self%entries_number + 1_I4P
   associate(e => self%entries(self%entries_number))
      e%scale = trim(scale)
      e%dataset = trim(dataset)
      e%dim = dim
      e%address = UNDEFINED_ADDRESS
      if (present(address)) e%address = address
      e%is_new = .true.
   endassociate
   endsubroutine add_scale_entry

   pure function scale_entries(self, scale) result(n)
   !< Return the datasets attached to a scale so far.
   class(hdf5_writer), intent(in) :: self  !< The file.
   character(*),       intent(in) :: scale !< Path of the scale.
   integer(I8P)                   :: n     !< The entries.
   integer(I4P)                   :: k     !< Counter.

   n = 0_I8P
   do k = 1_I4P, self%entries_number
      if (self%entries(k)%scale == trim(scale)) n = n + 1_I8P
   enddo
   endfunction scale_entries

   subroutine build_reference_lists(self, error)
   !< Before the headers are laid out: write again the REFERENCE_LIST of each scale with entries new since the last commit, its
   !< references blank; mark changed a scale there before whose datasets move, so that its header is laid out with theirs.
   class(hdf5_writer), intent(inout) :: self     !< The file.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   type(element_type)                :: element  !< The compound of an entry.
   type(byte_writer)                 :: m        !< Its datatype message.
   integer(I1P), allocatable         :: bytes(:) !< The entries.
   integer(I8P)                      :: c, q     !< Entries of a scale, counter.
   integer(I4P)                      :: i, j, k, l !< Objects, counters.
   logical                           :: moves    !< A dataset of the scale gets a new header.
   character(:), allocatable         :: scale    !< Path of a scale (a copy: the entries are changed).

   call m%put(54_I8P, 1)                                  ! version 3, class 6: compound
   call m%put(2_I8P, 3)                                   ! of 2 members
   call m%put(16_I8P, 4)                                  ! in 16 bytes
   call m%put_text('dataset'//achar(0))
   call m%put(0_I8P, 1)                                   ! at 0
   call m%put(23_I8P, 1); call m%put(0_I8P, 3); call m%put(8_I8P, 4) ! a reference to an object, of 8 bytes
   call m%put_text('dimension'//achar(0))
   call m%put(8_I8P, 1)                                   ! at 8
   call m%put(16_I8P, 1); call m%put(0_I8P, 3); call m%put(4_I8P, 4) ! an unsigned integer, little-endian, of 4 bytes
   call m%put(0_I8P, 2); call m%put(32_I8P, 2)                        ! all of its 32 bits
   element%name = 'compound'
   element%n = 16_I8P
   element%is_known = .false.
   allocate(element%message(m%n))
   element%message = m%b(1:m%n)
   do k = 1_I4P, self%entries_number
      if (error%failed()) return
      if (.not.is_first(k)) cycle ! each scale once
      scale = self%entries(k)%scale
      block
         i = self%find(scale)
         if (i == 0_I4P) then
            call error%set(HDF5_ERROR_NOT_FOUND, 'no scale '//scale)
            return
         endif
         if (any(self%entries(1:self%entries_number)%is_new .and. same_scale(k))) then
            c = self%scale_entries(scale)
            allocate(bytes(16_I8P * c))
            bytes = 0_I1P
            q = 0_I8P
            do l = 1_I4P, self%entries_number
               if (self%entries(l)%scale /= scale) cycle
               if (len(self%entries(l)%dataset) == 0) call le_at(bytes, 16_I8P*q, 8_I8P, self%entries(l)%address)
               call le_at(bytes, 16_I8P*q + 8_I8P, 4_I8P, self%entries(l)%dim)
               self%entries(l)%is_new = .false.
               q = q + 1_I8P
            enddo
            if (index(self%nodes(i)%attribute_names, achar(0)//'REFERENCE_LIST'//achar(0)) > 0) &
               call self%delete_attribute(scale, 'REFERENCE_LIST', error)
            if (.not.error%failed()) call self%add_attribute(scale, 'REFERENCE_LIST', element, list_shape(c), bytes, error)
            deallocate(bytes)
         endif
         if (self%nodes(i)%is_kept .and. .not.self%nodes(i)%is_changed) then
            moves = .false.
            do l = 1_I4P, self%entries_number
               if (self%entries(l)%scale /= scale .or. len(self%entries(l)%dataset) == 0) cycle
               j = self%find(self%entries(l)%dataset)
               if (j == 0_I4P) cycle
               if (.not.self%nodes(j)%is_kept .or. self%nodes(j)%is_changed) moves = .true.
            enddo
            if (moves) call self%mark_changed(i)
         endif
      endblock
   enddo
   contains
      logical function is_first(e)
      !< Return true if an entry is the first of its scale.
      integer(I4P), intent(in) :: e !< The entry.
      integer(I4P)             :: p !< Counter.

      is_first = .true.
      do p = 1_I4P, e - 1_I4P
         if (self%entries(p)%scale == self%entries(e)%scale) then
            is_first = .false.
            return
         endif
      enddo
      endfunction is_first

      elemental logical function same_scale_of(entry, scale)
      !< Return true if an entry is of a scale.
      type(scale_entry), intent(in) :: entry !< The entry.
      character(*),      intent(in) :: scale !< Path of the scale.

      same_scale_of = entry%scale == scale
      endfunction same_scale_of

      function same_scale(e) result(mask)
      !< Return, for each entry, true if it is of the scale of an entry.
      integer(I4P), intent(in) :: e                            !< The entry.
      logical                  :: mask(self%entries_number)    !< The mask.

      mask = same_scale_of(self%entries(1:self%entries_number), self%entries(e)%scale)
      endfunction same_scale

      pure function list_shape(n) result(shape_)
      !< Return the shape of a list of n entries.
      integer(I8P), intent(in) :: n      !< The entries.
      type(data_shape)         :: shape_ !< The shape.

      shape_%rank = 1_I4P
      shape_%dims(1) = n
      shape_%n = n
      endfunction list_shape
   endsubroutine build_reference_lists

   subroutine patch_reference_lists(self, w, base)
   !< After the headers are laid out, before they are written: put the address of each dataset in the REFERENCE_LIST of its scale,
   !< in the block of the scale laid out now (its header, new; or the block its first block leads to, an object there before),
   !< and make the checksum of that block again (none in a header of version 1).
   class(hdf5_writer), intent(in)    :: self  !< The file.
   type(byte_writer),  intent(inout) :: w     !< The metadata laid out.
   integer(I8P),       intent(in)    :: base  !< Address of the metadata.
   integer(I8P)                      :: first !< Bytes of the metadata before the block of a scale.
   integer(I8P)                      :: from  !< Before its messages.
   integer(I8P)                      :: last  !< To the end of its messages.
   integer(I8P)                      :: data  !< Before the entries of REFERENCE_LIST.
   integer(I8P)                      :: wide  !< Bytes of the size of the messages of a first block.
   integer(I4P)                      :: framing !< Of the messages: 2, as in a header of version 2; 1, of version 1.
   logical                           :: summed  !< The block has a checksum.
   integer(I8P)                      :: q, address !< Counter, address of a dataset.
   integer(I4P)                      :: i, j, k, l !< Objects, counters.

   do k = 1_I4P, self%entries_number
      if (.not.is_first(k)) cycle
      i = self%find(self%entries(k)%scale)
      if (i == 0_I4P) cycle
      associate(node => self%nodes(i))
         if (node%anchored%n > 0_I8P) then ! there before: the block its first block leads to
            if (node%anchor_version == 2_I4P) then
               wide = ishft(1_I8P, int(iand(int(node%anchored%b(6), I8P), 3_I8P)))
               first = number_at(node%anchored%b, 6_I8P + wide + 4_I8P, 8_I8P) - base
               last = first + number_at(node%anchored%b, 6_I8P + wide + 12_I8P, 8_I8P) - 4_I8P
               from = first + 4_I8P ! OCHK
               framing = 2_I4P
               summed = .true.
            else
               first = number_at(node%anchored%b, 24_I8P, 8_I8P) - base
               last = first + number_at(node%anchored%b, 32_I8P, 8_I8P)
               from = first
               framing = 1_I4P
               summed = .false.
            endif
         elseif (node%address /= UNDEFINED_ADDRESS .and. node%address >= base .and. .not.node%is_kept) then ! new: its header
            first = node%address - base
            wide = ishft(1_I8P, int(iand(int(w%b(first+6), I8P), 3_I8P))) ! OHDR, version, flags, the size of its messages
            from = first + 6_I8P + wide
            last = from + number_at(w%b, first + 6_I8P, wide)
            framing = 2_I4P
            summed = .true.
         elseif (node%is_kept .and. node%is_changed .and. node%address >= base) then ! there before, moved (no first block to lead)
            first = node%address - base
            wide = ishft(1_I8P, int(iand(int(w%b(first+6), I8P), 3_I8P)))
            from = first + 6_I8P + wide
            last = from + number_at(w%b, first + 6_I8P, wide)
            framing = 2_I4P
            summed = .true.
         else
            cycle ! not laid out now: as it was
         endif
      endassociate
      if (first < 0_I8P .or. last > w%n) cycle
      data = place_of_list(from, last, framing)
      if (data < 0_I8P) cycle
      q = 0_I8P
      do l = 1_I4P, self%entries_number
         if (self%entries(l)%scale /= self%entries(k)%scale) cycle
         address = self%entries(l)%address
         if (len(self%entries(l)%dataset) > 0) then
            j = self%find(self%entries(l)%dataset)
            address = UNDEFINED_ADDRESS
            if (j > 0_I4P) address = self%nodes(j)%address
         endif
         call le_at(w%b, data + 16_I8P*q, 8_I8P, address)
         q = q + 1_I8P
      enddo
      if (summed) call le_at(w%b, last, 4_I8P, lookup3(w%b(first+1:last), last - first))
   enddo
   contains
      logical function is_first(e)
      !< Return true if an entry is the first of its scale.
      integer(I4P), intent(in) :: e !< The entry.
      integer(I4P)             :: p !< Counter.

      is_first = .true.
      do p = 1_I4P, e - 1_I4P
         if (self%entries(p)%scale == self%entries(e)%scale) then
            is_first = .false.
            return
         endif
      enddo
      endfunction is_first

      function place_of_list(start, end_, frame) result(at)
      !< Return the bytes of the metadata before the data of the attribute REFERENCE_LIST of a block (of version 3, as HDFor
      !< writes it); -1 if it is not there.
      integer(I8P), intent(in) :: start, end_ !< The messages of the block: bytes of the metadata before them, to their end.
      integer(I4P), intent(in) :: frame !< Their framing: 2, of a header of version 2; 1, of version 1.
      integer(I8P)             :: at    !< The place.
      integer(I8P)             :: p, kind, n, body, length !< A message: where, what, its bytes, its body, its name.
      character(*), parameter  :: NAME = 'REFERENCE_LIST' !< The attribute.

      at = -1_I8P
      p = start
      do while (p + merge(4_I8P, 8_I8P, frame == 2_I4P) <= end_)
         if (frame == 2_I4P) then
            kind = iand(int(w%b(p+1), I8P), 255_I8P)
            n = number_at(w%b, p + 1_I8P, 2_I8P)
            body = p + 4_I8P
         else
            kind = number_at(w%b, p, 2_I8P)
            n = number_at(w%b, p + 2_I8P, 2_I8P)
            body = p + 8_I8P
         endif
         if (kind == int(MESSAGE_ATTRIBUTE, I8P) .and. body + 9_I8P <= end_) then
            if (w%b(body+1) == 3_I1P) then ! version 3: name, datatype, dataspace, data
               length = number_at(w%b, body + 2_I8P, 2_I8P)
               if (length == len(NAME, kind=I8P) + 1_I8P .and. body + 9_I8P + length <= end_) then
                  if (all(w%b(body+10:body+9+len(NAME)) == text_bytes(NAME))) then
                     at = body + 9_I8P + length + number_at(w%b, body + 4_I8P, 2_I8P) + number_at(w%b, body + 6_I8P, 2_I8P)
                     return
                  endif
               endif
            endif
         endif
         p = body + n
      enddo
      endfunction place_of_list

      pure function text_bytes(t) result(b)
      !< Return the bytes of a text.
      character(*), intent(in) :: t         !< The text.
      integer(I1P)             :: b(len(t)) !< Its bytes.
      integer                  :: p         !< Counter.

      do p = 1, len(t)
         b(p) = int(ichar(t(p:p)), I1P)
      enddo
      endfunction text_bytes
   endsubroutine patch_reference_lists

   pure function number_at(b, at, n) result(v)
   !< Return the number of `n` bytes after the first `at` of a block, little-endian. Given the block and the place, not a section
   !< of it: nvfortran 26.9 (-O2 and above) gives a procedure it inlines a section of an allocatable component one element
   !< further on (szaghi/HDFor#3, B22).
   integer(I1P), intent(in) :: b(:) !< The block.
   integer(I8P), intent(in) :: at   !< Bytes before the number.
   integer(I8P), intent(in) :: n    !< Its bytes.
   integer(I8P)             :: v    !< The number.
   integer(I8P)             :: q    !< Counter.

   v = 0_I8P
   do q = at + n, at + 1_I8P, -1_I8P
      v = ior(ishft(v, 8), iand(int(b(q), I8P), 255_I8P))
   enddo
   endfunction number_at

   pure subroutine le_at(b, at, n, value)
   !< Put a number in the `n` bytes after the first `at` of a block, little-endian (given the block and the place, as
   !< `number_at`).
   integer(I1P), intent(inout) :: b(:)  !< The block.
   integer(I8P), intent(in)    :: at    !< Bytes before the number.
   integer(I8P), intent(in)    :: n     !< Its bytes.
   integer(I8P), intent(in)    :: value !< The number.
   integer(I8P)                :: q     !< Counter.

   do q = 1_I8P, n
      b(at+q) = int(ibits(value, 8 * (q - 1), 8) - merge(256_I8P, 0_I8P, ibits(value, 8 * (q - 1), 8) > 127_I8P), I1P)
   enddo
   endsubroutine le_at

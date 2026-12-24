   ! HDFor, objects deleted and moved, attributes renamed (szaghi/HDFor#4, 6.1). An object deleted loses its link, and so do all
   ! that only it leads to: its group is written again without it; its space is not used again (`compact` writes a file without
   ! it). An object moved keeps its header, and its address: its old group and its new one are written again. In a file of one
   ! rank.
   subroutine remove_node(self, path, error)
   !< Delete the link to an object, and with it what it holds (a group).
   class(hdf5_writer), intent(inout) :: self  !< The file.
   character(*),       intent(in)    :: path  !< Path of the object.
   type(hdf5_error),   intent(inout) :: error !< The error.
   integer(I4P)                      :: i, p  !< The object, its group.

   i = self%find(path)
   if (i == 0_I4P) then
      call error%set(HDF5_ERROR_NOT_FOUND, 'no object '//trim(path))
      return
   elseif (i == 1_I4P) then
      call error%set(HDF5_ERROR_ARGUMENT, 'the root group is not deleted')
      return
   endif
   p = self%nodes(i)%parent
   call unlink(self, i)
   call mark_gone(self, i)
   call self%mark_changed(p)
   call rebuild_table(self)
   call forget_paths(self, path)
   endsubroutine remove_node

   subroutine move_node(self, path, to, error)
   !< Move a link to an object to another path (in the same group or another, made if needed); the object keeps its header.
   class(hdf5_writer), intent(inout) :: self  !< The file.
   character(*),       intent(in)    :: path  !< Path of the object.
   character(*),       intent(in)    :: to    !< Its new path.
   type(hdf5_error),   intent(inout) :: error !< The error.
   integer(I4P)                      :: i, p, q, j !< The object, its old group, its new group, counter.
   character(:), allocatable         :: above !< The path of the new group.
   character(:), allocatable         :: name  !< The new name.
   integer                           :: slash !< Where the name starts.

   i = self%find(path)
   if (i == 0_I4P) then
      call error%set(HDF5_ERROR_NOT_FOUND, 'no object '//trim(path))
      return
   elseif (i == 1_I4P) then
      call error%set(HDF5_ERROR_ARGUMENT, 'the root group is not moved')
      return
   endif
   if (self%find(to) > 0_I4P) then
      call error%set(HDF5_ERROR_EXISTS, 'there is already '//trim(to))
      return
   endif
   slash = index(trim(to), '/', back=.true.)
   name = trim(to(slash+1:))
   above = '/'
   if (slash > 1) above = to(1:slash-1)
   if (len(name) == 0) then
      call error%set(HDF5_ERROR_ARGUMENT, 'a new path with no name: '//trim(to))
      return
   endif
   q = self%find(above)
   if (q == 0_I4P) then
      call self%add_group(above, error)
      if (error%failed()) return
      q = self%find(above)
   endif
   if (.not.self%nodes(q)%is_group) then
      call error%set(HDF5_ERROR_ARGUMENT, trim(above)//' is not a group: nothing moves into it')
      return
   endif
   j = q ! not into what it holds
   do while (j > 0_I4P)
      if (j == i) then
         call error%set(HDF5_ERROR_ARGUMENT, trim(path)//' does not move into itself: '//trim(to))
         return
      endif
      j = self%nodes(j)%parent
   enddo
   p = self%nodes(i)%parent
   call unlink(self, i)
   self%nodes(i)%name = name
   self%nodes(i)%parent = q
   self%nodes(i)%next = 0_I4P
   if (self%nodes(q)%first == 0_I4P) then
      self%nodes(q)%first = i
   else
      self%nodes(self%nodes(q)%last)%next = i
   endif
   self%nodes(q)%last = i
   self%nodes(q)%links = self%nodes(q)%links + 1_I4P
   self%nodes(i)%order = self%nodes(q)%next_order
   self%nodes(q)%next_order = self%nodes(q)%next_order + 1_I8P
   call self%mark_changed(p)
   call self%mark_changed(q)
   self%is_moved = .true. ! a group may now hold an object added before it: the layout follows the groups
   call rebuild_table(self)
   call rename_paths(self, path, to)
   endsubroutine move_node

   subroutine rename_attribute(self, path, name, new_name, error)
   !< Rename an attribute of an object: its message written again (of version 3) with the new name, its type, shape and data as
   !< they are. Of an object there before, its attributes were taken first.
   class(hdf5_writer), intent(inout) :: self     !< The file.
   character(*),       intent(in)    :: path     !< Path of the object.
   character(*),       intent(in)    :: name     !< Name of the attribute.
   character(*),       intent(in)    :: new_name !< Its new name.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   type(byte_writer)                 :: others   !< The attribute messages, the one renamed written again.
   integer(I8P)                      :: at, n, body, version, length, type_n, space_n, data_at, pad
   integer(I4P)                      :: i        !< The object.
   logical                           :: done     !< The attribute was found.
   character(:), allocatable         :: left     !< The names of the attributes, the new one in place of the old.

   i = self%find(path)
   if (i == 0_I4P) then
      call error%set(HDF5_ERROR_NOT_FOUND, 'no object '//trim(path))
      return
   endif
   if (self%nodes(i)%is_kept .and. .not.self%nodes(i)%is_taken) then
      call error%set(HDF5_ERROR_STATE, 'the attributes of '//trim(path)//' were not read')
      return
   endif
   if (index(self%nodes(i)%attribute_names, achar(0)//trim(name)//achar(0)) == 0) then
      call error%set(HDF5_ERROR_NOT_FOUND, 'no attribute '//trim(name)//' of '//trim(path))
      return
   endif
   if (index(self%nodes(i)%attribute_names, achar(0)//trim(new_name)//achar(0)) > 0) then
      call error%set(HDF5_ERROR_EXISTS, 'there is already the attribute '//trim(new_name)//' of '//trim(path))
      return
   endif
   if (len_trim(new_name) == 0 .or. len_trim(new_name) > NAME_MAX) then
      call error%set(HDF5_ERROR_ARGUMENT, 'an attribute with a name of '//text_of(len_trim(new_name, kind=I8P))//' characters')
      return
   endif
   at = 0_I8P
   done = .false.
   associate(a => self%nodes(i)%attributes)
      do while (at < a%n)
         n = number_at(a%b, at + 1_I8P, 2_I8P)
         body = at + 4_I8P
         version = iand(int(a%b(body+1), I8P), 255_I8P)
         length = number_at(a%b, body + 2_I8P, 2_I8P)
         type_n = number_at(a%b, body + 4_I8P, 2_I8P)
         space_n = number_at(a%b, body + 6_I8P, 2_I8P)
         if (.not.done .and. is_named()) then ! written again, of version 3: name, datatype, dataspace, data
            pad = merge(8_I8P, 1_I8P, version == 1_I8P) ! version 1 pads each part to 8 bytes
            data_at = body + merge(8_I8P, merge(9_I8P, 8_I8P, version == 3_I8P), version == 1_I8P)
            call put_renamed()
            done = .true.
         else
            call others%put_bytes(a%b(at+1:at+4+n), 4_I8P + n)
         endif
         at = at + 4_I8P + n
      enddo
   endassociate
   self%nodes(i)%attributes = others
   at = index(self%nodes(i)%attribute_names, achar(0)//trim(name)//achar(0))
   left = self%nodes(i)%attribute_names(1:at)//trim(new_name)//self%nodes(i)%attribute_names(at+len_trim(name)+1:)
   call move_alloc(from=left, to=self%nodes(i)%attribute_names)
   call self%mark_changed(i)
   contains
      logical function is_named()
      !< Return true if the message at hand is that of the attribute.
      integer(I8P) :: first, k !< Bytes of its body before its name, counter.

      first = merge(9_I8P, 8_I8P, version == 3_I8P)
      is_named = length - 1_I8P == len_trim(name, kind=I8P)
      if (.not.is_named) return
      do k = 1_I8P, length - 1_I8P
         if (achar(iand(int(self%nodes(i)%attributes%b(body+first+k), I4P), 255_I4P)) /= name(k:k)) then
            is_named = .false.
            return
         endif
      enddo
      endfunction is_named

      subroutine put_renamed()
      !< Append the message of the attribute with its new name.
      type(byte_writer) :: m        !< The message.
      integer(I8P)      :: t, s, d  !< Where its datatype, dataspace and data start.
      integer(I8P)      :: total    !< Bytes of its body.

      t = data_at + round(length) ! the name, then the datatype, the dataspace, the data
      s = t + round(type_n)
      d = s + round(space_n)
      total = 9_I8P + len_trim(new_name, kind=I8P) + 1_I8P + type_n + space_n + (at + 4_I8P + n - d)
      call m%put(int(MESSAGE_ATTRIBUTE, I8P), 1)
      call m%put(total, 2)
      call m%put(iand(int(self%nodes(i)%attributes%b(at+4), I8P), 255_I8P), 1) ! its flags
      call m%put(3_I8P, 1)
      call m%put(0_I8P, 1)
      call m%put(len_trim(new_name, kind=I8P) + 1_I8P, 2)
      call m%put(type_n, 2)
      call m%put(space_n, 2)
      call m%put(character_set(trim(new_name)), 1)
      call m%put_text(trim(new_name)//achar(0))
      call m%put_bytes(self%nodes(i)%attributes%b(t+1:t+type_n), type_n)
      call m%put_bytes(self%nodes(i)%attributes%b(s+1:s+space_n), space_n)
      if (at + 4_I8P + n > d) call m%put_bytes(self%nodes(i)%attributes%b(d+1:at+4+n), at + 4_I8P + n - d)
      call others%put_bytes(m%b, m%n)
      endsubroutine put_renamed

      pure function round(k) result(r)
      !< Return bytes of a part of the message, padded to 8 in version 1.
      integer(I8P), intent(in) :: k !< Its bytes.
      integer(I8P)             :: r !< Them, padded.

      r = (k + pad - 1_I8P) / pad * pad
      endfunction round
   endsubroutine rename_attribute

   subroutine unlink(self, i)
   !< Take an object out of the list of its group.
   type(hdf5_writer), intent(inout) :: self !< The file.
   integer(I4P),      intent(in)    :: i    !< The object.
   integer(I4P)                     :: p, j, before !< Its group, counter, the object before it.

   p = self%nodes(i)%parent
   before = 0_I4P
   j = self%nodes(p)%first
   do while (j > 0_I4P .and. j /= i)
      before = j
      j = self%nodes(j)%next
   enddo
   if (j == 0_I4P) return
   if (before == 0_I4P) then
      self%nodes(p)%first = self%nodes(i)%next
   else
      self%nodes(before)%next = self%nodes(i)%next
   endif
   if (self%nodes(p)%last == i) self%nodes(p)%last = before
   self%nodes(p)%links = self%nodes(p)%links - 1_I4P
   self%nodes(i)%next = 0_I4P
   endsubroutine unlink

   recursive subroutine mark_gone(self, i)
   !< Mark an object, and what it holds, as gone: no header is written for it.
   type(hdf5_writer), intent(inout) :: self !< The file.
   integer(I4P),      intent(in)    :: i    !< The object.
   integer(I4P)                     :: j    !< Counter.

   self%nodes(i)%is_gone = .true.
   j = self%nodes(i)%first
   do while (j > 0_I4P)
      call mark_gone(self, j)
      j = self%nodes(j)%next
   enddo
   endsubroutine mark_gone

   subroutine rebuild_table(self)
   !< Make the table of the objects again, of those not gone.
   type(hdf5_writer), intent(inout) :: self !< The file.
   integer(I4P)                     :: j    !< Counter.

   self%table = 0_I4P
   do j = 2_I4P, self%nodes_number
      if (self%nodes(j)%is_gone) cycle
      self%table(self%slot_of(self%nodes(j)%parent, self%nodes(j)%name)) = j
   enddo
   endsubroutine rebuild_table

   subroutine forget_paths(self, path)
   !< Forget what points to an object deleted, or to what it held: its entries in the REFERENCE_LIST of scales.
   type(hdf5_writer), intent(inout) :: self !< The file.
   character(*),      intent(in)    :: path !< Its path.
   integer(I4P)                     :: k, n !< Counters.

   n = 0_I4P
   do k = 1_I4P, self%entries_number
      if (is_below(self%entries(k)%scale, path) .or. is_below(self%entries(k)%dataset, path)) cycle
      n = n + 1_I4P
      if (n /= k) self%entries(n) = self%entries(k)
   enddo
   self%entries_number = n
   endsubroutine forget_paths

   subroutine rename_paths(self, path, to)
   !< The paths kept of an object moved, and of what it holds: the targets of references, the entries of scales.
   type(hdf5_writer), intent(inout) :: self !< The file.
   character(*),      intent(in)    :: path !< Its old path.
   character(*),      intent(in)    :: to   !< Its new path.
   integer(I4P)                     :: k    !< Counter.

   do k = 1_I4P, self%fixups_number
      if (is_below(self%fixups(k)%target, path)) self%fixups(k)%target = moved(self%fixups(k)%target)
   enddo
   do k = 1_I4P, self%entries_number
      if (is_below(self%entries(k)%scale, path)) self%entries(k)%scale = moved(self%entries(k)%scale)
      if (is_below(self%entries(k)%dataset, path)) self%entries(k)%dataset = moved(self%entries(k)%dataset)
   enddo
   contains
      function moved(old) result(new)
      !< Return a path under the new path.
      character(*), intent(in)  :: old !< The path under the old one.
      character(:), allocatable :: new !< Under the new one.

      new = trim(to)//old(len_trim(path)+1:)
      endfunction moved
   endsubroutine rename_paths

   pure logical function is_below(candidate, path)
   !< Return true if a path is that of an object, or of what it holds.
   character(*), intent(in) :: candidate !< The path.
   character(*), intent(in) :: path      !< The object's path.

   is_below = .false.
   if (len(candidate) < len_trim(path)) return
   if (candidate(1:len_trim(path)) /= trim(path)) return
   is_below = len(candidate) == len_trim(path)
   if (.not.is_below) is_below = candidate(len_trim(path)+1:len_trim(path)+1) == '/'
   endfunction is_below

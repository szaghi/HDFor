   ! HDFor, walking a file (szaghi/HDFor#4, 6.3): every object below a group, once each, as H5Ovisit visits them; what is known
   ! of an object, of an attribute and of the file, as H5Oget_info, H5Dget_storage_size, H5Dget_offset, H5Aget_info and
   ! H5Fget_info tell it.
   subroutine visit(self, path, list, error)
   !< Return the path of every object below a group, once each: depth first, the links of each group in the order of their
   !< names, along hard links only (a soft or an external link leads to no object of its own), an object reached again by
   !< another hard link left out; as h5py's `visititems` (H5Ovisit) lists them.
   class(hdf5_file),          intent(inout)         :: self    !< The file.
   character(*),              intent(in)            :: path    !< Path of the group.
   character(:), allocatable, intent(out)           :: list(:) !< Paths of the objects below it.
   type(hdf5_error),          intent(out), optional :: error   !< The error.
   type(hdf5_error)                                 :: failure !< The error, local var.
   type(object_header), target                      :: header  !< Header of the group.
   character(1024), allocatable                     :: found(:) !< The paths, as found (of a fixed length: see `scales`).
   integer(I8P), allocatable                        :: seen(:) !< Addresses of the objects listed, and of the group.
   integer(I8P)                                     :: n, m    !< Paths found, addresses seen.
   integer(I4P)                                     :: longest, k !< Longest path, counter.
   character(:), allocatable                        :: top     !< The group's path, with its slash.

   allocate(found(64), seen(64))
   n = 0_I8P
   m = 0_I8P
   call self%locate(path, header, failure)
   if (.not.failure%failed()) then
      if (.not.is_group(header)) call failure%set(HDF5_ERROR_NOT_FOUND, 'not a group: '//trim(path))
   endif
   if (.not.failure%failed()) then
      top = trim(path)
      if (len(top) == 0) top = '/'
      if (top(1:1) /= '/') top = '/'//top
      if (top(len(top):len(top)) /= '/') top = top//'/'
      call remember(header%address)
      call walk(header, top, 0_I4P)
   endif
   longest = 1_I4P
   do k = 1_I4P, int(n, I4P)
      longest = max(longest, len_trim(found(k)))
   enddo
   allocate(character(longest) :: list(n))
   do k = 1_I4P, int(n, I4P)
      list(k) = found(k)
   enddo
   call conclude(failure, error)
   contains
      recursive subroutine walk(group, prefix, depth)
      !< List the objects below a group, depth first.
      type(object_header), intent(in), target :: group  !< Header of the group.
      character(*),        intent(in)         :: prefix !< Its path, with its slash.
      integer(I4P),        intent(in)         :: depth  !< Groups above it in the walk.
      type(group_link), allocatable           :: links(:) !< Its links.
      integer(I4P), allocatable               :: by(:)  !< Them, in the order of their names.
      type(object_header), target             :: child  !< Header of an object below.
      integer(I4P)                            :: i, j, t !< Counters.

      if (failure%failed() .or. depth > 1000_I4P) return
      call group_links(self%context, group, links, failure)
      if (failure%failed()) return
      allocate(by(size(links)))
      do i = 1_I4P, size(links, kind=I4P) ! insertion, by name
         by(i) = i
         do j = i, 2_I4P, -1_I4P
            if (.not.(links(by(j))%name < links(by(j-1))%name)) exit
            t = by(j)
            by(j) = by(j-1)
            by(j-1) = t
         enddo
      enddo
      do i = 1_I4P, size(links, kind=I4P)
         associate(link => links(by(i)))
            if (link%kind /= LINK_HARD) cycle
            if (is_seen(link%address)) cycle
            call remember(link%address)
            call add(prefix//link%name)
            call read_header(self%context, link%address, child, failure)
            if (failure%failed()) return
            if (is_group(child)) call walk(child, prefix//link%name//'/', depth + 1_I4P)
            if (failure%failed()) return
         endassociate
      enddo
      endsubroutine walk

      subroutine add(name)
      !< Add a path to the list.
      character(*), intent(in)     :: name  !< The path.
      character(1024), allocatable :: grown(:) !< More room.

      if (n == size(found, kind=I8P)) then
         allocate(grown(2_I8P * n))
         grown(1:n) = found(1:n)
         call move_alloc(from=grown, to=found)
      endif
      n = n + 1_I8P
      found(n) = name
      endsubroutine add

      subroutine remember(address)
      !< Keep the address of an object listed.
      integer(I8P), intent(in)  :: address !< Its address.
      integer(I8P), allocatable :: grown(:) !< More room.

      if (m == size(seen, kind=I8P)) then
         allocate(grown(2_I8P * m))
         grown(1:m) = seen(1:m)
         call move_alloc(from=grown, to=seen)
      endif
      m = m + 1_I8P
      seen(m) = address
      endsubroutine remember

      logical function is_seen(address)
      !< Return true if an object was listed.
      integer(I8P), intent(in) :: address !< Its address.

      is_seen = any(seen(1:m) == address)
      endfunction is_seen
   endsubroutine visit

   subroutine info(self, path, information, error, attribute)
   !< Return what is known of an object (or of its attribute `attribute`): what it is, its address (the same object has the
   !< same address), its hard links, its attributes, where and in how many bytes its data are, their filters, when it was
   !< changed; of the root, the size of the file and the version of its superblock.
   class(hdf5_file),  intent(inout)         :: self        !< The file.
   character(*),      intent(in)            :: path        !< Path of the object.
   type(hdf5_info),   intent(out)           :: information !< What is known of it.
   type(hdf5_error),  intent(out), optional :: error       !< The error.
   character(*),      intent(in),  optional :: attribute   !< Name of an attribute of it: what is known of that.
   type(hdf5_error)                         :: failure     !< The error, local var.
   type(hdf5_error)                         :: other       !< An error that does not stop the rest.
   type(object_header), target              :: header      !< Header of the object.
   type(data_source)                        :: source      !< Its data.
   type(chunk_list)                         :: chunks      !< Its chunks.
   type(byte_cursor)                        :: c           !< Reader of a message.
   character(:), allocatable                :: names(:)    !< Names of its attributes.
   integer(I4P)                             :: i, r        !< Counter, rank.

   information%kind = self%kind_of(path, failure, attribute=attribute)
   if (.not.failure%failed() .and. len_trim(information%kind) == 0) then
      if (present(attribute)) then
         call failure%set(HDF5_ERROR_NOT_FOUND, 'no attribute '//trim(attribute)//' of '//trim(path))
      else
         call failure%set(HDF5_ERROR_NOT_FOUND, 'no object '//trim(path))
      endif
   endif
   if (.not.failure%failed()) call self%locate(path, header, failure)
   if (failure%failed()) then
      allocate(information%filters(0))
      call conclude(failure, error)
      return
   endif
   allocate(information%filters(0))
   if (present(attribute)) then ! an attribute: in the header of its object, its data with it
      call attribute_source(self%context, header, attribute, source, failure)
      if (.not.failure%failed()) then
         information%layout = 'compact'
         information%storage = source%shape%n * source%element%n
         information%is_allocated = .true.
      endif
      call conclude(failure, error)
      return
   endif
   information%address = header%address
   information%links = header%links ! a header of version 1 tells them; of version 2, its message 22 if more than one
   information%mtime = header%mtime
   do i = 1_I4P, header%messages_number
      select case(header%messages(i)%kind)
      case(18_I4P) ! the time of modification: version, 3 bytes, seconds
         call header%cursor(i, c)
         call c%skip(4_I8P)
         information%mtime = c%get(4)
      case(22_I4P) ! the count of hard links: version, the count
         call header%cursor(i, c)
         call c%skip(1_I8P)
         information%links = c%get(4)
      endselect
   enddo
   call attribute_names(self%context, header, names, other)
   if (allocated(names)) information%attributes = size(names, kind=I8P)
   if (header%address == self%context%root) then ! the file
      information%file_size = self%context%store%bytes()
      call self%context%peek(0_I8P, 16_I8P, c, other)
      if (.not.other%failed()) then
         call c%skip(8_I8P)
         information%superblock = c%get(1)
      endif
   endif
   if (.not.is_group(header) .and. header%find(MESSAGE_LAYOUT) > 0_I4P) then ! a dataset: where its data are
      call dataset_source(self%context, header, source, other)
      if (other%code == HDF5_ERROR_UNSUPPORTED .and. source%layout == CHUNKED) other = hdf5_error() ! a filter HDFor does not
                                                                     ! read: where its chunks are and how many bytes, still
      if (.not.other%failed()) then
         if (allocated(source%external_names)) then
            information%layout = 'external'
            information%is_allocated = .true.
         elseif (source%layout == VIRTUAL .or. allocated(source%virtual)) then
            information%layout = 'virtual'
            information%is_allocated = .true.
         else
            select case(source%layout)
            case(IN_MEMORY)
               information%layout = 'compact'
               information%storage = source%shape%n * source%element%n
               information%is_allocated = .true.
            case(CONTIGUOUS)
               information%layout = 'contiguous'
               information%is_allocated = source%address /= UNDEFINED_ADDRESS
               if (information%is_allocated) then
                  information%offset = self%context%base + source%address ! a byte of the file, a user block counted
                  information%storage = source%shape%n * source%element%n
               endif
            case(CHUNKED)
               information%layout = 'chunked'
               r = source%shape%rank
               if (source%chunks%address /= UNDEFINED_ADDRESS) then
                  call list_chunks(self%context, source%chunks, source%shape%dims(1:r), source%element%n, chunks, other)
                  if (.not.other%failed() .and. chunks%n > 0_I8P) then ! the chunks written: an index may keep room for others
                     information%storage = sum(chunks%bytes(1:chunks%n), mask=chunks%address(1:chunks%n) /= UNDEFINED_ADDRESS)
                     information%is_allocated = any(chunks%address(1:chunks%n) /= UNDEFINED_ADDRESS)
                  endif
               endif
               deallocate(information%filters)
               allocate(information%filters(source%chunks%filters%n))
               do i = 1_I4P, source%chunks%filters%n
                  information%filters(i) = filter_name(source%chunks%filters%id(i))
               enddo
            endselect
         endif
      endif
   endif
   call conclude(failure, error)
   contains
      pure function filter_name(id) result(name)
      !< Return the name of a filter, by its number.
      integer(I4P), intent(in) :: id   !< Its number.
      character(16)            :: name !< Its name.

      select case(id)
      case(1_I4P)
         name = 'deflate'
      case(2_I4P)
         name = 'shuffle'
      case(3_I4P)
         name = 'fletcher32'
      case(4_I4P)
         name = 'szip'
      case(5_I4P)
         name = 'nbit'
      case(6_I4P)
         name = 'scaleoffset'
      case(32000_I4P)
         name = 'lzf'
      case(32015_I4P)
         name = 'zstd'
      case default
         write(name, '(A,I0)') 'filter ', id
      endselect
      endfunction filter_name
   endsubroutine info

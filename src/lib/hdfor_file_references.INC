   ! HDFor, references to objects, to attributes and to regions (szaghi/HDFor#4, 3.6): read in both encodings, that before
   ! HDF5 1.12 (an address; a region in the global heap) and that from 1.12 on (a blob in the global heap); written in the
   ! encoding before 1.12, which every version of the library and h5py read. An address is told as the path of the object,
   ! found by one walk of the file from its root, along hard links.
   subroutine read_references(self, path, targets, error, attribute, attributes)
   !< Read references, of any kind: the path of the object each points to, blank for a null reference; with `attributes`, the name
   !< of the attribute a reference to an attribute points to, blank for the others.
   class(hdf5_file),          intent(inout)                   :: self       !< The file.
   character(*),              intent(in)                      :: path       !< Path of the references.
   character(:), allocatable, intent(out)                     :: targets(:) !< Paths of the objects.
   type(hdf5_error),          intent(out),   optional         :: error      !< The error.
   character(*),              intent(in),    optional         :: attribute  !< Name of the attribute to read in its place.
   character(:), allocatable, intent(out),   optional         :: attributes(:) !< Names of the attributes pointed to.
   type(hdf5_error)                                           :: failure    !< The error, local var.
   type(hdf5_region), allocatable                             :: regions(:) !< What each points to.
   character(:), allocatable                                  :: attrs(:)   !< Names of the attributes.
   integer(I4P)                                               :: k, n       !< Counters, longest path.

   call read_pointed(self, path, attribute, regions, attrs, failure)
   n = 0_I4P
   if (.not.failure%failed()) then
      do k = 1_I4P, size(regions)
         n = max(n, len(regions(k)%path))
      enddo
   endif
   if (failure%failed()) then
      if (allocated(regions)) deallocate(regions)
      if (allocated(attrs)) deallocate(attrs)
      allocate(regions(0))
      allocate(character(0) :: attrs(0))
   endif
   allocate(character(n) :: targets(size(regions)))
   do k = 1_I4P, size(regions)
      targets(k) = regions(k)%path
   enddo
   if (present(attributes)) call move_alloc(from=attrs, to=attributes)
   call conclude(failure, error)
   endsubroutine read_references

   subroutine read_regions(self, path, regions, error, attribute)
   !< Read references to regions: each the path of its dataset and its boxes, `start` and `count`, the fastest dimension first,
   !< from 1; all of a dataset is one box, its shape.
   class(hdf5_file),               intent(inout)         :: self       !< The file.
   character(*),                   intent(in)            :: path       !< Path of the references.
   type(hdf5_region), allocatable, intent(out)           :: regions(:) !< The regions.
   type(hdf5_error),               intent(out), optional :: error      !< The error.
   character(*),                   intent(in),  optional :: attribute  !< Name of the attribute to read in its place.
   type(hdf5_error)                                      :: failure    !< The error, local var.
   character(:), allocatable                             :: attrs(:)   !< Names of attributes, none here.

   call read_pointed(self, path, attribute, regions, attrs, failure, only_regions=.true.)
   if (failure%failed() .and. .not.allocated(regions)) allocate(regions(0))
   call conclude(failure, error)
   endsubroutine read_regions

   subroutine write_references(self, path, targets, error)
   !< Write references to objects, a dataset of rank 1, in the encoding before HDF5 1.12: each the address of the object at
   !< a path (a group or a dataset written or declared before, in this file; blank for a null reference), written when the
   !< object has its place, at every flush. Not as attributes; in a file of one rank.
   class(hdf5_file), intent(inout)         :: self       !< The file.
   character(*),     intent(in)            :: path       !< Path of the references.
   character(*),     intent(in)            :: targets(:) !< Paths of the objects.
   type(hdf5_error), intent(out), optional :: error      !< The error.
   type(hdf5_error)                        :: failure    !< The error, local var.
   type(element_type)                      :: element    !< What an element is.
   integer(I1P), allocatable               :: bytes(:)   !< The references, their addresses still to come.
   integer(I8P)                            :: address    !< Address of the references.
   integer(I4P)                            :: k          !< Counter.

   call check_writing(self, failure, path)
   do k = 1_I4P, size(targets)
      if (.not.failure%failed()) call check_target(self, targets(k), failure)
   enddo
   if (.not.failure%failed()) then
      element = reference_element(0_I4P)
      allocate(bytes(8 * size(targets)))
      bytes = 0_I1P
      call self%writer%write_elements(path, element, shape_of([size(targets, kind=I8P)]), bytes, failure, address=address)
   endif
   if (.not.failure%failed()) then
      do k = 1_I4P, size(targets)
         if (len_trim(targets(k)) > 0) call self%writer%add_fixup(address + 8_I8P * (k - 1_I4P), trim(targets(k)))
      enddo
   endif
   call conclude(failure, error)
   endsubroutine write_references

   subroutine write_regions(self, path, regions, error)
   !< Write references to regions, a dataset of rank 1, in the encoding before HDF5 1.12: each the address of its dataset and
   !< its boxes, a hyperslab (all of the dataset if it has no boxes, or is_all), in the global heap. The datasets must be
   !< written or declared before, in this file; a region of no path is a null reference. Not as attributes; in a file of one
   !< rank.
   class(hdf5_file),  intent(inout)         :: self       !< The file.
   character(*),      intent(in)            :: path       !< Path of the references.
   type(hdf5_region), intent(in)            :: regions(:) !< The regions.
   type(hdf5_error),  intent(out), optional :: error      !< The error.
   type(hdf5_error)                         :: failure    !< The error, local var.
   type(element_type)                       :: element    !< What an element is.
   type(byte_writer)                        :: w          !< The objects of the global heap.
   integer(I8P), allocatable                :: sizes(:)   !< Bytes of each.
   integer(I8P), allocatable                :: places(:)  !< Where each is.
   integer(I1P), allocatable                :: ids(:)     !< Their elements, as the heap gives them.
   integer(I1P), allocatable                :: bytes(:)   !< The references.
   integer(I8P)                             :: before     !< Bytes of the objects before one.
   integer(I4P)                             :: k          !< Counter.

   call check_writing(self, failure, path)
   allocate(sizes(size(regions)), places(size(regions)))
   do k = 1_I4P, size(regions)
      sizes(k) = 0_I8P
      if (failure%failed()) cycle
      if (.not.allocated(regions(k)%path)) cycle
      if (len_trim(regions(k)%path) == 0) cycle
      call check_target(self, regions(k)%path, failure)
      if (allocated(regions(k)%start)) then
         if (.not.allocated(regions(k)%count)) then
            call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': a region with start, without count')
         elseif (any(shape(regions(k)%start) /= shape(regions(k)%count))) then
            call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': a region whose start and count differ in shape')
         elseif (any(regions(k)%start < 1_I8P) .or. any(regions(k)%count < 1_I8P)) then
            call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': a region from 1, its boxes of one element at least')
         endif
      endif
      if (failure%failed()) cycle
      before = w%n
      call w%put(0_I8P, 8)                     ! the address of the dataset, written at every flush
      call encode_selection(w, regions(k))
      sizes(k) = w%n - before
   enddo
   if (.not.failure%failed()) then
      if (w%n == 0_I8P) allocate(w%b(0))
      call self%writer%put_objects(w%b(1:w%n), sizes, sizes, ids, failure, places)
   endif
   if (.not.failure%failed()) then
      allocate(bytes(12 * size(regions)))
      do k = 1_I4P, size(regions) ! a heap id: the collection and the index, without the length the heap gives
         bytes(12*(k-1)+1:12*k) = ids(16*(k-1)+5:16*k)
      enddo
      element = reference_element(1_I4P)
      call self%writer%write_elements(path, element, shape_of([size(regions, kind=I8P)]), bytes, failure)
   endif
   if (.not.failure%failed()) then
      do k = 1_I4P, size(regions)
         if (sizes(k) > 0_I8P) call self%writer%add_fixup(places(k), trim(regions(k)%path))
      enddo
   endif
   call conclude(failure, error)
   endsubroutine write_regions

   subroutine check_target(self, target, error)
   !< Check that a reference can point to an object: a group or a dataset of the file being written, not a soft link.
   class(hdf5_file), intent(inout) :: self   !< The file.
   character(*),     intent(in)    :: target !< Path of the object; blank for a null reference.
   type(hdf5_error), intent(inout) :: error  !< The error.
   integer(I4P)                    :: i      !< The object.

   if (len_trim(target) == 0 .or. error%failed()) return
   if (self%writer%store%ranks() > 1_I4P) then
      call error%set(HDF5_ERROR_STATE, 'references are not written in a file written by several ranks')
      return
   endif
   i = self%writer%find(trim(target))
   if (i <= 0_I4P) then
      call error%set(HDF5_ERROR_NOT_FOUND, 'a reference to '//trim(target)//': there is nothing there yet, written or '// &
                     'declared in this file')
   elseif (self%writer%nodes(i)%link_kind /= 0_I4P) then
      call error%set(HDF5_ERROR_ARGUMENT, 'a reference to '//trim(target)//', a link: it points to an object')
   endif
   endsubroutine check_target

   pure function reference_element(kind_) result(element)
   !< Return what an element of references is, in the encoding before HDF5 1.12: 0, to objects (an address); 1, to regions
   !< (an object of the global heap).
   integer(I4P), intent(in) :: kind_   !< Their kind.
   type(element_type)       :: element !< What an element is.

   element%name = 'reference'
   element%n = merge(8_I8P, 12_I8P, kind_ == 0_I4P)
   allocate(element%message(8)) ! allocated first: nvfortran 26.9 does not allocate a component of a result on assignment
   element%message = int([23_I8P, int(kind_, I8P), 0_I8P, 0_I8P, element%n, 0_I8P, 0_I8P, 0_I8P], I1P) ! version 1, class 7
   endfunction reference_element

   subroutine read_pointed(self, path, attribute, regions, attrs, error, only_regions)
   !< Read references, of any kind, into what each points to: the path of its object (blank if null), its boxes if it is a
   !< region, the name of its attribute if it is an attribute.
   class(hdf5_file),               intent(inout)        :: self         !< The file.
   character(*),                   intent(in)           :: path         !< Path of the references.
   character(*),                   intent(in), optional :: attribute    !< Name of the attribute to read in its place.
   type(hdf5_region), allocatable, intent(out)          :: regions(:)   !< What each points to.
   character(:), allocatable,      intent(out)          :: attrs(:)     !< Names of the attributes pointed to.
   type(hdf5_error),               intent(inout)        :: error        !< The error.
   logical,                        intent(in), optional :: only_regions !< References to regions only.
   type(data_source)                                    :: source       !< The references.
   type(global_heap)                                    :: heap         !< The last collection read.
   type(byte_cursor)                                    :: c            !< Reader of an object of the heap.
   integer(I1P), allocatable, target                    :: blob(:)      !< An object of the heap.
   integer(I1P), allocatable                            :: bytes(:)     !< The elements.
   integer(I8P), allocatable                            :: addresses(:) !< Addresses of the objects of the file.
   character(:), allocatable                            :: paths(:)     !< Their paths.
   character(:), allocatable                            :: names(:)     !< Names of the attributes, built here.
   integer(I8P)                                         :: width        !< Bytes of an element.
   integer(I8P)                                         :: at           !< Bytes before an element.
   integer(I8P)                                         :: address      !< Address of an object.
   integer(I8P)                                         :: n            !< Elements.
   integer(I8P)                                         :: k            !< Counter.
   integer(I4P)                                         :: kind_        !< Kind of the references.
   integer(I4P)                                         :: each         !< Kind of one, from HDF5 1.12 on.
   integer(I4P)                                         :: o            !< Bytes of an address.
   integer(I4P)                                         :: longest      !< Longest name of an attribute.
   character(:), allocatable                            :: name         !< Name of an attribute.
   character(256), allocatable                          :: found(:)     !< Names of attributes, as found.

   allocate(character(0) :: attrs(0))
   call self%prepare(path, '', -1_I4P, source, error, attribute)
   if (error%failed()) return
   kind_ = reference_kind(source%element)
   if (kind_ < 0_I4P .or. kind_ > 4_I4P) then
      call error%set(HDF5_ERROR_KIND, trim(path)//' is '//trim(source%element%name)//', not references')
      return
   endif
   if (present(only_regions)) then ! those of HDF5 1.12 on tell their kind each, in their first byte
      if (only_regions .and. (kind_ == 0_I4P .or. kind_ == 4_I4P)) then
         call error%set(HDF5_ERROR_KIND, trim(path)//' holds references to '//merge('objects   ', 'attributes', &
                        kind_ /= 4_I4P)//', not to regions')
         return
      endif
   endif
   call source_bytes(self%context, source, bytes, error)
   if (error%failed()) return
   call object_map(self, addresses, paths, error)
   if (error%failed()) return
   o = self%context%osize
   width = source%element%n
   n = source%shape%n
   allocate(regions(n), found(n))
   found = ''
   do k = 1_I8P, n
      at = (k - 1_I8P) * width
      address = UNDEFINED_ADDRESS
      select case(kind_)
      case(0_I4P) ! an address
         address = little(bytes(at+1:at+o))
      case(1_I4P) ! an object of the heap: the address, then the selection
         if (.not.heap_object(bytes(at+1:at+o), bytes(at+o+1:at+o+4))) cycle
         if (error%failed()) return
         address = c%get_address(o)
         call decode_selection(c, regions(k), error)
      case(2_I4P:4_I4P) ! its own kind, flags, the size of the blob and its place in the heap
         if (bytes(at+1) == 0_I1P) cycle ! a null reference
         each = int(bytes(at+1), I4P)
         if (present(only_regions)) then
            if (only_regions .and. each /= 3_I4P) then
               call error%set(HDF5_ERROR_KIND, trim(path)//': a reference of kind '//text_of(int(each, I8P))// &
                              ', not to a region')
               return
            endif
         endif
         if (btest(int(bytes(at+2), I4P), 0)) then
            call error%set(HDF5_ERROR_UNSUPPORTED, trim(path)//': a reference to an object of another file')
            return
         endif
         if (each == 2_I4P) then ! an object: its token in the element itself, its bytes then the address
            address = little(bytes(at+4:at+3+min(8_I8P, iand(int(bytes(at+3), I8P), 255_I8P))))
         else ! a region, an attribute: a blob in the heap, its token first
            if (.not.heap_object(bytes(at+7:at+6+o), bytes(at+7+o:at+10+o))) cycle
            if (error%failed()) return
            address = little_of(int(c%get(1), I4P))
         endif
         if (each == 3_I4P) then
            call c%skip(8_I8P) ! the size of the selection and the rank of the dataset
            call decode_selection(c, regions(k), error)
         elseif (each == 4_I4P) then
            name = c%get_text(c%get(2))
            found(k) = name
         endif
      endselect
      if (error%failed()) return
      if (address == UNDEFINED_ADDRESS .or. address == 0_I8P) cycle ! a null reference
      regions(k)%path = path_at(address)
      if (error%failed()) return
      if (regions(k)%is_all) call whole(regions(k))
      if (error%failed()) return
   enddo
   do k = 1_I8P, n
      if (.not.allocated(regions(k)%path)) regions(k)%path = ''
   enddo
   longest = 0_I4P
   do k = 1_I8P, n
      longest = max(longest, len_trim(found(k)))
   enddo
   allocate(character(longest) :: names(n))
   do k = 1_I8P, n
      names(k) = found(k)
   enddo
   deallocate(attrs)
   call move_alloc(from=names, to=attrs)
   contains
      pure function little(b) result(v)
      !< Return a number, little-endian; all the bits set is no address.
      integer(I1P), intent(in) :: b(:) !< Its bytes.
      integer(I8P)             :: v    !< The number.
      integer                  :: q    !< Counter.

      v = 0_I8P
      do q = size(b), 1, -1
         v = ior(ishft(v, 8), iand(int(b(q), I8P), 255_I8P))
      enddo
      if (size(b) < 8 .and. v == ishft(1_I8P, 8 * size(b)) - 1_I8P) v = UNDEFINED_ADDRESS
      endfunction little

      function little_of(m) result(v)
      !< Return the next number of m bytes of the object of the heap, little-endian.
      integer(I4P), intent(in) :: m !< Its bytes.
      integer(I8P)             :: v !< The number.

      v = c%get(m)
      endfunction little_of

      function heap_object(where, index) result(is_there)
      !< Read an object of the global heap, given the address of its collection and its index; false if the reference is null.
      integer(I1P), intent(in) :: where(:) !< Address of the collection.
      integer(I1P), intent(in) :: index(:) !< Index of the object.
      logical                  :: is_there !< There is an object.
      integer(I8P)             :: a        !< The address.

      a = little(where)
      is_there = a /= 0_I8P .and. a /= UNDEFINED_ADDRESS
      if (.not.is_there) return
      call heap_bytes(self%context, heap, a, little(index), blob, error)
      if (error%failed()) return
      c = byte_cursor()
      c%b => blob
      c%n = size(blob, kind=I8P)
      endfunction heap_object

      function path_at(a) result(p)
      !< Return the path of the object at an address.
      integer(I8P), intent(in)  :: a !< The address.
      character(:), allocatable :: p !< Its path.
      integer(I4P)              :: q !< Counter.

      p = ''
      do q = 1_I4P, size(addresses)
         if (addresses(q) == a) then
            p = trim(paths(q))
            return
         endif
      enddo
      call error%set(HDF5_ERROR_NOT_FOUND, trim(path)//': a reference to no object of the file, address '//text_of(a))
      endfunction path_at

      subroutine whole(r)
      !< Make all of a dataset one box, its shape.
      type(hdf5_region), intent(inout) :: r    !< The region.
      integer(I8P), allocatable        :: d(:) !< The shape of the dataset.

      call self%dims(r%path, d, error)
      if (error%failed()) return
      if (allocated(r%start)) deallocate(r%start, r%count)
      allocate(r%start(size(d), 1), r%count(size(d), 1))
      r%start(:, 1) = 1_I8P
      r%count(:, 1) = d
      endsubroutine whole
   endsubroutine read_pointed

   subroutine object_map(self, addresses, paths, error)
   !< Walk the file from its root along hard links and list each group and dataset once: its address and its first path (the
   !< names of a group sorted).
   class(hdf5_file),          intent(inout) :: self         !< The file.
   integer(I8P), allocatable, intent(out)   :: addresses(:) !< Their addresses.
   character(:), allocatable, intent(out)   :: paths(:)     !< Their paths.
   type(hdf5_error),          intent(inout) :: error        !< The error.
   type(object_header), target              :: header       !< Header of an object.
   type(group_link), allocatable            :: links(:)     !< The links of a group.
   integer(I8P), allocatable                :: grown_a(:)   !< More addresses.
   character(1024), allocatable             :: found(:)     !< The paths, as found.
   character(1024), allocatable             :: grown_p(:)   !< More paths.
   logical, allocatable                     :: is_group_(:) !< The object is a group.
   logical, allocatable                     :: grown_g(:)   !< More of them.
   integer(I4P)                             :: n            !< Objects found.
   integer(I4P)                             :: next         !< The next group to list.
   integer(I4P)                             :: j, q         !< Counters.
   integer(I4P)                             :: longest      !< Longest path.
   character(:), allocatable                :: child        !< Path of a child.

   call self%locate('/', header, error)
   if (error%failed()) return
   allocate(addresses(64), found(64), is_group_(64))
   n = 1_I4P
   addresses(1) = header%address
   found(1) = '/'
   is_group_(1) = .true.
   next = 0_I4P
   do while (next < n)
      next = next + 1_I4P
      if (.not.is_group_(next)) cycle
      call read_header(self%context, addresses(next), header, error)
      if (error%failed()) return
      call group_links(self%context, header, links, error)
      if (error%failed()) return
      do j = 1_I4P, size(links)
         if (links(j)%kind /= LINK_HARD) cycle
         if (any(addresses(1:n) == links(j)%address)) cycle
         child = trim(found(next))//'/'//links(j)%name
         if (found(next) == '/') child = '/'//links(j)%name
         if (n == size(addresses)) then
            allocate(grown_a(2*n), grown_p(2*n), grown_g(2*n))
            grown_a(1:n) = addresses(1:n)
            grown_p(1:n) = found(1:n)
            grown_g(1:n) = is_group_(1:n)
            call move_alloc(from=grown_a, to=addresses)
            call move_alloc(from=grown_p, to=found)
            call move_alloc(from=grown_g, to=is_group_)
         endif
         n = n + 1_I4P
         addresses(n) = links(j)%address
         found(n) = child
         call read_header(self%context, links(j)%address, header, error)
         if (error%failed()) return
         is_group_(n) = is_group(header)
      enddo
   enddo
   longest = 1_I4P
   do q = 1_I4P, n
      longest = max(longest, len_trim(found(q)))
   enddo
   allocate(character(longest) :: paths(n))
   do q = 1_I4P, n
      paths(q) = found(q)
   enddo
   addresses = addresses(1:n)
   endsubroutine object_map

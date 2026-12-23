!< HDFor, the groups and their links.
module hdfor_group
!< HDFor, the groups and their links (HDF5 File Format Specification 3.0, sections III.B to III.D, IV.A.2.c, IV.A.2.g).
!<
!< The links of a group are in a B-tree of symbol tables (the old style), in the messages of its header, or in a fractal
!< heap with a B-tree of the names. A name is looked for in the B-tree where there is one, not by reading the group.
use hdfor_btree, only : btree1_leaves, btree1_node, btree2_all, btree2_open, btree2_tree, btree2_with_hash
use hdfor_bytes, only : byte_cursor, to_i1p, UNDEFINED_ADDRESS
use hdfor_checksum, only : lookup3
use hdfor_context, only : hdf5_context
use hdfor_error, only : hdf5_error, text_of, HDF5_ERROR_FORMAT, HDF5_ERROR_NOT_FOUND, HDF5_ERROR_UNSUPPORTED
use hdfor_header, only : object_header, read_header, MESSAGE_LINK, MESSAGE_LINK_INFO, MESSAGE_SYMBOL_TABLE
use hdfor_heap, only : fractal_heap, heap_object, open_heap, open_names
use penf, only : I1P, I4P, I8P
implicit none
private
public :: first_name
public :: group_link
public :: group_links
public :: LINK_EXTERNAL, LINK_HARD, LINK_SOFT
public :: is_before
public :: is_group
public :: link_info
public :: link_names
public :: resolve
public :: sort_names
public :: hash_of_name

integer(I4P), parameter :: LINK_NONE     = -1_I4P !< No link.
integer(I4P), parameter :: LINK_HARD     = 0_I4P  !< A link to an object.
integer(I4P), parameter :: LINK_SOFT     = 1_I4P  !< A link to a path.
integer(I4P), parameter :: LINK_EXTERNAL = 64_I4P !< A link to an object of another file.
integer(I4P), parameter :: SOFT_MAX      = 32_I4P !< Most soft links on the way to an object: a loop ends.
integer(I8P), parameter :: LINK_RECORD   = 11_I8P !< Bytes of a record of the B-tree of the names: hash and identifier.

type :: group_link
   !< A link.
   integer(I4P)              :: kind = LINK_NONE            !< What it is.
   integer(I8P)              :: address = UNDEFINED_ADDRESS !< Address of the object, if it is hard.
   character(:), allocatable :: name                        !< Its name.
   character(:), allocatable :: path                        !< The path it stands for, if it is soft or external.
   character(:), allocatable :: file                        !< The file of its object, if it is external.
   integer(I8P)              :: order = -1_I8P              !< Its order of creation, if its group keeps it; -1 if not.
endtype group_link

type :: name_list
   !< A growing list of names, packed one after the other.
   character(:), allocatable :: text       !< The names.
   integer(I8P), allocatable :: last(:)    !< Last character of each.
   integer(I8P)              :: n = 0_I8P  !< Names.
endtype name_list
contains
   function is_group(header)
   !< Return true if an object is a group.
   type(object_header), intent(in) :: header   !< Header of the object.
   logical                         :: is_group !< It is a group.

   is_group = header%find(MESSAGE_SYMBOL_TABLE) > 0_I4P .or. header%find(MESSAGE_LINK_INFO) > 0_I4P .or. &
              header%find(MESSAGE_LINK) > 0_I4P
   endfunction is_group

   subroutine resolve(context, path, address, error, outside_file, outside_path)
   !< Find the object of a path, through groups and soft links. An external link on the way is an error, unless `outside_file`
   !< is asked: then it and `outside_path` tell where the object is (the address is undefined).
   type(hdf5_context), intent(inout) :: context   !< The file.
   character(*),       intent(in)    :: path      !< The path, from the root.
   integer(I8P),       intent(out)   :: address   !< Address of the object's header, or `UNDEFINED_ADDRESS`.
   type(hdf5_error),   intent(inout) :: error     !< The error.
   character(:), allocatable, intent(out), optional :: outside_file !< The file an external link leads to.
   character(:), allocatable, intent(out), optional :: outside_path !< The path there, the rest of the path after it.
   type(object_header), target       :: header    !< Header of a group on the way.
   type(group_link)                  :: link      !< A link on the way.
   character(:), allocatable         :: left      !< What is left of the path.
   character(:), allocatable         :: name      !< Its first name.
   integer(I4P)                      :: followed  !< Soft links followed.
   integer(I8P)                      :: here      !< Address of the group.

   address = UNDEFINED_ADDRESS
   if (error%failed()) return
   left = trim(path)
   here = context%root
   followed = 0_I4P
   do
      call first_name(left, name)
      if (len(name) == 0) exit
      if (name == '.') cycle
      call read_header(context, here, header, error)
      if (error%failed()) return
      if (.not.is_group(header)) then
         call not_found
         return
      endif
      call find_link(context, header, name, link, error)
      if (error%failed()) return
      select case(link%kind)
      case(LINK_NONE)
         call not_found
         return
      case(LINK_HARD)
         here = link%address
      case(LINK_SOFT)
         followed = followed + 1_I4P
         if (followed > SOFT_MAX) then
            call error%set(HDF5_ERROR_NOT_FOUND, 'more than '//text_of(int(SOFT_MAX, I8P))//' soft links on the way to '// &
                           trim(path))
            return
         endif
         if (index(link%path, '/') == 1) here = context%root
         left = link%path//'/'//left
      case(LINK_EXTERNAL)
         if (present(outside_file) .and. present(outside_path)) then
            outside_file = link%file
            outside_path = link%path//'/'//left
            return
         endif
         call error%set(HDF5_ERROR_UNSUPPORTED, 'external link in '//trim(path)//' (to '//link%file//')')
         return
      case default
         call error%set(HDF5_ERROR_UNSUPPORTED, 'a link of kind '//text_of(int(link%kind, I8P))//' in '//trim(path))
         return
      endselect
   enddo
   address = here
   contains
      subroutine not_found()
      !< The path leads nowhere.

      call error%set(HDF5_ERROR_NOT_FOUND, 'no object '//trim(path))
      endsubroutine not_found
   endsubroutine resolve

   subroutine first_name(path, name)
   !< Take the first name off a path.
   character(:), allocatable, intent(inout) :: path  !< The path; what is left of it.
   character(:), allocatable, intent(out)   :: name  !< Its first name, empty at the end.
   integer(I4P)                             :: first !< First character of the name.
   integer(I4P)                             :: last  !< Last character of the name.

   first = verify(path, '/')
   if (first == 0_I4P) then
      name = ''
      path = ''
      return
   endif
   last = index(path(first:), '/')
   if (last == 0_I4P) then
      last = len(path)
   else
      last = first + last - 2_I4P
   endif
   name = path(first:last)
   path = path(last+1:)
   endsubroutine first_name

   subroutine find_link(context, header, name, link, error)
   !< Find a link of a group by its name.
   type(hdf5_context),  intent(inout)      :: context !< The file.
   type(object_header), intent(in), target :: header  !< Header of the group.
   character(*),        intent(in)         :: name    !< Name of the link.
   type(group_link),    intent(out)        :: link    !< The link; its kind is `LINK_NONE` if there is none.
   type(hdf5_error),    intent(inout)      :: error   !< The error.
   type(byte_cursor)                       :: c       !< Reader of a message.
   integer(I8P)                            :: tree    !< Address of the B-tree.
   integer(I8P)                            :: heap    !< Address of the heap.
   integer(I4P)                            :: i       !< Counter.

   i = header%find(MESSAGE_SYMBOL_TABLE)
   if (i > 0_I4P) then
      call header%cursor(i, c)
      tree = c%get_address(context%osize)
      heap = c%get_address(context%osize)
      call find_symbol(context, tree, heap, name, link, error)
      return
   endif
   call link_info(context, header, heap, tree, error)
   if (error%failed()) return
   if (heap /= UNDEFINED_ADDRESS) then
      call find_dense(context, heap, tree, name, link, error)
      return
   endif
   do i = 1_I4P, header%messages_number
      if (header%messages(i)%kind /= MESSAGE_LINK) cycle
      call header%cursor(i, c)
      call decode_link(context, c, link, error)
      if (error%failed()) return
      if (link%name == name .and. len(link%name) == len(name)) return
   enddo
   link%kind = LINK_NONE
   endsubroutine find_link

   subroutine link_info(context, header, heap, tree, error, is_ordered, largest)
   !< Return the heap and the B-tree of the links of a group, undefined if they are in its header.
   type(hdf5_context),  intent(in)         :: context !< The file.
   type(object_header), intent(in), target :: header  !< Header of the group.
   integer(I8P),        intent(out)        :: heap    !< Address of the heap.
   integer(I8P),        intent(out)        :: tree    !< Address of the B-tree.
   type(hdf5_error),    intent(inout)      :: error   !< The error.
   logical,             intent(out), optional :: is_ordered !< The group keeps the order of creation of its links.
   integer(I8P),        intent(out), optional :: largest    !< The largest order of creation given, -1 if none.
   type(byte_cursor)                       :: c       !< Reader of the message.
   integer(I8P)                            :: version !< Its version.
   integer(I8P)                            :: flags   !< Its flags.
   integer(I4P)                            :: i       !< Index of the message.

   heap = UNDEFINED_ADDRESS
   tree = UNDEFINED_ADDRESS
   if (present(is_ordered)) is_ordered = .false.
   if (present(largest)) largest = -1_I8P
   i = header%find(MESSAGE_LINK_INFO)
   if (i == 0_I4P) return
   call header%cursor(i, c)
   version = c%get(1)
   flags = c%get(1)
   if (present(is_ordered)) is_ordered = btest(flags, 0)
   if (btest(flags, 0)) then ! the largest order of creation given
      if (present(largest)) then
         largest = c%get(8)
      else
         call c%skip(8_I8P)
      endif
   endif
   heap = c%get_address(context%osize)
   tree = c%get_address(context%osize)
   if (version /= 0_I8P .or. c%short) call error%set(HDF5_ERROR_FORMAT, 'damaged file: the links of the group at address '// &
                                                     text_of(header%address), header%address)
   endsubroutine link_info

   subroutine decode_link(context, c, link, error)
   !< Decode a link message.
   type(hdf5_context), intent(in)    :: context !< The file.
   type(byte_cursor),  intent(inout) :: c       !< Reader of the message.
   type(group_link),   intent(out)   :: link    !< The link.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   integer(I8P)                      :: version !< Version of the message.
   integer(I8P)                      :: flags   !< Its flags.
   integer(I8P)                      :: n       !< Bytes of a text.

   version = c%get(1)
   flags = c%get(1)
   link%kind = LINK_HARD
   if (btest(flags, 3)) link%kind = int(c%get(1), I4P)
   link%order = -1_I8P
   if (btest(flags, 2)) link%order = c%get(8) ! creation order
   if (btest(flags, 4)) call c%skip(1_I8P) ! character set
   n = c%get(int(ishft(1_I8P, iand(flags, 3_I8P)), I4P))
   link%name = c%get_text(n)
   link%path = ''
   if (link%kind == LINK_HARD) then
      link%address = c%get_address(context%osize)
   elseif (link%kind == LINK_SOFT) then
      n = c%get(2)
      link%path = c%get_text(n)
   elseif (link%kind == LINK_EXTERNAL) then ! its flags (0), then the name of the file and the path there, each null-ended
      n = c%get(2)
      call external_target(c%get_text(n), link)
   endif
   if (version /= 1_I8P .or. c%short) call error%set(HDF5_ERROR_FORMAT, 'damaged file: a link', c%address)
   endsubroutine decode_link

   subroutine external_target(info, link)
   !< Take the file and the path of an external link out of its information: a byte of flags, then the two, null-ended.
   character(*),     intent(in)    :: info !< The information.
   type(group_link), intent(inout) :: link !< The link.
   integer                         :: z    !< The null after the name of the file.

   link%file = ''
   link%path = ''
   if (len(info) < 2) return
   z = index(info(2:), achar(0))
   if (z == 0) then
      link%file = info(2:)
      return
   endif
   link%file = info(2:z)
   link%path = info(z+2:)
   z = index(link%path, achar(0))
   if (z > 0) link%path = link%path(1:z-1)
   endsubroutine external_target

   subroutine heap_link(context, heap, id, link, error)
   !< Decode a link kept in a fractal heap.
   type(hdf5_context), intent(inout)  :: context  !< The file.
   type(fractal_heap), intent(in)     :: heap     !< The heap.
   integer(I1P),       intent(in)     :: id(:)    !< Identifier of the link.
   type(group_link),   intent(out)    :: link     !< The link.
   type(hdf5_error),   intent(inout)  :: error    !< The error.
   integer(I1P), pointer, contiguous  :: bytes(:) !< The message.
   type(byte_cursor)                  :: c        !< Its reader.
   integer(I8P)                       :: n        !< Its bytes.

   call heap_object(context, heap, id, bytes, n, error)
   if (error%failed()) return
   c%b => bytes
   c%n = n
   c%address = heap%address
   call decode_link(context, c, link, error)
   deallocate(bytes)
   endsubroutine heap_link

   subroutine find_dense(context, heap_address, tree_address, name, link, error)
   !< Find a link in a fractal heap, by the B-tree of the hashes of the names.
   type(hdf5_context), intent(inout) :: context      !< The file.
   integer(I8P),       intent(in)    :: heap_address !< Address of the heap.
   integer(I8P),       intent(in)    :: tree_address !< Address of the B-tree.
   character(*),       intent(in)    :: name         !< Name of the link.
   type(group_link),   intent(out)   :: link         !< The link.
   type(hdf5_error),   intent(inout) :: error        !< The error.
   type(fractal_heap)                :: heap         !< The heap.
   type(btree2_tree)                 :: tree         !< The B-tree.
   integer(I1P), allocatable         :: records(:,:) !< Records with the hash of the name.
   integer(I8P)                      :: n            !< Their number.
   integer(I8P)                      :: i            !< Counter.

   call open_heap(context, heap_address, heap, error)
   call check_id_size(heap, error)
   call btree2_open(context, tree_address, 5_I4P, LINK_RECORD, tree, error)
   call btree2_with_hash(context, tree, hash_of_name(name), 0_I8P, records, n, error)
   if (error%failed()) return
   do i = 1_I8P, n
      call heap_link(context, heap, records(5:,i), link, error)
      if (error%failed()) return
      if (link%name == name .and. len(link%name) == len(name)) return
   enddo
   link%kind = LINK_NONE
   endsubroutine find_dense

   subroutine check_id_size(heap, error)
   !< Check that the identifiers of a heap of links have the size the B-tree gives them.
   type(fractal_heap), intent(in)    :: heap  !< The heap.
   type(hdf5_error),   intent(inout) :: error !< The error.

   if (error%failed()) return
   if (heap%id_size /= int(LINK_RECORD, I4P) - 4_I4P) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the fractal heap of a group', heap%address)
   endif
   endsubroutine check_id_size

   pure function hash_of_name(name) result(hash)
   !< Return the hash of a name, by which the B-trees are sorted.
   character(*), intent(in)  :: name     !< The name.
   integer(I8P)              :: hash     !< Its hash.
   integer(I1P)              :: bytes(len(name)) !< Its bytes.
   integer(I4P)              :: i        !< Counter.

   do i = 1_I4P, len(name)
      bytes(i) = to_i1p(int(ichar(name(i:i)), I8P))
   enddo
   hash = lookup3(bytes, len(name, kind=I8P))
   endfunction hash_of_name

   ! symbol tables
   function name_at(names, offset) result(name)
   !< Return the name at an offset of a local heap.
   type(byte_cursor), intent(inout) :: names  !< Reader of the heap.
   integer(I8P),      intent(in)    :: offset !< Bytes before the name.
   character(:), allocatable        :: name   !< The name.
   integer(I8P)                     :: last   !< Bytes up to its end.

   name = ''
   if (offset < 0_I8P .or. offset >= names%n) then
      names%short = .true.
      return
   endif
   last = offset
   do while (last < names%n)
      if (names%b(last+1) == 0_I1P) exit
      last = last + 1_I8P
   enddo
   if (last == names%n) names%short = .true.
   names%at = offset
   name = names%get_text(last - offset)
   endfunction name_at

   subroutine find_symbol(context, tree, heap, name, link, error)
   !< Find a link of a group of the old style.
   type(hdf5_context), intent(inout) :: context  !< The file.
   integer(I8P),       intent(in)    :: tree     !< Address of the B-tree.
   integer(I8P),       intent(in)    :: heap     !< Address of the heap of the names.
   character(*),       intent(in)    :: name     !< Name of the link.
   type(group_link),   intent(out)   :: link     !< The link.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   type(byte_cursor)                 :: names    !< Reader of the names.
   type(byte_cursor)                 :: c        !< Reader of a node.
   integer(I8P)                      :: where    !< Address of a node.
   integer(I8P)                      :: used     !< Its children, or links.
   integer(I8P)                      :: step     !< Bytes of a child and its key, or of a link.
   integer(I8P)                      :: start    !< Bytes before the first.
   integer(I8P)                      :: low, high, middle !< Bounds of the search.
   integer(I8P)                      :: key      !< Offset of a name.
   integer(I4P)                      :: level    !< Level of a node.

   link%name = ''
   call open_names(context, heap, names, error)
   where = tree
   level = -1_I4P
   step = int(context%lsize + context%osize, I8P)
   do
      call btree1_node(context, where, 0_I4P, int(context%lsize, I8P), level, c, used, error)
      if (error%failed()) return
      if (used == 0_I8P) return
      ! the child whose names end at the first key that is not before the name
      start = c%at
      low = 0_I8P
      high = used - 1_I8P
      do while (low < high)
         middle = (low + high) / 2_I8P
         c%at = start + (middle + 1_I8P) * step
         key = c%get(context%lsize)
         if (is_before(name_at(names, key), name)) then
            low = middle + 1_I8P
         else
            high = middle
         endif
      enddo
      c%at = start + low * step + context%lsize
      where = c%get_address(context%osize)
      if (level == 0_I4P) exit
      level = level - 1_I4P
   enddo
   step = 2_I8P * context%osize + 24_I8P
   call open_symbols(context, where, c, used, error)
   if (error%failed()) return
   start = c%at
   low = 0_I8P
   high = used
   do while (low < high)
      middle = (low + high) / 2_I8P
      c%at = start + middle * step
      key = c%get(context%osize)
      if (is_before(name_at(names, key), name)) then
         low = middle + 1_I8P
      else
         high = middle
      endif
   enddo
   if (low < used) then
      c%at = start + low * step
      call decode_symbol(context, c, names, link)
      if (link%name /= name .or. len(link%name) /= len(name)) link%kind = LINK_NONE
   endif
   if (c%short .or. names%short) call error%set(HDF5_ERROR_FORMAT, 'damaged file: the symbol table at address '// &
                                                text_of(tree), tree)
   endsubroutine find_symbol

   subroutine open_symbols(context, address, c, n, error)
   !< Read a node of symbols: the cursor comes back at the first one.
   type(hdf5_context), intent(inout) :: context !< The file.
   integer(I8P),       intent(in)    :: address !< Address of the node.
   type(byte_cursor),  intent(out)   :: c       !< Its reader.
   integer(I8P),       intent(out)   :: n       !< Its symbols.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   logical                           :: is_node !< It has the signature.

   n = 0_I8P
   call context%load(address, 8_I8P, c, error)
   if (error%failed()) return
   is_node = c%is_text('SNOD')
   call c%skip(2_I8P)
   n = c%get(2)
   if (.not.is_node) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: no symbols at address '//text_of(address), address)
      return
   endif
   call context%load(address, 8_I8P + n * (2_I8P * context%osize + 24_I8P), c, error)
   c%at = 8_I8P
   endsubroutine open_symbols

   subroutine decode_symbol(context, c, names, link)
   !< Decode an entry of a symbol table.
   type(hdf5_context), intent(in)    :: context !< The file.
   type(byte_cursor),  intent(inout) :: c       !< Reader of the node.
   type(byte_cursor),  intent(inout) :: names   !< Reader of the names.
   type(group_link),   intent(out)   :: link    !< The link.
   integer(I8P)                      :: offset  !< Offset of the name.
   integer(I8P)                      :: cache   !< What the last bytes hold.
   integer(I8P)                      :: value   !< Offset of the path, for a soft link.

   offset = c%get(context%osize)
   link%address = c%get_address(context%osize)
   cache = c%get(4)
   call c%skip(4_I8P)
   value = c%get(4)
   call c%skip(12_I8P)
   link%name = name_at(names, offset)
   link%path = ''
   link%kind = LINK_HARD
   if (cache == 2_I8P) then
      link%kind = LINK_SOFT
      link%path = name_at(names, value)
   endif
   endsubroutine decode_symbol

   ! listing
   subroutine link_names(context, header, names, error)
   !< Return the names of the links of a group, sorted.
   type(hdf5_context),        intent(inout)      :: context      !< The file.
   type(object_header),       intent(in), target :: header       !< Header of the group.
   character(:), allocatable, intent(out)        :: names(:)     !< The names.
   type(hdf5_error),          intent(inout)      :: error        !< The error.
   type(name_list)                               :: list         !< The names, packed.
   type(group_link)                              :: link         !< A link.
   type(byte_cursor)                             :: c            !< Reader of a message.
   type(byte_cursor)                             :: texts        !< Reader of the names of a local heap.
   type(fractal_heap)                            :: heap         !< The heap.
   type(btree2_tree)                             :: tree         !< The B-tree.
   integer(I1P), allocatable                     :: records(:,:) !< Its records.
   integer(I8P), allocatable                     :: nodes(:)     !< Nodes of symbols.
   integer(I8P)                                  :: nodes_number !< Their number.
   integer(I8P)                                  :: heap_address !< Address of the heap.
   integer(I8P)                                  :: tree_address !< Address of the B-tree.
   integer(I8P)                                  :: used         !< Symbols of a node.
   integer(I8P)                                  :: i, j         !< Counters.
   integer(I4P)                                  :: m            !< Counter.

   m = header%find(MESSAGE_SYMBOL_TABLE)
   if (m > 0_I4P) then
      call header%cursor(m, c)
      tree_address = c%get_address(context%osize)
      heap_address = c%get_address(context%osize)
      call open_names(context, heap_address, texts, error)
      if (error%failed()) return
      nodes_number = 0_I8P
      call btree1_leaves(context, tree_address, 0_I4P, int(context%lsize, I8P), -1_I4P, nodes, nodes_number, error)
      if (error%failed()) return
      do i = 1_I8P, nodes_number
         call open_symbols(context, nodes(i), c, used, error)
         if (error%failed()) return
         do j = 1_I8P, used
            call decode_symbol(context, c, texts, link)
            call add_name(list, link%name)
         enddo
         if (c%short .or. texts%short) call error%set(HDF5_ERROR_FORMAT, 'damaged file: the symbols at address '// &
                                                      text_of(nodes(i)), nodes(i))
         if (error%failed()) return
      enddo
   else
      call link_info(context, header, heap_address, tree_address, error)
      if (error%failed()) return
      if (heap_address /= UNDEFINED_ADDRESS) then
         call open_heap(context, heap_address, heap, error)
         call check_id_size(heap, error)
         call btree2_open(context, tree_address, 5_I4P, LINK_RECORD, tree, error)
         call btree2_all(context, tree, records, error)
         if (error%failed()) return
         do i = 1_I8P, size(records, dim=2, kind=I8P)
            call heap_link(context, heap, records(5:,i), link, error)
            if (error%failed()) return
            call add_name(list, link%name)
         enddo
      else
         do m = 1_I4P, header%messages_number
            if (header%messages(m)%kind /= MESSAGE_LINK) cycle
            call header%cursor(m, c)
            call decode_link(context, c, link, error)
            if (error%failed()) return
            call add_name(list, link%name)
         enddo
      endif
   endif
   call unpack_names(list, names)
   call sort_names(names)
   endsubroutine link_names

   subroutine group_links(context, header, links, error)
   !< Return the links of a group, as they are stored: hard ones with their address, soft ones with their path.
   type(hdf5_context),        intent(inout)      :: context      !< The file.
   type(object_header),       intent(in), target :: header       !< Header of the group.
   type(group_link), allocatable, intent(out)    :: links(:)     !< The links, in the order of the storage.
   type(group_link), allocatable                 :: grown(:)     !< More room for them.
   integer(I8P)                                  :: found        !< Links found.
   type(hdf5_error),          intent(inout)      :: error        !< The error.
   type(group_link)                              :: link         !< A link.
   type(byte_cursor)                             :: c            !< Reader of a message.
   type(byte_cursor)                             :: texts        !< Reader of the names of a local heap.
   type(fractal_heap)                            :: heap         !< The heap.
   type(btree2_tree)                             :: tree         !< The B-tree.
   integer(I1P), allocatable                     :: records(:,:) !< Its records.
   integer(I8P), allocatable                     :: nodes(:)     !< Nodes of symbols.
   integer(I8P)                                  :: nodes_number !< Their number.
   integer(I8P)                                  :: heap_address !< Address of the heap.
   integer(I8P)                                  :: tree_address !< Address of the B-tree.
   integer(I8P)                                  :: used         !< Symbols of a node.
   integer(I8P)                                  :: i, j         !< Counters.
   integer(I4P)                                  :: m            !< Counter.

   found = 0_I8P
   m = header%find(MESSAGE_SYMBOL_TABLE)
   if (m > 0_I4P) then
      call header%cursor(m, c)
      tree_address = c%get_address(context%osize)
      heap_address = c%get_address(context%osize)
      call open_names(context, heap_address, texts, error)
      if (error%failed()) return
      nodes_number = 0_I8P
      call btree1_leaves(context, tree_address, 0_I4P, int(context%lsize, I8P), -1_I4P, nodes, nodes_number, error)
      if (error%failed()) return
      do i = 1_I8P, nodes_number
         call open_symbols(context, nodes(i), c, used, error)
         if (error%failed()) return
         do j = 1_I8P, used
            call decode_symbol(context, c, texts, link)
            call add_link
         enddo
         if (c%short .or. texts%short) call error%set(HDF5_ERROR_FORMAT, 'damaged file: the symbols at address '// &
                                                      text_of(nodes(i)), nodes(i))
         if (error%failed()) return
      enddo
   else
      call link_info(context, header, heap_address, tree_address, error)
      if (error%failed()) return
      if (heap_address /= UNDEFINED_ADDRESS) then
         call open_heap(context, heap_address, heap, error)
         call check_id_size(heap, error)
         call btree2_open(context, tree_address, 5_I4P, LINK_RECORD, tree, error)
         call btree2_all(context, tree, records, error)
         if (error%failed()) return
         do i = 1_I8P, size(records, dim=2, kind=I8P)
            call heap_link(context, heap, records(5:,i), link, error)
            if (error%failed()) return
            call add_link
         enddo
      else
         do m = 1_I4P, header%messages_number
            if (header%messages(m)%kind /= MESSAGE_LINK) cycle
            call header%cursor(m, c)
            call decode_link(context, c, link, error)
            if (error%failed()) return
            call add_link
         enddo
      endif
   endif
   if (.not.allocated(links)) allocate(links(0))
   if (size(links, kind=I8P) > found) then ! to the links found: a copy, not links = links(1:found), that nvfortran 26.9 spoils
      allocate(grown(found))
      do i = 1_I8P, found
         grown(i)%kind = links(i)%kind
         grown(i)%address = links(i)%address
         grown(i)%name = links(i)%name
         grown(i)%path = links(i)%path
         if (allocated(links(i)%file)) grown(i)%file = links(i)%file
         grown(i)%order = links(i)%order
      enddo
      call move_alloc(from=grown, to=links)
   endif
   contains
      subroutine add_link()
      !< Keep a link.
      integer(I8P) :: k !< Counter.

      if (.not.allocated(links)) then
         allocate(links(64))
         found = 0_I8P
      endif
      if (found == size(links, kind=I8P)) then
         allocate(grown(2_I8P*found))
         do k = 1_I8P, found ! component by component: the texts have their own lengths
            grown(k)%kind = links(k)%kind
            grown(k)%address = links(k)%address
            grown(k)%name = links(k)%name
            grown(k)%path = links(k)%path
            if (allocated(links(k)%file)) grown(k)%file = links(k)%file
            grown(k)%order = links(k)%order
         enddo
         call move_alloc(from=grown, to=links)
      endif
      found = found + 1_I8P
      links(found)%kind = link%kind
      links(found)%address = link%address
      links(found)%name = link%name
      links(found)%path = link%path
      if (allocated(link%file)) links(found)%file = link%file
      links(found)%order = link%order
      endsubroutine add_link
   endsubroutine group_links

   subroutine add_name(list, name)
   !< Append a name to a list.
   type(name_list), intent(inout) :: list     !< The list.
   character(*),    intent(in)    :: name     !< The name.
   character(:), allocatable      :: text     !< More room for the names.
   integer(I8P), allocatable      :: last(:)  !< More room for their ends.
   integer(I8P)                   :: used     !< Characters in use.

   if (.not.allocated(list%last)) then
      allocate(list%last(64))
      allocate(character(1024) :: list%text)
   endif
   used = 0_I8P
   if (list%n > 0_I8P) used = list%last(list%n)
   if (list%n == size(list%last, kind=I8P)) then
      allocate(last(2_I8P*list%n))
      last(1:list%n) = list%last(1:list%n)
      call move_alloc(from=last, to=list%last)
   endif
   if (used + len(name) > len(list%text, kind=I8P)) then
      allocate(character(2_I8P*(used + len(name))) :: text)
      text(1:used) = list%text(1:used)
      call move_alloc(from=text, to=list%text)
   endif
   list%text(used+1:used+len(name)) = name
   list%n = list%n + 1_I8P
   list%last(list%n) = used + len(name)
   endsubroutine add_name

   subroutine unpack_names(list, names)
   !< Return the names of a list as an array.
   type(name_list),           intent(in)  :: list     !< The list.
   character(:), allocatable, intent(out) :: names(:) !< The names.
   integer(I8P)                           :: longest  !< Characters of the longest name.
   integer(I8P)                           :: first    !< First character of a name.
   integer(I8P)                           :: i        !< Counter.

   longest = 1_I8P
   first = 1_I8P
   do i = 1_I8P, list%n
      longest = max(longest, list%last(i) - first + 1_I8P)
      first = list%last(i) + 1_I8P
   enddo
   allocate(character(longest) :: names(list%n))
   first = 1_I8P
   do i = 1_I8P, list%n
      names(i) = list%text(first:list%last(i))
      first = list%last(i) + 1_I8P
   enddo
   endsubroutine unpack_names

   pure function is_before(a, b)
   !< Return true if a name comes before another, byte by byte.
   character(*), intent(in) :: a         !< A name.
   character(*), intent(in) :: b         !< Another.
   logical                  :: is_before !< `a` comes first.
   integer(I4P)             :: i         !< Counter.
   integer(I4P)             :: x, y      !< Codes of two characters.

   do i = 1_I4P, min(len(a), len(b))
      x = iand(ichar(a(i:i)), 255_I4P)
      y = iand(ichar(b(i:i)), 255_I4P)
      if (x == y) cycle
      is_before = x < y
      return
   enddo
   is_before = len(a) < len(b)
   endfunction is_before

   subroutine sort_names(names)
   !< Sort names, byte by byte (heapsort: no name order makes it slow).
   character(*), intent(inout) :: names(:) !< The names.
   character(len(names))       :: one      !< A name.
   integer(I8P)                :: n        !< Names left.
   integer(I8P)                :: i        !< Counter.

   n = size(names, kind=I8P)
   do i = n / 2_I8P, 1_I8P, -1_I8P
      call sift(i, n)
   enddo
   do i = n, 2_I8P, -1_I8P
      one = names(i)
      names(i) = names(1)
      names(1) = one
      call sift(1_I8P, i - 1_I8P)
   enddo
   contains
      subroutine sift(root, last)
      !< Let a name sink to its place in the heap.
      integer(I8P), intent(in) :: root  !< Where it is.
      integer(I8P), intent(in) :: last  !< Last name of the heap.
      integer(I8P)             :: at    !< Where it goes.
      integer(I8P)             :: child !< The larger of the two below.

      one = names(root)
      at = root
      do while (2_I8P * at <= last)
         child = 2_I8P * at
         if (child < last) then
            if (is_before(names(child), names(child+1))) child = child + 1_I8P
         endif
         if (.not.is_before(one, names(child))) exit
         names(at) = names(child)
         at = child
      enddo
      names(at) = one
      endsubroutine sift
   endsubroutine sort_names
endmodule hdfor_group

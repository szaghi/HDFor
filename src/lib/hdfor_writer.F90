!< HDFor, a file being written.
module hdfor_writer
!< HDFor, a file being written (HDF5 File Format Specification 3.0).
!<
!< The data go to the file as they come. The tree of groups, datasets and attributes stays in memory, and is laid out and
!< written when the file is closed or flushed: first the metadata, after the data, then the superblock at the start of the
!< file. Until then the file has no signature: a program that dies leaves a file that nobody takes for a good one.
!<
!< The layout is that of superblock 2: object headers of version 2, links in the header of a group up to `COMPACT_MAX` and in
!< a fractal heap of one block with a version 2 B-tree above it. Every block of metadata has a checksum.
use hdfor_bytes, only : byte_writer, is_host_little, swap_bytes, to_i1p, UNDEFINED_ADDRESS
use hdfor_checksum, only : lookup3
use hdfor_datatype, only : data_shape, element_type, encode_shape, encode_type
use hdfor_error, only : hdf5_error, text_of, HDF5_ERROR_ARGUMENT, HDF5_ERROR_EXISTS, HDF5_ERROR_NOT_FOUND
use hdfor_group, only : first_name, hash_of_name, is_before
use hdfor_header, only : MESSAGE_ATTRIBUTE, MESSAGE_DATASPACE, MESSAGE_DATATYPE, MESSAGE_FILL, MESSAGE_GROUP_INFO, &
                         MESSAGE_LAYOUT, MESSAGE_LINK, MESSAGE_LINK_INFO
use hdfor_signature, only : SIGNATURE
use hdfor_store, only : byte_store
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
private
public :: hdf5_writer

integer(I4P), parameter :: NAME_MAX    = 1024_I4P  !< Longest name, characters.
integer(I4P), parameter :: COMPACT_MAX = 8_I4P     !< Most links in the header of a group.
integer(I8P), parameter :: MESSAGE_MAX = 65535_I8P !< Most bytes of a message.
integer(I8P), parameter :: SUPERBLOCK  = 48_I8P    !< Bytes of the superblock.
integer(I8P), parameter :: RECORD      = 11_I8P    !< Bytes of a record of the B-tree: hash and identifier.
integer(I8P), parameter :: NODE_MIN    = 512_I8P   !< Bytes of the smallest node of a B-tree.
integer(I8P), parameter :: NODE_MAX    = 65536_I8P !< Bytes of the largest node.
integer(I8P), parameter :: HEAP_MAX    = 2147483648_I8P !< Bytes of the largest heap block the HDF5 library reads.
integer(I4P), parameter :: LEVELS_MAX  = 8_I4P     !< Most levels of a B-tree: more records than any heap holds.

type :: writer_node
   !< A group or a dataset.
   character(:), allocatable :: name                !< Its name.
   integer(I4P)              :: parent = 0_I4P      !< The group that holds it.
   integer(I4P)              :: next = 0_I4P        !< The next object of the same group.
   integer(I4P)              :: first = 0_I4P       !< The first object it holds.
   integer(I4P)              :: last = 0_I4P        !< The last object it holds.
   integer(I4P)              :: links = 0_I4P       !< Objects it holds.
   logical                   :: is_group = .true.   !< It is a group.
   type(element_type)        :: element             !< What an element of the dataset is.
   type(data_shape)          :: shape               !< Its shape.
   type(byte_writer)         :: layout              !< Message that tells where its data are.
   integer(I4P)              :: attributes_number = 0_I4P !< Its attributes.
   type(byte_writer)         :: attributes          !< Their messages, one after the other.
   character(:), allocatable :: attribute_names     !< Their names, each between zeros.
   integer(I8P)              :: address = UNDEFINED_ADDRESS !< Address of its header.
endtype writer_node

type :: hdf5_writer
   !< A file being written.
   class(byte_store), allocatable :: store       !< The bytes of the file.
   integer(I8P)                   :: n = 0_I8P   !< Bytes of the file in use.
   integer(I4P)                   :: nodes_number = 0_I4P !< Groups and datasets.
   type(writer_node), allocatable :: nodes(:)    !< The groups and datasets, a group before what it holds.
   integer(I4P), allocatable      :: table(:)    !< Hash table of the nodes, by parent and name.
   contains
      procedure, pass(self) :: add_group   !< Add a group, and those above it.
      procedure, pass(self) :: find        !< Find an object.
      procedure, pass(self) :: finish      !< Write the metadata and the superblock.
      procedure, pass(self) :: start       !< Start an empty file.
      procedure, pass(self), private :: add_attribute !< Add an attribute to an object.
      procedure, pass(self), private :: add_dataset   !< Add a dataset.
      procedure, pass(self), private :: add_node      !< Add an object to a group.
      procedure, pass(self), private :: child         !< Find an object of a group.
      procedure, pass(self), private :: slot_of       !< Return the place of an object in the table.
      procedure, pass(self) :: write_I1P => writer_write_I1P !< Write a dataset or an attribute, kind I1P.
      procedure, pass(self) :: write_I2P => writer_write_I2P !< Write a dataset or an attribute, kind I2P.
      procedure, pass(self) :: write_I4P => writer_write_I4P !< Write a dataset or an attribute, kind I4P.
      procedure, pass(self) :: write_I8P => writer_write_I8P !< Write a dataset or an attribute, kind I8P.
      procedure, pass(self) :: write_R4P => writer_write_R4P !< Write a dataset or an attribute, kind R4P.
      procedure, pass(self) :: write_R8P => writer_write_R8P !< Write a dataset or an attribute, kind R8P.
      procedure, pass(self) :: write_text => writer_write_text !< Write a dataset or an attribute of text.
endtype hdf5_writer
contains
   ! the tree
   subroutine start(self)
   !< Start an empty file: a root group, and room for the superblock.
   class(hdf5_writer), intent(inout) :: self !< The file.

   if (allocated(self%nodes)) deallocate(self%nodes)
   if (allocated(self%table)) deallocate(self%table)
   allocate(self%nodes(64))
   allocate(self%table(0:255))
   self%table = 0_I4P
   self%nodes_number = 1_I4P
   self%nodes(1)%name = ''
   self%nodes(1)%attribute_names = achar(0)
   self%n = SUPERBLOCK
   endsubroutine start

   function slot_of(self, parent, name) result(slot)
   !< Return where an object is in the table, or where it would go.
   class(hdf5_writer), intent(in) :: self   !< The file.
   integer(I4P),       intent(in) :: parent !< The group.
   character(*),       intent(in) :: name   !< Name of the object.
   integer(I8P)                   :: slot   !< Its place.
   integer(I8P)                   :: mask   !< Places less one: a power of 2 less one.
   integer(I4P)                   :: i      !< The object at a place.

   mask = size(self%table, kind=I8P) - 1_I8P
   slot = iand(hash_of_name(name) + 40503_I8P * int(parent, I8P), mask)
   do
      i = self%table(slot)
      if (i == 0_I4P) return
      if (self%nodes(i)%parent == parent) then
         if (len(self%nodes(i)%name) == len(name)) then
            if (self%nodes(i)%name == name) return
         endif
      endif
      slot = iand(slot + 1_I8P, mask)
   enddo
   endfunction slot_of

   function child(self, parent, name)
   !< Find an object of a group; return 0 if there is none.
   class(hdf5_writer), intent(in) :: self   !< The file.
   integer(I4P),       intent(in) :: parent !< The group.
   character(*),       intent(in) :: name   !< Name of the object.
   integer(I4P)                   :: child  !< The object.

   child = self%table(self%slot_of(parent, name))
   endfunction child

   subroutine add_node(self, parent, name, i, error)
   !< Add an object to a group.
   class(hdf5_writer), intent(inout) :: self     !< The file.
   integer(I4P),       intent(in)    :: parent   !< The group.
   character(*),       intent(in)    :: name     !< Name of the object.
   integer(I4P),       intent(out)   :: i        !< The object.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   type(writer_node), allocatable    :: grown(:) !< More room for the objects.
   integer(I4P)                      :: j        !< Counter.

   i = 0_I4P
   if (len(name) > NAME_MAX .or. name == '.') then
      call error%set(HDF5_ERROR_ARGUMENT, 'a name of '//text_of(len(name, kind=I8P))//' characters: '//name)
      return
   endif
   if (self%nodes_number == size(self%nodes)) then
      allocate(grown(2*size(self%nodes)))
      do j = 1_I4P, self%nodes_number
         grown(j) = self%nodes(j)
      enddo
      call move_alloc(from=grown, to=self%nodes)
   endif
   i = self%nodes_number + 1_I4P
   self%nodes_number = i
   self%nodes(i)%name = name
   self%nodes(i)%parent = parent
   self%nodes(i)%attribute_names = achar(0)
   if (2_I4P * self%nodes_number > size(self%table)) then
      j = 4_I4P * size(self%table)
      deallocate(self%table)
      allocate(self%table(0:j-1))
      self%table = 0_I4P
      do j = 2_I4P, self%nodes_number
         self%table(self%slot_of(self%nodes(j)%parent, self%nodes(j)%name)) = j
      enddo
   else
      self%table(self%slot_of(parent, name)) = i
   endif
   if (self%nodes(parent)%first == 0_I4P) then
      self%nodes(parent)%first = i
   else
      self%nodes(self%nodes(parent)%last)%next = i
   endif
   self%nodes(parent)%last = i
   self%nodes(parent)%links = self%nodes(parent)%links + 1_I4P
   endsubroutine add_node

   function find(self, path) result(i)
   !< Find an object by its path; return 0 if there is none.
   class(hdf5_writer), intent(in) :: self !< The file.
   character(*),       intent(in) :: path !< The path.
   integer(I4P)                   :: i    !< The object.
   character(:), allocatable      :: left !< What is left of the path.
   character(:), allocatable      :: name !< Its first name.

   i = 1_I4P
   left = trim(path)
   do while (i > 0_I4P)
      call first_name(left, name)
      if (len(name) == 0) exit
      if (name /= '.') i = self%child(i, name)
   enddo
   endfunction find

   subroutine add_group(self, path, error)
   !< Add a group, and those above it. It is not an error if it exists.
   class(hdf5_writer), intent(inout) :: self  !< The file.
   character(*),       intent(in)    :: path  !< Path of the group.
   type(hdf5_error),   intent(inout) :: error !< The error.
   integer(I4P)                      :: i     !< The group.

   i = 0_I4P
   call make_groups(self, trim(path), .true., i, error)
   endsubroutine add_group

   subroutine make_groups(self, path, is_whole, i, error, last)
   !< Follow a path from the root, adding the groups that are not there.
   class(hdf5_writer),        intent(inout)         :: self     !< The file.
   character(*),              intent(in)            :: path     !< The path.
   logical,                   intent(in)            :: is_whole !< The last name is a group too.
   integer(I4P),              intent(out)           :: i        !< The last group.
   type(hdf5_error),          intent(inout)         :: error    !< The error.
   character(:), allocatable, intent(out), optional :: last     !< The last name, if it is not a group.
   character(:), allocatable                        :: left     !< What is left of the path.
   character(:), allocatable                        :: name     !< A name.
   character(:), allocatable                        :: next     !< The name after it.
   integer(I4P)                                     :: below    !< An object of the group.

   i = 1_I4P
   left = path
   call first_name(left, name)
   do while (len(name) > 0)
      call first_name(left, next)
      if (len(next) == 0 .and. .not.is_whole) then
         if (present(last)) last = name
         return
      endif
      if (name /= '.') then
         below = self%child(i, name)
         if (below == 0_I4P) then
            call self%add_node(i, name, below, error)
            if (error%failed()) return
         elseif (.not.self%nodes(below)%is_group) then
            call error%set(HDF5_ERROR_EXISTS, 'a dataset, not a group: '//name//' of '//path)
            return
         endif
         i = below
      endif
      name = next
   enddo
   if (present(last)) last = ''
   endsubroutine make_groups

   subroutine add_dataset(self, path, element, shape_, address, error)
   !< Add a dataset and reserve the place of its data, one piece aligned to 8 bytes.
   class(hdf5_writer), intent(inout) :: self    !< The file.
   character(*),       intent(in)    :: path    !< Path of the dataset.
   type(element_type), intent(in)    :: element !< What an element is.
   type(data_shape),   intent(in)    :: shape_  !< Its shape.
   integer(I8P),       intent(out)   :: address !< Address of the data.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   character(:), allocatable         :: name    !< Name of the dataset.
   integer(I8P)                      :: n       !< Bytes of the data.
   integer(I4P)                      :: parent  !< Its group.
   integer(I4P)                      :: i       !< The dataset.

   address = UNDEFINED_ADDRESS
   call make_groups(self, trim(path), .false., parent, error, name)
   if (error%failed()) return
   if (len(name) == 0) then
      call error%set(HDF5_ERROR_ARGUMENT, 'a dataset without a name')
      return
   endif
   if (self%child(parent, name) > 0_I4P) then
      call error%set(HDF5_ERROR_EXISTS, 'there is already '//trim(path))
      return
   endif
   call self%add_node(parent, name, i, error)
   if (error%failed()) return
   n = shape_%n * element%n
   if (n > 0_I8P) then
      address = (self%n + 7_I8P) / 8_I8P * 8_I8P
      self%n = address + n
   endif
   self%nodes(i)%is_group = .false.
   self%nodes(i)%element = element
   self%nodes(i)%shape = shape_
   call self%nodes(i)%layout%put(3_I8P, 1) ! version
   call self%nodes(i)%layout%put(1_I8P, 1) ! contiguous
   call self%nodes(i)%layout%put(address, 8)
   call self%nodes(i)%layout%put(n, 8)
   endsubroutine add_dataset

   subroutine add_attribute(self, path, name, element, shape_, bytes, error)
   !< Add an attribute to an object.
   class(hdf5_writer), intent(inout) :: self     !< The file.
   character(*),       intent(in)    :: path     !< Path of the object.
   character(*),       intent(in)    :: name     !< Name of the attribute.
   type(element_type), intent(in)    :: element  !< What an element is.
   type(data_shape),   intent(in)    :: shape_   !< Its shape.
   integer(I1P),       intent(in)    :: bytes(:) !< Its data.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   type(byte_writer)                 :: kind     !< Message of the kind.
   type(byte_writer)                 :: space    !< Message of the shape.
   integer(I8P)                      :: n        !< Bytes of the message.
   integer(I4P)                      :: i        !< The object.

   i = self%find(path)
   if (i == 0_I4P) then
      call error%set(HDF5_ERROR_NOT_FOUND, 'no object '//trim(path))
      return
   endif
   if (len_trim(name) == 0 .or. len_trim(name) > NAME_MAX) then
      call error%set(HDF5_ERROR_ARGUMENT, 'an attribute with a name of '//text_of(len_trim(name, kind=I8P))//' characters')
      return
   endif
   if (index(self%nodes(i)%attribute_names, achar(0)//trim(name)//achar(0)) > 0) then
      call error%set(HDF5_ERROR_EXISTS, 'there is already the attribute '//trim(name)//' of '//trim(path))
      return
   endif
   call encode_type(kind, element)
   call encode_shape(space, shape_)
   n = 10_I8P + len_trim(name, kind=I8P) + kind%n + space%n + size(bytes, kind=I8P)
   if (n > MESSAGE_MAX) then
      call error%set(HDF5_ERROR_ARGUMENT, 'the attribute '//trim(name)//' takes '//text_of(n)//' bytes, more than '// &
                     text_of(MESSAGE_MAX))
      return
   endif
   associate(node => self%nodes(i))
      node%attributes_number = node%attributes_number + 1_I4P
      node%attribute_names = node%attribute_names//trim(name)//achar(0)
      call put_head(node%attributes, MESSAGE_ATTRIBUTE, n, 0_I8P)
      call node%attributes%put(3_I8P, 1)                             ! version
      call node%attributes%put(0_I8P, 1)
      call node%attributes%put(len_trim(name, kind=I8P) + 1_I8P, 2)
      call node%attributes%put(kind%n, 2)
      call node%attributes%put(space%n, 2)
      call node%attributes%put(character_set(trim(name)), 1)
      call node%attributes%put_text(trim(name)//achar(0))
      call node%attributes%put_bytes(kind%b, kind%n)
      call node%attributes%put_bytes(space%b, space%n)
      call node%attributes%put_bytes(bytes, size(bytes, kind=I8P))
   endassociate
   endsubroutine add_attribute

   ! the metadata
   subroutine finish(self, error)
   !< Write the metadata after the data, then the superblock.
   class(hdf5_writer), intent(inout) :: self  !< The file.
   type(hdf5_error),   intent(inout) :: error !< The error.
   type(byte_writer)                 :: w     !< The metadata.
   type(byte_writer)                 :: s     !< The superblock.
   integer(I8P)                      :: base  !< Address of the metadata.
   integer(I4P)                      :: i     !< Counter.

   if (error%failed()) return
   base = (self%n + 7_I8P) / 8_I8P * 8_I8P
   do i = self%nodes_number, 1_I4P, -1_I4P ! what a group holds comes before it
      if (self%nodes(i)%is_group) then
         call put_group(self, i, w, base, error)
      else
         call put_dataset(self%nodes(i), w, base)
      endif
      if (error%failed()) return
   enddo
   call self%store%write_I1P(base, w%b, w%n, error)
   self%n = base + w%n
   call self%store%flush(error) ! the superblock must never be there without what it leads to
   call s%put_bytes(SIGNATURE, 8_I8P)
   call s%put(2_I8P, 1)                  ! version
   call s%put(8_I8P, 1)                  ! bytes of an address
   call s%put(8_I8P, 1)                  ! bytes of a length
   call s%put(0_I8P, 1)
   call s%put(0_I8P, 8)                  ! base address
   call s%put(UNDEFINED_ADDRESS, 8)      ! no extension
   call s%put(self%n, 8)                 ! end of the file
   call s%put(self%nodes(1)%address, 8)  ! root group
   call s%put(lookup3(s%b, s%n), 4)
   call self%store%write_I1P(0_I8P, s%b, s%n, error)
   call self%store%flush(error)
   endsubroutine finish

   subroutine put_head(w, kind, n, flags)
   !< Append the head of a message of an object header.
   type(byte_writer), intent(inout) :: w     !< The metadata.
   integer(I4P),      intent(in)    :: kind  !< What the message is.
   integer(I8P),      intent(in)    :: n     !< Its bytes.
   integer(I8P),      intent(in)    :: flags !< Its flags.

   call w%put(int(kind, I8P), 1)
   call w%put(n, 2)
   call w%put(flags, 1)
   endsubroutine put_head

   subroutine put_header(node, messages, w, base)
   !< Append an object header: the messages given, then the attributes.
   type(writer_node), intent(inout) :: node     !< The object; it gets its address.
   type(byte_writer), intent(in)    :: messages !< The messages.
   type(byte_writer), intent(inout) :: w        !< The metadata.
   integer(I8P),      intent(in)    :: base     !< Address of the metadata.
   integer(I8P)                     :: n        !< Bytes of the messages.
   integer(I8P)                     :: first    !< Bytes before the header.
   integer(I8P)                     :: flags    !< Flags of the header.
   integer(I4P)                     :: wide     !< Bytes of the size.

   n = messages%n + node%attributes%n
   first = w%n
   node%address = base + first
   flags = 0_I8P
   if (n > 255_I8P) flags = 1_I8P
   if (n > 65535_I8P) flags = 2_I8P
   wide = int(ishft(1_I8P, flags), I4P)
   if (node%attributes_number > 8_I4P) flags = ior(flags, 16_I8P)
   call w%put_text('OHDR')
   call w%put(2_I8P, 1)
   call w%put(flags, 1)
   if (node%attributes_number > 8_I4P) then ! more attributes in a header than usual: the header says how many it may hold
      call w%put(int(min(65535_I4P, node%attributes_number), I8P), 2)
      call w%put(6_I8P, 2)
   endif
   call w%put(n, wide)
   call w%put_bytes(messages%b, messages%n)
   if (node%attributes%n > 0_I8P) call w%put_bytes(node%attributes%b, node%attributes%n)
   call seal(w, first)
   endsubroutine put_header

   subroutine seal(w, first)
   !< Append the checksum of what was appended after the first bytes.
   type(byte_writer), intent(inout) :: w     !< The metadata.
   integer(I8P),      intent(in)    :: first !< Bytes before the block.

   call w%put(lookup3(w%b(first+1:w%n), w%n - first), 4)
   endsubroutine seal

   subroutine put_dataset(node, w, base)
   !< Append the header of a dataset.
   type(writer_node), intent(inout) :: node !< The dataset.
   type(byte_writer), intent(inout) :: w    !< The metadata.
   integer(I8P),      intent(in)    :: base !< Address of the metadata.
   type(byte_writer)                :: m    !< The messages.
   type(byte_writer)                :: part !< A message.

   call encode_shape(part, node%shape)
   call put_head(m, MESSAGE_DATASPACE, part%n, 0_I8P)
   call m%put_bytes(part%b, part%n)
   part%n = 0_I8P
   call encode_type(part, node%element)
   call put_head(m, MESSAGE_DATATYPE, part%n, 1_I8P)
   call m%put_bytes(part%b, part%n)
   call put_head(m, MESSAGE_FILL, 2_I8P, 1_I8P)
   call m%put(3_I8P, 1)  ! version
   call m%put(10_I8P, 1) ! storage allocated late, fill value written if set; none is
   call put_head(m, MESSAGE_LAYOUT, node%layout%n, 0_I8P)
   call m%put_bytes(node%layout%b, node%layout%n)
   call put_header(node, m, w, base)
   endsubroutine put_dataset

   subroutine put_group(self, i, w, base, error)
   !< Append the header of a group, and its heap and B-tree if it holds many objects.
   class(hdf5_writer), intent(inout) :: self  !< The file.
   integer(I4P),       intent(in)    :: i     !< The group.
   type(byte_writer),  intent(inout) :: w     !< The metadata.
   integer(I8P),       intent(in)    :: base  !< Address of the metadata.
   type(hdf5_error),   intent(inout) :: error !< The error.
   type(byte_writer)                 :: m     !< The messages.
   type(byte_writer)                 :: link  !< A link.
   integer(I8P)                      :: heap  !< Address of the heap.
   integer(I8P)                      :: tree  !< Address of the B-tree.
   integer(I4P)                      :: j     !< An object of the group.

   heap = UNDEFINED_ADDRESS
   tree = UNDEFINED_ADDRESS
   if (self%nodes(i)%links > COMPACT_MAX) call put_links(self, i, w, base, heap, tree, error)
   if (error%failed()) return
   call put_head(m, MESSAGE_LINK_INFO, 18_I8P, 0_I8P)
   call m%put(0_I8P, 1) ! version
   call m%put(0_I8P, 1) ! the order of creation is not kept
   call m%put(heap, 8)
   call m%put(tree, 8)
   call put_head(m, MESSAGE_GROUP_INFO, 2_I8P, 1_I8P)
   call m%put(0_I8P, 2)
   if (self%nodes(i)%links <= COMPACT_MAX) then
      j = self%nodes(i)%first
      do while (j > 0_I4P)
         link%n = 0_I8P
         call put_link(link, self%nodes(j))
         call put_head(m, MESSAGE_LINK, link%n, 0_I8P)
         call m%put_bytes(link%b, link%n)
         j = self%nodes(j)%next
      enddo
   endif
   call put_header(self%nodes(i), m, w, base)
   endsubroutine put_group

   subroutine put_link(w, node)
   !< Append the message of a link to an object.
   type(byte_writer), intent(inout) :: w    !< The message.
   type(writer_node), intent(in)    :: node !< The object.
   integer(I8P)                     :: n    !< Bytes of the name.
   integer(I8P)                     :: utf8 !< 1 if the name is not ASCII.
   integer(I8P)                     :: wide !< 1 if the number of bytes takes two.

   n = len(node%name, kind=I8P)
   utf8 = character_set(node%name)
   wide = merge(1_I8P, 0_I8P, n > 255_I8P)
   call w%put(1_I8P, 1)                  ! version
   call w%put(wide + 16_I8P * utf8, 1)   ! a hard link
   if (utf8 == 1_I8P) call w%put(utf8, 1)
   call w%put(n, int(1_I8P + wide, I4P))
   call w%put_text(node%name)
   call w%put(node%address, 8)
   endsubroutine put_link

   pure function character_set(name) result(code)
   !< Return the code of the characters of a name: 0 for ASCII, 1 for UTF-8.
   character(*), intent(in) :: name !< The name.
   integer(I8P)             :: code !< The code.
   integer(I4P)             :: i    !< Counter.

   code = 0_I8P
   do i = 1_I4P, len(name)
      if (iand(ichar(name(i:i)), 255_I4P) > 127_I4P) code = 1_I8P
   enddo
   endfunction character_set

   subroutine put_links(self, group, w, base, heap_address, tree_address, error)
   !< Append the links of a group as a fractal heap of one block and a B-tree of the hashes of the names.
   class(hdf5_writer), intent(inout) :: self         !< The file.
   integer(I4P),       intent(in)    :: group        !< The group.
   type(byte_writer),  intent(inout) :: w            !< The metadata.
   integer(I8P),       intent(in)    :: base         !< Address of the metadata.
   integer(I8P),       intent(out)   :: heap_address !< Address of the heap.
   integer(I8P),       intent(out)   :: tree_address !< Address of the B-tree.
   type(hdf5_error),   intent(inout) :: error        !< The error.
   integer(I8P), parameter           :: HEAD = 17_I8P !< Bytes of the block before its checksum.
   integer(I8P), parameter           :: HEAP_HEADER = 142_I8P !< Bytes of the header before its checksum.
   integer(I8P), allocatable         :: hash(:)      !< Hash of each name.
   integer(I8P), allocatable         :: offset(:)    !< Offset of each link in the heap.
   integer(I8P), allocatable         :: bytes(:)     !< Bytes of each link.
   integer(I4P), allocatable         :: node(:)      !< The objects.
   integer(I4P), allocatable         :: order(:)     !< The links by hash.
   integer(I8P)                      :: n            !< Links.
   integer(I8P)                      :: size_        !< Bytes of the block.
   integer(I8P)                      :: first        !< Bytes before a structure.
   integer(I8P)                      :: i            !< Counter.
   integer(I4P)                      :: j            !< An object.

   n = self%nodes(group)%links
   allocate(hash(n), offset(n), bytes(n), node(n), order(n))
   size_ = HEAD + 4_I8P
   j = self%nodes(group)%first
   do i = 1_I8P, n
      node(i) = j
      order(i) = int(i, I4P)
      hash(i) = hash_of_name(self%nodes(j)%name)
      size_ = size_ + 14_I8P + len(self%nodes(j)%name)
      j = self%nodes(j)%next
   enddo
   i = 4096_I8P
   do while (i < size_)
      i = 2_I8P * i
   enddo
   size_ = i
   if (size_ > HEAP_MAX) then
      call error%set(HDF5_ERROR_ARGUMENT, 'a group with too many names for one heap: '//text_of(n))
      return
   endif
   ! the header of the heap
   heap_address = base + w%n
   first = w%n
   call w%put_text('FRHP')
   call w%put(0_I8P, 1)
   call w%put(RECORD - 4_I8P, 2)            ! bytes of an identifier
   call w%put(0_I8P, 2)                     ! no filters
   call w%put(2_I8P, 1)                     ! the blocks have checksums
   call w%put(4096_I8P, 4)                  ! largest object
   call w%put(0_I8P, 8)                     ! no objects outside the blocks
   call w%put(UNDEFINED_ADDRESS, 8)
   call w%put(0_I8P, 8)                     ! free space: none is kept track of
   call w%put(UNDEFINED_ADDRESS, 8)
   call w%put(size_, 8)                     ! space of the blocks
   call w%put(size_, 8)                     ! allocated
   call w%put(size_, 8)                     ! where the next block would start
   call w%put(n, 8)                         ! objects
   call w%pad(w%n + 32_I8P)                 ! huge and tiny objects: none
   call w%put(4_I8P, 2)                     ! blocks of a row
   call w%put(size_, 8)                     ! bytes of the first block
   call w%put(max(NODE_MAX, size_), 8)      ! bytes of the largest block
   call w%put(32_I8P, 2)                    ! bits of an offset
   call w%put(1_I8P, 2)
   call w%put(heap_address + HEAP_HEADER + 4_I8P, 8)
   call w%put(0_I8P, 2)                     ! the first block holds objects
   call seal(w, first)
   ! its block
   first = w%n
   call w%put_text('FHDB')
   call w%put(0_I8P, 1)
   call w%put(heap_address, 8)
   call w%put(0_I8P, 4)                     ! offset of the block
   call w%put(0_I8P, 4)                     ! the checksum, for now
   do i = 1_I8P, n
      offset(i) = w%n - first
      call put_link(w, self%nodes(node(i)))
      bytes(i) = w%n - first - offset(i)
   enddo
   call w%pad(first + size_)
   call w%patch(first + HEAD, lookup3(w%b(first+1:w%n), size_), 4)
   ! the B-tree
   call sort_links(self, node, hash, order)
   call put_tree(w, base, hash, offset, bytes, order, tree_address)
   endsubroutine put_links

   subroutine sort_links(self, node, hash, order)
   !< Sort links by the hash of the name, then by the name (heapsort).
   class(hdf5_writer), intent(in)    :: self     !< The file.
   integer(I4P),       intent(in)    :: node(:)  !< The objects.
   integer(I8P),       intent(in)    :: hash(:)  !< The hashes.
   integer(I4P),       intent(inout) :: order(:) !< The links, sorted.
   integer(I4P)                      :: one      !< A link.
   integer(I8P)                      :: i        !< Counter.

   do i = size(order, kind=I8P) / 2_I8P, 1_I8P, -1_I8P
      call sift(i, size(order, kind=I8P))
   enddo
   do i = size(order, kind=I8P), 2_I8P, -1_I8P
      one = order(i)
      order(i) = order(1)
      order(1) = one
      call sift(1_I8P, i - 1_I8P)
   enddo
   contains
      function comes_before(a, b)
      !< Return true if a link comes before another.
      integer(I4P), intent(in) :: a            !< A link.
      integer(I4P), intent(in) :: b            !< Another.
      logical                  :: comes_before !< The first comes before.

      if (hash(a) /= hash(b)) then
         comes_before = hash(a) < hash(b)
      else
         comes_before = is_before(self%nodes(node(a))%name, self%nodes(node(b))%name)
      endif
      endfunction comes_before

      subroutine sift(root, last)
      !< Let a link sink to its place in the heap.
      integer(I8P), intent(in) :: root  !< Where it is.
      integer(I8P), intent(in) :: last  !< Last link of the heap.
      integer(I4P)             :: moved !< The link.
      integer(I8P)             :: at    !< Where it goes.
      integer(I8P)             :: below !< The larger of the two below.

      moved = order(root)
      at = root
      do while (2_I8P * at <= last)
         below = 2_I8P * at
         if (below < last) then
            if (comes_before(order(below), order(below+1))) below = below + 1_I8P
         endif
         if (.not.comes_before(moved, order(below))) exit
         order(at) = order(below)
         at = below
      enddo
      order(at) = moved
      endsubroutine sift
   endsubroutine sort_links

   subroutine put_tree(w, base, hash, offset, bytes, order, address)
   !< Append the version 2 B-tree of the links of a group.
   type(byte_writer), intent(inout) :: w         !< The metadata.
   integer(I8P),      intent(in)    :: base      !< Address of the metadata.
   integer(I8P),      intent(in)    :: hash(:)   !< Hash of each name.
   integer(I8P),      intent(in)    :: offset(:) !< Offset of each link in the heap.
   integer(I8P),      intent(in)    :: bytes(:)  !< Bytes of each link.
   integer(I4P),      intent(in)    :: order(:)  !< The links by hash.
   integer(I8P),      intent(out)   :: address   !< Address of the B-tree.
   integer(I8P)                     :: n         !< Links.
   integer(I8P)                     :: node_size !< Bytes of a node.
   integer(I8P)                     :: capacity(0:LEVELS_MAX) !< Most records of a subtree, by level.
   integer(I4P)                     :: total_size(0:LEVELS_MAX) !< Bytes of its number of records.
   integer(I4P)                     :: count_size !< Bytes of a node's number of records.
   integer(I8P)                     :: pointer_  !< Bytes of a pointer to a node.
   integer(I8P)                     :: most      !< Most records of a node.
   integer(I8P)                     :: root      !< Address of the first node.
   integer(I8P)                     :: held      !< Its records.
   integer(I8P)                     :: first     !< Bytes before a structure.
   integer(I4P)                     :: depth     !< Levels above the leaves.

   n = size(order, kind=I8P)
   node_size = NODE_MIN
   do while (node_size < NODE_MAX .and. (node_size - 10_I8P) / RECORD < n)
      node_size = 2_I8P * node_size
   enddo
   most = (node_size - 10_I8P) / RECORD
   capacity(0) = most
   count_size = bytes_for(most)
   total_size(0) = 0_I4P
   depth = 0_I4P
   do while (capacity(depth) < n)
      pointer_ = 8_I8P + count_size + total_size(depth)
      depth = depth + 1_I4P
      most = (node_size - 10_I8P - pointer_) / (RECORD + pointer_)
      capacity(depth) = (most + 1_I8P) * capacity(depth-1) + most
      total_size(depth) = bytes_for(capacity(depth))
   enddo
   call put_node(1_I8P, n, depth, root, held)
   address = base + w%n
   first = w%n
   call w%put_text('BTHD')
   call w%put(0_I8P, 1)
   call w%put(5_I8P, 1)        ! names of links
   call w%put(node_size, 4)
   call w%put(RECORD, 2)
   call w%put(int(depth, I8P), 2)
   call w%put(100_I8P, 1)      ! when a node splits, per cent
   call w%put(40_I8P, 1)       ! when nodes merge
   call w%put(root, 8)
   call w%put(held, 2)
   call w%put(n, 8)
   call seal(w, first)
   contains
      recursive subroutine put_node(low, high, level, where, records)
      !< Append a node with the links from `low` to `high`, after what is below it.
      integer(I8P), intent(in)  :: low        !< First link.
      integer(I8P), intent(in)  :: high       !< Last link.
      integer(I4P), intent(in)  :: level      !< Level of the node.
      integer(I8P), intent(out) :: where      !< Address of the node.
      integer(I8P), intent(out) :: records    !< Its records.
      integer(I8P), allocatable :: below(:,:) !< Address, records and links of each child.
      integer(I8P), allocatable :: own(:)     !< Links of this node.
      integer(I8P)              :: children   !< Children.
      integer(I8P)              :: left       !< Links left for the children.
      integer(I8P)              :: at         !< Next link.
      integer(I8P)              :: here       !< Bytes before the node.
      integer(I8P)              :: k          !< Counter.

      if (level == 0_I4P) then
         records = high - low + 1_I8P
         allocate(own(records))
         do k = 1_I8P, records
            own(k) = low + k - 1_I8P
         enddo
      else
         children = (high - low + 1_I8P + capacity(level-1) + 1_I8P) / (capacity(level-1) + 1_I8P)
         records = children - 1_I8P
         allocate(own(records), below(3,children))
         at = low
         do k = 1_I8P, children
            ! the links left, less one between each two children left, in equal parts
            left = high - at + 1_I8P - (children - k)
            below(3,k) = left / (children - k + 1_I8P)
            call put_node(at, at + below(3,k) - 1_I8P, level - 1_I4P, below(1,k), below(2,k))
            at = at + below(3,k)
            if (k < children) own(k) = at
            at = at + 1_I8P
         enddo
      endif
      here = w%n
      where = base + here
      if (level == 0_I4P) then
         call w%put_text('BTLF')
      else
         call w%put_text('BTIN')
      endif
      call w%put(0_I8P, 1)
      call w%put(5_I8P, 1)
      do k = 1_I8P, records
         call w%put(hash(order(own(k))), 4)
         call w%put(0_I8P, 1)                     ! an object in a block of the heap
         call w%put(offset(order(own(k))), 4)
         call w%put(bytes(order(own(k))), 2)
      enddo
      if (level > 0_I4P) then
         do k = 1_I8P, children
            call w%put(below(1,k), 8)
            call w%put(below(2,k), count_size)
            if (level > 1_I4P) call w%put(below(3,k), total_size(level-1))
         enddo
      endif
      call seal(w, here)
      call w%pad(here + node_size)
      endsubroutine put_node
   endsubroutine put_tree

   pure function bytes_for(n)
   !< Return the bytes that hold the numbers up to `n`.
   integer(I8P), intent(in) :: n         !< The largest number.
   integer(I4P)             :: bytes_for !< Bytes.

   bytes_for = (63_I4P - leadz(max(1_I8P, n))) / 8_I4P + 1_I4P
   endfunction bytes_for

   ! the data
   subroutine writer_write_text(self, path, shape_, x, error, attribute)
   !< Write a dataset, or an attribute, of text: fixed length, padded with blanks.
   class(hdf5_writer), intent(inout)        :: self      !< The file.
   character(*),       intent(in)           :: path      !< Path of the object.
   type(data_shape),   intent(in)           :: shape_    !< Shape of the texts.
   character(*),       intent(in)           :: x(:)      !< The texts.
   type(hdf5_error),   intent(inout)        :: error     !< The error.
   character(*),       intent(in), optional :: attribute !< Name of the attribute.
   type(element_type)                       :: element   !< What an element is.
   integer(I1P), allocatable                :: bytes(:)  !< The bytes of the texts.
   integer(I8P)                             :: address   !< Address of the data.
   integer(I8P)                             :: i, j      !< Counters.

   if (error%failed()) return
   element%name = 'text'
   element%n = max(1_I8P, len(x, kind=I8P)) ! HDF5 has no text of no characters
   allocate(bytes(element%n*shape_%n))
   bytes = 32_I1P
   do j = 1_I8P, shape_%n
      do i = 1_I8P, len(x, kind=I8P)
         bytes((j-1)*element%n+i) = to_i1p(int(iand(ichar(x(j)(i:i)), 255), I8P))
      enddo
   enddo
   if (present(attribute)) then
      call self%add_attribute(path, attribute, element, shape_, bytes, error)
   else
      call self%add_dataset(path, element, shape_, address, error)
      call self%store%write_I1P(address, bytes, size(bytes, kind=I8P), error)
   endif
   endsubroutine writer_write_text
#define KIND_NAME 'I1P'
#define VARTYPE integer(I1P)
#define WRITER_WRITE writer_write_I1P
#define STORE_WRITE write_I1P
#include "hdfor_writer_values.INC"
#define KIND_NAME 'I2P'
#define VARTYPE integer(I2P)
#define WRITER_WRITE writer_write_I2P
#define STORE_WRITE write_I2P
#include "hdfor_writer_values.INC"
#define KIND_NAME 'I4P'
#define VARTYPE integer(I4P)
#define WRITER_WRITE writer_write_I4P
#define STORE_WRITE write_I4P
#include "hdfor_writer_values.INC"
#define KIND_NAME 'I8P'
#define VARTYPE integer(I8P)
#define WRITER_WRITE writer_write_I8P
#define STORE_WRITE write_I8P
#include "hdfor_writer_values.INC"
#define KIND_NAME 'R4P'
#define VARTYPE real(R4P)
#define WRITER_WRITE writer_write_R4P
#define STORE_WRITE write_R4P
#include "hdfor_writer_values.INC"
#define KIND_NAME 'R8P'
#define VARTYPE real(R8P)
#define WRITER_WRITE writer_write_R8P
#define STORE_WRITE write_R8P
#include "hdfor_writer_values.INC"
endmodule hdfor_writer

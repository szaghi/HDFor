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
use hdfor_bytes, only : byte_cursor, byte_writer, is_host_little, swap_bytes, to_i1p, UNDEFINED_ADDRESS
use hdfor_checksum, only : lookup3
use hdfor_datatype, only : data_shape, element_type, encode_shape, encode_type, RANK_MAX
use hdfor_error, only : hdf5_error, text_of, HDF5_ERROR_ARGUMENT, HDF5_ERROR_EXISTS, HDF5_ERROR_KIND, HDF5_ERROR_NOT_FOUND, &
                        HDF5_ERROR_IO, HDF5_ERROR_SHAPE, HDF5_ERROR_STATE, HDF5_ERROR_UNSUPPORTED
use hdfor_filter, only : apply_filters, decode_filters, encode_filters, filter_pipeline, undo_filters
use hdfor_group, only : first_name, hash_of_name, is_before
use hdfor_header, only : MESSAGE_ATTRIBUTE, MESSAGE_DATASPACE, MESSAGE_DATATYPE, MESSAGE_FILL, MESSAGE_FILTERS, &
                         MESSAGE_ATTRIBUTE_INFO, MESSAGE_GROUP_INFO, MESSAGE_LAYOUT, MESSAGE_LINK, MESSAGE_LINK_INFO, &
                         MESSAGE_CONTINUATION
use hdfor_signature, only : SIGNATURE
use hdfor_selection, only : data_box, BOX_RANK_MAX
use hdfor_store, only : byte_store
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
use, intrinsic :: iso_c_binding, only : c_associated, c_f_pointer, c_loc, c_ptr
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
integer(I8P), parameter :: CHUNK_BYTES = 1048576_I8P !< Most bytes of a chunk, unless an element is larger.
integer(I8P), parameter :: GROWING_CHUNK_BYTES = 65536_I8P !< The same for a dataset of one rank that grows: each flush writes a
                                                           !< copy of its chunks filled in part, so they are kept small. A
                                                           !< shared one holds no chunk: it takes CHUNK_BYTES, and its index,
                                                           !< written again at each flush, stays small.
integer(I4P), parameter, public :: SHARED_OWNER = -1_I4P !< The owner of a dataset that every rank writes, each its part.
integer(I4P), parameter :: CHILDREN    = 64_I4P    !< Most children of a node of the B-tree of the chunks: the format's default.
integer(I4P), parameter :: LEVELS_MAX  = 8_I4P     !< Most levels of a B-tree: more records than any heap holds.

type :: chunk_plan
   !< How a dataset is divided in chunks: along one dimension, the slower ones one by one, the faster ones whole. The elements
   !< of a chunk are then next to each other in the array.
   integer(I4P)              :: rank = 0_I4P           !< Rank of the dataset.
   integer(I8P)              :: dims(RANK_MAX) = 1_I8P !< Dimensions of a chunk, the fastest first.
   integer(I4P)              :: split = 1_I4P          !< The dimension divided.
   integer(I8P)              :: n = 0_I8P              !< Chunks.
   integer(I8P)              :: row = 1_I8P            !< Elements of the dimensions before it.
   integer(I8P)              :: parts = 1_I8P          !< Parts of the dimension divided.
   integer(I8P)              :: elements = 1_I8P       !< Elements of a chunk.
   integer(I8P), allocatable :: address(:)             !< Address of each chunk.
   integer(I8P), allocatable :: bytes(:)               !< Its bytes in the file.
   integer(I8P), allocatable :: mask(:)                !< Filters left out for it.
endtype chunk_plan

type :: held_chunk
   !< A chunk of a declared dataset, compressed, kept until it is placed: allocated to its size, nothing more. While boxes fill it,
   !< it is kept as it is, with a mark for each element written; it is compressed when its last element is.
   integer(I1P), allocatable :: b(:)        !< Its bytes, compressed.
   integer(I1P), allocatable :: raw(:)      !< Its bytes, while boxes fill it.
   integer(I1P), allocatable :: got(:)      !< 1 for each element written, while boxes fill it.
   integer(I8P)              :: filled = 0_I8P !< Elements written.
   integer(I8P)              :: need = 0_I8P   !< Elements of the chunk in the dataset, at its largest.
   logical                   :: is_final = .false. !< Complete: compressed, and not to be written again.
   logical                   :: is_dirty = .false. !< Filled in part, and changed since it last went to the file.
endtype held_chunk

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
   type(byte_writer)         :: filters             !< Message of its filters, empty if it has none.
   type(byte_writer)         :: attributes          !< Their messages, one after the other.
   character(:), allocatable :: attribute_names     !< Their names, each between zeros.
   integer(I8P)              :: address = UNDEFINED_ADDRESS !< Address of its header.
   ! a dataset declared: added first, its data written later, by one rank
   logical                   :: is_declared = .false. !< Its data are written after it is added.
   logical                   :: is_written = .false.  !< Its data are written.
   logical                   :: is_boxed = .false.    !< Some of its data are written by boxes.
   logical                   :: grows = .false.       !< It can grow: its last dimension, while the file is open.
   ! an object of a file opened to change it: there before, rewritten only if it changes
   logical                   :: is_kept = .false.     !< It is in the file: its header is at `address`.
   logical                   :: is_changed = .false.  !< It is in the file and changes: it gets a new header.
   logical                   :: is_loaded = .false.   !< Its header was read: its messages, and the links of a group.
   integer(I4P)              :: link_kind = 0_I4P     !< 0, a hard link to it; 1, a soft link, to `link_path`; 64, an
                                                      !< external link, to `link_path` of `link_file`.
   character(:), allocatable :: link_path             !< The path of a soft link.
   character(:), allocatable :: link_file             !< The file of an external link.
   type(byte_writer)         :: kept                  !< Its messages that go as they are into its new header.
   integer(I8P)              :: order = 0_I8P         !< Links of its group made before it: its order of creation.
   integer(I8P)              :: next_order = 0_I8P    !< The order of creation of the next link of a group.
   logical                   :: is_ordered = .false.  !< A group that keeps the order its links are made in: its new groups too.
   logical                   :: is_taken = .false.    !< Its attributes were taken with the others: they can change.
   integer(I4P)              :: owner = 0_I4P         !< The rank that writes its data.
   integer(I8P)              :: data = UNDEFINED_ADDRESS !< Address of its data, if they are in one piece.
   integer(I4P)              :: level = 0_I4P         !< Level of compression; 0, in one piece.
   integer(I4P)              :: bits = 0_I4P          !< n-bit (5) or scale-offset (6) before deflate; 0, none (6.4).
   logical                   :: is_gone = .false.     !< Deleted, or held by a group deleted: no header is written (6.1).
   logical                   :: is_anchored = .false. !< Written, in a file read while it is written: it keeps its address.
   integer(I8P)              :: first_bytes = 0_I8P   !< Bytes of the first block of its header, as last laid out new.
   type(byte_writer)         :: extra                 !< Messages of its header, encoded by its maker, with their heads:
                                                      !< the list of the other files of its data (6.5).
   integer(I4P)              :: bits_value = 0_I4P    !< Its parameter: bits kept, or decimal digits of reals.
   integer(I4P)              :: chunked = 0_I4P       !< Its chunks: the place of their plan in `chunks` of the file; 0 if it is
                                                      !< not in chunks (held apart: 360 bytes a record, szaghi/HDFor#4 5.7).
   ! an object there before keeps its address when it changes: its first block, rewritten in place, leads to its new messages
   integer(I4P)              :: anchor_version = 0_I4P !< Version of its header there before (1, 2); 0, none.
   integer(I8P)              :: anchor = 0_I8P        !< Bytes of its first block there before.
   integer(I8P)              :: hard_links = 1_I8P    !< Hard links to it, as a header of version 1 tells them.
   type(byte_writer)         :: anchored              !< That first block, rewritten, until it is written at `address`.
endtype writer_node

type :: chunk_part
   !< The chunks of a dataset in chunks, apart from its record: the objects not in chunks do not carry them.
   type(chunk_plan)              :: plan    !< Its chunks, until they are placed.
   type(held_chunk), allocatable :: held(:) !< Its chunks, compressed, until they are placed.
endtype chunk_part

type :: address_fixup
   !< A place of the file that holds the address of an object, written when the object has its place: a reference.
   integer(I8P)              :: at = 0_I8P !< The place.
   character(:), allocatable :: target     !< Path of the object.
endtype address_fixup

type :: scale_entry
   !< A dataset attached to a dimension scale, by one of its dimensions: an entry of the REFERENCE_LIST of the scale.
   character(:), allocatable :: scale                       !< Path of the scale.
   character(:), allocatable :: dataset                     !< Path of the dataset; blank if kept by its address.
   integer(I8P)              :: address = UNDEFINED_ADDRESS !< Address of a dataset there before that no path names.
   integer(I8P)              :: dim = 0_I8P                 !< Its dimension, the slowest 0.
   logical                   :: is_new = .true.             !< Kept since the last commit.
endtype scale_entry

type :: hdf5_writer
   !< A file being written.
   class(byte_store), allocatable :: store       !< The bytes of the file.
   integer(I8P)                   :: n = 0_I8P   !< Bytes of the file in use.
   integer(I4P)                   :: nodes_number = 0_I4P !< Groups and datasets.
   type(writer_node), allocatable :: nodes(:)    !< The groups and datasets, a group before what it holds.
   integer(I4P)                   :: chunks_number = 0_I4P !< Datasets in chunks.
   type(chunk_part), allocatable  :: chunks(:)   !< Their chunks (`writer_node%chunked`).
   integer(I4P), allocatable      :: table(:)    !< Hash table of the nodes, by parent and name.
   logical                        :: is_broken = .false. !< A declaration was refused, or a write failed while writing.
   logical                        :: is_abandoned = .false. !< The program gave the file up, on this rank.
   integer(I8P)                   :: extension = UNDEFINED_ADDRESS !< The extension of the superblock of a file changed.
   logical                        :: is_adopting = .false. !< Objects there before are being added to the tree.
   logical                        :: is_moved = .false.    !< An object was moved: the layout follows the groups (6.1).
   logical                        :: is_swmr = .false.     !< Read by others while written (6.2): superblock 3, every object
                                                           !< keeps its address after its first commit.
   integer(I8P)                   :: mark = 0_I8P !< Hash of what was declared so far: groups, datasets, attributes.
   type(address_fixup), allocatable :: fixups(:) !< The places that hold the addresses of objects: references.
   integer(I4P)                   :: fixups_number = 0_I4P !< Places in use.
   type(scale_entry), allocatable :: entries(:) !< The datasets attached to scales: their REFERENCE_LIST (one rank).
   integer(I4P)                   :: entries_number = 0_I4P !< Entries in use.
   contains
      procedure, pass(self) :: add_group   !< Add a group, and those above it.
      procedure, pass(self) :: add_link    !< Add a soft link, and the groups above it.
      procedure, pass(self) :: add_copy    !< Add a dataset copied, its messages as they are.
      procedure, pass(self) :: put_chunk_tree !< Write the B-tree of chunks anywhere in a dataset, after the end.
      procedure, pass(self) :: shared_idle !< Join a collective write of a shared dataset with nothing to write.
      procedure, pass(self) :: is_shared   !< Return true if a dataset is shared by the ranks.
      procedure, pass(self) :: commit      !< Agree with the other ranks, then write the metadata and the superblock.
      procedure, pass(self) :: declare     !< Add a dataset whose data are written later, by one rank.
      procedure, pass(self) :: put_texts   !< Put texts of variable length in the global heap.
      procedure, pass(self) :: append_texts !< Append texts of variable length to a dataset of them that grows.
      procedure, pass(self) :: put_objects !< Put objects of variable length in the global heap: sequences, references.
      procedure, pass(self) :: add_fixup   !< Keep a place that holds the address of an object, written at every commit.
      procedure, pass(self) :: add_scale_entry !< Keep that a dataset is attached to a scale: its REFERENCE_LIST.
      procedure, pass(self) :: add_elsewhere !< Add a dataset whose data are elsewhere: its layout and messages given.
      procedure, pass(self) :: remove_node !< Delete the link to an object, and what it holds.
      procedure, pass(self) :: move_node   !< Move the link to an object to another path.
      procedure, pass(self) :: rename_attribute !< Rename an attribute of an object.
      procedure, pass(self) :: put_block   !< Put a block after the end of the file: a heap of names.
      procedure, pass(self) :: scale_entries !< Return the datasets attached to a scale so far.
      procedure, pass(self), private :: build_reference_lists !< Write again the REFERENCE_LIST of the scales, before the layout.
      procedure, pass(self), private :: patch_reference_lists !< Put the addresses in the REFERENCE_LIST of the scales laid out.
      procedure, pass(self) :: extend      !< Make a dataset that grows larger: its last dimension.
      procedure, pass(self) :: find        !< Find an object.
      procedure, pass(self) :: finish      !< Write the metadata and the superblock.
      procedure, pass(self) :: start       !< Start an empty file.
      procedure, pass(self) :: start_from  !< Start from a file that exists, to change it.
      procedure, pass(self) :: adopt       !< Add to the tree an object there before.
      procedure, pass(self) :: keep        !< Keep the messages of an object there before, for its new header.
      procedure, pass(self) :: mark_changed !< Mark an object there before, and those above it, as changed.
      procedure, pass(self) :: take        !< Take the attributes of an object there before, to change them.
      procedure, pass(self) :: delete_attribute !< Delete an attribute of an object.
      procedure, pass(self) :: adopt_growth !< Make a dataset there before one that grows, its chunks as they are.
      procedure, pass(self) :: open_chunk  !< Open again the last chunk of a dataset there before, filled in part.
      procedure, pass(self)          :: add_attribute !< Add an attribute to an object (also of hdfor_file: dimension scales).
      procedure, pass(self), private :: add_dataset   !< Add a dataset.
      procedure, pass(self), private :: check_declared !< Check a write into a declared dataset.
      procedure, pass(self), private :: check_box     !< Check a write of a box into a declared dataset.
      procedure, pass(self), private :: chunk_need    !< Return the elements of a chunk in the dataset, at its largest.
      procedure, pass(self), private :: hold_chunk    !< Keep a compressed chunk until it is placed.
      procedure, pass(self), private :: note          !< Add a record to the hash of what was declared.
      procedure, pass(self), private :: settle        !< Place the chunks that wait.
      procedure, pass(self), private :: end_chunks    !< Write the index of the chunks of a dataset.
      procedure, pass(self), private :: put_chunk     !< Write a chunk.
      procedure, pass(self), private :: start_chunks  !< Add a dataset in chunks.
      procedure, pass(self), private :: add_node      !< Add an object to a group.
      procedure, pass(self)          :: child         !< Find an object of a group.
      procedure, pass(self), private :: slot_of       !< Return the place of an object in the table.
      procedure, pass(self) :: write_I1P => writer_write_I1P !< Write a dataset or an attribute, kind I1P.
      procedure, pass(self) :: write_I2P => writer_write_I2P !< Write a dataset or an attribute, kind I2P.
      procedure, pass(self) :: write_I4P => writer_write_I4P !< Write a dataset or an attribute, kind I4P.
      procedure, pass(self) :: write_I8P => writer_write_I8P !< Write a dataset or an attribute, kind I8P.
      procedure, pass(self) :: write_R4P => writer_write_R4P !< Write a dataset or an attribute, kind R4P.
      procedure, pass(self) :: write_R8P => writer_write_R8P !< Write a dataset or an attribute, kind R8P.
      procedure, pass(self) :: write_text => writer_write_text !< Write a dataset or an attribute of text.
      procedure, pass(self) :: write_elements !< Write a dataset or an attribute of elements given as bytes, their type given.
      procedure, pass(self) :: box_I1P => writer_box_I1P !< Write a box of a declared dataset, kind I1P.
      procedure, pass(self) :: box_I2P => writer_box_I2P !< Write a box of a declared dataset, kind I2P.
      procedure, pass(self) :: box_I4P => writer_box_I4P !< Write a box of a declared dataset, kind I4P.
      procedure, pass(self) :: box_I8P => writer_box_I8P !< Write a box of a declared dataset, kind I8P.
      procedure, pass(self) :: box_R4P => writer_box_R4P !< Write a box of a declared dataset, kind R4P.
      procedure, pass(self) :: box_R8P => writer_box_R8P !< Write a box of a declared dataset, kind R8P.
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
   self%is_broken = .false.
   self%is_abandoned = .false. ! a file given up before, by the same object, is not this one
   self%mark = 0_I8P
   ! nothing of a file written before by the same object: its references were put, at their places, into this one
   self%fixups_number = 0_I4P
   self%entries_number = 0_I4P
   self%chunks_number = 0_I4P
   if (allocated(self%chunks)) deallocate(self%chunks) ! their chunks held, if any, with them
   self%extension = UNDEFINED_ADDRESS
   self%is_adopting = .false.
   self%is_moved = .false.
   endsubroutine start

   subroutine start_from(self, root, end_, extension)
   !< Start from a file that exists: its root group is there, and what is written goes after its end.
   class(hdf5_writer), intent(inout) :: self      !< The file.
   integer(I8P),       intent(in)    :: root      !< Address of the header of its root group.
   integer(I8P),       intent(in)    :: end_      !< Its bytes.
   integer(I8P),       intent(in)    :: extension !< Address of the extension of its superblock.

   call self%start
   self%nodes(1)%is_kept = .true.
   self%nodes(1)%address = root
   self%n = end_
   self%extension = extension
   endsubroutine start_from

   subroutine adopt(self, parent, name, kind, address, path, i, error, order)
   !< Add to the tree a link of a group there before: a hard one to an object, or a soft one to a path. Nothing changes.
   class(hdf5_writer), intent(inout) :: self    !< The file.
   integer(I4P),       intent(in)    :: parent  !< The group.
   character(*),       intent(in)    :: name    !< Name of the link.
   integer(I4P),       intent(in)    :: kind    !< 0, hard; 1, soft.
   integer(I8P),       intent(in)    :: address !< Address of the object, if hard.
   character(*),       intent(in)    :: path    !< The path, if soft.
   integer(I4P),       intent(out)   :: i       !< The object.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   integer(I8P),       intent(in), optional :: order !< Its order of creation, if its group keeps it.

   self%is_adopting = .true.
   call self%add_node(parent, name, i, error)
   self%is_adopting = .false.
   if (error%failed()) return
   associate(node => self%nodes(i))
      node%is_group = .false. ! until its header is read
      node%is_kept = .true.
      node%address = address
      node%link_kind = kind
      node%link_path = path
      node%attribute_names = achar(0)
   endassociate
   if (present(order)) then
      if (order >= 0_I8P) then
         self%nodes(i)%order = order
         self%nodes(parent)%next_order = max(self%nodes(parent)%next_order, order + 1_I8P)
      endif
   endif
   endsubroutine adopt

   subroutine keep(self, i, messages, is_group, is_ordered, next_order, version, first, links)
   !< Keep the messages of an object there before, those that its new header has as they are, and what it is.
   class(hdf5_writer), intent(inout) :: self     !< The file.
   integer(I4P),       intent(in)    :: i        !< The object.
   type(byte_writer),  intent(in)    :: messages !< The messages, each with its head as in a header of version 2.
   logical,            intent(in)    :: is_group !< It is a group.
   logical,            intent(in), optional :: is_ordered !< A group that keeps the order of creation of its links.
   integer(I8P),       intent(in), optional :: next_order !< The order of creation its next link gets.
   integer(I4P),       intent(in), optional :: version !< Version of its header (1, 2): it keeps its address when it changes.
   integer(I8P),       intent(in), optional :: first   !< Bytes of the first block of its header.
   integer(I8P),       intent(in), optional :: links   !< Hard links to it (a header of version 1).

   self%nodes(i)%kept = messages
   if (present(is_ordered)) self%nodes(i)%is_ordered = is_ordered
   if (present(next_order)) self%nodes(i)%next_order = max(self%nodes(i)%next_order, next_order)
   self%nodes(i)%is_group = is_group
   self%nodes(i)%is_loaded = .true.
   if (present(version) .and. present(first)) then
      self%nodes(i)%anchor_version = version
      self%nodes(i)%anchor = first
   endif
   if (present(links)) self%nodes(i)%hard_links = max(links, 1_I8P)
   endsubroutine keep

   subroutine take(self, i, messages, names)
   !< Take the attributes of an object there before with the others (they are then in its header, compact), out of the messages
   !< kept as they are, so that they can be added to, replaced and deleted.
   class(hdf5_writer), intent(inout) :: self     !< The file.
   integer(I4P),       intent(in)    :: i        !< The object.
   type(byte_writer),  intent(in)    :: messages !< Its attribute messages, with their heads.
   character(*),       intent(in)    :: names    !< Their names, each after a zero and followed by one.
   type(byte_writer)                 :: others   !< The messages kept that are not attributes.
   integer(I8P)                      :: at, n    !< A message: bytes before it, its bytes.
   integer(I4P)                      :: kind     !< What it is.

   at = 0_I8P
   do while (at < self%nodes(i)%kept%n)
      kind = int(iand(int(self%nodes(i)%kept%b(at+1), I4P), 255_I4P), I4P)
      n = iand(int(self%nodes(i)%kept%b(at+2), I8P), 255_I8P) + 256_I8P * iand(int(self%nodes(i)%kept%b(at+3), I8P), 255_I8P)
      if (kind /= MESSAGE_ATTRIBUTE .and. kind /= MESSAGE_ATTRIBUTE_INFO) &
         call others%put_bytes(self%nodes(i)%kept%b(at+1:at+4+n), 4_I8P + n)
      at = at + 4_I8P + n
   enddo
   self%nodes(i)%kept = others
   self%nodes(i)%attributes = messages
   self%nodes(i)%attribute_names = names
   self%nodes(i)%is_taken = .true.
   endsubroutine take

   subroutine delete_attribute(self, path, name, error)
   !< Delete an attribute of an object: of one there before, it was taken first.
   class(hdf5_writer), intent(inout) :: self    !< The file.
   character(*),       intent(in)    :: path    !< Path of the object.
   character(*),       intent(in)    :: name    !< Name of the attribute.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   type(byte_writer)                 :: others  !< The attribute messages left.
   integer(I8P)                      :: at, n   !< A message: bytes before it, its bytes.
   integer(I8P)                      :: first   !< Bytes of its body before the name.
   integer(I8P)                      :: length  !< Bytes of the name, its zero included.
   integer(I4P)                      :: i       !< The object.
   character(:), allocatable         :: left    !< The names of the attributes left.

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
   at = 0_I8P
   associate(a => self%nodes(i)%attributes)
      do while (at < a%n)
         n = iand(int(a%b(at+2), I8P), 255_I8P) + 256_I8P * iand(int(a%b(at+3), I8P), 255_I8P)
         first = merge(9_I8P, 8_I8P, a%b(at+5) == 3_I1P) ! the body: version 3 has the character set before the name
         length = iand(int(a%b(at+7), I8P), 255_I8P) + 256_I8P * iand(int(a%b(at+8), I8P), 255_I8P)
         if (.not.is_named()) call others%put_bytes(a%b(at+1:at+4+n), 4_I8P + n)
         at = at + 4_I8P + n
      enddo
   endassociate
   self%nodes(i)%attributes = others
   at = index(self%nodes(i)%attribute_names, achar(0)//trim(name)//achar(0))
   ! the names left built apart, then assigned: nvfortran 26.9 assigns a component from an expression of itself wrong here
   left = self%nodes(i)%attribute_names(1:at)//self%nodes(i)%attribute_names(at+len_trim(name)+2:)
   call move_alloc(from=left, to=self%nodes(i)%attribute_names)
   call self%mark_changed(i)
   contains
      logical function is_named()
      !< Return true if the message at hand is that of the attribute.
      integer(I8P) :: k !< Counter.

      is_named = length - 1_I8P == len_trim(name, kind=I8P)
      if (.not.is_named) return
      do k = 1_I8P, length - 1_I8P
         if (achar(iand(int(self%nodes(i)%attributes%b(at+4+first+k), I4P), 255_I4P)) /= name(k:k)) then
            is_named = .false.
            return
         endif
      enddo
      endfunction is_named
   endsubroutine delete_attribute

   subroutine adopt_growth(self, i, element, shape_, chunk_dims, level, first, address, bytes, mask, edge, error, shared)
   !< Make a dataset there before one that grows, declared, its chunks where they are. Its chunks must be laid out as HDFor lays
   !< them out (the dimensions before one whole, those after it of one element); `edge` returns the last chunk along the last
   !< dimension if it is filled in part (0 if none): it must be opened again, with `open_chunk`.
   class(hdf5_writer), intent(inout) :: self          !< The file.
   integer(I4P),       intent(in)    :: i             !< The dataset.
   type(element_type), intent(in)    :: element       !< What an element is.
   type(data_shape),   intent(in)    :: shape_        !< Its shape, with what it can grow to.
   integer(I8P),       intent(in)    :: chunk_dims(:) !< Dimensions of a chunk.
   integer(I4P),       intent(in)    :: level         !< Level of compression; 0, no filters.
   integer(I8P),       intent(in)    :: first(:,:)    !< Elements before each chunk in the file, each way.
   integer(I8P),       intent(in)    :: address(:)    !< Their addresses.
   integer(I8P),       intent(in)    :: bytes(:)      !< Their bytes.
   integer(I8P),       intent(in)    :: mask(:)       !< Their filters left out.
   integer(I8P),       intent(out)   :: edge          !< The last chunk if filled in part, 0 if none.
   type(hdf5_error),   intent(inout) :: error         !< The error.
   logical,            intent(in)    :: shared        !< A file of several ranks: the dataset is shared by them.
   type(byte_writer)                 :: others        !< The messages kept, but the shape and the layout.
   integer(I8P)                      :: o, stride, c, at, n !< Counters.
   integer(I4P)                      :: r, k, m, kind !< Rank, dimension divided, counters.

   edge = 0_I8P
   r = shape_%rank
   k = r
   do m = 1_I4P, r - 1_I4P
      if (chunk_dims(m) /= shape_%dims(m)) then
         k = m
         exit
      endif
   enddo
   do m = k + 1_I4P, r
      if (chunk_dims(m) /= 1_I8P) then
         call error%set(HDF5_ERROR_UNSUPPORTED, self%nodes(i)%name//' has chunks laid out as HDFor does not: it does not '// &
                        'grow yet')
         return
      endif
   enddo
   if (shared .and. level > 0_I4P) then
      call error%set(HDF5_ERROR_UNSUPPORTED, self%nodes(i)%name//' is compressed: in a file of several ranks it is shared, '// &
                     'and a shared dataset that grows is not compressed')
      return
   endif
   if (self%nodes(i)%chunked == 0_I4P) call add_chunks(self, i)
   associate(node => self%nodes(i), part => self%chunks(self%nodes(i)%chunked))
      node%element = element
      node%shape = shape_
      node%grows = .true.
      node%level = level
      part%plan%rank = r
      part%plan%split = k
      part%plan%dims = 1_I8P
      part%plan%dims(1:r) = chunk_dims(1:r)
      part%plan%row = product(shape_%dims(1:k-1))
      part%plan%elements = part%plan%row * chunk_dims(k)
      call count_chunks(part%plan, node%shape)
      allocate(part%plan%address(part%plan%n), part%plan%bytes(part%plan%n), part%plan%mask(part%plan%n))
      part%plan%address = UNDEFINED_ADDRESS
      part%plan%bytes = 0_I8P
      part%plan%mask = 0_I8P
      if (.not.shared) allocate(part%held(part%plan%n)) ! shared: written where its chunks are
      do n = 1_I8P, size(address, kind=I8P)
         o = 0_I8P
         stride = 1_I8P
         do m = k + 1_I4P, r
            o = o + first(m,n) * stride
            stride = stride * shape_%dims(m)
         enddo
         c = o * part%plan%parts + first(k,n) / chunk_dims(k) + 1_I8P
         if (c < 1_I8P .or. c > part%plan%n) cycle
         part%plan%address(c) = address(n)
         part%plan%bytes(c) = bytes(n)
         part%plan%mask(c) = mask(n)
         if (allocated(part%held)) part%held(c)%is_final = .true.
      enddo
      if (k == r .and. part%plan%n > 0_I8P .and. mod(shape_%dims(r), chunk_dims(r)) /= 0_I8P) then
         if (part%plan%address(part%plan%n) /= UNDEFINED_ADDRESS) edge = part%plan%n
      endif
      at = 0_I8P
      do while (at < node%kept%n) ! the shape and the layout are written again
         kind = iand(int(node%kept%b(at+1), I4P), 255_I4P)
         n = iand(int(node%kept%b(at+2), I8P), 255_I8P) + 256_I8P * iand(int(node%kept%b(at+3), I8P), 255_I8P)
         if (kind /= MESSAGE_DATASPACE .and. kind /= MESSAGE_LAYOUT) call others%put_bytes(node%kept%b(at+1:at+4+n), 4_I8P + n)
         at = at + 4_I8P + n
      enddo
      node%kept = others
      node%is_declared = .true.
      node%owner = 0_I4P
      if (shared) node%owner = SHARED_OWNER ! every rank writes its part
   endassociate
   call self%mark_changed(i)
   endsubroutine adopt_growth

   subroutine open_chunk(self, i, c, bytes)
   !< Open again the last chunk of a dataset there before, filled in part: its elements in the dataset are written, the others
   !< wait for those the dataset grows by.
   class(hdf5_writer), intent(inout) :: self     !< The file.
   integer(I4P),       intent(in)    :: i        !< The dataset.
   integer(I8P),       intent(in)    :: c        !< The chunk.
   integer(I1P),       intent(in)    :: bytes(:) !< Its data, without filters.
   integer(I8P)                      :: first    !< Elements of the dataset before it.
   integer(I8P)                      :: held     !< Its elements in the dataset.

   associate(node => self%nodes(i), part => self%chunks(self%nodes(i)%chunked))
      call chunk_place(part%plan, node%shape%dims(1:node%shape%rank), c, first, held)
      allocate(part%held(c)%raw(part%plan%elements * node%element%n), part%held(c)%got(part%plan%elements))
      part%held(c)%raw = 0_I1P
      part%held(c)%raw(1:min(size(bytes, kind=I8P), size(part%held(c)%raw, kind=I8P))) = &
         bytes(1:min(size(bytes, kind=I8P), size(part%held(c)%raw, kind=I8P)))
      part%held(c)%got = 0_I1P
      part%held(c)%got(1:held) = 1_I1P
      part%held(c)%filled = held
      part%held(c)%is_final = .false.
      part%held(c)%is_dirty = .false.
   endassociate
   call self%chunk_need(i, c, self%chunks(self%nodes(i)%chunked)%held(c)%need)
   endsubroutine open_chunk

   subroutine mark_changed(self, i)
   !< Mark an object there before as changed, and the groups above it: their headers say where it is, and it moves.
   class(hdf5_writer), intent(inout) :: self !< The file.
   integer(I4P),       intent(in)    :: i    !< The object.
   integer(I4P)                      :: j    !< Counter.

   j = i
   do while (j > 0_I4P)
      if (self%nodes(j)%is_kept) self%nodes(j)%is_changed = .true.
      j = self%nodes(j)%parent
   enddo
   endsubroutine mark_changed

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
   if (.not.self%is_adopting) call self%mark_changed(parent) ! a group there before gets a link: it changes
   self%nodes(i)%order = self%nodes(parent)%next_order
   self%nodes(parent)%next_order = self%nodes(parent)%next_order + 1_I8P
   self%nodes(i)%is_ordered = self%nodes(parent)%is_ordered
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

   subroutine add_group(self, path, error, track_order)
   !< Add a group, and those above it. It is not an error if it exists. With `track_order`, the group (the last of the path)
   !< keeps the order its links are made in, or not; a group that exists must already be so.
   class(hdf5_writer), intent(inout)        :: self        !< The file.
   character(*),       intent(in)           :: path        !< Path of the group.
   type(hdf5_error),   intent(inout)        :: error       !< The error.
   logical,            intent(in), optional :: track_order !< The group keeps the order its links are made in.
   integer(I4P)                             :: i           !< The group.
   integer(I4P)                             :: before      !< Objects before the call.
   type(byte_writer)                        :: record      !< What is added, for the hash.

   i = 0_I4P
   before = self%nodes_number
   call make_groups(self, trim(path), .true., i, error)
   if (error%failed()) return
   if (present(track_order)) then
      if (i > before) then ! made now
         self%nodes(i)%is_ordered = track_order
      elseif (self%nodes(i)%is_ordered .neqv. track_order) then
         call error%set(HDF5_ERROR_EXISTS, 'the group '//trim(path)//' exists, and '// &
                        trim(merge('keeps   ', 'does not', self%nodes(i)%is_ordered))//' keep the order of its links')
         return
      endif
   endif
   call record%put(1_I8P, 1)
   call record%put_text(trim(path))
   if (present(track_order)) call record%put(merge(2_I8P, 1_I8P, track_order), 1)
   call self%note(record)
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

   subroutine add_dataset(self, path, element, shape_, i, error)
   !< Add a dataset; where its data are is told later.
   class(hdf5_writer), intent(inout) :: self    !< The file.
   character(*),       intent(in)    :: path    !< Path of the dataset.
   type(element_type), intent(in)    :: element !< What an element is.
   type(data_shape),   intent(in)    :: shape_  !< Its shape.
   integer(I4P),       intent(out)   :: i       !< The dataset.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   character(:), allocatable         :: name    !< Name of the dataset.
   integer(I4P)                      :: parent  !< Its group.

   i = 0_I4P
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
   self%nodes(i)%is_group = .false.
   self%nodes(i)%element = element
   self%nodes(i)%shape = shape_
   endsubroutine add_dataset

   subroutine add_link(self, path, target, error, file)
   !< Add a soft link: a name that stands for a path, which need not lead anywhere yet; with `file`, an external link, to the
   !< path in that file. The groups above it are made.
   class(hdf5_writer), intent(inout)        :: self   !< The file.
   character(*),       intent(in)           :: path   !< Path of the link.
   character(*),       intent(in)           :: target !< The path it stands for.
   type(hdf5_error),   intent(inout)        :: error  !< The error.
   character(*),       intent(in), optional :: file   !< The file of an external link.
   character(:), allocatable         :: name   !< Name of the link.
   integer(I4P)                      :: parent !< Its group.
   integer(I4P)                      :: i      !< The link.
   type(byte_writer)                 :: record !< What is added, for the hash.

   call make_groups(self, trim(path), .false., parent, error, name)
   if (error%failed()) return
   if (len(name) == 0 .or. len_trim(target) == 0) then
      call error%set(HDF5_ERROR_ARGUMENT, 'a link without a name, or to no path: '//trim(path))
      return
   endif
   if (len_trim(target) > 65535) then
      call error%set(HDF5_ERROR_ARGUMENT, 'the path of a soft link is longer than 65535 characters')
      return
   endif
   if (present(file)) then
      if (len_trim(file) == 0 .or. len_trim(file) + len_trim(target) + 3 > 65535) then
         call error%set(HDF5_ERROR_ARGUMENT, 'an external link to no file, or of a file and path longer than 65532 characters')
         return
      endif
   endif
   if (self%child(parent, name) > 0_I4P) then
      call error%set(HDF5_ERROR_EXISTS, 'there is already '//trim(path))
      return
   endif
   call self%add_node(parent, name, i, error)
   if (error%failed()) return
   self%nodes(i)%is_group = .false.
   self%nodes(i)%link_kind = 1_I4P
   self%nodes(i)%link_path = trim(target)
   if (present(file)) then
      self%nodes(i)%link_kind = 64_I4P
      self%nodes(i)%link_file = trim(file)
   endif
   self%nodes(i)%attribute_names = achar(0)
   call record%put(4_I8P, 1)
   call record%put_text(trim(path)//achar(0)//trim(target))
   if (present(file)) call record%put_text(achar(0)//trim(file))
   call self%note(record)
   endsubroutine add_link

   subroutine add_copy(self, path, messages, attributes, names, error)
   !< Add a dataset copied from another: its messages as they are (its layout too, written for the copy of the data), and its
   !< attributes, compact. The groups above it are made.
   class(hdf5_writer), intent(inout) :: self       !< The file.
   character(*),       intent(in)    :: path       !< Path of the copy.
   type(byte_writer),  intent(in)    :: messages   !< Its messages, each with its head as in a header of version 2.
   type(byte_writer),  intent(in)    :: attributes !< Its attribute messages, with their heads.
   character(*),       intent(in)    :: names      !< Their names, each after a zero and followed by one.
   type(hdf5_error),   intent(inout) :: error      !< The error.
   character(:), allocatable         :: name       !< Name of the copy.
   integer(I4P)                      :: parent     !< Its group.
   integer(I4P)                      :: i          !< The copy.
   type(byte_writer)                 :: record     !< What is added, for the hash.

   call make_groups(self, trim(path), .false., parent, error, name)
   if (error%failed()) return
   if (len(name) == 0) then
      call error%set(HDF5_ERROR_ARGUMENT, 'a copy without a name')
      return
   endif
   if (self%child(parent, name) > 0_I4P) then
      call error%set(HDF5_ERROR_EXISTS, 'there is already '//trim(path))
      return
   endif
   call self%add_node(parent, name, i, error)
   if (error%failed()) return
   associate(node => self%nodes(i)) ! written as an object there before that changed: its messages, then its attributes
      node%is_group = .false.
      node%is_kept = .true.
      node%is_changed = .true.
      node%is_loaded = .true.
      node%is_taken = .true.
      node%kept = messages
      node%attributes = attributes
      node%attribute_names = names
   endassociate
   call record%put(5_I8P, 1)
   call record%put_text(trim(path))
   call self%note(record)
   endsubroutine add_copy

   pure function tree_bytes(n, node_size) result(bytes)
   !< Return the bytes of a version 1 B-tree of chunks: its nodes, level by level, up to the root.
   integer(I8P), intent(in) :: n         !< The chunks.
   integer(I8P), intent(in) :: node_size !< Bytes of a node.
   integer(I8P)             :: bytes     !< Bytes of the tree.
   integer(I8P)             :: nodes     !< Nodes of a level.

   bytes = 0_I8P
   nodes = n
   do while (nodes > 0_I8P)
      nodes = (nodes + CHILDREN - 1_I8P) / CHILDREN
      bytes = bytes + nodes * node_size
      if (nodes == 1_I8P) exit
   enddo
   endfunction tree_bytes

   subroutine put_chunk_tree(self, first, address, bytes, mask, final, root, error)
   !< Write, after the end of the file, the version 1 B-tree that lists chunks anywhere in a dataset, in any order; return its
   !< root, undefined if there is no chunk.
   class(hdf5_writer), intent(inout) :: self         !< The file.
   integer(I8P),       intent(in)    :: first(:,:)   !< Elements before each chunk, along each dimension, the fastest first.
   integer(I8P),       intent(in)    :: address(:)   !< Their addresses.
   integer(I8P),       intent(in)    :: bytes(:)     !< Their bytes.
   integer(I8P),       intent(in)    :: mask(:)      !< Their filters left out.
   integer(I8P),       intent(in)    :: final(:)     !< A key after every chunk, along each dimension.
   integer(I8P),       intent(out)   :: root         !< Address of the root.
   type(hdf5_error),   intent(inout) :: error        !< The error.
   type(byte_writer)                 :: w            !< The B-tree.
   integer(I4P), allocatable         :: by(:)        !< The chunks, sorted.
   integer(I8P), allocatable         :: child(:)     !< Addresses of the children of a level.
   integer(I4P), allocatable         :: lead(:)      !< The chunk whose key comes before each.
   integer(I8P), allocatable         :: child_up(:)  !< Addresses of the nodes of the level.
   integer(I4P), allocatable         :: lead_up(:)   !< The chunk whose key comes before each.
   integer(I8P)                      :: base         !< Address of the B-tree.
   integer(I8P)                      :: node_size    !< Bytes of a node.
   integer(I8P)                      :: n            !< Children of the level.
   integer(I8P)                      :: nodes        !< Nodes of the level.
   integer(I8P)                      :: used         !< Children of a node.
   integer(I8P)                      :: j, c         !< Counters.
   integer(I4P)                      :: rank         !< Rank of the dataset.
   integer(I4P)                      :: level        !< The level.
   integer(I4P)                      :: k, one       !< Counter, a chunk.

   root = UNDEFINED_ADDRESS
   if (error%failed() .or. size(address) == 0) return
   rank = size(first, dim=1, kind=I4P)
   n = size(address, kind=I8P)
   allocate(by(n))
   do j = 1_I8P, n
      by(j) = int(j, I4P)
   enddo
   do j = n / 2_I8P, 1_I8P, -1_I8P ! heapsort, by the elements before them, the slowest dimension first
      call sift(j, n)
   enddo
   do j = n, 2_I8P, -1_I8P
      one = by(j)
      by(j) = by(1)
      by(1) = one
      call sift(1_I8P, j - 1_I8P)
   enddo
   node_size = 24_I8P + CHILDREN * 8_I8P + (CHILDREN + 1_I8P) * (8_I8P + 8_I8P * (rank + 1_I4P))
   base = self%store%place((self%n + 7_I8P) / 8_I8P * 8_I8P, tree_bytes(n, node_size)) ! aligned as data: rank 0 writes it,
   allocate(child(n), lead(n))                                                          ! never on a page of another rank
   do j = 1_I8P, n
      child(j) = address(by(j))
      lead(j) = by(j)
   enddo
   level = 0_I4P
   do
      nodes = (n + CHILDREN - 1_I8P) / CHILDREN
      allocate(child_up(nodes), lead_up(nodes))
      do j = 1_I8P, nodes
         child_up(j) = base + w%n + (j - 1_I8P) * node_size
         lead_up(j) = lead((j-1_I8P)*CHILDREN+1_I8P)
      enddo
      do j = 1_I8P, nodes
         used = min(int(CHILDREN, I8P), n - (j - 1_I8P) * CHILDREN)
         call w%put_text('TREE')
         call w%put(1_I8P, 1)                  ! chunks
         call w%put(int(level, I8P), 1)
         call w%put(used, 2)
         call w%put(merge(child_up(max(1_I8P, j-1_I8P)), UNDEFINED_ADDRESS, j > 1_I8P), 8)
         call w%put(merge(child_up(min(nodes, j+1_I8P)), UNDEFINED_ADDRESS, j < nodes), 8)
         do c = (j - 1_I8P) * CHILDREN + 1_I8P, (j - 1_I8P) * CHILDREN + used
            call put_key(lead(c))
            call w%put(child(c), 8)
         enddo
         if (j < nodes) then
            call put_key(lead(j*CHILDREN+1_I8P))
         else
            call put_key(0_I4P) ! after every chunk
         endif
         call w%pad(child_up(j) - base + node_size)
      enddo
      call move_alloc(from=child_up, to=child)
      call move_alloc(from=lead_up, to=lead)
      n = nodes
      if (n == 1_I8P) exit
      level = level + 1_I4P
   enddo
   call self%store%write_I1P(base, w%b, w%n, error)
   if (error%failed()) return
   self%n = base + w%n
   root = child(1)
   contains
      function comes_before(a, b)
      !< Return true if a chunk comes before another in the file's order: the slowest dimension first.
      integer(I4P), intent(in) :: a, b         !< The chunks.
      logical                  :: comes_before !< The first comes before.
      integer(I4P)             :: d            !< Counter.

      comes_before = .false.
      do d = rank, 1_I4P, -1_I4P
         if (first(d,a) /= first(d,b)) then
            comes_before = first(d,a) < first(d,b)
            return
         endif
      enddo
      endfunction comes_before

      subroutine sift(top, last)
      !< Let a chunk sink to its place in the heap.
      integer(I8P), intent(in) :: top   !< Where it is.
      integer(I8P), intent(in) :: last  !< Last chunk of the heap.
      integer(I4P)             :: moved !< The chunk.
      integer(I8P)             :: at    !< Where it goes.
      integer(I8P)             :: below !< The larger of the two below.

      moved = by(top)
      at = top
      do while (2_I8P * at <= last)
         below = 2_I8P * at
         if (below < last) then
            if (comes_before(by(below), by(below+1))) below = below + 1_I8P
         endif
         if (.not.comes_before(moved, by(below))) exit
         by(at) = by(below)
         at = below
      enddo
      by(at) = moved
      endsubroutine sift

      subroutine put_key(chunk)
      !< Append the key of a chunk: its bytes, its filters left out, the elements before it; with 0, the key after every chunk.
      integer(I4P), intent(in) :: chunk !< The chunk, 0 for the key after every chunk.
      integer(I4P)             :: d     !< Counter.

      if (chunk == 0_I4P) then
         call w%put(0_I8P, 4)
         call w%put(0_I8P, 4)
         do d = rank, 1_I4P, -1_I4P
            call w%put(final(d), 8)
         enddo
      else
         call w%put(bytes(chunk), 4)
         call w%put(mask(chunk), 4)
         do d = rank, 1_I4P, -1_I4P
            call w%put(first(d,chunk), 8)
         enddo
      endif
      call w%put(0_I8P, 8) ! the bytes of an element: always 0
      endsubroutine put_key
   endsubroutine put_chunk_tree

   subroutine add_piece(self, path, element, shape_, address, error)
   !< Add a dataset and reserve the place of its data, one piece aligned to 8 bytes.
   class(hdf5_writer), intent(inout) :: self    !< The file.
   character(*),       intent(in)    :: path    !< Path of the dataset.
   type(element_type), intent(in)    :: element !< What an element is.
   type(data_shape),   intent(in)    :: shape_  !< Its shape.
   integer(I8P),       intent(out)   :: address !< Address of the data.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   integer(I8P)                      :: n       !< Bytes of the data.
   integer(I4P)                      :: i       !< The dataset.

   address = UNDEFINED_ADDRESS
   call self%add_dataset(path, element, shape_, i, error)
   if (error%failed()) return
   n = shape_%n * element%n
   if (n > 0_I8P) then
      address = self%store%place((self%n + 7_I8P) / 8_I8P * 8_I8P, n)
      self%n = address + n
   endif
   call self%nodes(i)%layout%put(3_I8P, 1) ! version
   call self%nodes(i)%layout%put(1_I8P, 1) ! contiguous
   call self%nodes(i)%layout%put(address, 8)
   call self%nodes(i)%layout%put(n, 8)
   endsubroutine add_piece

   ! chunks
   pure function is_chunked(shape_, compression)
   !< Return true if a dataset goes in chunks: it must have a dimension, and elements.
   type(data_shape), intent(in)           :: shape_      !< Its shape.
   integer(I4P),     intent(in), optional :: compression !< Level of compression asked.
   logical                                :: is_chunked  !< It goes in chunks.

   is_chunked = .false.
   if (present(compression)) is_chunked = compression > 0_I4P .and. shape_%rank > 0_I4P .and. shape_%n > 0_I8P
   endfunction is_chunked

   subroutine check_compression(compression, is_attribute, error)
   !< Check the level of compression.
   integer(I4P),     intent(in), optional :: compression  !< The level.
   logical,          intent(in)           :: is_attribute !< An attribute is written.
   type(hdf5_error), intent(inout)        :: error        !< The error.

   if (.not.present(compression)) return
   if (compression < 0_I4P .or. compression > 9_I4P) then
      call error%set(HDF5_ERROR_ARGUMENT, 'compression '//text_of(int(compression, I8P))//': it goes from 0, none, to 9')
   elseif (is_attribute .and. compression > 0_I4P) then
      call error%set(HDF5_ERROR_ARGUMENT, 'an attribute cannot be compressed')
   endif
   endsubroutine check_compression

   subroutine start_chunks(self, path, element, shape_, level, i, plan, error, grows, chunks, shared)
   !< Add a dataset in chunks, and divide it. One that grows is divided as if it had already grown: its chunks take as many
   !< elements of the last dimension as their size allows, not only those it has now. With `chunks`, as they say: the
   !< dimensions before one whole, that one divided, those after it of one element (HDFor's layout; another is refused).
   class(hdf5_writer), intent(inout)        :: self    !< The file.
   character(*),       intent(in)           :: path    !< Path of the dataset.
   type(element_type), intent(in)           :: element !< What an element is.
   type(data_shape),   intent(in)           :: shape_  !< Its shape.
   integer(I4P),       intent(in)           :: level   !< Level of compression; 0, no filters.
   integer(I4P),       intent(out)          :: i       !< The dataset.
   type(chunk_plan),   intent(out)          :: plan    !< How it is divided.
   type(hdf5_error),   intent(inout)        :: error   !< The error.
   logical,            intent(in), optional :: grows   !< It grows, along its last dimension.
   integer(I8P),       intent(in), optional :: chunks(:) !< The dimensions of a chunk, asked.
   logical,            intent(in), optional :: shared  !< Shared by the ranks: it holds no chunk filled in part.
   integer(I8P)                             :: most    !< Most elements of a chunk.
   integer(I8P)                             :: along   !< Elements of a dimension, as far as the chunks go.
   integer(I4P)                             :: k       !< Counter.
   logical                                  :: grows_  !< It grows, local var.
   logical                                  :: shared_ !< Shared by the ranks, local var.

   grows_ = .false.
   if (present(grows)) grows_ = grows
   shared_ = .false.
   if (present(shared)) shared_ = shared
   if (present(chunks)) call check_chunks(error)
   if (error%failed()) return
   call self%add_dataset(path, element, shape_, i, error)
   if (error%failed()) return
   if (level > 0_I4P) call encode_filters(self%nodes(i)%filters, element%n, level)
   plan%rank = shape_%rank
   if (present(chunks)) then ! as asked: the dimension divided is the last one of more than one element, or the first
      plan%split = 1_I4P
      do k = plan%rank, 1_I4P, -1_I4P
         if (chunks(k) > 1_I8P) then
            plan%split = k
            exit
         endif
      enddo
      plan%dims(1:plan%rank) = chunks
      plan%row = product(shape_%dims(1:plan%split-1))
   else
      most = max(1_I8P, merge(GROWING_CHUNK_BYTES, CHUNK_BYTES, grows_ .and. .not.shared_) / element%n)
      do k = 1_I4P, plan%rank
         plan%split = k
         along = shape_%dims(k)
         if (grows_ .and. k == plan%rank) along = ishft(huge(1_I8P), -1)
         plan%dims(k) = max(1_I8P, min(along, most / plan%row))
         if (plan%dims(k) < along .or. k == plan%rank) exit
         plan%row = plan%row * shape_%dims(k)
      enddo
   endif
   k = plan%split
   plan%elements = plan%row * plan%dims(k)
   call count_chunks(plan, shape_)
   allocate(plan%address(plan%n), plan%bytes(plan%n), plan%mask(plan%n))
   plan%address = UNDEFINED_ADDRESS
   plan%bytes = 0_I8P
   plan%mask = 0_I8P
   contains
      subroutine check_chunks(error)
      !< Check the chunks asked: of the rank of the dataset, of one element at least, laid out as HDFor lays them out.
      type(hdf5_error), intent(inout) :: error !< The error.
      integer(I4P)                    :: d     !< The dimension divided.
      integer(I4P)                    :: r     !< Rank.

      r = shape_%rank
      if (size(chunks) /= r .or. r < 1_I4P) then
         call error%set(HDF5_ERROR_ARGUMENT, trim(path)//': chunk_dims has '//text_of(size(chunks, kind=I8P))// &
                        ' entries for a dataset of rank '//text_of(int(r, I8P)))
         return
      endif
      if (any(chunks < 1_I8P)) then
         call error%set(HDF5_ERROR_ARGUMENT, trim(path)//': a chunk has one element at least along each dimension')
         return
      endif
      d = 1_I4P
      do k = r, 1_I4P, -1_I4P
         if (chunks(k) > 1_I8P) then
            d = k
            exit
         endif
      enddo
      if (any(chunks(1:d-1) /= shape_%dims(1:d-1))) then
         call error%set(HDF5_ERROR_UNSUPPORTED, trim(path)//': chunks are the dimensions before one whole, that one '// &
                        'divided, those after it of one element')
      elseif (chunks(d) > shape_%dims(d) .and. .not.(grows_ .and. d == r)) then
         call error%set(HDF5_ERROR_ARGUMENT, trim(path)//': a chunk larger than the dataset')
      endif
      endsubroutine check_chunks
   endsubroutine start_chunks

   pure subroutine count_chunks(plan, shape_)
   !< Count the chunks of a plan for the dimensions of a shape.
   type(chunk_plan), intent(inout) :: plan   !< How the dataset is divided.
   type(data_shape), intent(in)    :: shape_ !< Its shape now.
   integer(I4P)                    :: k      !< The dimension divided.

   k = plan%split
   plan%parts = (shape_%dims(k) + plan%dims(k) - 1_I8P) / plan%dims(k)
   plan%n = 0_I8P
   if (shape_%n > 0_I8P) plan%n = plan%parts * (shape_%n / (plan%row * shape_%dims(k)))
   endsubroutine count_chunks
   pure subroutine chunk_place(plan, dims, c, first, held)
   !< Return where the elements of a chunk are in the array.
   type(chunk_plan), intent(in)  :: plan  !< How the dataset is divided.
   integer(I8P),     intent(in)  :: dims(:) !< Its dimensions.
   integer(I8P),     intent(in)  :: c     !< The chunk, from 1.
   integer(I8P),     intent(out) :: first !< Elements before it.
   integer(I8P),     intent(out) :: held  !< Its elements.
   integer(I8P)                  :: part  !< Part of the dimension divided.

   part = mod(c - 1_I8P, plan%parts)
   first = ((c - 1_I8P) / plan%parts * dims(plan%split) + part * plan%dims(plan%split)) * plan%row
   held = min(plan%dims(plan%split), dims(plan%split) - part * plan%dims(plan%split)) * plan%row
   endsubroutine chunk_place

   subroutine put_chunk(self, plan, c, bytes, element, level, packed, error)
   !< Compress a chunk and write it.
   class(hdf5_writer),               intent(inout) :: self      !< The file.
   type(chunk_plan),                 intent(inout) :: plan      !< How the dataset is divided.
   integer(I8P),                     intent(in)    :: c         !< The chunk, from 1.
   integer(I1P),                     intent(in)    :: bytes(:)  !< Its data.
   integer(I8P),                     intent(in)    :: element   !< Bytes of an element.
   integer(I4P),                     intent(in)    :: level     !< Level of compression.
   integer(I1P), target, contiguous, intent(inout) :: packed(:) !< Room for the chunk as it goes to the file.
   type(hdf5_error),                 intent(inout) :: error     !< The error.

   call apply_filters(bytes, size(bytes, kind=I8P), element, level, packed, plan%bytes(c), plan%mask(c))
   self%n = self%store%place(self%n, plan%bytes(c))
   plan%address(c) = self%n
   call self%store%write_I1P(self%n, packed, plan%bytes(c), error)
   self%n = self%n + plan%bytes(c)
   endsubroutine put_chunk

   subroutine end_chunks(self, i, plan, error)
   !< Write the version 1 B-tree that lists the chunks of a dataset, level by level.
   class(hdf5_writer), intent(inout) :: self         !< The file.
   integer(I4P),       intent(in)    :: i            !< The dataset.
   type(chunk_plan),   intent(in)    :: plan         !< Its chunks.
   type(hdf5_error),   intent(inout) :: error        !< The error.
   type(byte_writer)                 :: w            !< The B-tree.
   integer(I8P), allocatable         :: address(:)   !< Addresses of the children of a level.
   integer(I8P), allocatable         :: first(:)     !< The first chunk of each; after the last, the chunks and one more.
   integer(I8P), allocatable         :: address_up(:) !< Addresses of the nodes of the level.
   integer(I8P), allocatable         :: first_up(:)  !< The first chunk of each.
   integer(I8P)                      :: base         !< Address of the B-tree.
   integer(I8P)                      :: node_size    !< Bytes of a node.
   integer(I8P)                      :: n            !< Children of the level.
   integer(I8P)                      :: nodes        !< Nodes of the level.
   integer(I8P)                      :: used         !< Children of a node.
   integer(I8P)                      :: j, c         !< Counters.
   integer(I4P)                      :: level        !< The level.
   integer(I4P)                      :: k            !< Counter.

   if (error%failed()) return
   node_size = 24_I8P + CHILDREN * 8_I8P + (CHILDREN + 1_I8P) * (8_I8P + 8_I8P * (plan%rank + 1_I4P))
   n = count(plan%address(1:plan%n) /= UNDEFINED_ADDRESS) ! the chunks in the file: those never written are left out
   ! aligned as data, if the store aligns: rank 0 writes the index, the owner the chunk before it; on one page of the file, two
   ! nodes of an NFS file system without locks would each send back the other's bytes as they were (szaghi/HDFor#6)
   base = self%store%place((self%n + 7_I8P) / 8_I8P * 8_I8P, tree_bytes(n, node_size))
   allocate(address(n), first(n+1))
   n = 0_I8P
   do j = 1_I8P, plan%n
      if (plan%address(j) == UNDEFINED_ADDRESS) cycle
      n = n + 1_I8P
      address(n) = plan%address(j)
      first(n) = j
   enddo
   first(n+1) = plan%n + 1_I8P
   if (n == 0_I8P) then ! no chunk yet: an index nowhere
      call put_layout(UNDEFINED_ADDRESS)
      return
   endif
   level = 0_I4P
   do
      nodes = (n + CHILDREN - 1_I8P) / CHILDREN
      allocate(address_up(nodes), first_up(nodes+1))
      do j = 1_I8P, nodes
         address_up(j) = base + w%n + (j - 1_I8P) * node_size
         first_up(j) = first((j-1_I8P)*CHILDREN+1_I8P)
      enddo
      first_up(nodes+1) = first(n+1)
      do j = 1_I8P, nodes
         used = min(int(CHILDREN, I8P), n - (j - 1_I8P) * CHILDREN)
         call w%put_text('TREE')
         call w%put(1_I8P, 1)                  ! chunks
         call w%put(int(level, I8P), 1)
         call w%put(used, 2)
         if (j > 1_I8P) then
            call w%put(address_up(j-1), 8)
         else
            call w%put(UNDEFINED_ADDRESS, 8)
         endif
         if (j < nodes) then
            call w%put(address_up(j+1), 8)
         else
            call w%put(UNDEFINED_ADDRESS, 8)
         endif
         do c = (j - 1_I8P) * CHILDREN + 1_I8P, (j - 1_I8P) * CHILDREN + used
            call put_key(first(c))
            call w%put(address(c), 8)
         enddo
         if (j < nodes .or. first((j-1_I8P)*CHILDREN+used+1_I8P) <= plan%n) then
            call put_key(first((j-1_I8P)*CHILDREN+used+1_I8P))
         else
            call put_key(plan%n + 1_I8P) ! after the last chunk of the dataset
         endif
         call w%pad(address_up(j) - base + node_size)
      enddo
      call move_alloc(from=address_up, to=address)
      call move_alloc(from=first_up, to=first)
      n = nodes
      if (n == 1_I8P) exit
      level = level + 1_I4P
   enddo
   call self%store%write_I1P(base, w%b, w%n, error)
   if (w%n > 0_I8P) self%n = base + w%n ! nothing written: the end of the file stays where it is
   call put_layout(address(1))
   contains
      subroutine put_layout(root)
      !< Append the layout message: chunks of version 3, listed by the B-tree at `root`.
      integer(I8P), intent(in) :: root !< Address of the root of the B-tree, `UNDEFINED_ADDRESS` if there is none.

      associate(layout => self%nodes(i)%layout)
         call layout%put(3_I8P, 1) ! version
         call layout%put(2_I8P, 1) ! chunks
         call layout%put(int(plan%rank + 1_I4P, I8P), 1)
         call layout%put(root, 8)
         do k = plan%rank, 1_I4P, -1_I4P
            call layout%put(plan%dims(k), 4)
         enddo
         call layout%put(self%nodes(i)%element%n, 4)
      endassociate
      endsubroutine put_layout

      subroutine put_key(chunk)
      !< Append the key of a chunk: its bytes, its mask, the elements before it. The one after the last has no bytes, and comes
      !< after it along each dimension.
      integer(I8P), intent(in) :: chunk           !< The chunk, from 1.
      integer(I8P)             :: at(RANK_MAX)    !< Elements before it.
      integer(I8P)             :: left            !< Chunks left.
      integer(I8P)             :: last            !< The chunk, or the last one.
      integer(I4P)             :: m               !< Counter.

      last = min(chunk, plan%n)
      at = 0_I8P
      at(plan%split) = mod(last - 1_I8P, plan%parts) * plan%dims(plan%split)
      left = (last - 1_I8P) / plan%parts
      do m = plan%split + 1_I4P, plan%rank
         at(m) = mod(left, self%nodes(i)%shape%dims(m))
         left = left / self%nodes(i)%shape%dims(m)
      enddo
      if (chunk > plan%n) then
         call w%put(0_I8P, 8)
         do m = plan%rank, 1_I4P, -1_I4P
            call w%put(at(m) + plan%dims(m), 8)
         enddo
         call w%put(self%nodes(i)%element%n, 8)
      else
         call w%put(plan%bytes(chunk), 4)
         call w%put(plan%mask(chunk), 4)
         do m = plan%rank, 1_I4P, -1_I4P
            call w%put(at(m), 8)
         enddo
         call w%put(0_I8P, 8)
      endif
      endsubroutine put_key
   endsubroutine end_chunks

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
   if (i > 0_I4P) then
      if (self%nodes(i)%is_kept .and. .not.self%nodes(i)%is_taken) then
         call error%set(HDF5_ERROR_STATE, 'the attributes of '//trim(path)//', there before, were not read')
         return
      endif
      if (self%nodes(i)%is_kept) call self%mark_changed(i)
   endif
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
   call kind%put(3_I8P, 1)
   call kind%put_text(trim(path)//achar(0)//trim(name))
   call kind%put_bytes(space%b, space%n)
   call kind%put_bytes(bytes, size(bytes, kind=I8P))
   call self%note(kind)
   endsubroutine add_attribute

   ! the metadata
   ! datasets declared, and the ranks
   subroutine declare(self, path, element, shape_, owner, error, compression, most, chunks, bits, bits_value)
   !< Add a dataset whose data are written later, by the rank `owner`. In a file written by several ranks, every rank declares
   !< every dataset, in the same order and with the same arguments: each rank then knows where every dataset goes. With `most`,
   !< the dataset grows: its last dimension, up to `most` of it, or without limit if that is `UNDEFINED_ADDRESS`; it goes in
   !< chunks, compressed or not.
   class(hdf5_writer), intent(inout)        :: self        !< The file.
   character(*),       intent(in)           :: path        !< Path of the dataset.
   type(element_type), intent(in)           :: element     !< What an element is.
   type(data_shape),   intent(in)           :: shape_      !< Its shape.
   integer(I4P),       intent(in)           :: owner       !< The rank that writes its data.
   type(hdf5_error),   intent(inout)        :: error       !< The error.
   integer(I4P),       intent(in), optional :: compression !< Level of compression, 0 (none) to 9.
   integer(I8P),       intent(in), optional :: most(:)     !< What the dimensions can grow to: the last one only.
   integer(I8P),       intent(in), optional :: chunks(:)   !< The dimensions of a chunk, asked; it goes in chunks then.
   integer(I4P),       intent(in), optional :: bits        !< n-bit (5) or scale-offset (6): it goes in chunks then.
   integer(I4P),       intent(in), optional :: bits_value  !< Its parameter: bits kept, or decimal digits of reals.
   type(chunk_plan)                         :: plan        !< How it is divided, if it goes in chunks.
   type(byte_writer)                        :: record      !< What is declared, for the hash.
   type(data_shape)                         :: grown       !< Its shape, with what it can grow to.
   integer(I8P)                             :: address     !< Address of its data, in one piece.
   integer(I4P)                             :: level       !< Level of compression, local var.
   integer(I4P)                             :: i, k        !< The dataset; counter.

   grown = shape_
   if (present(most)) then
      k = shape_%rank
      if (element%name == 'text' .and. .not.element%is_variable) then
         call error%set(HDF5_ERROR_ARGUMENT, trim(path)//': a text of fixed length does not grow (of variable length it does)')
      elseif (k < 1_I4P .or. size(most) /= k) then
         call error%set(HDF5_ERROR_ARGUMENT, trim(path)//': max_dims has '//text_of(size(most, kind=I8P))// &
                        ' entries for a dataset of rank '//text_of(int(k, I8P)))
      elseif (any(most(1:k-1) /= shape_%dims(1:k-1))) then
         call error%set(HDF5_ERROR_ARGUMENT, trim(path)//': only the last dimension grows; the others have max_dims '// &
                        'equal to dims')
      elseif (most(k) /= UNDEFINED_ADDRESS .and. most(k) < shape_%dims(k)) then
         call error%set(HDF5_ERROR_ARGUMENT, trim(path)//': max_dims below dims')
      else
         grown%has_most = .true.
         grown%most(1:k) = most
      endif
      if (error%failed()) then
         self%is_broken = .true.
         return
      endif
   endif
   call check_compression(compression, .false., error)
   if (.not.error%failed() .and. owner == SHARED_OWNER .and. present(compression) .and. grown%has_most) then
      if (compression > 0_I4P) call error%set(HDF5_ERROR_UNSUPPORTED, trim(path)//': a shared dataset that grows is not '// &
                                              'compressed: the chunks its ranks fill in part move at every flush')
   endif
   if (.not.error%failed() .and. owner /= SHARED_OWNER .and. (owner < 0_I4P .or. owner >= self%store%ranks())) &
      call error%set(HDF5_ERROR_ARGUMENT, 'the owner of '//trim(path)//' is rank '//text_of(int(owner, I8P))// &
                     ': the ranks go from 0 to '//text_of(int(self%store%ranks() - 1_I4P, I8P)))
   if (error%failed()) then
      self%is_broken = .true.
      return
   endif
   if (present(bits)) then
      if (bits > 0_I4P .and. owner == SHARED_OWNER) call error%set(HDF5_ERROR_UNSUPPORTED, trim(path)// &
         ': a shared dataset with n-bit or scale-offset (a dataset of one rank has them)')
      if (error%failed()) then
         self%is_broken = .true.
         return
      endif
   endif
   if (is_chunked(shape_, compression) .or. grown%has_most .or. present(chunks) .or. present(bits)) then
      level = 0_I4P
      if (present(compression)) level = compression
      call self%start_chunks(path, element, grown, level, i, plan, error, grows=grown%has_most, chunks=chunks, &
                             shared=owner == SHARED_OWNER)
      if (.not.error%failed() .and. present(bits)) then ! its filters, now that the elements of a chunk are known
         self%nodes(i)%bits = bits
         self%nodes(i)%bits_value = bits_value
         self%nodes(i)%filters%n = 0_I8P
         call encode_filters(self%nodes(i)%filters, element%n, level, bits, bits_value, plan%elements, &
                             element%name(1:1) == 'R', element%is_unsigned)
         if (element%name(1:1) /= 'R' .and. bits == 5_I4P) self%nodes(i)%element%used = int(bits_value, I8P) ! n-bit: its
      endif                                                                       ! datatype tells the bits kept
      if (error%failed()) then
         self%is_broken = .true.
         return
      endif
      call add_chunks(self, i)
      self%chunks(self%nodes(i)%chunked)%plan = plan
      self%nodes(i)%level = level
      self%nodes(i)%grows = grown%has_most
      if (owner == SHARED_OWNER .and. level == 0_I4P) then ! every rank writes its part where the chunks are: they are placed
         call place_chunks(self, i, 1_I8P)                    ! now, the same on all
      else ! held until placed: compressed, of one rank or shared (`gather_shared`, `settle`)
         allocate(self%chunks(self%nodes(i)%chunked)%held(plan%n))
      endif
   else
      call add_piece(self, path, element, shape_, address, error)
      if (error%failed()) then
         self%is_broken = .true.
         return
      endif
      i = self%find(path)
      self%nodes(i)%data = address
   endif
   self%nodes(i)%is_declared = .true.
   self%nodes(i)%owner = owner
   call record%put(2_I8P, 1)
   call record%put_text(trim(path)//achar(0)//trim(element%name)//achar(0))
   call record%put(element%n, 8)
   call record%put(int(shape_%rank, I8P), 1)
   do i = 1_I4P, shape_%rank
      call record%put(shape_%dims(i), 8)
   enddo
   call record%put(int(owner, I8P), 4)
   if (present(compression)) call record%put(int(compression, I8P), 1)
   if (grown%has_most) call record%put(grown%most(grown%rank), 8)
   if (present(chunks)) then
      do i = 1_I4P, size(chunks, kind=I4P)
         call record%put(chunks(i), 8)
      enddo
   endif
   call self%note(record)
   endsubroutine declare

   subroutine extend(self, i, dims, error)
   !< Make a dataset that grows larger: its last dimension, the others as they are. In a file written by several ranks every rank
   !< extends it, with the same dimensions: they are metadata.
   class(hdf5_writer), intent(inout) :: self    !< The file.
   integer(I4P),       intent(in)    :: i       !< The dataset.
   integer(I8P),       intent(in)    :: dims(:) !< Its new dimensions.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   type(held_chunk), allocatable     :: held(:) !< Room for the chunks, as many as it will have.
   integer(I8P), allocatable         :: one(:)  !< Room for a list of the plan.
   type(byte_writer)                 :: record  !< What is extended, for the hash.
   integer(I8P)                      :: m       !< Chunks before.
   integer(I8P)                      :: c       !< Counter.
   integer(I4P)                      :: r       !< Rank.

   associate(node => self%nodes(i))
      r = node%shape%rank
      if (.not.node%grows) then
         call error%set(HDF5_ERROR_STATE, node%name//' does not grow: declare it with max_dims')
      elseif (size(dims) /= r) then
         call error%set(HDF5_ERROR_ARGUMENT, node%name//' has rank '//text_of(int(r, I8P))//', not '// &
                        text_of(size(dims, kind=I8P)))
      elseif (any(dims(1:r-1) /= node%shape%dims(1:r-1))) then
         call error%set(HDF5_ERROR_SHAPE, node%name//' grows only along its last dimension')
      elseif (node%shape%most(r) /= UNDEFINED_ADDRESS .and. dims(r) > node%shape%most(r)) then
         call error%set(HDF5_ERROR_SHAPE, node%name//' grows up to '//text_of(node%shape%most(r))// &
                        ' along its last dimension')
      endif
   endassociate
   if (error%failed()) then
      self%is_broken = .true. ! a change of the metadata that the other ranks may not see
      return
   endif
   if (dims(r) < self%nodes(i)%shape%dims(r)) then
      call shrink(self, i, dims(r), error)
      call record%put(4_I8P, 1)
      call record%put_text(self%nodes(i)%name//achar(0))
      call record%put(dims(r), 8)
      call self%note(record)
      return
   endif
   associate(node => self%nodes(i), part => self%chunks(self%nodes(i)%chunked))
      node%shape%dims(r) = dims(r)
      node%shape%n = product(node%shape%dims(1:r))
      m = part%plan%n
      call count_chunks(part%plan, node%shape)
      if (part%plan%n > m) then ! the new chunks come after the others, whatever dimension is divided
         allocate(one(part%plan%n))
         one(1:m) = part%plan%address(1:m)
         one(m+1:) = UNDEFINED_ADDRESS
         call move_alloc(from=one, to=part%plan%address)
         allocate(one(part%plan%n))
         one(1:m) = part%plan%bytes(1:m)
         one(m+1:) = 0_I8P
         call move_alloc(from=one, to=part%plan%bytes)
         allocate(one(part%plan%n))
         one(1:m) = part%plan%mask(1:m)
         one(m+1:) = 0_I8P
         call move_alloc(from=one, to=part%plan%mask)
      endif
   endassociate
   if (self%nodes(i)%owner == SHARED_OWNER) then ! the new chunks of a shared dataset are placed now
      call place_chunks(self, i, m + 1_I8P)
   elseif (self%chunks(self%nodes(i)%chunked)%plan%n > m) then
      associate(node => self%nodes(i), part => self%chunks(self%nodes(i)%chunked))
         allocate(held(part%plan%n))
         do c = 1_I8P, m ! the chunks kept move, they are not copied
            call move_alloc(from=part%held(c)%b, to=held(c)%b)
            call move_alloc(from=part%held(c)%raw, to=held(c)%raw)
            call move_alloc(from=part%held(c)%got, to=held(c)%got)
            held(c)%filled = part%held(c)%filled
            held(c)%need = part%held(c)%need
            held(c)%is_final = part%held(c)%is_final
            held(c)%is_dirty = part%held(c)%is_dirty
         enddo
         call move_alloc(from=held, to=part%held)
      endassociate
   endif
   call record%put(3_I8P, 1)
   call record%put_text(self%nodes(i)%name//achar(0))
   call record%put(dims(r), 8)
   call self%note(record)
   endsubroutine extend

   subroutine shrink(self, i, n, error)
   !< Make a dataset that grows smaller, along its last dimension, to `n`: the chunks past it are dropped; a chunk it now ends in is
   !< opened again, its elements past the end not written, so that the dataset grows there again (in a new copy of the chunk:
   !< the file is never written over). Of a shared dataset, the chunks stay where they are placed.
   class(hdf5_writer), intent(inout) :: self    !< The file.
   integer(I4P),       intent(in)    :: i       !< The dataset.
   integer(I8P),       intent(in)    :: n       !< Its new last dimension.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   integer(I8P)                      :: old(RANK_MAX) !< Its dimensions before.
   integer(I8P), allocatable         :: one(:)  !< A list of the plan, cut.
   type(held_chunk), allocatable     :: held(:) !< The chunks kept.
   integer(I8P)                      :: first   !< Elements before a chunk.
   integer(I8P)                      :: had, has_ !< Elements of a chunk in the dataset, before and now.
   integer(I8P)                      :: c       !< Counter.
   integer(I4P)                      :: r       !< Rank.

   associate(node => self%nodes(i), part => self%chunks(self%nodes(i)%chunked))
      r = node%shape%rank
      old = node%shape%dims
      node%shape%dims(r) = n
      node%shape%n = product(node%shape%dims(1:r))
      call count_chunks(part%plan, node%shape)
      one = part%plan%address(1:part%plan%n)
      call move_alloc(from=one, to=part%plan%address)
      one = part%plan%bytes(1:part%plan%n)
      call move_alloc(from=one, to=part%plan%bytes)
      one = part%plan%mask(1:part%plan%n)
      call move_alloc(from=one, to=part%plan%mask)
      if (allocated(part%held)) then
         allocate(held(part%plan%n))
         do c = 1_I8P, part%plan%n ! the chunks kept move, they are not copied
            call move_alloc(from=part%held(c)%b, to=held(c)%b)
            call move_alloc(from=part%held(c)%raw, to=held(c)%raw)
            call move_alloc(from=part%held(c)%got, to=held(c)%got)
            held(c)%filled = part%held(c)%filled
            held(c)%need = part%held(c)%need
            held(c)%is_final = part%held(c)%is_final
            held(c)%is_dirty = part%held(c)%is_dirty
         enddo
         call move_alloc(from=held, to=part%held)
      endif
   endassociate
   if (self%nodes(i)%owner == SHARED_OWNER .or. .not.holds(self, i)) return
   if (self%nodes(i)%owner /= self%store%rank()) return ! its chunks are its owner's
   do c = 1_I8P, self%chunks(self%nodes(i)%chunked)%plan%n
      call chunk_place(self%chunks(self%nodes(i)%chunked)%plan, old(1:r), c, first, had)
      call chunk_place(self%chunks(self%nodes(i)%chunked)%plan, self%nodes(i)%shape%dims(1:r), c, first, has_)
      if (has_ >= had) cycle
      call cut_chunk(c, has_)
      if (error%failed()) return
   enddo
   contains
      subroutine cut_chunk(c, kept)
      !< Open a chunk again with its first `kept` elements; those after them are not written.
      integer(I8P), intent(in)               :: c        !< The chunk.
      integer(I8P), intent(in)               :: kept     !< Its elements kept.
      integer(I1P), allocatable              :: bytes(:) !< Its data.
      integer(I1P), allocatable, target      :: message(:) !< Its filters, as written.
      type(byte_cursor)                      :: cursor   !< Reader of them.
      type(filter_pipeline)                  :: filters  !< Its filters.
      type(byte_writer)                      :: own      !< HDFor's filters, written.
      integer(I8P)                           :: m        !< Bytes of the chunk.
      integer(I8P)                           :: width    !< Bytes of an element.

      associate(node => self%nodes(i), part => self%chunks(self%nodes(i)%chunked))
         width = node%element%n
         if (allocated(part%held(c)%raw)) then ! filling: the elements past the end are not written
            part%held(c)%raw(kept*width+1_I8P:) = 0_I1P
            part%held(c)%got(kept+1_I8P:) = 0_I1P
            part%held(c)%filled = count(part%held(c)%got == 1_I1P, kind=I8P)
            part%held(c)%is_dirty = .true.
            return
         endif
         if (allocated(part%held(c)%b)) then ! complete, waiting to be placed
            call move_alloc(from=part%held(c)%b, to=bytes)
         elseif (part%plan%address(c) /= UNDEFINED_ADDRESS) then ! complete, in the file
            allocate(bytes(part%plan%bytes(c)))
            call self%store%read_I1P(part%plan%address(c), bytes, part%plan%bytes(c), error)
         else
            return ! never written: nothing to cut
         endif
         m = size(bytes, kind=I8P)
         if (node%filters%n > 0_I8P) then
            message = node%filters%b(1:node%filters%n)
         elseif (node%level > 0_I4P) then ! a dataset there before: its filters, HDFor's own, are among the messages it keeps
            call encode_filters(own, width, node%level)
            message = own%b(1:own%n)
         endif
         if (allocated(message) .and. .not.error%failed()) then
            cursor%b => message
            cursor%n = size(message, kind=I8P)
            call decode_filters(cursor, filters, error)
            if (.not.error%failed()) call undo_filters(filters, part%plan%mask(c), bytes, m, part%plan%elements * width, &
                                                       part%plan%address(c), error)
         endif
         if (error%failed()) return
         bytes(kept*width+1_I8P:) = 0_I1P
      endassociate
      call self%open_chunk(i, c, bytes)
      self%chunks(self%nodes(i)%chunked)%held(c)%is_dirty = .true. ! it goes to the file again, elsewhere
      endsubroutine cut_chunk
   endsubroutine shrink

   subroutine chunk_need(self, i, c, need)
   !< Return the elements of a chunk in its dataset, at its largest: a chunk of a dataset that grows is complete when every element
   !< it can have is written, not only those the dataset has now.
   class(hdf5_writer), intent(in)  :: self   !< The file.
   integer(I4P),       intent(in)  :: i      !< The dataset.
   integer(I8P),       intent(in)  :: c      !< The chunk, from 1.
   integer(I8P),       intent(out) :: need   !< Its elements.
   integer(I8P)                    :: largest(RANK_MAX) !< The dimensions of the dataset at its largest.
   integer(I8P)                    :: first  !< Elements before the chunk.
   integer(I4P)                    :: r      !< Rank.

   r = self%nodes(i)%shape%rank
   largest = self%nodes(i)%shape%dims
   if (self%nodes(i)%grows) then
      largest(r) = self%nodes(i)%shape%most(r)
      if (largest(r) == UNDEFINED_ADDRESS) largest(r) = ishft(huge(1_I8P), -1)
   endif
   call chunk_place(self%chunks(self%nodes(i)%chunked)%plan, largest(1:r), c, first, need)
   endsubroutine chunk_need

   subroutine check_declared(self, i, path, element, shape_, error, compression)
   !< Check a write into a declared dataset: its rank, its kind, its shape, once.
   class(hdf5_writer), intent(in)           :: self        !< The file.
   integer(I4P),       intent(in)           :: i           !< The dataset.
   character(*),       intent(in)           :: path        !< Its path.
   type(element_type), intent(in)           :: element     !< What an element written is.
   type(data_shape),   intent(in)           :: shape_      !< The shape written.
   type(hdf5_error),   intent(inout)        :: error       !< The error.
   integer(I4P),       intent(in), optional :: compression !< Level of compression asked.

   associate(node => self%nodes(i))
      if (node%owner == SHARED_OWNER) then
         call error%set(HDF5_ERROR_ARGUMENT, trim(path)//' is shared: every rank writes its box through its handle, '// &
                        'together')
      elseif (self%store%rank() /= node%owner) then
         call error%set(HDF5_ERROR_ARGUMENT, trim(path)//' is written by rank '//text_of(int(node%owner, I8P))// &
                        ', not by rank '//text_of(int(self%store%rank(), I8P)))
      elseif (node%is_written .or. node%is_boxed) then
         call error%set(HDF5_ERROR_EXISTS, 'the data of '//trim(path)//' are written already')
      elseif (node%element%name /= element%name .or. node%element%n /= element%n) then
         call error%set(HDF5_ERROR_KIND, trim(path)//' is declared of kind '//trim(node%element%name)//', written as '// &
                        trim(element%name))
      elseif (node%shape%rank /= shape_%rank .or. any(node%shape%dims /= shape_%dims)) then
         call error%set(HDF5_ERROR_SHAPE, trim(path)//' is written with another shape than it is declared with')
      elseif (present(compression)) then
         if (compression /= node%level) call error%set(HDF5_ERROR_ARGUMENT, trim(path)//' is declared with compression '// &
                                                       text_of(int(node%level, I8P)))
      endif
   endassociate
   endsubroutine check_declared

   subroutine hold_chunk(self, i, c, bytes, packed)
   !< Compress a complete chunk of a declared dataset, and make it final. In a file of one rank it goes to the file at once; in a
   !< file of several ranks it waits, compressed, until the chunks are placed (`settle`), every rank agreeing where.
   class(hdf5_writer),               intent(inout) :: self      !< The file.
   integer(I4P),                     intent(in)    :: i         !< The dataset.
   integer(I8P),                     intent(in)    :: c         !< The chunk, from 1.
   integer(I1P),                     intent(in)    :: bytes(:)  !< Its data.
   integer(I1P), target, contiguous, intent(inout) :: packed(:) !< Room for the chunk compressed.
   type(hdf5_error)                                :: error     !< The error of a write, kept in the dataset.

   call pack_chunk(self%nodes(i), self%chunks(self%nodes(i)%chunked), c, bytes, packed)
   self%chunks(self%nodes(i)%chunked)%held(c)%is_final = .true.
   self%chunks(self%nodes(i)%chunked)%held(c)%is_dirty = .false.
   if (self%store%ranks() == 1_I4P) then
      self%n = self%store%place(self%n, self%chunks(self%nodes(i)%chunked)%plan%bytes(c))
      self%chunks(self%nodes(i)%chunked)%plan%address(c) = self%n
      call self%store%write_I1P(self%n, self%chunks(self%nodes(i)%chunked)%held(c)%b, &
                                self%chunks(self%nodes(i)%chunked)%plan%bytes(c), error)
      self%n = self%n + self%chunks(self%nodes(i)%chunked)%plan%bytes(c)
      deallocate(self%chunks(self%nodes(i)%chunked)%held(c)%b)
      if (error%failed()) self%is_broken = .true. ! failed while writing: the file is not finished
   endif
   endsubroutine hold_chunk

   subroutine pack_chunk(node, part, c, bytes, packed)
   !< Take a chunk through the filters of its dataset, if it has, and keep it as it goes to the file.
   type(writer_node),                intent(in)    :: node      !< The dataset.
   type(chunk_part),                 intent(inout) :: part      !< Its chunks.
   integer(I8P),                     intent(in)    :: c         !< The chunk, from 1.
   integer(I1P),                     intent(in)    :: bytes(:)  !< Its data.
   integer(I1P), target, contiguous, intent(inout) :: packed(:) !< Room for the chunk compressed.
   integer(I8P)                                    :: m         !< Bytes of the chunk as it goes to the file.

   if (node%level > 0_I4P .or. node%bits > 0_I4P) then
      call apply_filters(bytes, size(bytes, kind=I8P), node%element%n, node%level, packed, m, part%plan%mask(c), &
                         node%bits, node%bits_value, node%element%name(1:1) == 'R', node%element%is_unsigned)
      part%held(c)%b = packed(1:m)
   else
      m = size(bytes, kind=I8P)
      part%plan%mask(c) = 0_I8P
      part%held(c)%b = bytes
   endif
   part%plan%bytes(c) = m
   endsubroutine pack_chunk

   subroutine add_chunks(self, i)
   !< Give an object a part of its own for its chunks, if it has none: it goes in chunks.
   class(hdf5_writer), intent(inout) :: self     !< The file.
   integer(I4P),       intent(in)    :: i        !< The object.
   type(chunk_part), allocatable     :: grown(:) !< More room for the parts.
   type(held_chunk), allocatable     :: keep(:)  !< The chunks of a part, while it moves.
   integer(I4P)                      :: k        !< Counter.

   if (self%nodes(i)%chunked > 0_I4P) return
   if (.not.allocated(self%chunks)) allocate(self%chunks(8))
   if (self%chunks_number == size(self%chunks)) then
      allocate(grown(2*size(self%chunks)))
      do k = 1_I4P, self%chunks_number
         if (allocated(self%chunks(k)%held)) call move_alloc(from=self%chunks(k)%held, to=keep) ! moved, not copied
         grown(k) = self%chunks(k)
         if (allocated(keep)) call move_alloc(from=keep, to=grown(k)%held)
      enddo
      call move_alloc(from=grown, to=self%chunks)
   endif
   self%chunks_number = self%chunks_number + 1_I4P
   self%nodes(i)%chunked = self%chunks_number
   endsubroutine add_chunks

   pure function holds(self, i) result(is_)
   !< Return true if an object holds chunks until they are placed: one in chunks, of one rank or compressed.
   class(hdf5_writer), intent(in) :: self !< The file.
   integer(I4P),       intent(in) :: i    !< The object.
   logical                        :: is_  !< It does.

   is_ = .false.
   if (self%nodes(i)%chunked > 0_I4P) is_ = allocated(self%chunks(self%nodes(i)%chunked)%held)
   endfunction holds
   subroutine check_box(self, i, path, name, width, error)
   !< Check a write of a box into a declared dataset: its rank, its kind, before its data are written whole or placed.
   class(hdf5_writer), intent(in)    :: self  !< The file.
   integer(I4P),       intent(in)    :: i     !< The dataset.
   character(*),       intent(in)    :: path  !< Its path.
   character(*),       intent(in)    :: name  !< Name of the kind written.
   integer(I8P),       intent(in)    :: width !< Bytes of an element written.
   type(hdf5_error),   intent(inout) :: error !< The error.

   associate(node => self%nodes(i))
      if (.not.node%is_declared) then
         call error%set(HDF5_ERROR_STATE, trim(path)//' is written whole: declare a dataset to write it by boxes')
      elseif (self%store%rank() /= node%owner .and. node%owner /= SHARED_OWNER) then
         call error%set(HDF5_ERROR_ARGUMENT, trim(path)//' is written by rank '//text_of(int(node%owner, I8P))// &
                        ', not by rank '//text_of(int(self%store%rank(), I8P)))
      elseif (node%is_written) then
         call error%set(HDF5_ERROR_EXISTS, 'the data of '//trim(path)//' are written already')
      elseif (node%element%name /= name .or. node%element%n /= width) then
         call error%set(HDF5_ERROR_KIND, trim(path)//' is declared of kind '//trim(node%element%name)//', written as '// &
                        trim(name))
      endif
   endassociate
   endsubroutine check_box


   subroutine note(self, record)
   !< Add a record to the hash of what was declared: the ranks of a file must declare the same.
   class(hdf5_writer), intent(inout) :: self   !< The file.
   type(byte_writer),  intent(inout) :: record !< The record.

   call record%put(self%mark, 4)
   self%mark = lookup3(record%b, record%n)
   endsubroutine note

   subroutine commit(self, error, closing, image)
   !< Agree with the other ranks, place the chunks that wait, then write the metadata and the superblock. Every rank calls it;
   !< but for an image (a copy of the writer over an image store, on one rank): what a flush would write, for a read.
   class(hdf5_writer), intent(inout) :: self  !< The file.
   type(hdf5_error),   intent(inout)        :: error   !< The error.
   logical,            intent(in), optional :: closing !< The file is closed right after.
   logical,            intent(in), optional :: image   !< An image: a dataset whose data are not written yet is no error.
   integer(I8P)                             :: b(4)    !< The bytes of the hash of what was declared.
   integer(I8P)                      :: s(8)  !< Their sums, and those of their squares, over the ranks.
   integer(I4P)                      :: k     !< Counter.

   if (.not.allocated(self%store)) return ! no file being written: the caller has its error
   if (self%is_abandoned .and. .not.error%failed()) call error%set(HDF5_ERROR_STATE, 'the file is abandoned: it is not '// &
                                                                   'finished')
   if (self%is_broken .and. .not.error%failed()) call error%set(HDF5_ERROR_STATE, 'a declaration was refused, or a '// &
                                                                'write failed while writing: the file is not finished')
   call self%store%agree(error%failed(), error) ! on any rank: the file is not finished, on every rank
   if (error%failed()) return
   if (self%store%ranks() > 1_I4P) then
      ! the ranks declared the same if each byte of the hash is the same on all: (sum b)^2 = ranks * sum b^2
      b = [(iand(ishft(self%mark, -8 * k), 255_I8P), k=0, 3)]
      s = self%store%total_I8P([b, b * b])
      if (any(s(1:4)**2 /= self%store%ranks() * s(5:8))) then
         call error%set(HDF5_ERROR_STATE, 'the ranks have not declared the same groups, datasets and attributes')
         return
      endif
   endif
   if (error%failed()) return
   call self%settle(error, image)
   call index_shared(self, error)
   call self%store%agree(error%failed(), error) ! the chunks are written by their owners: one may have failed alone
   if (error%failed()) return
   call self%finish(error, closing)
   call self%store%agree(error%failed(), error) ! the superblock is written by rank 0 alone
   endsubroutine commit

   subroutine place_chunks(self, i, first)
   !< Place the chunks of a shared dataset from one on, whole, one after the other after the end of the file: every rank places
   !< them the same way, and writes its part of them there.
   class(hdf5_writer), intent(inout) :: self  !< The file.
   integer(I4P),       intent(in)    :: i     !< The dataset.
   integer(I8P),       intent(in)    :: first !< The first chunk placed.
   integer(I8P)                      :: c     !< Counter.

   associate(plan => self%chunks(self%nodes(i)%chunked)%plan)
      do c = first, plan%n
         plan%bytes(c) = plan%elements * self%nodes(i)%element%n
         self%n = self%store%place((self%n + 7_I8P) / 8_I8P * 8_I8P, plan%bytes(c))
         plan%address(c) = self%n
         plan%mask(c) = 0_I8P
         self%n = self%n + plan%bytes(c)
      enddo
   endassociate
   endsubroutine place_chunks

   subroutine index_shared(self, error)
   !< Write again the index of the chunks of each shared dataset in chunks, after its chunks placed since.
   class(hdf5_writer), intent(inout) :: self  !< The file.
   type(hdf5_error),   intent(inout) :: error !< The error.
   type(chunk_plan)                  :: plan  !< The chunks of a dataset.
   integer(I4P)                      :: i     !< Counter.

   do i = 1_I4P, self%nodes_number
      if (error%failed()) return
      if (.not.self%is_shared(i)) cycle ! compressed: `settle` writes its index
      if (self%nodes(i)%chunked == 0_I4P) cycle ! in one piece
      if (.not.allocated(self%chunks(self%nodes(i)%chunked)%plan%address)) cycle
      self%nodes(i)%layout%n = 0_I8P
      plan = self%chunks(self%nodes(i)%chunked)%plan
      call self%end_chunks(i, plan, error)
   enddo
   endsubroutine index_shared

   function is_shared(self, i) result(is_)
   !< Return true if a dataset is shared by the ranks and not compressed: each write of it is collective. A compressed one is held
   !< as a dataset of one rank is, by each rank its part, until `settle`.
   class(hdf5_writer), intent(in) :: self !< The file.
   integer(I4P),       intent(in) :: i    !< The dataset.
   logical                        :: is_  !< It is.

   is_ = .false.
   if (i < 1_I4P .or. i > self%nodes_number) return
   is_ = self%nodes(i)%is_declared .and. self%nodes(i)%owner == SHARED_OWNER .and. self%nodes(i)%level == 0_I4P
   endfunction is_shared

   subroutine shared_idle(self, error)
   !< Join a collective write of a shared dataset with nothing to write: a rank whose write was refused, or that has no box.
   class(hdf5_writer), intent(inout) :: self    !< The file.
   type(hdf5_error),   intent(inout) :: error   !< The error, kept if this rank has one.
   type(hdf5_error)                  :: failure !< The error of the write.
   integer(I8P)                      :: none(0) !< No run.
   integer(I1P)                      :: nothing(0) !< No byte.

   call self%store%write_runs(none, none, nothing, failure)
   if (failure%failed() .and. .not.error%failed()) error = failure
   endsubroutine shared_idle

   subroutine gather_shared(self, error)
   !< Bring together, on one rank, the parts of each chunk of the shared datasets compressed that several ranks hold: then each
   !< chunk has one rank that holds it, and `settle` places it from the sizes of all, as a chunk of a dataset of one rank. A chunk
   !< that a rank wrote whole is kept by it (by the first such rank, if boxes overlap: the parts of the others are dropped); else
   !< the first rank with a part receives the others' (`exchange`), and keeps the chunk open, or compresses it if it is complete
   !< now. Every rank then knows which chunks are complete, and refuses a box that reaches one. Every rank calls it.
   class(hdf5_writer), intent(inout) :: self      !< The file.
   type(hdf5_error),   intent(inout) :: error     !< The error.
   integer(I8P), parameter           :: NONE = huge(1_I8P) !< No rank.
   integer(I8P), allocatable         :: state(:)  !< Of each chunk: a part held, a whole held; then the ranks that hold them.
   integer(I8P), allocatable         :: least(:)  !< Of each chunk: the first rank that holds a part, a whole.
   integer(I8P), allocatable         :: counts(:) !< Bytes sent to each rank.
   integer(I8P), allocatable         :: first(:)  !< Bytes before those sent to each rank.
   integer(I1P), allocatable         :: out(:)    !< The parts sent: for each, its chunk, its marks, its bytes.
   integer(I1P), allocatable         :: in(:)     !< The parts received.
   integer(I1P), allocatable         :: raw(:)    !< A chunk complete, to compress.
   integer(I1P), allocatable         :: packed(:) !< Room for it compressed.
   integer(I8P)                      :: me        !< This rank.
   integer(I8P)                      :: n         !< Chunks of a dataset.
   integer(I8P)                      :: width     !< Bytes of an element.
   integer(I8P)                      :: elements  !< Elements of a chunk.
   integer(I8P)                      :: message   !< Bytes of a part sent.
   integer(I8P)                      :: at        !< Bytes of the parts before one.
   integer(I8P)                      :: c, p, t   !< Counters.
   integer(I4P)                      :: i         !< Counter.

   if (self%store%ranks() == 1_I4P) return
   me = int(self%store%rank(), I8P)
   do i = 1_I4P, self%nodes_number
      if (error%failed()) return
      if (.not.self%nodes(i)%is_declared .or. self%nodes(i)%owner /= SHARED_OWNER .or. .not.holds(self, i)) cycle
      associate(node => self%nodes(i), part => self%chunks(self%nodes(i)%chunked))
         n = part%plan%n
         width = node%element%n
         elements = part%plan%elements
         message = 8_I8P + elements + elements * width
         allocate(state(2_I8P*n), least(2_I8P*n), counts(0:self%store%ranks()-1), first(0:self%store%ranks()-1))
         state = 0_I8P
         do c = 1_I8P, n
            if (allocated(part%held(c)%raw)) state(c) = 1_I8P
            if (allocated(part%held(c)%b)) state(n+c) = 1_I8P
         enddo
         least = self%store%least_I8P(merge(me, NONE, state > 0_I8P))
         state = self%store%total_I8P(state)
         counts = 0_I8P
         do c = 1_I8P, n
            if (state(n+c) > 0_I8P) then ! whole on a rank: the first of them keeps it, and it is complete on every rank
               if (allocated(part%held(c)%b) .and. least(n+c) /= me) deallocate(part%held(c)%b)
               call drop_part(c)
               part%held(c)%is_final = .true.
            elseif (state(c) > 1_I8P .and. allocated(part%held(c)%raw) .and. least(c) /= me) then
               counts(least(c)) = counts(least(c)) + message
            endif
         enddo
         first(0) = 0_I8P
         do t = 1_I8P, self%store%ranks() - 1_I8P
            first(t) = first(t-1) + counts(t-1)
         enddo
         allocate(out(sum(counts)))
         do c = 1_I8P, n ! each part to the first rank that holds one, in the order of the chunks
            if (state(n+c) > 0_I8P .or. state(c) < 2_I8P .or. .not.allocated(part%held(c)%raw) .or. least(c) == me) cycle
            t = least(c)
            out(first(t)+1:first(t)+8) = transfer(c, [0_I1P], 8)
            out(first(t)+9:first(t)+8+elements) = part%held(c)%got
            out(first(t)+9+elements:first(t)+message) = part%held(c)%raw
            first(t) = first(t) + message
            call drop_part(c)
         enddo
         call self%store%exchange(counts, out, in, error)
         if (.not.error%failed()) then
            at = 0_I8P
            do while (at + message <= size(in, kind=I8P)) ! the parts received: each element written goes in the chunk
               c = transfer(in(at+1:at+8), c)
               do p = 1_I8P, elements
                  if (in(at+8+p) == 0_I1P) cycle
                  part%held(c)%raw((p-1_I8P)*width+1:p*width) = in(at+8+elements+(p-1_I8P)*width+1:at+8+elements+p*width)
                  if (part%held(c)%got(p) == 0_I1P) then
                     part%held(c)%got(p) = 1_I1P
                     part%held(c)%filled = part%held(c)%filled + 1_I8P
                  endif
               enddo
               part%held(c)%is_dirty = .true.
               at = at + message
            enddo
         endif
         state(1:n) = 0_I8P
         do c = 1_I8P, n ! complete now: compressed, and final on every rank
            if (.not.allocated(part%held(c)%raw)) cycle
            if (part%held(c)%filled /= part%held(c)%need) cycle
            if (.not.allocated(packed)) allocate(packed(elements * width + 4_I8P))
            call move_alloc(from=part%held(c)%raw, to=raw)
            deallocate(part%held(c)%got)
            call self%hold_chunk(i, c, raw, packed)
            state(c) = 1_I8P
         enddo
         state(1:n) = self%store%total_I8P(state(1:n))
         do c = 1_I8P, n
            if (state(c) > 0_I8P) part%held(c)%is_final = .true.
         enddo
         deallocate(state, least, counts, first, out)
         if (allocated(in)) deallocate(in)
         if (allocated(packed)) deallocate(packed)
      endassociate
   enddo
   contains
      subroutine drop_part(c)
      !< Drop the part of a chunk this rank holds: sent, or overwritten by a whole chunk.
      integer(I8P), intent(in) :: c !< The chunk.

      if (allocated(self%chunks(self%nodes(i)%chunked)%held(c)%raw)) deallocate(self%chunks(self%nodes(i)%chunked)%held(c)%raw)
      if (allocated(self%chunks(self%nodes(i)%chunked)%held(c)%got)) deallocate(self%chunks(self%nodes(i)%chunked)%held(c)%got)
      self%chunks(self%nodes(i)%chunked)%held(c)%filled = 0_I8P
      self%chunks(self%nodes(i)%chunked)%held(c)%is_dirty = .false.
      endsubroutine drop_part
   endsubroutine gather_shared

   subroutine settle(self, error, image)
   !< Place the chunks of the declared datasets that wait, in the order they were declared: every rank places them the same way,
   !< from the sizes that the owners give, and only the owner writes them. A chunk waits when it is complete and not yet in the
   !< file (several ranks), or when it is filled in part and changed since it last went to the file: then a copy goes, with zeros
   !< where nothing is written yet, and the chunk stays open; the next copy goes elsewhere, the file is never written over. The
   !< index of the chunks of each such dataset is written again, after them.
   class(hdf5_writer), intent(inout) :: self     !< The file.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   logical, intent(in), optional     :: image    !< An image: a dataset whose data are not written yet is no error.
   integer(I8P), allocatable         :: sizes(:) !< Bytes, then filters left out, of every chunk; then 1 if the dataset has data.
   integer(I1P), allocatable         :: packed(:) !< Room for a chunk compressed.
   integer(I1P), allocatable         :: raw(:)   !< A chunk filled in part.
   type(chunk_plan)                  :: plan     !< The chunks of a dataset.
   integer(I8P)                      :: total    !< Chunks of the declared datasets in chunks.
   integer(I8P)                      :: k        !< Chunks before those of a dataset.
   integer(I8P)                      :: c        !< Counter.
   integer(I4P)                      :: i        !< Counter.
   integer(I4P)                      :: d        !< Datasets in chunks before one.
   integer(I4P)                      :: datasets !< Declared datasets in chunks.

   call gather_shared(self, error)
   if (error%failed()) return
   total = 0_I8P
   datasets = 0_I4P
   do i = 1_I4P, self%nodes_number
      if (.not.waits(i)) cycle
      total = total + self%chunks(self%nodes(i)%chunked)%plan%n
      datasets = datasets + 1_I4P
   enddo
   if (datasets == 0_I4P) return
   allocate(sizes(2_I8P * total + datasets))
   sizes = 0_I8P
   k = 0_I8P
   d = 0_I4P
   do i = 1_I4P, self%nodes_number
      if (.not.waits(i)) cycle
      associate(node => self%nodes(i), part => self%chunks(self%nodes(i)%chunked))
         if (node%owner == self%store%rank() .or. node%owner == SHARED_OWNER) then ! shared: each rank its chunks
            do c = 1_I8P, part%plan%n
               if (allocated(part%held(c)%raw) .and. part%held(c)%is_dirty .and. .not.allocated(part%held(c)%b)) then
                  if (.not.allocated(packed)) allocate(packed(part%plan%elements * node%element%n + 4_I8P))
                  call move_alloc(from=part%held(c)%raw, to=raw) ! out of the dataset, which pack_chunk changes
                  call pack_chunk(node, part, c, raw, packed) ! a copy of a chunk filled in part
                  call move_alloc(from=raw, to=part%held(c)%raw)
               endif
               if (allocated(part%held(c)%b)) then
                  sizes(k+c) = part%plan%bytes(c)
                  sizes(total+k+c) = part%plan%mask(c)
               endif
            enddo
            if (allocated(packed)) deallocate(packed)
            if (node%is_written .or. node%is_boxed) sizes(2_I8P*total+d+1_I8P) = 1_I8P
         endif
         k = k + part%plan%n
         d = d + 1_I4P
      endassociate
   enddo
   sizes = self%store%total_I8P(sizes)
   k = 0_I8P
   d = 0_I4P
   do i = 1_I4P, self%nodes_number
      if (.not.waits(i)) cycle
      associate(node => self%nodes(i), part => self%chunks(self%nodes(i)%chunked))
         if (.not.node%grows .and. sizes(2_I8P*total+d+1_I8P) == 0_I8P .and. .not.is_image()) then
            call error%set(HDF5_ERROR_STATE, 'the data of '//node%name//', declared compressed, are not written: '// &
                           'they must be before the file is flushed or closed')
            return
         endif
         if (any(sizes(k+1:k+part%plan%n) > 0_I8P)) then
            if (node%owner == self%store%rank() .or. node%owner == SHARED_OWNER) &
               call self%store%select_writer(self%store%rank())
            do c = 1_I8P, part%plan%n
               if (sizes(k+c) == 0_I8P) cycle
               self%n = self%store%place(self%n, sizes(k+c))
               part%plan%address(c) = self%n
               part%plan%bytes(c) = sizes(k+c)
               part%plan%mask(c) = sizes(total+k+c)
               if (allocated(part%held(c)%b)) then ! the rank that holds it: its owner, or one of the ranks if shared
                  call self%store%write_I1P(self%n, part%held(c)%b, sizes(k+c), error)
                  deallocate(part%held(c)%b)
                  part%held(c)%is_dirty = .false.
               endif
               self%n = self%n + sizes(k+c)
               if (error%failed()) exit
            enddo
            call self%store%select_writer(0_I4P)
         endif
         if (error%failed()) return
         node%layout%n = 0_I8P ! the index is written again, with the chunks in the file now
         plan = part%plan
         call self%end_chunks(i, plan, error)
         if (error%failed()) return
         k = k + part%plan%n
         d = d + 1_I4P
      endassociate
   enddo
   contains
      pure function waits(j)
      !< Return true if a dataset is declared and in chunks: its chunks are placed here, and its index written.
      integer(I4P), intent(in) :: j     !< The dataset.
      logical                  :: waits !< It is.

      waits = self%nodes(j)%is_declared .and. holds(self, j)
      endfunction waits

      pure function is_image()
      !< Return true if the commit is an image.
      logical :: is_image !< It is.

      is_image = .false.
      if (present(image)) is_image = image
      endfunction is_image
   endsubroutine settle
   subroutine finish(self, error, closing)
   !< Write the metadata after the data, then the superblock.
   class(hdf5_writer), intent(inout)        :: self    !< The file.
   type(hdf5_error),   intent(inout)        :: error   !< The error.
   logical,            intent(in), optional :: closing !< The file is closed right after.
   type(byte_writer)                 :: w     !< The metadata.
   type(byte_writer)                 :: s     !< The superblock.
   integer(I8P)                      :: base  !< Address of the metadata.
   integer(I8P)                      :: bytes !< Bytes of the metadata.
   integer(I8P), allocatable         :: laid(:) !< Their bytes and the address of every object, as rank 0 lays them out.
   type(byte_writer)                 :: own   !< The headers this rank encodes, of the datasets it owns (several ranks).
   integer(I1P), allocatable         :: parts(:) !< On rank 0, those of the other ranks, from rank 1 on: each its sizes, then
                                                 !< its headers.
   integer(I8P), allocatable         :: next(:)  !< On rank 0, for each rank, where its next size is in `parts`.
   integer(I8P), allocatable         :: taken(:) !< And where its next header is.
   integer(I4P)                      :: i     !< Counter.

   if (error%failed()) return
   ! the metadata, written by rank 0, start aligned if the store aligns, whatever their size (not known before they are laid
   ! out): never on the page of the data of another rank (szaghi/HDFor#6)
   base = self%store%place((self%n + 7_I8P) / 8_I8P * 8_I8P, huge(1_I8P))
   if (self%store%ranks() == 1_I4P) then
      if (self%entries_number > 0_I4P) call self%build_reference_lists(error) ! before the layout: they change headers
      call lay_out
      if (self%entries_number > 0_I4P) call self%patch_reference_lists(w, base) ! the addresses, now that they are known
      if (.not.error%failed() .and. w%n > 0_I8P) call self%store%write_I1P(base, w%b, w%n, error) ! none if nothing changed
      call write_anchors
      bytes = w%n
   else ! the owners encode the headers of their datasets and send them to rank 0, which lays out all in the same order
      call encode_own
      if (self%store%rank() == 0_I4P) then
         if (.not.error%failed()) call lay_out
         if (.not.error%failed() .and. w%n > 0_I8P) call self%store%write_I1P(base, w%b, w%n, error) ! none if nothing changed
         call write_anchors
      endif
      allocate(laid(self%nodes_number+1))
      laid(1) = w%n
      laid(2:) = self%nodes(1:self%nodes_number)%address
      call self%store%broadcast_I8P(laid) ! the others need only where the objects are
      do i = 1_I4P, self%nodes_number
         self%nodes(i)%address = laid(i+1_I4P)
      enddo
      bytes = laid(1)
   endif
   if (bytes > 0_I8P) self%n = base + bytes ! nothing written: the end of the file stays where it is
   if (.not.error%failed()) call put_fixups ! the addresses of the objects that references point to, now that they are placed
   ! the superblock must never be there without what it leads to: every rank knows that the metadata are written, then that
   ! they reached the file, before it is written; a rank that stopped alone would leave the others waiting in the sync
   call self%store%agree(error%failed(), error)
   if (error%failed()) return
   call flush_store
   call self%store%agree(error%failed(), error)
   if (error%failed()) return
   if (self%is_swmr) call anchor_all ! from now on every object keeps its address: a reader holds it
   call s%put_bytes(SIGNATURE, 8_I8P)
   call s%put(merge(3_I8P, 2_I8P, self%is_swmr), 1) ! version: 3 for a file read while it is written
   call s%put(8_I8P, 1)                  ! bytes of an address
   call s%put(8_I8P, 1)                  ! bytes of a length
   call s%put(merge(merge(0_I8P, 5_I8P, closes()), 0_I8P, self%is_swmr), 1) ! of 3: open to be written, read while written
   call s%put(0_I8P, 8)                  ! base address
   call s%put(self%extension, 8)         ! the extension of a file changed, kept; none in a new one
   call s%put(self%n, 8)                 ! end of the file
   call s%put(self%nodes(1)%address, 8)  ! root group
   call s%put(lookup3(s%b, s%n), 4)
   call self%store%write_I1P(0_I8P, s%b, s%n, error)
   ! the superblock handed to the system, readable; made durable by the next sync, as the library leaves it (one sync a flush,
   ! the one above, which keeps the order: a crash of the machine leaves the file as at this flush or at the one before)
   if (closes()) then
      call flush_store
   elseif (.not.error%failed()) then
      call self%store%publish(error)
   endif
   contains
      subroutine anchor_all
      !< In a file read while it is written: every object laid out new keeps its address from now on, its first block of the
      !< size it was laid out (a reader that holds the address reads its new messages through it, as HDF5's SWMR reader).
      integer(I4P) :: j !< Counter.

      do j = 1_I4P, self%nodes_number
         associate(node => self%nodes(j))
            if (node%is_gone .or. node%link_kind /= 0_I4P .or. node%is_anchored .or. node%is_kept) cycle
            if (node%address == UNDEFINED_ADDRESS .or. node%first_bytes == 0_I8P) cycle
            node%is_anchored = .true.
            node%anchor_version = 2_I4P
            node%anchor = node%first_bytes
         endassociate
      enddo
      endsubroutine anchor_all

      subroutine write_anchors
      !< Write the first block of each object there before that changed, rewritten to lead to its new messages, at its address:
      !< after the metadata it leads to.
      integer(I4P) :: j !< Counter.

      do j = 1_I4P, self%nodes_number
         if (self%nodes(j)%anchored%n == 0_I8P) cycle
         if (.not.error%failed()) call self%store%write_I1P(self%nodes(j)%address, self%nodes(j)%anchored%b, &
                                                            self%nodes(j)%anchored%n, error)
         self%nodes(j)%anchored%n = 0_I8P
      enddo
      endsubroutine write_anchors

      subroutine lay_out
      !< Lay the metadata out after the data: every header gets its address. In a file of several ranks rank 0 does it alone,
      !< and gives the addresses to the others: 16 ranks of a machine laying out the same metadata at once closed 10^5 datasets
      !< 7 times slower than one rank (szaghi/HDFor#4 5.4). There the headers that their owners encoded (`encode_own`) are
      !< copied as they came, in the same order: the file is the same, byte for byte, as when rank 0 encoded them all.

      integer(I4P), allocatable :: order(:) !< The objects in the order they are laid out.
      integer(I4P)              :: o        !< Counter.

      call order_of(order)
      do o = 1_I4P, size(order, kind=I4P) ! what a group holds comes before it
         i = order(o)
         if (self%nodes(i)%link_kind /= 0_I4P) cycle ! a soft or external link: no header, only a link in its group
         if (self%nodes(i)%is_gone) cycle             ! deleted: no link leads to it
         if (self%nodes(i)%is_kept .and. .not.self%nodes(i)%is_changed) cycle ! there before, as it was: it stays where it is
         if (allocated(next)) then
            if (encoder(i) > 0_I4P) then ! encoded by its owner: its header as it came
               call take_part(encoder(i))
               cycle
            endif
         endif
         if (self%nodes(i)%is_group) then
            call put_group(self, i, w, base, error)
         elseif (self%nodes(i)%is_kept .and. self%nodes(i)%is_declared) then ! there before, and grows
            call put_grown(self%nodes(i), w, base)
         elseif (self%nodes(i)%is_kept) then
            call put_header(self%nodes(i), self%nodes(i)%kept, w, base)
         else
            call put_dataset(self%nodes(i), w, base)
         endif
         if (error%failed()) exit
      enddo
      endsubroutine lay_out

      subroutine order_of(order)
      !< Return the order of the layout, what a group holds before it: the objects from the last added to the first (an object is
      !< added after its group); after a move (a group may then hold an object added before it), what each group holds, depth
      !< first, then the group.
      integer(I4P), allocatable, intent(out) :: order(:) !< The objects.
      integer(I4P), allocatable              :: stack(:), child(:) !< Groups on the way, and the next object of each.
      integer(I4P)                           :: n, top, j !< Objects ordered, groups on the way, an object.

      if (.not.self%is_moved) then
         order = [(j, j=self%nodes_number, 1_I4P, -1_I4P)]
         return
      endif
      allocate(order(self%nodes_number), stack(self%nodes_number), child(self%nodes_number))
      n = 0_I4P
      top = 1_I4P
      stack(1) = 1_I4P
      child(1) = self%nodes(1)%first
      do while (top > 0_I4P)
         j = child(top)
         if (j > 0_I4P) then
            child(top) = self%nodes(j)%next
            if (self%nodes(j)%first > 0_I4P) then ! a group holding objects: they first
               top = top + 1_I4P
               stack(top) = j
               child(top) = self%nodes(j)%first
            else
               n = n + 1_I4P
               order(n) = j
            endif
         else ! what the group holds is ordered: the group
            n = n + 1_I4P
            order(n) = stack(top)
            top = top - 1_I4P
         endif
      enddo
      order = order(1:n)
      endsubroutine order_of

      pure function encoder(j) result(rank)
      !< Return the rank that encodes the header of an object, in a file of several ranks: the owner of a dataset added in
      !< this file and not shared; rank 0 for every other object (groups, shared datasets, those there before).
      integer(I4P), intent(in) :: j    !< The object.
      integer(I4P)             :: rank !< The rank.

      rank = 0_I4P
      associate(node => self%nodes(j))
         if (.not.node%is_group .and. node%link_kind == 0_I4P .and. .not.node%is_kept .and. node%owner > 0_I4P) &
            rank = node%owner
      endassociate
      endfunction encoder

      subroutine encode_own
      !< Encode the headers of the datasets this rank owns, in the order of `lay_out`, and send them to rank 0, each rank its
      !< sizes then its headers (one exchange, every rank): their addresses come from rank 0. Rank 0 encodes its own with the
      !< rest; it keeps where the part of each rank starts. A gather and one write by rank 0: the owners' headers written
      !< each by its rank, together, took longer than rank 0 encoding them all (256 ranks, PBS job 201010).
      type(byte_writer)         :: out     !< What this rank sends: its sizes, then its headers.
      integer(I8P), allocatable :: counts(:) !< Bytes for each rank.
      integer(I8P), allocatable :: owned(:)  !< On rank 0, the headers each rank encodes.
      integer(I1P)              :: none(1) !< Nothing to send.
      integer(I8P)              :: first   !< Bytes before a header.
      integer(I8P)              :: at      !< Bytes of `parts` before the part of a rank.
      integer(I8P)              :: k       !< Counter.
      integer(I4P)              :: me      !< This rank.
      integer(I4P)              :: r       !< A rank.

      me = self%store%rank()
      allocate(counts(0:self%store%ranks()-1_I4P), source=0_I8P)
      if (me /= 0_I4P) then
         do i = self%nodes_number, 1_I4P, -1_I4P
            if (encoder(i) /= me) cycle
            first = own%n
            call put_dataset(self%nodes(i), own, 0_I8P)
            call out%put(own%n - first, 8)
         enddo
         if (own%n > 0_I8P) call out%put_bytes(own%b, own%n)
         counts(0) = out%n
      endif
      if (out%n > 0_I8P) then
         call self%store%exchange(counts, out%b(1:out%n), parts, error)
      else
         call self%store%exchange(counts, none(1:0), parts, error)
      endif
      if (me /= 0_I4P .or. error%failed()) return
      allocate(owned(0:self%store%ranks()-1_I4P), source=0_I8P)
      do i = 1_I4P, self%nodes_number
         if (encoder(i) > 0_I4P) owned(encoder(i)) = owned(encoder(i)) + 1_I8P
      enddo
      allocate(next(0:self%store%ranks()-1_I4P), taken(0:self%store%ranks()-1_I4P), source=0_I8P)
      at = 0_I8P
      do r = 1_I4P, self%store%ranks() - 1_I4P
         next(r) = at
         taken(r) = at + 8_I8P * owned(r)
         at = taken(r)
         do k = 0_I8P, owned(r) - 1_I8P
            at = at + size_at(next(r) + 8_I8P * k)
         enddo
      enddo
      endsubroutine encode_own

      subroutine take_part(r)
      !< Append to the metadata of rank 0 the next header that rank r encoded; it gets its address.
      integer(I4P), intent(in) :: r !< The rank.
      integer(I8P)             :: n !< Bytes of the header.

      n = size_at(next(r))
      next(r) = next(r) + 8_I8P
      self%nodes(i)%address = base + w%n
      call w%put_bytes(parts(taken(r)+1_I8P:taken(r)+n), n)
      taken(r) = taken(r) + n
      endsubroutine take_part

      pure function size_at(at) result(n)
      !< Return the size of a header sent to rank 0: 8 bytes of `parts` after the first `at`, little-endian.
      integer(I8P), intent(in) :: at !< Bytes before it.
      integer(I8P)             :: n  !< The size.
      integer(I4P)             :: q  !< Counter.

      n = 0_I8P
      do q = 8_I4P, 1_I4P, -1_I4P
         n = ior(ishft(n, 8), iand(int(parts(at+q), I8P), 255_I8P))
      enddo
      endfunction size_at

      function closes()
      !< Return true if the file is closed right after.
      logical :: closes !< It is.

      closes = .false.
      if (present(closing)) closes = closing
      endfunction closes

      subroutine put_fixups
      !< Write, at each place that holds the address of an object, the address of its header.
      integer(I1P) :: b(8)    !< An address, little-endian.
      integer(I4P) :: k, j, q !< Counters.

      do k = 1_I4P, self%fixups_number
         j = self%find(self%fixups(k)%target)
         if (j <= 0_I4P) cycle ! checked when the reference was written
         do q = 1_I4P, 8_I4P
            b(q) = to_i1p(iand(ishft(self%nodes(j)%address, -8 * (q - 1_I4P)), 255_I8P))
         enddo
         call self%store%write_I1P(self%fixups(k)%at, b, 8_I8P, error)
         if (error%failed()) return
      enddo
      endsubroutine put_fixups

      subroutine flush_store
      !< Hand the bytes to the system; before a close, as the store wants it then.
      logical :: is_closing !< The file is closed right after.

      is_closing = .false.
      if (present(closing)) is_closing = closing
      if (is_closing) then
         call self%store%flush_at_close(error)
      else
         call self%store%flush(error)
      endif
      endsubroutine flush_store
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

   subroutine put_anchored(node, messages, w, base)
   !< Append the new messages of an object there before, in a block that its first block, rewritten in place (`anchored`, written
   !< at its address after the metadata), leads to by a continuation message: its address stays, and so every reference to it.
   !< The first block keeps its size and the version of the header: of version 2, a continuation, null messages, its checksum;
   !< of version 1, the same in the framing of version 1 (and the new block too). Nothing is appended if the first block is too
   !< small to lead anywhere: the object then gets a new header elsewhere.
   type(writer_node), intent(inout) :: node     !< The object.
   type(byte_writer), intent(in)    :: messages !< The messages, each with its head as in a header of version 2.
   type(byte_writer), intent(inout) :: w        !< The metadata.
   integer(I8P),      intent(in)    :: base     !< Address of the metadata.
   type(byte_writer)                :: block    !< The new block.
   type(byte_writer)                :: a        !< The first block, rewritten.
   integer(I8P)                     :: data     !< Bytes of the messages of the first block.
   integer(I8P)                     :: rest     !< Of them, after the continuation.
   integer(I8P)                     :: wide     !< Bytes of the size of the messages (version 2).
   integer(I8P)                     :: count_   !< Messages of the header (version 1).
   integer(I8P)                     :: at       !< Where the block starts in the metadata.
   logical                          :: fits     !< The first block can lead to the new one.

   a%n = 0_I8P
   node%anchored = a
   fits = .false.
   if (node%anchor_version == 2_I4P) then
      do wide = 1_I8P, 8_I8P ! the smallest size of the size that fits, 1, 2, 4 or 8 bytes
         if (wide /= 1_I8P .and. wide /= 2_I8P .and. wide /= 4_I8P .and. wide /= 8_I8P) cycle
         data = node%anchor - 6_I8P - wide - 4_I8P
         rest = data - 20_I8P
         if (rest < 0_I8P) exit
         if (wide < 8_I8P) then
            if (data >= ishft(1_I8P, 8 * int(wide))) cycle
         endif
         if (rest == 0_I8P .or. rest >= 4_I8P) then
            fits = .true.
            exit
         endif
      enddo
      if (.not.fits) return
      call block%put_text('OCHK')
      call block%put_bytes(messages%b, messages%n)
      if (node%attributes%n > 0_I8P) call block%put_bytes(node%attributes%b, node%attributes%n)
      call block%put(lookup3(block%b(1:block%n), block%n), 4)
      at = w%n
      call w%put_bytes(block%b, block%n)
      call a%put_text('OHDR')
      call a%put(2_I8P, 1)
      call a%put(merge(0_I8P, merge(1_I8P, merge(2_I8P, 3_I8P, wide == 4_I8P), wide == 2_I8P), wide == 1_I8P), 1)
      call a%put(data, int(wide))
      call put_head(a, MESSAGE_CONTINUATION, 16_I8P, 0_I8P)
      call a%put(base + at, 8)
      call a%put(block%n, 8)
      do while (rest > 0_I8P) ! null messages, of 65535 bytes at most
         count_ = min(rest - 4_I8P, 65535_I8P)
         if (rest - 4_I8P - count_ > 0_I8P .and. rest - 4_I8P - count_ < 4_I8P) count_ = count_ - 4_I8P
         call put_head(a, 0_I4P, count_, 0_I8P)
         call a%pad(a%n + count_)
         rest = rest - 4_I8P - count_
      enddo
      call a%put(lookup3(a%b(1:a%n), a%n), 4)
   elseif (node%anchor_version == 1_I4P) then
      data = node%anchor - 16_I8P
      rest = data - 24_I8P
      if (rest < 0_I8P .or. mod(data, 8_I8P) /= 0_I8P) return
      count_ = 0_I8P
      call frame(messages)
      call frame(node%attributes)
      if (count_ < 0_I8P) return
      call w%align(8_I8P) ! the blocks of a header of version 1 start aligned
      at = w%n
      call w%put_bytes(block%b, block%n)
      call a%put(1_I8P, 1)
      call a%put(0_I8P, 1)
      call a%put(count_ + 1_I8P + (rest + 65535_I8P) / 65536_I8P, 2) ! with the continuation and the null messages
      call a%put(node%hard_links, 4)
      call a%put(data, 4)
      call a%pad(16_I8P)
      call a%put(int(MESSAGE_CONTINUATION, I8P), 2)
      call a%put(16_I8P, 2)
      call a%put(0_I8P, 4)
      call a%put(base + at, 8)
      call a%put(block%n, 8)
      do while (rest > 0_I8P) ! null messages, of 65528 bytes at most (a multiple of 8)
         count_ = min(rest - 8_I8P, 65528_I8P)
         call a%put(0_I8P, 2)
         call a%put(count_, 2)
         call a%put(0_I8P, 4)
         call a%pad(a%n + count_)
         rest = rest - 8_I8P - count_
      enddo
   else
      return
   endif
   node%anchored = a
   contains
      subroutine frame(m)
      !< Append messages framed as in a header of version 1 to the new block: a head of 8 bytes, the data to a multiple of 8.
      type(byte_writer), intent(in) :: m    !< The messages, framed as in a header of version 2.
      integer(I8P)                  :: p, n, padded !< A message: bytes before it, its bytes, them to a multiple of 8.

      p = 0_I8P
      do while (p + 4_I8P <= m%n .and. count_ >= 0_I8P)
         n = iand(int(m%b(p+2), I8P), 255_I8P) + 256_I8P * iand(int(m%b(p+3), I8P), 255_I8P)
         padded = (n + 7_I8P) / 8_I8P * 8_I8P
         if (padded > 65535_I8P .or. p + 4_I8P + n > m%n) then
            count_ = -1_I8P ! does not fit a header of version 1
            return
         endif
         call block%put(iand(int(m%b(p+1), I8P), 255_I8P), 2)
         call block%put(padded, 2)
         call block%put(iand(int(m%b(p+4), I8P), 255_I8P), 1)
         call block%put(0_I8P, 3)
         if (n > 0_I8P) call block%put_bytes(m%b(p+5:p+4+n), n)
         call block%pad(block%n + padded - n)
         count_ = count_ + 1_I8P
         p = p + 4_I8P + n
      enddo
      endsubroutine frame
   endsubroutine put_anchored

   subroutine put_header(node, given, w, base)
   !< Append an object header: the messages given, then the attributes. An object with attributes lists them in an attribute
   !< info message, if the messages have none: without it the library counts none (H5Oget_info, H5Aget_num_attrs), though
   !< it finds them one by one.
   type(writer_node), intent(inout) :: node     !< The object; it gets its address.
   type(byte_writer), intent(in)    :: given    !< The messages.
   type(byte_writer), intent(inout) :: w        !< The metadata.
   integer(I8P),      intent(in)    :: base     !< Address of the metadata.
   type(byte_writer)                :: messages !< Them, and the attribute info if needed.
   integer(I8P)                     :: n        !< Bytes of the messages.
   integer(I8P)                     :: first    !< Bytes before the header.
   integer(I8P)                     :: flags    !< Flags of the header.
   integer(I4P)                     :: wide     !< Bytes of the size.

   messages = given
   if (node%attributes%n > 0_I8P .and. .not.has_info()) then ! compact: version 0, nothing tracked, no heap, no index
      call put_head(messages, MESSAGE_ATTRIBUTE_INFO, 18_I8P, 0_I8P)
      call messages%put(0_I8P, 1)
      call messages%put(0_I8P, 1)
      call messages%put(UNDEFINED_ADDRESS, 8)
      call messages%put(UNDEFINED_ADDRESS, 8)
   endif
   if ((node%is_kept .or. node%is_anchored) .and. node%anchor_version > 0_I4P) then ! it keeps its address: its first
      call put_anchored(node, messages, w, base)                                    ! block, in place, leads here
      if (node%anchored%n > 0_I8P) return
   endif
   n = messages%n + node%attributes%n
   first = w%n
   node%address = base + first
   flags = 0_I8P
   if (n > 255_I8P) flags = 1_I8P
   if (n > 65535_I8P) flags = 2_I8P
   wide = int(ishft(1_I8P, flags), I4P)
   call w%put_text('OHDR')
   call w%put(2_I8P, 1)
   call w%put(flags, 1)
   call w%put(n, wide)
   call w%put_bytes(messages%b, messages%n)
   if (node%attributes%n > 0_I8P) call w%put_bytes(node%attributes%b, node%attributes%n)
   call seal(w, first)
   node%first_bytes = w%n - first
   contains
      logical function has_info()
      !< Return true if the messages given have an attribute info message.
      integer(I8P) :: at, k !< A message: bytes before it, its bytes.

      has_info = .false.
      at = 0_I8P
      do while (at + 4_I8P <= given%n)
         if (iand(int(given%b(at+1), I4P), 255_I4P) == MESSAGE_ATTRIBUTE_INFO) then
            has_info = .true.
            return
         endif
         k = iand(int(given%b(at+2), I8P), 255_I8P) + 256_I8P * iand(int(given%b(at+3), I8P), 255_I8P)
         at = at + 4_I8P + k
      enddo
      endfunction has_info
   endsubroutine put_header

   subroutine seal(w, first)
   !< Append the checksum of what was appended after the first bytes.
   type(byte_writer), intent(inout) :: w     !< The metadata.
   integer(I8P),      intent(in)    :: first !< Bytes before the block.

   call w%put(lookup3(w%b(first+1:w%n), w%n - first), 4)
   endsubroutine seal

   subroutine put_grown(node, w, base)
   !< Append the header of a dataset there before that grows: its shape and its layout written again, its other messages as they
   !< were.
   type(writer_node), intent(inout) :: node !< The dataset.
   type(byte_writer), intent(inout) :: w    !< The metadata.
   integer(I8P),      intent(in)    :: base !< Address of the metadata.
   type(byte_writer)                :: m    !< The messages.
   type(byte_writer)                :: part !< A message.

   call encode_shape(part, node%shape)
   call put_head(m, MESSAGE_DATASPACE, part%n, 0_I8P)
   call m%put_bytes(part%b, part%n)
   if (node%kept%n > 0_I8P) call m%put_bytes(node%kept%b, node%kept%n)
   call put_head(m, MESSAGE_LAYOUT, node%layout%n, 0_I8P)
   call m%put_bytes(node%layout%b, node%layout%n)
   call put_header(node, m, w, base)
   endsubroutine put_grown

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
   if (node%filters%n > 0_I8P) then
      call put_head(m, MESSAGE_FILTERS, node%filters%n, 1_I8P)
      call m%put_bytes(node%filters%b, node%filters%n)
   endif
   if (node%extra%n > 0_I8P) call m%put_bytes(node%extra%b, node%extra%n) ! with their heads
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
   integer(I8P)                      :: creation !< Address of the B-tree by the order of creation.
   integer(I4P)                      :: j     !< An object of the group.

   heap = UNDEFINED_ADDRESS
   tree = UNDEFINED_ADDRESS
   creation = UNDEFINED_ADDRESS
   if (self%nodes(i)%links > COMPACT_MAX) call put_links(self, i, w, base, heap, tree, error, creation)
   if (error%failed()) return
   if (self%nodes(i)%is_ordered) then ! the order of creation kept and indexed: the highest order given, the B-tree by it if dense
      call put_head(m, MESSAGE_LINK_INFO, 34_I8P, 0_I8P)
      call m%put(0_I8P, 1)
      call m%put(3_I8P, 1)
      call m%put(max(0_I8P, self%nodes(i)%next_order - 1_I8P), 8)
      call m%put(heap, 8)
      call m%put(tree, 8)
      call m%put(creation, 8)
   else
      call put_head(m, MESSAGE_LINK_INFO, 18_I8P, 0_I8P)
      call m%put(0_I8P, 1) ! version
      call m%put(0_I8P, 1) ! the order of creation is not kept
      call m%put(heap, 8)
      call m%put(tree, 8)
   endif
   call put_head(m, MESSAGE_GROUP_INFO, 2_I8P, 1_I8P)
   call m%put(0_I8P, 2)
   if (self%nodes(i)%links <= COMPACT_MAX) then
      j = self%nodes(i)%first
      do while (j > 0_I4P)
         link%n = 0_I8P
         call put_link(link, self%nodes(j), self%nodes(i)%is_ordered)
         call put_head(m, MESSAGE_LINK, link%n, 0_I8P)
         call m%put_bytes(link%b, link%n)
         j = self%nodes(j)%next
      enddo
   endif
   if (self%nodes(i)%kept%n > 0_I8P) call m%put_bytes(self%nodes(i)%kept%b, self%nodes(i)%kept%n) ! there before
   call put_header(self%nodes(i), m, w, base)
   endsubroutine put_group

   subroutine put_link(w, node, track_order)
   !< Append the message of a link to an object, with its order of creation if the groups keep it.
   type(byte_writer), intent(inout) :: w    !< The message.
   type(writer_node), intent(in)    :: node !< The object.
   logical,           intent(in)    :: track_order !< The order of creation goes with the link.
   integer(I8P)                     :: n    !< Bytes of the name.
   integer(I8P)                     :: utf8 !< 1 if the name is not ASCII.
   integer(I8P)                     :: wide !< 1 if the number of bytes takes two.
   integer(I8P)                     :: ordered !< 4 if the order of creation goes with the link.

   n = len(node%name, kind=I8P)
   utf8 = character_set(node%name)
   wide = merge(1_I8P, 0_I8P, n > 255_I8P)
   call w%put(1_I8P, 1)                  ! version
   ordered = merge(4_I8P, 0_I8P, track_order)
   if (node%link_kind /= 0_I4P) then     ! a soft link, or external: its kind given
      call w%put(wide + 8_I8P + ordered + 16_I8P * utf8, 1)
      call w%put(int(node%link_kind, I8P), 1)
   else
      call w%put(wide + ordered + 16_I8P * utf8, 1) ! a hard link
   endif
   if (track_order) call w%put(node%order, 8)
   if (utf8 == 1_I8P) call w%put(utf8, 1)
   call w%put(n, int(1_I8P + wide, I4P))
   call w%put_text(node%name)
   if (node%link_kind == 1_I4P) then
      call w%put(len(node%link_path, kind=I8P), 2)
      call w%put_text(node%link_path)
   elseif (node%link_kind == 64_I4P) then ! its flags, 0; the file and the path, each null-ended
      call w%put(3_I8P + len(node%link_file, kind=I8P) + len(node%link_path, kind=I8P), 2)
      call w%put(0_I8P, 1)
      call w%put_text(node%link_file//achar(0)//node%link_path//achar(0))
   else
      call w%put(node%address, 8)
   endif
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

   subroutine put_links(self, group, w, base, heap_address, tree_address, error, creation_address)
   !< Append the links of a group as a fractal heap of one block and a B-tree of the hashes of the names.
   class(hdf5_writer), intent(inout) :: self         !< The file.
   integer(I4P),       intent(in)    :: group        !< The group.
   type(byte_writer),  intent(inout) :: w            !< The metadata.
   integer(I8P),       intent(in)    :: base         !< Address of the metadata.
   integer(I8P),       intent(out)   :: heap_address !< Address of the heap.
   integer(I8P),       intent(out)   :: tree_address !< Address of the B-tree.
   type(hdf5_error),   intent(inout) :: error        !< The error.
   integer(I8P),       intent(out)   :: creation_address !< Address of the B-tree by the order of creation, if kept.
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
   integer(I8P)                      :: i, k         !< Counters.
   integer(I4P)                      :: j            !< An object.

   n = self%nodes(group)%links
   allocate(hash(n), offset(n), bytes(n), node(n), order(n))
   size_ = HEAD + 4_I8P
   j = self%nodes(group)%first
   do i = 1_I8P, n
      node(i) = j
      order(i) = int(i, I4P)
      hash(i) = hash_of_name(self%nodes(j)%name)
      size_ = size_ + 14_I8P + len(self%nodes(j)%name) + merge(8_I8P, 0_I8P, self%nodes(group)%is_ordered)
      if (self%nodes(j)%link_kind == 1_I4P) size_ = size_ + 3_I8P + len(self%nodes(j)%link_path)
      if (self%nodes(j)%link_kind == 64_I4P) size_ = size_ + 6_I8P + len(self%nodes(j)%link_path) + &
                                                     len(self%nodes(j)%link_file)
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
      call put_link(w, self%nodes(node(i)), self%nodes(group)%is_ordered)
      bytes(i) = w%n - first - offset(i)
   enddo
   call w%pad(first + size_)
   call w%patch(first + HEAD, lookup3(w%b(first+1:w%n), size_), 4)
   ! the B-tree
   call sort_links(self, node, hash, order)
   call put_tree(w, base, hash, offset, bytes, order, tree_address)
   creation_address = UNDEFINED_ADDRESS
   if (self%nodes(group)%is_ordered) then ! the B-tree by the order of creation: the links are in it already
      do i = 1_I8P, n ! the records sorted by the order of creation: the links of a group there before come by name
         hash(i) = self%nodes(node(i))%order
         k = i
         do while (k > 1_I8P)
            if (hash(order(k-1)) <= hash(i)) exit
            order(k) = order(k-1)
            k = k - 1_I8P
         enddo
         order(k) = int(i, I4P)
      enddo
      call put_tree(w, base, hash, offset, bytes, order, creation_address, kind=6_I4P)
   endif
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

   subroutine put_tree(w, base, hash, offset, bytes, order, address, kind)
   !< Append the version 2 B-tree of the links of a group.
   type(byte_writer), intent(inout) :: w         !< The metadata.
   integer(I8P),      intent(in)    :: base      !< Address of the metadata.
   integer(I8P),      intent(in)    :: hash(:)   !< Hash of each name.
   integer(I8P),      intent(in)    :: offset(:) !< Offset of each link in the heap.
   integer(I8P),      intent(in)    :: bytes(:)  !< Bytes of each link.
   integer(I4P),      intent(in)    :: order(:)  !< The links by hash.
   integer(I8P),      intent(out)   :: address   !< Address of the B-tree.
   integer(I4P),      intent(in), optional :: kind !< 5, the links by the hash of their names (default); 6, by creation.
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
   integer(I4P)                     :: kind_     !< What the records are.
   integer(I8P)                     :: key       !< Bytes of their key: a hash, or a creation order.
   integer(I8P)                     :: record_   !< Bytes of a record.

   kind_ = 5_I4P
   if (present(kind)) kind_ = kind
   key = merge(8_I8P, 4_I8P, kind_ == 6_I4P)
   record_ = key + 7_I8P
   n = size(order, kind=I8P)
   node_size = NODE_MIN
   do while (node_size < NODE_MAX .and. (node_size - 10_I8P) / record_ < n)
      node_size = 2_I8P * node_size
   enddo
   most = (node_size - 10_I8P) / record_
   capacity(0) = most
   count_size = bytes_for(most)
   total_size(0) = 0_I4P
   depth = 0_I4P
   do while (capacity(depth) < n)
      pointer_ = 8_I8P + count_size + total_size(depth)
      depth = depth + 1_I4P
      most = (node_size - 10_I8P - pointer_) / (record_ + pointer_)
      capacity(depth) = (most + 1_I8P) * capacity(depth-1) + most
      total_size(depth) = bytes_for(capacity(depth))
   enddo
   call put_node(1_I8P, n, depth, root, held)
   address = base + w%n
   first = w%n
   call w%put_text('BTHD')
   call w%put(0_I8P, 1)
   call w%put(int(kind_, I8P), 1) ! the links, by name or by creation
   call w%put(node_size, 4)
   call w%put(record_, 2)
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
      call w%put(int(kind_, I8P), 1)
      do k = 1_I8P, records
         call w%put(hash(order(own(k))), int(key, I4P))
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
   subroutine put_texts(self, x, bytes, error)
   !< Put texts of variable length in collections of the global heap after the end of the file, each without its trailing blanks;
   !< return their elements, 16 bytes each, little-endian: its length, the address of its collection and its index there.
   class(hdf5_writer),        intent(inout) :: self     !< The file.
   character(*),              intent(in)    :: x(:)     !< The texts.
   integer(I1P), allocatable, intent(out)   :: bytes(:) !< Their elements.
   type(hdf5_error),          intent(inout) :: error    !< The error.
   integer(I8P), parameter :: OBJECTS_MAX = 65535_I8P !< Most objects of a collection: their index has 2 bytes.
   type(byte_writer)       :: heap   !< A collection.
   integer(I8P)            :: n      !< Bytes of a text.
   integer(I8P)            :: used   !< Bytes of a collection taken by its objects.
   integer(I8P)            :: total  !< Bytes of the collection.
   integer(I8P)            :: at     !< Its address.
   integer(I8P)            :: last   !< The last text of the collection.
   integer(I8P)            :: m      !< Texts.
   integer(I8P)            :: i, j, k !< Counters.

   m = size(x, kind=I8P)
   allocate(bytes(16_I8P*m))
   j = 1_I8P
   do while (j <= m)
      used = 16_I8P
      last = j - 1_I8P
      do while (last < m .and. last - j + 1_I8P < OBJECTS_MAX)
         last = last + 1_I8P
         used = used + 16_I8P + (len_trim(x(last), kind=I8P) + 7_I8P) / 8_I8P * 8_I8P
      enddo
      total = max(4096_I8P, used + 16_I8P) ! room for the object of the free space
      at = (self%n + 7_I8P) / 8_I8P * 8_I8P
      heap%n = 0_I8P
      call heap%put_text('GCOL')
      call heap%put(1_I8P, 1)
      call heap%put(0_I8P, 3)
      call heap%put(total, 8)
      do k = j, last
         n = len_trim(x(k), kind=I8P)
         call heap%put(k - j + 1_I8P, 2) ! its index, from 1
         call heap%put(0_I8P, 2)          ! references: none, as the library writes them
         call heap%put(0_I8P, 4)
         call heap%put(n, 8)
         do i = 1_I8P, n
            call heap%put(int(iand(ichar(x(k)(i:i)), 255), I8P), 1)
         enddo
         call heap%pad(heap%n + mod(8_I8P - mod(n, 8_I8P), 8_I8P))
         bytes((k-1)*16+1:(k-1)*16+4) = transfer(int(n, I4P), bytes(1:4))
         bytes((k-1)*16+5:(k-1)*16+12) = transfer(at, bytes(1:8))
         bytes((k-1)*16+13:(k-1)*16+16) = transfer(int(k - j + 1_I8P, I4P), bytes(1:4))
      enddo
      call heap%put(0_I8P, 2)                ! the free space
      call heap%put(0_I8P, 2)
      call heap%put(0_I8P, 4)
      call heap%put(total - used, 8)
      call heap%pad(total)
      call self%store%write_I1P(at, heap%b, total, error)
      if (error%failed()) then
         self%is_broken = .true.
         return
      endif
      self%n = at + total
      j = last + 1_I8P
   enddo
   if (.not.is_host_little()) then ! the elements are little-endian
      do k = 1_I8P, m
         bytes((k-1)*16+1:(k-1)*16+4) = bytes((k-1)*16+4:(k-1)*16+1:-1)
         bytes((k-1)*16+5:(k-1)*16+12) = bytes((k-1)*16+12:(k-1)*16+5:-1)
         bytes((k-1)*16+13:(k-1)*16+16) = bytes((k-1)*16+16:(k-1)*16+13:-1)
      enddo
   endif
   endsubroutine put_texts

   subroutine add_fixup(self, at, target)
   !< Keep a place of the file that holds the address of an object: it is written at every commit, when the object has its
   !< place (references).
   class(hdf5_writer), intent(inout) :: self   !< The file.
   integer(I8P),       intent(in)    :: at     !< The place.
   character(*),       intent(in)    :: target !< Path of the object.
   type(address_fixup), allocatable  :: grown(:) !< More places.

   if (.not.allocated(self%fixups)) allocate(self%fixups(16))
   if (self%fixups_number == size(self%fixups)) then
      allocate(grown(2 * size(self%fixups)))
      grown(1:self%fixups_number) = self%fixups(1:self%fixups_number)
      call move_alloc(from=grown, to=self%fixups)
   endif
   self%fixups_number = self%fixups_number + 1_I4P
   self%fixups(self%fixups_number)%at = at
   self%fixups(self%fixups_number)%target = target
   endsubroutine add_fixup

   subroutine put_objects(self, data, sizes, counts, bytes, error, places)
   !< Put objects of variable length in collections of the global heap after the end of the file: the bytes of each a piece of
   !< `data`, `sizes` of them; return their elements, 16 bytes each, little-endian: the length the element tells (`counts`:
   !< numbers of a sequence), the address of its collection and its index there. An object of no bytes is no object: its
   !< element is its length, 0, and no address, as the library writes it.
   class(hdf5_writer),        intent(inout) :: self      !< The file.
   integer(I1P),              intent(in)    :: data(:)   !< The bytes of the objects, one after the other.
   integer(I8P),              intent(in)    :: sizes(:)  !< Bytes of each.
   integer(I8P),              intent(in)    :: counts(:) !< Length of each, as its element tells it.
   integer(I1P), allocatable, intent(out)   :: bytes(:)  !< Their elements.
   type(hdf5_error),          intent(inout) :: error     !< The error.
   integer(I8P),              intent(out), optional :: places(:) !< Where the bytes of each object are in the file.
   integer(I8P), parameter :: OBJECTS_MAX = 65535_I8P !< Most objects of a collection: their index has 2 bytes.
   type(byte_writer)       :: heap    !< A collection.
   integer(I8P)            :: used    !< Bytes of a collection taken by its objects.
   integer(I8P)            :: total   !< Bytes of the collection.
   integer(I8P)            :: at      !< Its address.
   integer(I8P)            :: last    !< The last object of the collection.
   integer(I8P)            :: index   !< Index of an object in its collection.
   integer(I8P)            :: m       !< Objects.
   integer(I8P)            :: j, k    !< Counters.
   integer(I8P), allocatable :: first(:) !< Bytes of data before each object.

   m = size(sizes, kind=I8P)
   allocate(bytes(16_I8P*m))
   bytes = 0_I1P
   allocate(first(m + 1_I8P))
   first(1) = 0_I8P
   do k = 1_I8P, m
      first(k+1) = first(k) + sizes(k)
   enddo
   do k = 1_I8P, m ! the length of each element, little-endian
      call put_le(bytes((k-1)*16+1:(k-1)*16+4), counts(k), 4)
   enddo
   j = 1_I8P
   do while (j <= m)
      if (sizes(j) == 0_I8P) then ! no object
         j = j + 1_I8P
         cycle
      endif
      used = 16_I8P
      last = j - 1_I8P
      index = 0_I8P
      do while (last < m .and. index < OBJECTS_MAX)
         last = last + 1_I8P
         if (sizes(last) > 0_I8P) then
            index = index + 1_I8P
            used = used + 16_I8P + (sizes(last) + 7_I8P) / 8_I8P * 8_I8P
         endif
      enddo
      total = max(4096_I8P, used + 16_I8P) ! room for the object of the free space
      at = (self%n + 7_I8P) / 8_I8P * 8_I8P
      heap%n = 0_I8P
      call heap%put_text('GCOL')
      call heap%put(1_I8P, 1)
      call heap%put(0_I8P, 3)
      call heap%put(total, 8)
      index = 0_I8P
      do k = j, last
         if (sizes(k) == 0_I8P) cycle
         index = index + 1_I8P
         call heap%put(index, 2)  ! its index, from 1
         call heap%put(0_I8P, 2)  ! references: none, as the library writes them
         call heap%put(0_I8P, 4)
         call heap%put(sizes(k), 8)
         if (present(places)) places(k) = at + heap%n
         call heap%put_bytes(data(first(k)+1:first(k+1)), sizes(k))
         call heap%pad(heap%n + mod(8_I8P - mod(sizes(k), 8_I8P), 8_I8P))
         call put_le(bytes((k-1)*16+5:(k-1)*16+12), at, 8)
         call put_le(bytes((k-1)*16+13:(k-1)*16+16), index, 4)
      enddo
      call heap%put(0_I8P, 2)                ! the free space
      call heap%put(0_I8P, 2)
      call heap%put(0_I8P, 4)
      call heap%put(total - used, 8)
      call heap%pad(total)
      call self%store%write_I1P(at, heap%b, total, error)
      if (error%failed()) then
         self%is_broken = .true.
         return
      endif
      self%n = at + total
      j = last + 1_I8P
   enddo
   contains
      pure subroutine put_le(b, value, n)
      !< Put a number in bytes, little-endian.
      integer(I1P), intent(inout) :: b(:)  !< The bytes.
      integer(I8P), intent(in)    :: value !< The number.
      integer,      intent(in)    :: n     !< Its bytes.
      integer                     :: q     !< Counter.

      do q = 1, n
         b(q) = to_i1p(iand(ishft(value, -8 * (q - 1)), 255_I8P))
      enddo
      endsubroutine put_le
   endsubroutine put_objects

   subroutine append_texts(self, i, x, error)
   !< Append texts of variable length to a declared dataset of them that grows (rank 1): the texts in the global heap, their
   !< elements in the chunks, as a box of numbers goes.
   class(hdf5_writer), intent(inout) :: self      !< The file.
   integer(I4P),       intent(in)    :: i         !< The dataset.
   character(*),       intent(in)    :: x(:)      !< The texts.
   type(hdf5_error),   intent(inout) :: error     !< The error.
   integer(I1P), allocatable         :: bytes(:)  !< Their elements.
   integer(I1P), allocatable         :: raw(:)    !< A chunk complete.
   integer(I1P), allocatable         :: packed(:) !< Room for it as it goes to the file.
   integer(I8P)                      :: first     !< Elements before those appended.
   integer(I8P)                      :: at        !< An element, from 0.
   integer(I8P)                      :: long      !< Elements of a chunk.
   integer(I8P)                      :: c, p, e   !< Its chunk, its place there; counter.

   associate(node => self%nodes(i))
      if (node%element%name /= 'text' .or. .not.node%element%is_variable .or. .not.node%grows .or. &
          node%shape%rank /= 1_I4P) then
         call error%set(HDF5_ERROR_KIND, node%name//' is not a dataset of text of variable length that grows (rank 1)')
      elseif (self%store%ranks() > 1_I4P) then
         call error%set(HDF5_ERROR_STATE, node%name//': text of variable length is not written in a file written by '// &
                        'several ranks')
      endif
   endassociate
   if (error%failed()) return
   if (size(x) == 0) return
   first = self%nodes(i)%shape%dims(1)
   call self%put_texts(x, bytes, error)
   if (error%failed()) return
   call self%extend(i, [first + size(x, kind=I8P)], error)
   if (error%failed()) return
   self%nodes(i)%is_boxed = .true.
   long = self%chunks(self%nodes(i)%chunked)%plan%dims(1)
   do e = 1_I8P, size(x, kind=I8P)
      at = first + e - 1_I8P
      c = at / long + 1_I8P
      p = at - (c - 1_I8P) * long
      associate(held => self%chunks(self%nodes(i)%chunked)%held(c))
         if (held%is_final) then
            call error%set(HDF5_ERROR_EXISTS, 'texts of '//self%nodes(i)%name//' reach a chunk that is complete already')
            self%is_broken = .true.
            return
         endif
         if (.not.allocated(held%raw)) then
            allocate(held%raw(long * 16_I8P), held%got(long))
            held%raw = 0_I1P
            held%got = 0_I1P
            held%filled = 0_I8P
            call self%chunk_need(i, c, held%need)
         endif
         held%raw(p*16_I8P+1_I8P:(p+1_I8P)*16_I8P) = bytes((e-1_I8P)*16_I8P+1_I8P:e*16_I8P)
         held%is_dirty = .true.
         if (held%got(p+1_I8P) == 0_I1P) then
            held%got(p+1_I8P) = 1_I1P
            held%filled = held%filled + 1_I8P
         endif
         if (held%filled == held%need) then ! complete: final
            if (.not.allocated(packed)) allocate(packed(long * 16_I8P + 4_I8P))
            call move_alloc(from=held%raw, to=raw)
            deallocate(held%got)
         endif
      endassociate
      if (allocated(raw)) then
         call self%hold_chunk(i, c, raw, packed)
         deallocate(raw)
      endif
   enddo
   endsubroutine append_texts

   subroutine writer_write_text(self, path, shape_, x, error, attribute, compression, variable, encoding)
   !< Write a dataset, or an attribute, of text: fixed length, padded with blanks; or of variable length, each text without its
   !< trailing blanks in the global heap.
   class(hdf5_writer), intent(inout)        :: self      !< The file.
   character(*),       intent(in)           :: path      !< Path of the object.
   type(data_shape),   intent(in)           :: shape_    !< Shape of the texts.
   character(*),       intent(in)           :: x(:)      !< The texts.
   type(hdf5_error),   intent(inout)        :: error     !< The error.
   character(*),       intent(in), optional :: attribute !< Name of the attribute.
   integer(I4P),       intent(in), optional :: compression !< Level of compression, 0 (none) to 9.
   logical,            intent(in), optional :: variable  !< Text of variable length.
   integer(I4P),       intent(in), optional :: encoding  !< 0, ASCII; 1, UTF-8.
   type(chunk_plan)                         :: plan      !< How the dataset is divided.
   integer(I1P), allocatable                :: data(:)   !< Data of a chunk.
   integer(I1P), allocatable                :: packed(:) !< A chunk as it goes to the file.
   integer(I8P)                             :: first     !< Elements before a chunk.
   integer(I8P)                             :: held      !< Its elements.
   integer(I4P)                             :: node      !< The dataset.
   type(element_type)                       :: element   !< What an element is.
   integer(I1P), allocatable                :: bytes(:)  !< The bytes of the texts.
   integer(I8P)                             :: address   !< Address of the data.
   integer(I8P)                             :: i, j      !< Counters.

   call check_compression(compression, present(attribute), error)
   if (error%failed()) return
   element%name = 'text'
   if (present(encoding)) element%encoding = encoding
   if (present(variable)) element%is_variable = variable
   if (element%is_variable) then
      call write_variable
      return
   endif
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
      return
   endif
   node = self%find(path)
   if (node > 0_I4P) then
      if (self%nodes(node)%is_declared) then ! its place is known: the texts go there, padded to the length declared
         if (len(x, kind=I8P) > self%nodes(node)%element%n) then
            call error%set(HDF5_ERROR_SHAPE, trim(path)//' is declared with texts of '// &
                           text_of(self%nodes(node)%element%n)//' characters, written with '//text_of(len(x, kind=I8P)))
         else
            element%n = self%nodes(node)%element%n
            deallocate(bytes)
            allocate(bytes(element%n*shape_%n))
            bytes = 32_I1P
            do j = 1_I8P, shape_%n
               do i = 1_I8P, len(x, kind=I8P)
                  bytes((j-1)*element%n+i) = to_i1p(int(iand(ichar(x(j)(i:i)), 255), I8P))
               enddo
            enddo
            call self%check_declared(node, path, element, shape_, error, compression)
         endif
         if (error%failed()) return ! refused before any byte: the file stays sound, the caller has the error
         if (shape_%n > 0_I8P) then
            call self%store%select_writer(self%store%rank())
            call self%store%write_I1P(self%nodes(node)%data, bytes, size(bytes, kind=I8P), error)
            call self%store%select_writer(0_I4P)
         endif
         self%nodes(node)%is_written = .not.error%failed()
         if (error%failed()) self%is_broken = .true. ! failed while writing
         return
      endif
   endif
   if (self%store%ranks() > 1_I4P) then
      call error%set(HDF5_ERROR_STATE, 'declare '//trim(path)//' on every rank before its texts are written: '// &
                     'the file is written by several ranks')
      return
   endif
   if (is_chunked(shape_, compression)) then
      call self%start_chunks(path, element, shape_, compression, node, plan, error)
      if (error%failed()) return
      allocate(data(plan%elements*element%n), packed(plan%elements*element%n+4))
      do i = 1_I8P, plan%n
         call chunk_place(plan, shape_%dims, i, first, held)
         data(1:held*element%n) = bytes(first*element%n+1:(first+held)*element%n)
         data(held*element%n+1:) = 0_I1P
         call self%put_chunk(plan, i, data, element%n, compression, packed, error)
         if (error%failed()) exit
      enddo
      if (.not.error%failed()) call self%end_chunks(node, plan, error)
      if (error%failed()) self%is_broken = .true. ! failed while writing
   else
      call add_piece(self, path, element, shape_, address, error)
      if (error%failed()) return ! refused: nothing added
      call self%store%write_I1P(address, bytes, size(bytes, kind=I8P), error)
      if (error%failed()) self%is_broken = .true. ! failed while writing
   endif
   contains
      subroutine write_variable()
      !< Write text of variable length: the texts in collections of the global heap after the end of the file, then the
      !< elements, each its length, its collection and its object.
      if (present(compression)) then
         if (compression > 0_I4P) then
            call error%set(HDF5_ERROR_ARGUMENT, trim(path)//': text of variable length is written without compression')
            return
         endif
      endif
      node = self%find(path)
      if (node > 0_I4P .and. .not.present(attribute)) then
         call error%set(HDF5_ERROR_EXISTS, 'there is already '//trim(path)//': text of variable length is not declared')
         return
      endif
      if (self%store%ranks() > 1_I4P .and. .not.present(attribute)) then
         call error%set(HDF5_ERROR_STATE, trim(path)//': text of variable length is not written in a file written by '// &
                        'several ranks')
         return
      endif
      element%n = 16_I8P ! its length, the address of its collection and its index
      call self%put_texts(x(1:shape_%n), bytes, error)
      if (error%failed()) return
      if (present(attribute)) then
         call self%add_attribute(path, attribute, element, shape_, bytes, error)
      else
         call add_piece(self, path, element, shape_, address, error)
         if (error%failed()) return
         if (shape_%n > 0_I8P) call self%store%write_I1P(address, bytes, size(bytes, kind=I8P), error)
         if (error%failed()) self%is_broken = .true. ! failed while writing
      endif
      endsubroutine write_variable
   endsubroutine writer_write_text

   subroutine write_elements(self, path, element, shape_, bytes, error, attribute, compression, address)
   !< Write a dataset, or an attribute, of elements given as their bytes, little-endian, with their datatype encoded by the
   !< caller (`element%message`): booleans, complex numbers, tables, sequences, references. Not declared, nor by several ranks.
   class(hdf5_writer), intent(inout)        :: self      !< The file.
   character(*),       intent(in)           :: path      !< Path of the object.
   type(element_type), intent(in)           :: element   !< What an element is, its datatype message given.
   type(data_shape),   intent(in)           :: shape_    !< Shape of the elements.
   integer(I1P),       intent(in)           :: bytes(:)  !< Their bytes.
   type(hdf5_error),   intent(inout)        :: error     !< The error.
   character(*),       intent(in), optional :: attribute !< Name of the attribute.
   integer(I4P),       intent(in), optional :: compression !< Level of compression, 0 (none) to 9.
   integer(I8P),       intent(out), optional :: address  !< Address of the data, of a dataset in one piece.
   type(chunk_plan)                         :: plan      !< How the dataset is divided.
   integer(I1P), allocatable                :: data(:)   !< Data of a chunk.
   integer(I1P), allocatable                :: packed(:) !< A chunk as it goes to the file.
   integer(I8P)                             :: first     !< Elements before a chunk.
   integer(I8P)                             :: held      !< Its elements.
   integer(I4P)                             :: node      !< The dataset.
   integer(I8P)                             :: at        !< Address of the data.
   integer(I8P)                             :: i         !< Counter.

   if (present(address)) address = UNDEFINED_ADDRESS
   call check_compression(compression, present(attribute), error)
   if (error%failed()) return
   if (size(bytes, kind=I8P) /= shape_%n * element%n) then
      call error%set(HDF5_ERROR_ARGUMENT, trim(path)//': '//text_of(size(bytes, kind=I8P))//' bytes for '// &
                     text_of(shape_%n)//' elements of '//text_of(element%n))
      return
   endif
   if (present(attribute)) then
      call self%add_attribute(path, attribute, element, shape_, bytes, error)
      return
   endif
   node = self%find(path)
   if (node > 0_I4P) then
      call error%set(HDF5_ERROR_EXISTS, 'there is already '//trim(path))
      return
   endif
   if (self%store%ranks() > 1_I4P) then
      call error%set(HDF5_ERROR_STATE, trim(path)//': of '//trim(element%name)//', not written in a file written by '// &
                     'several ranks')
      return
   endif
   if (is_chunked(shape_, compression)) then
      call self%start_chunks(path, element, shape_, compression, node, plan, error)
      if (error%failed()) return
      allocate(data(plan%elements*element%n), packed(plan%elements*element%n+4))
      do i = 1_I8P, plan%n
         call chunk_place(plan, shape_%dims, i, first, held)
         data(1:held*element%n) = bytes(first*element%n+1:(first+held)*element%n)
         data(held*element%n+1:) = 0_I1P
         call self%put_chunk(plan, i, data, element%n, compression, packed, error)
         if (error%failed()) exit
      enddo
      if (.not.error%failed()) call self%end_chunks(node, plan, error)
      if (error%failed()) self%is_broken = .true. ! failed while writing
   else
      call add_piece(self, path, element, shape_, at, error)
      if (error%failed()) return ! refused: nothing added
      if (size(bytes) > 0) call self%store%write_I1P(at, bytes, size(bytes, kind=I8P), error)
      if (error%failed()) self%is_broken = .true. ! failed while writing
      if (present(address)) address = at
   endif
   endsubroutine write_elements
#define KIND_NAME 'I1P'
#define VARTYPE integer(I1P)
#define WRITER_WRITE writer_write_I1P
#define WRITER_BOX writer_box_I1P
#define STORE_WRITE write_I1P
#include "hdfor_writer_values.INC"
#define KIND_NAME 'I2P'
#define VARTYPE integer(I2P)
#define WRITER_WRITE writer_write_I2P
#define WRITER_BOX writer_box_I2P
#define STORE_WRITE write_I2P
#include "hdfor_writer_values.INC"
#define KIND_NAME 'I4P'
#define VARTYPE integer(I4P)
#define WRITER_WRITE writer_write_I4P
#define WRITER_BOX writer_box_I4P
#define STORE_WRITE write_I4P
#include "hdfor_writer_values.INC"
#define KIND_NAME 'I8P'
#define VARTYPE integer(I8P)
#define WRITER_WRITE writer_write_I8P
#define WRITER_BOX writer_box_I8P
#define STORE_WRITE write_I8P
#include "hdfor_writer_values.INC"
#define KIND_NAME 'R4P'
#define VARTYPE real(R4P)
#define WRITER_WRITE writer_write_R4P
#define WRITER_BOX writer_box_R4P
#define STORE_WRITE write_R4P
#include "hdfor_writer_values.INC"
#define KIND_NAME 'R8P'
#define VARTYPE real(R8P)
#define WRITER_WRITE writer_write_R8P
#define WRITER_BOX writer_box_R8P
#define STORE_WRITE write_R8P
#include "hdfor_writer_values.INC"
#define KIND_NAME 'I1P'
#define VARTYPE integer(I1P)
#define WRITER_BOX writer_box_I1P
#define STORE_WRITE write_I1P
#include "hdfor_writer_box.INC"
#define KIND_NAME 'I2P'
#define VARTYPE integer(I2P)
#define WRITER_BOX writer_box_I2P
#define STORE_WRITE write_I2P
#include "hdfor_writer_box.INC"
#define KIND_NAME 'I4P'
#define VARTYPE integer(I4P)
#define WRITER_BOX writer_box_I4P
#define STORE_WRITE write_I4P
#include "hdfor_writer_box.INC"
#define KIND_NAME 'I8P'
#define VARTYPE integer(I8P)
#define WRITER_BOX writer_box_I8P
#define STORE_WRITE write_I8P
#include "hdfor_writer_box.INC"
#define KIND_NAME 'R4P'
#define VARTYPE real(R4P)
#define WRITER_BOX writer_box_R4P
#define STORE_WRITE write_R4P
#include "hdfor_writer_box.INC"
#define KIND_NAME 'R8P'
#define VARTYPE real(R8P)
#define WRITER_BOX writer_box_R8P
#define STORE_WRITE write_R8P
#include "hdfor_writer_box.INC"

#include "hdfor_writer_scales.INC"

#include "hdfor_writer_elsewhere.INC"

#include "hdfor_writer_change.INC"
endmodule hdfor_writer

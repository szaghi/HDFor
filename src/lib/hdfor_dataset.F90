!< HDFor, the data of datasets and attributes.
module hdfor_dataset
!< HDFor, the data of datasets and attributes (HDF5 File Format Specification 3.0, sections IV.A.2.e, f, i and m, IV.B).
!<
!< `data_source` tells what the data are and where: in the file as one piece, or already in memory when they came with the
!< metadata. Small data of a dataset and those of an attribute are read alike.
use hdfor_btree, only : btree2_all, btree2_open, btree2_tree, btree2_with_hash
use hdfor_bytes, only : byte_cursor, byte_writer, is_host_little, swap_bytes, UNDEFINED_ADDRESS
use hdfor_chunk, only : chunk_layout, chunk_values_I1P, chunk_values_I2P, chunk_values_I4P, chunk_values_I8P, &
                        chunk_values_R4P, chunk_values_R8P, chunk_box_I1P, chunk_box_I2P, chunk_box_I4P, chunk_box_I8P, &
                        chunk_box_R4P, chunk_box_R8P, INDEX_BTREE, INDEX_BTREE2, INDEX_EARRAY, INDEX_FIXED, &
                        INDEX_IMPLICIT, INDEX_SINGLE
use hdfor_context, only : hdf5_context
use hdfor_datatype, only : data_shape, decode_shape, element_type, RANK_MAX
use hdfor_error, only : hdf5_error, text_of, HDF5_ERROR_FORMAT, HDF5_ERROR_KIND, HDF5_ERROR_MEMORY, HDF5_ERROR_NOT_FOUND, &
                        HDF5_ERROR_UNSUPPORTED
use hdfor_filter, only : decode_filters
use hdfor_group, only : hash_of_name, sort_names
use hdfor_header, only : object_header, read_header, MESSAGE_ATTRIBUTE, MESSAGE_ATTRIBUTE_INFO, MESSAGE_DATASPACE, &
                         MESSAGE_DATATYPE, MESSAGE_EXTERNAL, MESSAGE_FILL, MESSAGE_FILL_OLD, MESSAGE_FILTERS, &
                         MESSAGE_LAYOUT
use hdfor_global_heap, only : global_heap, heap_bytes
use hdfor_heap, only : fractal_heap, heap_object, open_heap, open_names
use hdfor_selection, only : data_box, BOX_RANK_MAX
use hdfor_types, only : decode_element, flatten
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_is_nan, ieee_positive_inf, ieee_quiet_nan, ieee_value
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
private
public :: attribute_source
public :: box_values_I1P, box_values_I2P, box_values_I4P, box_values_I8P, box_values_R4P, box_values_R8P
public :: converted_box_I1P, converted_box_I2P, converted_box_I4P, converted_box_I8P, converted_box_R4P, converted_box_R8P
public :: converted_values_I1P, converted_values_I2P, converted_values_I4P, converted_values_I8P, converted_values_R4P, &
          converted_values_R8P
public :: check_unsigned, is_number, is_widening
public :: attribute_messages
public :: attribute_names
public :: data_source
public :: CHUNKED
public :: IN_MEMORY
public :: CONTIGUOUS, VIRTUAL
public :: dataset_source
public :: flatten_source
public :: source_bytes
public :: source_values_I1P, source_values_I2P, source_values_I4P, source_values_I8P, source_values_R4P, source_values_R8P

integer(I4P), parameter :: IN_MEMORY  = 0_I4P !< The data came with the metadata.
integer(I4P), parameter :: CONTIGUOUS = 1_I4P !< The data are one piece of the file.
integer(I4P), parameter :: CHUNKED    = 2_I4P !< The data are in chunks.
integer(I4P), parameter :: VIRTUAL    = 3_I4P !< The data are those of other datasets, mapped (made in memory by hdfor_file).
integer(I4P), parameter :: RANK_LAYOUT_MAX = 33_I4P !< Most dimensions of a layout of version 1 or 2: 32 and the element.
integer(I8P), parameter :: ATTRIBUTE_RECORD = 17_I8P !< Bytes of a record of the B-tree of the attributes.

type :: data_source
   !< What the data are and where.
   type(element_type)        :: element                     !< What an element is.
   type(data_shape)          :: shape                       !< How many there are.
   integer(I4P)              :: layout = IN_MEMORY          !< Where they are.
   integer(I8P)              :: address = UNDEFINED_ADDRESS !< Their address, if they are one piece.
   integer(I1P), allocatable :: bytes(:)                    !< The data, if they are in memory.
   type(chunk_layout)        :: chunks                      !< How they are divided, if they are in chunks.
   integer(I1P), allocatable :: fill(:)                     !< The bytes of an element never written, zeros if not here.
   integer(I1P), allocatable :: virtual(:)                  !< A virtual dataset: its mappings, as the global heap keeps them.
   character(1024), allocatable :: external_names(:)        !< Data in other files: the name of each, in order,
   integer(I8P), allocatable :: external_offset(:)          !< where the data start in each,
   integer(I8P), allocatable :: external_size(:)            !< and their bytes there (the last may be unlimited).
endtype data_source

interface narrow
   !< Keep of each integer the bits in use, the sign extended (an integer type of a precision below its width).
   module procedure narrow_I1P, narrow_I2P, narrow_I4P, narrow_I8P
endinterface narrow
contains
   ! datasets
   subroutine dataset_source(context, header, source, error)
   !< Tell what the data of a dataset are and where.
   type(hdf5_context),  intent(inout)      :: context !< The file.
   type(object_header), intent(in), target :: header  !< Header of the dataset.
   type(data_source),   intent(out)        :: source  !< Its data.
   type(hdf5_error),    intent(inout)      :: error   !< The error.
   type(byte_cursor)                       :: c       !< Reader of a message.
   integer(I4P)                            :: i       !< Index of a message.

   i = header%find(MESSAGE_LAYOUT)
   if (i == 0_I4P) then
      call error%set(HDF5_ERROR_NOT_FOUND, 'not a dataset')
      return
   endif
   call read_type(context, header, source%element, error)
   i = header%find(MESSAGE_DATASPACE)
   if (i == 0_I4P) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: a dataset without a shape', header%address)
      return
   endif
   if (header%messages(i)%is_shared) call error%set(HDF5_ERROR_UNSUPPORTED, 'a shared dataspace', header%address)
   call header%cursor(i, c)
   call decode_shape(c, context%lsize, source%shape, error)
   if (error%failed()) return
   i = header%find(MESSAGE_EXTERNAL)
   if (i > 0_I4P) then ! the data in other files, raw: read whole by hdfor_file (prepare)
      call header%cursor(i, c)
      call read_external(context, c, source, error)
      if (error%failed()) return
   endif
   call read_fill(header, source, error)
   call read_layout(context, header, source, error)
   endsubroutine dataset_source

   subroutine read_external(context, c, source, error)
   !< Read the list of the other files where the data of a dataset are: version, slots, the local heap of their names, then
   !< for each slot the name, the byte where the data start in its file, and their bytes there.
   type(hdf5_context), intent(inout) :: context !< The file.
   type(byte_cursor),  intent(inout) :: c       !< Reader of the message.
   type(data_source),  intent(inout) :: source  !< Data of the dataset.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   type(byte_cursor)                 :: names   !< The names of the files.
   integer(I8P)                      :: used    !< Slots in use.
   integer(I8P)                      :: heap    !< Address of the heap of the names.
   integer(I8P)                      :: offset  !< Of a name in the heap.
   integer(I8P)                      :: k, last !< Counters.

   if (c%get(1) /= 1_I8P) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the list of the other files of a dataset', c%address)
      return
   endif
   call c%skip(3_I8P)
   used = c%get(2)
   used = c%get(2) ! the slots allocated, then those in use
   heap = c%get_address(context%osize)
   if (c%short .or. used < 1_I8P .or. used > 65535_I8P) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the list of the other files of a dataset', c%address)
      return
   endif
   call open_names(context, heap, names, error)
   if (error%failed()) return
   allocate(source%external_names(used), source%external_offset(used), source%external_size(used))
   source%external_names = ''
   do k = 1_I8P, used
      offset = c%get(context%lsize)
      source%external_offset(k) = c%get(context%lsize)
      source%external_size(k) = c%get(context%lsize)
      if (offset < 0_I8P .or. offset >= names%n) then
         c%short = .true.
         exit
      endif
      last = offset
      do while (last < names%n)
         if (names%b(last+1) == 0_I1P) exit
         last = last + 1_I8P
      enddo
      if (last - offset > 1024_I8P) then
         c%short = .true.
         exit
      endif
      source%external_names(k) = transfer(names%b(offset+1:last), repeat(' ', int(last - offset)))
   enddo
   if (c%short) call error%set(HDF5_ERROR_FORMAT, 'damaged file: the list of the other files of a dataset', c%address)
   endsubroutine read_external

   subroutine read_virtual(context, c, source, error)
   !< Read the mappings of a virtual dataset: the object of the global heap that a layout message of version 4 points to.
   type(hdf5_context), intent(inout) :: context !< The file.
   type(byte_cursor),  intent(inout) :: c       !< Reader of the layout message, past its class.
   type(data_source),  intent(inout) :: source  !< Data of the dataset.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   type(global_heap)                 :: heap    !< The collection.
   integer(I8P)                      :: address !< Address of the collection.
   integer(I8P)                      :: index   !< Index of the object.

   address = c%get_address(context%osize)
   index = c%get(4)
   if (c%short) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the layout of a virtual dataset', c%address)
      return
   endif
   call heap_bytes(context, heap, address, index, source%virtual, error)
   source%layout = VIRTUAL
   endsubroutine read_virtual

   subroutine read_type(context, header, element, error)
   !< Read what the elements of a dataset are, in its header or in an object of its own.
   type(hdf5_context),  intent(inout)      :: context !< The file.
   type(object_header), intent(in), target :: header  !< Header of the dataset.
   type(element_type),  intent(out)        :: element !< What an element is.
   type(hdf5_error),    intent(inout)      :: error   !< The error.
   type(byte_cursor)                       :: c       !< Reader of a message.
   integer(I4P)                            :: i       !< Index of a message.

   i = header%find(MESSAGE_DATATYPE)
   if (i == 0_I4P) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: a dataset without a datatype', header%address)
      return
   endif
   call header%cursor(i, c)
   if (header%messages(i)%is_shared) then
      call shared_type(context, c, element, error)
   else
      call decode_element(c, element, error)
   endif
   endsubroutine read_type

   subroutine shared_type(context, c, element, error)
   !< Read a datatype that is an object of its own.
   type(hdf5_context), intent(inout) :: context !< The file.
   type(byte_cursor),  intent(inout) :: c       !< Reader of the message that tells where it is.
   type(element_type), intent(out)   :: element !< What an element is.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   type(object_header), target       :: header  !< Header of the datatype.
   type(byte_cursor)                 :: there   !< Reader of the datatype.
   integer(I8P)                      :: version !< Version of the message.
   integer(I8P)                      :: kind    !< Where the datatype is.
   integer(I8P)                      :: address !< Its address.
   integer(I4P)                      :: i       !< Index of a message.

   version = c%get(1)
   kind = c%get(1)
   if (version == 1_I8P) call c%skip(6_I8P + context%lsize) ! it holds an entry of a group: the place of a name comes first
   if (version == 1_I8P) kind = 2_I8P
   if (version == 3_I8P .and. kind /= 2_I8P) then
      call error%set(HDF5_ERROR_UNSUPPORTED, 'a datatype in the heap of shared messages', c%address)
      return
   endif
   address = c%get_address(context%osize)
   if (c%short .or. version < 1_I8P .or. version > 3_I8P) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: a shared message', c%address)
      return
   endif
   call read_header(context, address, header, error)
   if (error%failed()) return
   i = header%find(MESSAGE_DATATYPE)
   if (i > 0_I4P) then
      if (header%messages(i)%is_shared) i = 0_I4P ! it would point elsewhere again, without end
   endif
   if (i == 0_I4P) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: no datatype at address '//text_of(address), address)
      return
   endif
   call header%cursor(i, there)
   call decode_element(there, element, error)
   endsubroutine shared_type

   subroutine read_fill(header, source, error)
   !< Read the value of the elements never written. A value longer than its message is a damaged file, refused even where
   !< the data are all written (as the HDF5 library does: CVE-2018-11206); a value of another size than an element is left
   !< out.
   type(object_header), intent(in), target :: header  !< Header of the dataset.
   type(data_source),   intent(inout)      :: source  !< Its data.
   type(hdf5_error),    intent(inout)      :: error   !< The error.
   type(byte_cursor)                       :: c       !< Reader of the message.
   integer(I8P)                            :: version !< Its version.
   integer(I8P)                            :: flags   !< Its flags.
   integer(I8P)                            :: n       !< Bytes of the value.
   integer(I4P)                            :: i       !< Index of the message.
   logical                                 :: is_there !< There is a value.

   n = 0_I8P
   i = header%find(MESSAGE_FILL)
   if (i > 0_I4P) then
      call header%cursor(i, c)
      version = c%get(1)
      if (version == 3_I8P) then
         flags = c%get(1)
         is_there = btest(flags, 5)
      else
         call c%skip(2_I8P)
         flags = c%get(1)
         is_there = version == 1_I8P .or. flags /= 0_I8P
      endif
      if (is_there) n = c%get(4)
   else
      i = header%find(MESSAGE_FILL_OLD)
      if (i == 0_I4P) return
      call header%cursor(i, c)
      n = c%get(4)
   endif
   if (c%short .or. n < 0_I8P .or. n > c%left()) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the fill value of a dataset', c%address)
      return
   endif
   if (n /= source%element%n) return
   source%fill = c%b(c%at+1:c%at+n)
   endsubroutine read_fill

   subroutine read_layout(context, header, source, error)
   !< Read where the data are.
   type(hdf5_context),  intent(inout)      :: context !< The file.
   type(object_header), intent(in), target :: header  !< Header of the dataset.
   type(data_source),   intent(inout)      :: source  !< Its data.
   type(hdf5_error),    intent(inout)      :: error   !< The error.
   type(byte_cursor)                       :: c       !< Reader of the message.
   integer(I8P)                            :: version !< Its version.
   integer(I8P)                            :: kind    !< Where the data are.
   integer(I8P)                            :: rank    !< Dimensions listed, in the old versions.
   integer(I8P)                            :: n       !< Bytes of the data.
   type(byte_cursor)                       :: f       !< Reader of the message of the filters.
   integer(I4P)                            :: i       !< Index of a message.

   if (error%failed()) return
   call header%cursor(header%find(MESSAGE_LAYOUT), c)
   version = c%get(1)
   select case(version)
   case(1_I8P, 2_I8P)
      rank = c%get(1)
      kind = c%get(1)
      if (rank < 1_I8P .or. rank > int(RANK_LAYOUT_MAX, I8P)) then ! the rank and the element, at most 32 + 1 (as the library)
         call error%set(HDF5_ERROR_FORMAT, 'damaged file: the layout of a dataset, of dimensionality '//text_of(rank), &
                        c%address)
         return
      endif
      call c%skip(5_I8P)
      if (kind /= IN_MEMORY) source%address = c%get_address(context%osize)
      if (kind == CHUNKED) then
         source%chunks%address = source%address
         call chunk_dims(c, int(rank, I4P), 4_I4P, source, error)
      else
         call c%skip(4_I8P * rank)
      endif
      if (kind == IN_MEMORY) n = c%get(4)
   case(3_I8P, 4_I8P, 5_I8P) ! 5 (HDF5 2.0): as 4, with the size of a filtered chunk in 8 bytes in the index
      kind = c%get(1)
      if (version == 5_I8P .and. kind /= CHUNKED) then ! only chunked datasets are known so written
         call error%set(HDF5_ERROR_UNSUPPORTED, 'a data layout of version 5 that is not chunked', c%address)
         return
      endif
      if (kind == IN_MEMORY) n = c%get(2)
      if (kind == CONTIGUOUS) source%address = c%get_address(context%osize)
      if (kind == CHUNKED .and. version == 3_I8P) then
         rank = c%get(1)
         source%chunks%address = c%get_address(context%osize)
         call chunk_dims(c, int(rank, I4P), 4_I4P, source, error)
      elseif (kind == CHUNKED) then
         if (version == 5_I8P) source%chunks%size_bytes = 8_I8P
         call chunk_index(context, c, source, error)
      endif
   case default
      call error%set(HDF5_ERROR_UNSUPPORTED, 'a data layout of version '//text_of(version), c%address)
      return
   endselect
   source%layout = int(kind, I4P)
   select case(source%layout)
   case(IN_MEMORY)
      if (c%short .or. n > c%left()) then
         call error%set(HDF5_ERROR_FORMAT, 'damaged file: the data of a dataset', c%address)
         return
      endif
      source%bytes = c%b(c%at+1:c%at+n)
   case(CONTIGUOUS)
      if (c%short) call error%set(HDF5_ERROR_FORMAT, 'damaged file: the layout of a dataset', c%address)
   case(CHUNKED)
      i = header%find(MESSAGE_FILTERS)
      if (i > 0_I4P .and. .not.error%failed()) then
         call header%cursor(i, f)
         if (header%messages(i)%is_shared) call error%set(HDF5_ERROR_UNSUPPORTED, 'shared filters', header%address)
         call decode_filters(f, source%chunks%filters, error)
      endif
   case(3_I4P) ! virtual: its mappings in the global heap, read and done by hdfor_file (prepare)
      call read_virtual(context, c, source, error)
   case default
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the layout of a dataset', c%address)
   endselect
   endsubroutine read_layout

   subroutine chunk_dims(c, listed, width, source, error)
   !< Read the dimensions of a chunk. The last one listed is not one: it is the bytes of an element.
   type(byte_cursor), intent(inout) :: c      !< Reader of the message.
   integer(I4P),      intent(in)    :: listed !< Dimensions listed.
   integer(I4P),      intent(in)    :: width  !< Bytes of each.
   type(data_source), intent(inout) :: source !< Data of the dataset.
   type(hdf5_error),  intent(inout) :: error  !< The error.
   integer(I8P)                     :: bytes  !< Bytes of a chunk.
   integer(I8P)                     :: n      !< Bytes of an element.
   integer(I4P)                     :: i      !< Counter.

   source%chunks%rank = source%shape%rank
   source%chunks%most(1:source%shape%rank) = source%shape%most(1:source%shape%rank)
   if (listed /= source%shape%rank + 1_I4P .or. width < 1_I4P .or. width > 8_I4P .or. source%shape%rank < 1_I4P) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the chunks of a dataset', c%address)
      return
   endif
   do i = source%shape%rank, 1_I4P, -1_I4P
      source%chunks%dims(i) = c%get(width)
   enddo
   n = c%get(width)
   if (n /= source%element%n .or. c%short) call error%set(HDF5_ERROR_FORMAT, 'damaged file: the chunks of a dataset', c%address)
   bytes = source%element%n
   do i = 1_I4P, source%shape%rank
      if (source%chunks%dims(i) < 1_I8P) then
         call error%set(HDF5_ERROR_FORMAT, 'damaged file: the chunks of a dataset', c%address)
         return
      endif
      if (bytes > ishft(huge(1_I8P), -8) / source%chunks%dims(i)) then
         call error%set(HDF5_ERROR_FORMAT, 'damaged file: the chunks of a dataset', c%address)
         return
      endif
      bytes = bytes * source%chunks%dims(i)
   enddo
   endsubroutine chunk_dims

   subroutine chunk_index(context, c, source, error)
   !< Read how the chunks of a dataset are listed, in a layout message of version 4 or 5.
   type(hdf5_context), intent(in)    :: context !< The file.
   type(byte_cursor),  intent(inout) :: c       !< Reader of the message.
   type(data_source),  intent(inout) :: source  !< Data of the dataset.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   integer(I8P)                      :: flags   !< Flags of the message.
   integer(I8P)                      :: listed  !< Dimensions listed.
   integer(I8P)                      :: width   !< Bytes of each.
   integer(I8P)                      :: kind    !< How the chunks are listed.

   flags = c%get(1)
   listed = c%get(1)
   width = c%get(1)
   call chunk_dims(c, int(listed, I4P), int(width, I4P), source, error)
   if (error%failed()) return
   if (btest(flags, 0)) then
      call error%set(HDF5_ERROR_UNSUPPORTED, 'a dataset with the chunks at its edge left without filters', c%address)
      return
   endif
   kind = c%get(1)
   source%chunks%kind = int(kind, I4P)
   select case(source%chunks%kind)
   case(INDEX_SINGLE)
      if (btest(flags, 1)) then
         source%chunks%bytes = c%get(context%lsize)
         source%chunks%mask = c%get(4)
      endif
   case(INDEX_IMPLICIT)
      continue
   case(INDEX_FIXED)
      call c%skip(1_I8P) ! entries of a page: the array says it again
   case(INDEX_EARRAY)
      call c%skip(5_I8P) ! bits of the elements, elements of the index block, of the smallest blocks, of a page: the array
                         ! says them again
   case(INDEX_BTREE2)
      call c%skip(6_I8P) ! bytes of a node, percents to split and to merge: the B-tree says them again
   case default
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the chunks of a dataset', c%address)
   endselect
   source%chunks%address = c%get_address(context%osize)
   if (c%short) call error%set(HDF5_ERROR_FORMAT, 'damaged file: the chunks of a dataset', c%address)
   endsubroutine chunk_index

   ! attributes
   subroutine attribute_source(context, header, name, source, error)
   !< Tell what the data of an attribute are.
   type(hdf5_context),  intent(inout)      :: context      !< The file.
   type(object_header), intent(in), target :: header       !< Header of the object.
   character(*),        intent(in)         :: name         !< Name of the attribute.
   type(data_source),   intent(out)        :: source       !< Its data.
   type(hdf5_error),    intent(inout)      :: error        !< The error.
   type(fractal_heap)                      :: heap         !< The heap of the attributes.
   type(btree2_tree)                       :: tree         !< The B-tree of their names.
   type(byte_cursor)                       :: c            !< Reader of a message.
   integer(I1P), pointer, contiguous       :: bytes(:)     !< A message from the heap.
   integer(I1P), allocatable               :: records(:,:) !< Records with the hash of the name.
   character(:), allocatable               :: found        !< Name of an attribute.
   integer(I8P)                            :: n            !< Bytes, or records.
   integer(I8P)                            :: i            !< Counter.
   integer(I4P)                            :: m            !< Counter.
   logical                                 :: is_dense     !< The attributes are in a heap.

   if (error%failed()) return
   do m = 1_I4P, header%messages_number
      if (header%messages(m)%kind /= MESSAGE_ATTRIBUTE) cycle
      if (header%messages(m)%is_shared) then
         call error%set(HDF5_ERROR_UNSUPPORTED, 'a shared attribute', header%address)
         return
      endif
      call header%cursor(m, c)
      call decode_attribute(context, c, name, found, source, error)
      if (error%failed() .or. is_same(found, name)) return
   enddo
   call open_dense(context, header, heap, tree, is_dense, error)
   if (is_dense) then
      call btree2_with_hash(context, tree, hash_of_name(name), ATTRIBUTE_RECORD - 4_I8P, records, n, error)
      if (error%failed()) return
      do i = 1_I8P, n
         call dense_attribute(context, heap, records(:,i), bytes, c, error)
         if (error%failed()) return
         call decode_attribute(context, c, name, found, source, error)
         deallocate(bytes)
         if (error%failed() .or. is_same(found, name)) return
      enddo
   endif
   call error%set(HDF5_ERROR_NOT_FOUND, 'no attribute '//trim(name))
   endsubroutine attribute_source

   pure function is_same(found, name)
   !< Return true if a name is the one looked for, blanks at its end apart.
   character(*), intent(in) :: found   !< A name.
   character(*), intent(in) :: name    !< The one looked for.
   logical                  :: is_same !< They are the same.

   is_same = found == name
   endfunction is_same

   subroutine open_dense(context, header, heap, tree, is_dense, error)
   !< Open the heap and the B-tree of the attributes of an object, if they are there.
   type(hdf5_context),  intent(inout)      :: context  !< The file.
   type(object_header), intent(in), target :: header   !< Header of the object.
   type(fractal_heap),  intent(out)        :: heap     !< The heap.
   type(btree2_tree),   intent(out)        :: tree     !< The B-tree.
   logical,             intent(out)        :: is_dense !< They are there.
   type(hdf5_error),    intent(inout)      :: error    !< The error.
   type(byte_cursor)                       :: c        !< Reader of the message.
   integer(I8P)                            :: version  !< Its version.
   integer(I8P)                            :: flags    !< Its flags.
   integer(I8P)                            :: address(2) !< Addresses of the heap and of the B-tree.
   integer(I4P)                            :: m        !< Index of the message.

   is_dense = .false.
   m = header%find(MESSAGE_ATTRIBUTE_INFO)
   if (m == 0_I4P .or. error%failed()) return
   call header%cursor(m, c)
   version = c%get(1)
   flags = c%get(1)
   if (btest(flags, 0)) call c%skip(2_I8P) ! largest creation index
   address(1) = c%get_address(context%osize)
   address(2) = c%get_address(context%osize)
   if (c%short .or. version /= 0_I8P) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the attributes of an object', header%address)
      return
   endif
   if (address(1) == UNDEFINED_ADDRESS) return
   call open_heap(context, address(1), heap, error)
   if (.not.error%failed() .and. heap%id_size /= 8_I4P) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the fractal heap of the attributes', heap%address)
   endif
   call btree2_open(context, address(2), 8_I4P, ATTRIBUTE_RECORD, tree, error)
   is_dense = .not.error%failed()
   endsubroutine open_dense

   subroutine dense_attribute(context, heap, record, bytes, c, error)
   !< Bring in memory an attribute kept in a heap.
   type(hdf5_context),                intent(inout) :: context   !< The file.
   type(fractal_heap),                intent(in)    :: heap      !< The heap.
   integer(I1P),                      intent(in)    :: record(:) !< Record of the attribute.
   integer(I1P), pointer, contiguous, intent(out)   :: bytes(:)  !< The message: the caller frees it.
   type(byte_cursor),                 intent(out)   :: c         !< Its reader.
   type(hdf5_error),                  intent(inout) :: error     !< The error.
   integer(I8P)                                     :: n         !< Its bytes.

   if (iand(int(record(9), I4P), 2_I4P) /= 0_I4P) then
      call error%set(HDF5_ERROR_UNSUPPORTED, 'a shared attribute', heap%address)
      return
   endif
   call heap_object(context, heap, record(1:8), bytes, n, error)
   if (error%failed()) return
   c%b => bytes
   c%n = n
   c%address = heap%address
   endsubroutine dense_attribute

   subroutine decode_attribute(context, c, wanted, name, source, error)
   !< Decode an attribute message: its name, and all of it if it is the one wanted.
   type(hdf5_context),        intent(inout) :: context !< The file.
   type(byte_cursor),         intent(inout) :: c       !< Reader of the message.
   character(*),              intent(in)    :: wanted  !< Name of the attribute wanted.
   character(:), allocatable, intent(out)   :: name    !< Name of this one.
   type(data_source),         intent(out)   :: source  !< Its data.
   type(hdf5_error),          intent(inout) :: error   !< The error.
   type(byte_cursor)                        :: part    !< Reader of a part of the message.
   integer(I8P)                             :: version !< Version of the message.
   integer(I8P)                             :: flags   !< Its flags.
   integer(I8P)                             :: n(3)    !< Bytes of name, datatype and dataspace.
   integer(I8P)                             :: first   !< Bytes before a part.
   integer(I8P)                             :: pad     !< The parts take multiples of these bytes.
   integer(I4P)                             :: last    !< Last character of the name.

   version = c%get(1)
   flags = c%get(1)
   n(1) = c%get(2)
   n(2) = c%get(2)
   n(3) = c%get(2)
   if (version == 3_I8P) call c%skip(1_I8P) ! character set
   pad = merge(8_I8P, 1_I8P, version == 1_I8P)
   first = c%at
   name = c%get_text(n(1))
   last = index(name, achar(0)) - 1_I4P
   if (last >= 0_I4P) name = name(1:last)
   if (c%short .or. version < 1_I8P .or. version > 3_I8P) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: an attribute', c%address)
      return
   endif
   if (.not.is_same(name, wanted)) return
   c%at = first
   call c%skip((n(1) + pad - 1_I8P) / pad * pad)
   part = c
   part%n = min(c%n, c%at + n(2))
   if (version > 1_I8P .and. btest(flags, 0)) then
      call shared_type(context, part, source%element, error)
   else
      call decode_element(part, source%element, error)
   endif
   call c%skip((n(2) + pad - 1_I8P) / pad * pad)
   part = c
   part%n = min(c%n, c%at + n(3))
   if (version > 1_I8P .and. btest(flags, 1)) call error%set(HDF5_ERROR_UNSUPPORTED, 'a shared dataspace', c%address)
   call decode_shape(part, context%lsize, source%shape, error)
   call c%skip((n(3) + pad - 1_I8P) / pad * pad)
   if (error%failed()) return
   source%layout = IN_MEMORY
   if (c%short .or. (source%element%is_known .and. source%shape%n > c%left() / source%element%n)) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the attribute '//name, c%address)
      return
   endif
   source%bytes = c%b(c%at+1:c%n)
   endsubroutine decode_attribute

   subroutine attribute_names(context, header, names, error)
   !< Return the names of the attributes of an object, sorted.
   type(hdf5_context),        intent(inout)      :: context      !< The file.
   type(object_header),       intent(in), target :: header       !< Header of the object.
   character(:), allocatable, intent(out)        :: names(:)     !< The names.
   type(hdf5_error),          intent(inout)      :: error        !< The error.
   type(fractal_heap)                            :: heap         !< The heap of the attributes.
   type(btree2_tree)                             :: tree         !< The B-tree of their names.
   type(data_source)                             :: ignored      !< Data of an attribute, not read.
   type(byte_cursor)                             :: c            !< Reader of a message.
   integer(I1P), pointer, contiguous             :: bytes(:)     !< A message from the heap.
   integer(I1P), allocatable                     :: records(:,:) !< Records of the B-tree.
   character(:), allocatable                     :: found        !< Name of an attribute.
   character(:), allocatable                     :: grown(:)     !< More names, or longer ones.
   logical                                       :: is_dense     !< The attributes are in a heap.
   integer(I8P)                                  :: i            !< Counter.
   integer(I4P)                                  :: m            !< Counter.

   allocate(character(1) :: names(0))
   do m = 1_I4P, header%messages_number
      if (header%messages(m)%kind /= MESSAGE_ATTRIBUTE .or. header%messages(m)%is_shared) cycle
      call header%cursor(m, c)
      call decode_attribute(context, c, '', found, ignored, error)
      if (error%failed()) return
      call add
   enddo
   call open_dense(context, header, heap, tree, is_dense, error)
   if (is_dense) then
      call btree2_all(context, tree, records, error)
      if (error%failed()) return
      do i = 1_I8P, size(records, dim=2, kind=I8P)
         call dense_attribute(context, heap, records(:,i), bytes, c, error)
         if (error%failed()) return
         call decode_attribute(context, c, '', found, ignored, error)
         deallocate(bytes)
         if (error%failed()) return
         call add
      enddo
   endif
   call sort_names(names)
   contains
      subroutine add()
      !< Append a name.
      integer(I4P) :: k !< Counter.

      allocate(character(max(len(names), len(found))) :: grown(size(names)+1))
      do k = 1_I4P, size(names)
         grown(k) = names(k)
      enddo
      grown(size(grown)) = found
      call move_alloc(from=grown, to=names)
      endsubroutine add
   endsubroutine attribute_names

   subroutine attribute_messages(context, header, messages, names, error)
   !< Return the attribute messages of an object, those of its header and those of its heap, each with the head it has in a
   !< header of version 2, and their names, each followed by a zero: what an object there before takes into its new header.
   type(hdf5_context),        intent(inout)      :: context  !< The file.
   type(object_header),       intent(in), target :: header   !< Header of the object.
   type(byte_writer),         intent(out)        :: messages !< The messages.
   character(:), allocatable, intent(out)        :: names    !< Their names.
   type(hdf5_error),          intent(inout)      :: error    !< The error.
   type(fractal_heap)                            :: heap     !< The heap of the attributes.
   type(btree2_tree)                             :: tree     !< The B-tree of their names.
   type(data_source)                             :: ignored  !< Data of an attribute, not read.
   type(byte_cursor)                             :: c        !< Reader of a message.
   integer(I1P), pointer, contiguous             :: bytes(:) !< A message from the heap.
   integer(I1P), allocatable                     :: records(:,:) !< Records of the B-tree.
   character(:), allocatable                     :: found    !< Name of an attribute.
   logical                                       :: is_dense !< The attributes are in a heap.
   integer(I8P)                                  :: i        !< Counter.
   integer(I4P)                                  :: m        !< Counter.

   names = achar(0)
   do m = 1_I4P, header%messages_number
      if (header%messages(m)%kind /= MESSAGE_ATTRIBUTE) cycle
      if (header%messages(m)%is_shared) then
         call error%set(HDF5_ERROR_UNSUPPORTED, 'a shared attribute: its object is not changed', header%address)
         return
      endif
      call header%cursor(m, c)
      call decode_attribute(context, c, '', found, ignored, error)
      if (error%failed()) return
      call keep(header%bytes%b(header%messages(m)%at+1:header%messages(m)%at+header%messages(m)%n), header%messages(m)%n, &
                int(header%messages(m)%flags, I8P))
   enddo
   call open_dense(context, header, heap, tree, is_dense, error)
   if (is_dense) then
      call btree2_all(context, tree, records, error)
      if (error%failed()) return
      do i = 1_I8P, size(records, dim=2, kind=I8P)
         call dense_attribute(context, heap, records(:,i), bytes, c, error)
         if (error%failed()) return
         call decode_attribute(context, c, '', found, ignored, error)
         if (.not.error%failed()) call keep(bytes(1:c%n), c%n, 0_I8P)
         deallocate(bytes)
         if (error%failed()) return
      enddo
   endif
   contains
      subroutine keep(body, n, flags)
      !< Keep a message and its name.
      integer(I8P), intent(in) :: n       !< Its bytes.
      integer(I1P), intent(in) :: body(n) !< Them.
      integer(I8P), intent(in) :: flags   !< Its flags.

      if (n > 65535_I8P) then
         call error%set(HDF5_ERROR_UNSUPPORTED, 'an attribute of '//text_of(n)//' bytes, more than a header takes: '// &
                        'its object is not changed', header%address)
         return
      endif
      call messages%put(int(MESSAGE_ATTRIBUTE, I8P), 1)
      call messages%put(n, 2)
      call messages%put(flags, 1)
      call messages%put_bytes(body, n)
      names = names//found//achar(0)
      endsubroutine keep
   endsubroutine attribute_messages

   ! values
   subroutine flatten_source(context, source, error, member, parts, shape_only)
   !< Make the data of a source numbers of one kind: those of a member of a compound, of an array type (its dimensions before
   !< those of the data, the fastest first), opaque data as bytes, a complex number as two reals if `parts`. The data that
   !< need it are read whole and gathered in memory; with `shape_only` only the kind and the shape change.
   type(hdf5_context), intent(inout)        :: context    !< The file.
   type(data_source),  intent(inout)        :: source     !< The data.
   type(hdf5_error),   intent(inout)        :: error      !< The error.
   character(*),       intent(in), optional :: member     !< Path of the member, in compounds.
   logical,            intent(in), optional :: parts      !< A complex number is two reals.
   logical,            intent(in), optional :: shape_only !< Only the kind and the shape.
   type(element_type)                       :: leaf       !< What one number is.
   integer(I8P), allocatable                :: extra(:)   !< The dimensions the numbers of an element make.
   integer(I1P), allocatable                :: bytes(:)   !< The data as they are.
   integer(I1P), allocatable                :: gathered(:) !< The numbers, gathered.
   integer(I8P)                             :: offset     !< Bytes before the first number, in an element.
   integer(I8P)                             :: m          !< Bytes of the numbers of an element.
   integer(I8P)                             :: e          !< Counter.
   integer(I8P)                             :: k          !< Counter.
   integer(I8P)                             :: repeats    !< Times a member is in an element (an array of compounds).
   integer(I8P)                             :: stride     !< Bytes from one to the next.
   integer(I8P)                             :: run        !< Bytes of the member in one compound.
   integer(I4P)                             :: r          !< Rank of the data.
   integer(I4P)                             :: stat       !< Status of the allocation.
   logical                                  :: is_parts   !< A complex number is two reals.

   if (error%failed()) return
   is_parts = .false.
   if (present(parts)) is_parts = parts
   if (.not.allocated(source%element%message)) then
      if (present(member)) call error%set(HDF5_ERROR_NOT_FOUND, 'no member '//trim(member)//': not a compound')
      return
   endif
   if (.not.(source%element%is_derived .or. source%element%is_enum .or. present(member))) return
   if (source%element%name(1:1) == 'C' .and. .not.is_parts .and. .not.present(member)) return ! a complex number, whole
   call flatten(source%element, member, is_parts, leaf, offset, extra, error, repeats, stride)
   if (error%failed()) return
   r = source%shape%rank
   if (size(extra) + r > RANK_MAX) then
      call error%set(HDF5_ERROR_UNSUPPORTED, 'more than '//text_of(int(RANK_MAX, I8P))//' dimensions, those of its '// &
                     'elements counted')
      return
   endif
   m = leaf%n * product(extra)
   run = m / repeats ! bytes of the member in one compound: in an array of compounds it repeats, `stride` bytes apart
   ! gathered in memory: a member, or numbers in data that are not one piece of the file (the chunks know the dataset's own
   ! dimensions, not those of its numbers)
   if (offset /= 0_I8P .or. m /= source%element%n .or. repeats > 1_I8P .or. (size(extra) > 0 .and. (source%layout == CHUNKED .or. &
       (source%layout == CONTIGUOUS .and. source%address == UNDEFINED_ADDRESS)))) then
      if (present(shape_only)) then
         if (shape_only) then
            call reshape_source
            return
         endif
      endif
      call source_bytes(context, source, bytes, error)
      if (error%failed()) return
      if (offset == 0_I8P .and. m == source%element%n .and. repeats == 1_I8P) then ! the whole element: kept, not copied
         call move_alloc(from=bytes, to=source%bytes)
      else
         allocate(gathered(m * source%shape%n), stat=stat)
         if (stat /= 0_I4P) then
            call error%set(HDF5_ERROR_MEMORY, 'no memory for '//text_of(m * source%shape%n)//' bytes')
            return
         endif
         do e = 0_I8P, source%shape%n - 1_I8P
            do k = 0_I8P, repeats - 1_I8P
               gathered(e*m+k*run+1:e*m+(k+1)*run) = &
                  bytes(e*source%element%n+offset+k*stride+1:e*source%element%n+offset+k*stride+run)
            enddo
         enddo
         call move_alloc(from=gathered, to=source%bytes)
      endif
      source%layout = IN_MEMORY
      source%address = UNDEFINED_ADDRESS
      if (allocated(source%fill)) deallocate(source%fill)
   endif
   call reshape_source
   contains
      subroutine reshape_source()
      !< Give the source the kind of a number and the dimensions of the numbers.
      integer(I4P) :: k !< Counter.

      source%element = leaf
      if (size(extra) == 0) return
      source%shape%dims(size(extra)+1:size(extra)+r) = source%shape%dims(1:r)
      source%shape%most(size(extra)+1:size(extra)+r) = source%shape%most(1:r)
      do k = 1_I4P, size(extra)
         source%shape%dims(k) = extra(k)
         source%shape%most(k) = extra(k)
      enddo
      source%shape%rank = r + size(extra)
      source%shape%n = source%shape%n * product(extra)
      endsubroutine reshape_source
   endsubroutine flatten_source

   subroutine source_bytes(context, source, bytes, error)
   !< Read the data of a source as they are, bytes.
   type(hdf5_context),        intent(inout) :: context  !< The file.
   type(data_source),         intent(in)    :: source   !< The data.
   integer(I1P), allocatable, intent(out)   :: bytes(:) !< The bytes.
   type(hdf5_error),          intent(inout) :: error    !< The error.
   type(chunk_layout)                       :: text     !< How a text is divided.
   integer(I8P)                             :: n        !< Their number.
   integer(I8P)                             :: i        !< Counter.
   integer(I4P)                             :: stat     !< Status of the allocation.

   n = source%shape%n * source%element%n
   if (source%layout == CONTIGUOUS .and. source%address /= UNDEFINED_ADDRESS .and. n > context%n) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: more data than the file holds', source%address)
      return
   endif
   allocate(bytes(n), stat=stat)
   if (stat /= 0_I4P) then
      call error%set(HDF5_ERROR_MEMORY, 'no memory for '//text_of(n)//' bytes')
      return
   endif
   if (source%layout == CHUNKED) then
      ! the bytes of a text are one more dimension
      text = source%chunks
      text%is_text = .true.
      text%rank = source%chunks%rank + 1_I4P
      text%dims(1) = source%element%n
      text%dims(2:text%rank) = source%chunks%dims(1:source%chunks%rank)
      text%most(1) = source%element%n
      text%most(2:text%rank) = source%chunks%most(1:source%chunks%rank)
      call chunk_values_I1P(context, text, [source%element%n, source%shape%dims(1:source%shape%rank)], bytes, n, 0_I1P, error)
   elseif (source%layout == IN_MEMORY) then
      if (size(source%bytes, kind=I8P) < n) then
         call error%set(HDF5_ERROR_FORMAT, 'damaged file: fewer data than the shape tells')
         return
      endif
      bytes = source%bytes(1:n)
   elseif (source%address == UNDEFINED_ADDRESS) then
      bytes = 0_I1P
      if (allocated(source%fill)) then
         do i = 0_I8P, source%shape%n - 1_I8P
            bytes(i*source%element%n+1:(i+1)*source%element%n) = source%fill
         enddo
      endif
   else
      call context%store%read_I1P(context%base + source%address, bytes, n, error)
   endif
   endsubroutine source_bytes
#define VARTYPE integer(I1P)
#define NARROWED
#define SOURCE_VALUES source_values_I1P
#define CHUNK_VALUES chunk_values_I1P
#define STORE_READ read_I1P
#include "hdfor_source_values.INC"
#define VARTYPE integer(I2P)
#define NARROWED
#define SOURCE_VALUES source_values_I2P
#define CHUNK_VALUES chunk_values_I2P
#define STORE_READ read_I2P
#include "hdfor_source_values.INC"
#define VARTYPE integer(I4P)
#define NARROWED
#define SOURCE_VALUES source_values_I4P
#define CHUNK_VALUES chunk_values_I4P
#define STORE_READ read_I4P
#include "hdfor_source_values.INC"
#define VARTYPE integer(I8P)
#define NARROWED
#define SOURCE_VALUES source_values_I8P
#define CHUNK_VALUES chunk_values_I8P
#define STORE_READ read_I8P
#include "hdfor_source_values.INC"
#define VARTYPE real(R4P)
#define SOURCE_VALUES source_values_R4P
#define CHUNK_VALUES chunk_values_R4P
#define STORE_READ read_R4P
#include "hdfor_source_values.INC"
#define VARTYPE real(R8P)
#define SOURCE_VALUES source_values_R8P
#define CHUNK_VALUES chunk_values_R8P
#define STORE_READ read_R8P
#include "hdfor_source_values.INC"
#define VARTYPE integer(I1P)
#define NARROWED
#define BOX_VALUES box_values_I1P
#define CHUNK_BOX chunk_box_I1P
#define STORE_READ read_I1P
#include "hdfor_box_values.INC"
#define VARTYPE integer(I2P)
#define NARROWED
#define BOX_VALUES box_values_I2P
#define CHUNK_BOX chunk_box_I2P
#define STORE_READ read_I2P
#include "hdfor_box_values.INC"
#define VARTYPE integer(I4P)
#define NARROWED
#define BOX_VALUES box_values_I4P
#define CHUNK_BOX chunk_box_I4P
#define STORE_READ read_I4P
#include "hdfor_box_values.INC"
#define VARTYPE integer(I8P)
#define NARROWED
#define BOX_VALUES box_values_I8P
#define CHUNK_BOX chunk_box_I8P
#define STORE_READ read_I8P
#include "hdfor_box_values.INC"
#define VARTYPE real(R4P)
#define BOX_VALUES box_values_R4P
#define CHUNK_BOX chunk_box_R4P
#define STORE_READ read_R4P
#include "hdfor_box_values.INC"
#define VARTYPE real(R8P)
#define BOX_VALUES box_values_R8P
#define CHUNK_BOX chunk_box_R8P
#define STORE_READ read_R8P
#include "hdfor_box_values.INC"
#define VARTYPE integer(I1P)
#define KIND_NAME "I1P"
#define IS_INTEGER 1
#define SOURCE_VALUES source_values_I1P
#define BOX_VALUES box_values_I1P
#define CONVERTED_VALUES converted_values_I1P
#define CONVERTED_BOX converted_box_I1P
#define CONVERT_INTEGERS convert_integers_I1P
#define CONVERT_REALS convert_reals_I1P
#include "hdfor_convert_values.INC"
#define VARTYPE integer(I2P)
#define KIND_NAME "I2P"
#define IS_INTEGER 1
#define SOURCE_VALUES source_values_I2P
#define BOX_VALUES box_values_I2P
#define CONVERTED_VALUES converted_values_I2P
#define CONVERTED_BOX converted_box_I2P
#define CONVERT_INTEGERS convert_integers_I2P
#define CONVERT_REALS convert_reals_I2P
#include "hdfor_convert_values.INC"
#define VARTYPE integer(I4P)
#define KIND_NAME "I4P"
#define IS_INTEGER 1
#define SOURCE_VALUES source_values_I4P
#define BOX_VALUES box_values_I4P
#define CONVERTED_VALUES converted_values_I4P
#define CONVERTED_BOX converted_box_I4P
#define CONVERT_INTEGERS convert_integers_I4P
#define CONVERT_REALS convert_reals_I4P
#include "hdfor_convert_values.INC"
#define VARTYPE integer(I8P)
#define KIND_NAME "I8P"
#define IS_INTEGER 1
#define SOURCE_VALUES source_values_I8P
#define BOX_VALUES box_values_I8P
#define CONVERTED_VALUES converted_values_I8P
#define CONVERTED_BOX converted_box_I8P
#define CONVERT_INTEGERS convert_integers_I8P
#define CONVERT_REALS convert_reals_I8P
#include "hdfor_convert_values.INC"
#define VARTYPE real(R4P)
#define KIND_NAME "R4P"
#define IS_INTEGER 0
#define SOURCE_VALUES source_values_R4P
#define BOX_VALUES box_values_R4P
#define CONVERTED_VALUES converted_values_R4P
#define CONVERTED_BOX converted_box_R4P
#define CONVERT_INTEGERS convert_integers_R4P
#define CONVERT_REALS convert_reals_R4P
#include "hdfor_convert_values.INC"
#define VARTYPE real(R8P)
#define KIND_NAME "R8P"
#define IS_INTEGER 0
#define SOURCE_VALUES source_values_R8P
#define BOX_VALUES box_values_R8P
#define CONVERTED_VALUES converted_values_R8P
#define CONVERTED_BOX converted_box_R8P
#define CONVERT_INTEGERS convert_integers_R8P
#define CONVERT_REALS convert_reals_R8P
#include "hdfor_convert_values.INC"

   pure function is_widening(from, to) result(is_)
   !< Return true if a number of one kind always goes into another unchanged (szaghi/HDFor#4, D5): an integer into a wider
   !< integer, a real into a wider real, an integer into a real that holds every value of it; an unsigned integer as if it
   !< were signed and one byte wider (#4 D6), and one of 8 bytes into `I8P`, its values checked.
   character(*), intent(in) :: from !< The kind of the file.
   character(*), intent(in) :: to   !< The kind of the variable.
   logical                  :: is_  !< It does.

   select case(trim(from)//' '//trim(to))
   case('I1P I2P', 'I1P I4P', 'I1P I8P', 'I2P I4P', 'I2P I8P', 'I4P I8P', 'R4P R8P', &
        'I1P R4P', 'I1P R8P', 'I2P R4P', 'I2P R8P', 'I4P R8P', &
        'U1P I2P', 'U1P I4P', 'U1P I8P', 'U2P I4P', 'U2P I8P', 'U4P I8P', 'U1P R4P', 'U1P R8P', 'U2P R4P', 'U2P R8P', &
        'U4P R8P', 'U8P I8P', & ! an unsigned integer into the next wider kind; of 8 bytes, a value above huge(I8P) an error (D6)
        'R2P R4P', 'R2P R8P', 'R2P R16P', 'R4P R16P', 'R8P R16P', 'I1P R16P', 'I2P R16P', 'I4P R16P', 'I8P R16P', &
        'U1P R16P', 'U2P R16P', 'U4P R16P', 'U8P R16P') ! half reals have no Fortran kind; quad ones where the compiler has it
      is_ = .true.
   case default
      is_ = .false.
   endselect
   endfunction is_widening

   pure function is_number(kind_) result(is_)
   !< Return true if a kind is one of the numbers HDFor reads: six kinds of Fortran, four of unsigned integers, reals of 2 and
   !< 16 bytes.
   character(*), intent(in) :: kind_ !< The kind.
   logical                  :: is_   !< It is.

   select case(trim(kind_))
   case('I1P', 'I2P', 'I4P', 'I8P', 'R4P', 'R8P', 'U1P', 'U2P', 'U4P', 'U8P', 'R2P', 'R16P')
      is_ = .true.
   case default
      is_ = .false.
   endselect
   endfunction is_number

   elemental function half_value(bits) result(v)
   !< Return the value of an IEEE real of 2 bytes, given its bits: exact in R8P.
   integer(I2P), intent(in) :: bits !< Its bits.
   real(R8P)                :: v    !< Its value.
   integer(I4P)             :: b    !< The bits, as an unsigned number.
   integer(I4P)             :: e    !< The exponent.
   integer(I4P)             :: m    !< The mantissa.

   b = iand(int(bits, I4P), 65535_I4P)
   e = iand(ishft(b, -10), 31_I4P)
   m = iand(b, 1023_I4P)
   if (e == 31_I4P) then
      if (m == 0_I4P) then
         v = ieee_value(1._R8P, ieee_positive_inf)
      else
         v = ieee_value(1._R8P, ieee_quiet_nan)
      endif
   elseif (e == 0_I4P) then
      v = scale(real(m, R8P), -24) ! subnormal
   else
      v = scale(real(1024_I4P + m, R8P), e - 25_I4P)
   endif
   if (btest(b, 15)) v = -v
   endfunction half_value

   subroutine quad_values(context, source, v, n, kind_, error)
   !< Read IEEE reals of 16 bytes, rounded into R8P: one above its range is an error; one below it is 0.
   type(hdf5_context), intent(inout) :: context  !< The file.
   type(data_source),  intent(in)    :: source   !< The data.
   integer(I8P),       intent(in)    :: n        !< Elements.
   real(R8P),          intent(out)   :: v(n)     !< The values.
   character(*),       intent(in)    :: kind_    !< The kind they are read into.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   integer(I1P), allocatable         :: bytes(:) !< The data, as they are.
   integer(I8P)                      :: low      !< The lower 8 bytes of a value.
   integer(I8P)                      :: high     !< The higher 8 bytes.
   integer(I8P)                      :: e        !< Its exponent.
   integer(I8P)                      :: i        !< Counter.
   integer(I4P)                      :: k        !< Counter.

   call source_bytes(context, source, bytes, error)
   if (error%failed()) return
   do i = 1_I8P, n
      low = 0_I8P
      high = 0_I8P
      do k = 8_I4P, 1_I4P, -1_I4P ! little-endian, or big
         if (source%element%is_big) then
            low = ior(ishft(low, 8), iand(int(bytes((i-1)*16+17-k), I8P), 255_I8P))
            high = ior(ishft(high, 8), iand(int(bytes((i-1)*16+9-k), I8P), 255_I8P))
         else
            low = ior(ishft(low, 8), iand(int(bytes((i-1)*16+k), I8P), 255_I8P))
            high = ior(ishft(high, 8), iand(int(bytes((i-1)*16+8+k), I8P), 255_I8P))
         endif
      enddo
      e = ibits(high, 48, 15)
      ! the mantissa: 48 bits of the higher part, the 53 higher bits of the lower; rounded once, when added
      v(i) = scale(real(ibits(high, 0, 48), R8P), -48) + scale(real(ishft(low, -11), R8P), -101)
      if (e == 32767_I8P) then
         if (v(i) == 0._R8P) then
            v(i) = ieee_value(1._R8P, ieee_positive_inf)
         else
            v(i) = ieee_value(1._R8P, ieee_quiet_nan)
         endif
      elseif (e == 0_I8P) then
         v(i) = scale(v(i), -16382) ! subnormal: far below the range of R8P, 0
      else
         if (e - 16383_I8P > int(maxexponent(1._R8P), I8P)) then
            call error%set(HDF5_ERROR_KIND, 'a real of 16 bytes of exponent '//text_of(e - 16383_I8P)// &
                           ' does not fit in '//kind_)
            return
         endif
         v(i) = scale(1._R8P + v(i), int(e - 16383_I8P, I4P))
      endif
      if (btest(high, 63)) v(i) = -v(i)
   enddo
   endsubroutine quad_values

   subroutine check_unsigned(v, n, kind_, error)
   !< Check that unsigned integers of 8 bytes, read as the signed ones of their bits, are not above huge(I8P) (#4 D6).
   integer(I8P),     intent(in)    :: n     !< Elements.
   integer(I8P),     intent(in)    :: v(n)  !< The values, their bits as signed integers.
   character(*),     intent(in)    :: kind_ !< The kind they are read into.
   type(hdf5_error), intent(inout) :: error !< The error.
   integer(I8P)                    :: i     !< Counter.

   do i = 1_I8P, n
      if (v(i) < 0_I8P) then
         call error%set(HDF5_ERROR_KIND, 'the unsigned value '//unsigned_text(v(i))//' does not fit in '//kind_)
         return
      endif
   enddo
   endsubroutine check_unsigned

   pure function unsigned_text(v) result(text)
   !< Return the decimal digits of the unsigned integer of 8 bytes whose bits are those of a signed one.
   integer(I8P), intent(in)  :: v    !< The bits, as a signed integer.
   character(:), allocatable :: text !< Its digits.
   integer(I8P)              :: half !< The value halved, below huge(I8P).

   if (v >= 0_I8P) then
      text = text_of(v)
      return
   endif
   ! the value u = 2*half + its last bit = 10*(half/5) + 2*mod(half, 5) + its last bit: no step overflows
   half = ishft(v, -1)
   text = text_of(half / 5_I8P)//text_of(2_I8P * mod(half, 5_I8P) + iand(v, 1_I8P))
   endfunction unsigned_text
   pure subroutine narrow_I1P(x, n, element)
   !< Keep of each integer the bits in use (from `element%first`, `element%used` of them), the sign extended if it is signed.
   integer(I8P),       intent(in)    :: n       !< Elements.
   integer(I1P),       intent(inout) :: x(n)    !< The integers, as read.
   type(element_type), intent(in)    :: element !< Their type.
   integer(I8P)                      :: v       !< An integer, its bits.
   integer(I8P)                      :: i       !< Counter.

   do i = 1_I8P, n
      v = ibits(int(x(i), I8P), int(element%first, I4P), int(element%used, I4P))
      if (.not.element%is_unsigned .and. btest(v, int(element%used, I4P) - 1_I4P)) v = v - ishft(1_I8P, int(element%used, I4P))
      x(i) = int(v, I1P)
   enddo
   endsubroutine narrow_I1P
   pure subroutine narrow_I2P(x, n, element)
   !< Keep of each integer the bits in use (from `element%first`, `element%used` of them), the sign extended if it is signed.
   integer(I8P),       intent(in)    :: n       !< Elements.
   integer(I2P),       intent(inout) :: x(n)    !< The integers, as read.
   type(element_type), intent(in)    :: element !< Their type.
   integer(I8P)                      :: v       !< An integer, its bits.
   integer(I8P)                      :: i       !< Counter.

   do i = 1_I8P, n
      v = ibits(int(x(i), I8P), int(element%first, I4P), int(element%used, I4P))
      if (.not.element%is_unsigned .and. btest(v, int(element%used, I4P) - 1_I4P)) v = v - ishft(1_I8P, int(element%used, I4P))
      x(i) = int(v, I2P)
   enddo
   endsubroutine narrow_I2P
   pure subroutine narrow_I4P(x, n, element)
   !< Keep of each integer the bits in use (from `element%first`, `element%used` of them), the sign extended if it is signed.
   integer(I8P),       intent(in)    :: n       !< Elements.
   integer(I4P),       intent(inout) :: x(n)    !< The integers, as read.
   type(element_type), intent(in)    :: element !< Their type.
   integer(I8P)                      :: v       !< An integer, its bits.
   integer(I8P)                      :: i       !< Counter.

   do i = 1_I8P, n
      v = ibits(int(x(i), I8P), int(element%first, I4P), int(element%used, I4P))
      if (.not.element%is_unsigned .and. btest(v, int(element%used, I4P) - 1_I4P)) v = v - ishft(1_I8P, int(element%used, I4P))
      x(i) = int(v, I4P)
   enddo
   endsubroutine narrow_I4P
   pure subroutine narrow_I8P(x, n, element)
   !< Keep of each integer the bits in use (from `element%first`, `element%used` of them), the sign extended if it is signed.
   integer(I8P),       intent(in)    :: n       !< Elements.
   integer(I8P),       intent(inout) :: x(n)    !< The integers, as read.
   type(element_type), intent(in)    :: element !< Their type.
   integer(I8P)                      :: v       !< An integer, its bits.
   integer(I8P)                      :: i       !< Counter.

   do i = 1_I8P, n
      v = ibits(int(x(i), I8P), int(element%first, I4P), int(element%used, I4P))
      if (.not.element%is_unsigned .and. btest(v, int(element%used, I4P) - 1_I4P)) v = v - ishft(1_I8P, int(element%used, I4P))
      x(i) = int(v, I8P)
   enddo
   endsubroutine narrow_I8P
endmodule hdfor_dataset

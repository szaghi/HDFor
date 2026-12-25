!< HDFor, the file: what a program uses.
module hdfor_file
!< HDFor, the file: what a program uses.
!<
!< One type, `hdf5_file`. Its methods take the path of an object, such as `/block_1/pressure`; there is nothing else to open or to
!< close. Every method that can fail takes an optional `error`; without it a failure stops the program.
use hdfor_context, only : hdf5_context
use hdfor_chunk, only : chunk_list, list_chunks, read_chunk
use hdfor_dataset, only : attribute_messages, attribute_names, attribute_source, data_source, dataset_source, source_bytes, &
                          IN_MEMORY, CHUNKED, CONTIGUOUS, VIRTUAL, &
                          flatten_source, &
                          source_values_I1P, source_values_I2P, source_values_I4P, source_values_I8P, &
                          source_values_R4P, source_values_R8P, box_values_I1P, box_values_I2P, box_values_I4P, &
                          box_values_I8P, box_values_R4P, box_values_R8P, &
                          converted_box_I1P, converted_box_I2P, converted_box_I4P, converted_box_I8P, converted_box_R4P, &
                          converted_box_R8P, converted_values_I1P, converted_values_I2P, converted_values_I4P, &
                          converted_values_I8P, converted_values_R4P, converted_values_R8P, is_number, is_widening
use hdfor_datatype, only : data_shape, element_type, encode_type
use hdfor_compound, only : encode_table, hdf5_table
use hdfor_reference, only : decode_selection, encode_selection, hdf5_region
use hdfor_types, only : element_members, enumeration_of, reference_kind, sequence_base
use hdfor_error, only : conclude, hdf5_error, text_of, HDF5_ERROR_ARGUMENT, HDF5_ERROR_KIND, HDF5_ERROR_MEMORY, &
                        HDF5_ERROR_EXISTS, HDF5_ERROR_FORMAT, HDF5_ERROR_NOT_FOUND, &
                        HDF5_ERROR_RANK, HDF5_ERROR_SHAPE, HDF5_ERROR_STATE, HDF5_ERROR_UNSUPPORTED, HDF5_OK, &
                        HDF5_ERROR_IO, HDF5_ERROR_OPEN
use hdfor_bytes, only : byte_cursor, byte_writer, is_host_little, UNDEFINED_ADDRESS
use hdfor_checksum, only : lookup3
use hdfor_info, only : hdf5_info
use hdfor_group, only : group_link, group_links, is_group, link_info, link_names, resolve, LINK_EXTERNAL, LINK_HARD, LINK_SOFT
use hdfor_header, only : object_header, read_header, MESSAGE_ATTRIBUTE, MESSAGE_ATTRIBUTE_INFO, MESSAGE_CONTINUATION, &
                         MESSAGE_DATATYPE, MESSAGE_GROUP_INFO, MESSAGE_LAYOUT, &
                         MESSAGE_LINK, MESSAGE_LINK_INFO, MESSAGE_SYMBOL_TABLE, MESSAGE_EXTERNAL
use hdfor_global_heap, only : global_heap, heap_bytes
use hdfor_selection, only : box_of, data_box
use hdfor_store, only : byte_store, stream_store
use hdfor_store_image, only : image_store
use hdfor_superblock, only : read_superblock
use hdfor_walk, only : walk_metadata
use hdfor_writer, only : hdf5_writer, SHARED_OWNER
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P, R16P
use, intrinsic :: iso_c_binding, only : c_loc, c_null_ptr, c_ptr
implicit none
private
public :: hdf5_dataset
public :: hdf5_file
public :: assemble_source
public :: compact
public :: HDF5_UNLIMITED

integer(I8P), parameter :: HDF5_UNLIMITED = -1_I8P !< In `max_dims`, a dimension without limit.

integer(I4P), parameter :: CLOSED  = 0_I4P !< The file is not open.
integer(I4P), parameter :: READING = 1_I4P !< The file is open to be read.
integer(I4P), parameter :: WRITING = 2_I4P !< The file is open to be written.

integer(I8P) :: opened = 0_I8P !< Files opened or created so far: the serial number of the last one.

type :: bytes_of
   !< Bytes, one of a list.
   integer(I1P), allocatable :: b(:) !< The bytes.
endtype bytes_of

type :: hdf5_dataset
   !< A dataset of an open file, found once: its parts are read or written through it, with no search of its path. It is a value,
   !< with nothing to close; it serves the file it came from while that file stays open.
   private
   character(:), allocatable :: path           !< Its path.
   integer(I8P)              :: serial = 0_I8P !< Serial number of the file it came from, as it was open then.
   integer(I4P)              :: state = 0_I4P  !< What that file was open for.
   type(data_source)         :: source         !< Its data, in a file being read.
   integer(I4P)              :: node = 0_I4P   !< The dataset, in a file being written.
endtype hdf5_dataset

type :: hdf5_file
   !< An HDF5 file.
   private
   integer(I4P)       :: state = CLOSED !< What the file is open for.
   integer(I8P)       :: serial = 0_I8P !< Serial number of the file, as it is open now.
   logical            :: is_changing = .false. !< The file was there before: it is open to be changed.
   type(hdf5_context) :: context        !< The file being read; in a file being written, its image while it is read.
   type(hdf5_context) :: saved          !< The context of a file being changed, while the image is read in its place.
   logical            :: is_imaged = .false. !< The context is the image of the file being written.
   type(hdf5_writer)  :: writer         !< The file being written.
   character(:), allocatable :: filename !< Its name, as given: other files that it names (external data, sources of
                                         !< virtual datasets) are looked for in its directory too.
   integer(I4P)       :: hops = 0_I4P   !< External links followed to reach this file, opened by another to answer for it.
   contains
      procedure, pass(self) :: abandon !< Give up a file being written: it is not finished, and close fails on every rank.
      procedure, pass(self) :: attribute_names => file_attribute_names !< Return the names of the attributes of an object.
      procedure, pass(self) :: close   !< Close the file.
      procedure, pass(self) :: create  !< Create a file, to write it.
      procedure, pass(self) :: create_group !< Create a group, and those above it.
      procedure, pass(self) :: dataset !< Return the handle of a dataset, to read or write its parts.
      procedure, pass(self) :: declare !< Add a dataset whose data are written later, by one rank.
      procedure, pass(self) :: delete  !< Delete an object, or an attribute of it.
      procedure, pass(self) :: move    !< Move an object to another path, or rename an attribute of it.
      procedure, pass(self) :: copy    !< Copy a dataset, its data and attributes, in the file.
      procedure, pass(self) :: link    !< Add a soft link: a name for a path.
      procedure, pass(self) :: link_target !< Return the path a soft link stands for.
      procedure, pass(self) :: extend  !< Make a declared dataset that grows larger.
      procedure, pass(self) :: dims    !< Return the dimensions of a dataset or of an attribute.
      procedure, pass(self) :: chunk_dims !< Return the dimensions of a chunk of a dataset.
      procedure, pass(self) :: flush   !< Make what was written so far readable.
      procedure, pass(self) :: refresh !< Read what another program wrote since: a file read while it is written.
      procedure, pass(self) :: wait    !< Complete the writes started (`nonblocking`), on this rank.
      procedure, pass(self) :: has     !< Return true if there is an object at a path.
      procedure, pass(self) :: kind_of !< Return what an object is.
      procedure, pass(self) :: enumeration !< Return the names and values of the members of an enumeration.
      procedure, pass(self) :: members !< Return the paths of the members of a compound.
      procedure, pass(self) :: read_references  !< Read references: the paths of their objects.
      procedure, pass(self) :: scales           !< Return the paths of the dimension scales of a dataset.
      procedure, pass(self) :: set_scale        !< Make a dataset of rank 1 a dimension scale.
      procedure, pass(self) :: attach_scales    !< Give the dimensions of a dataset their scales.
      procedure, pass(self) :: read_regions     !< Read references to regions: paths and boxes.
      procedure, pass(self) :: write_references !< Write references to objects.
      procedure, pass(self) :: write_regions    !< Write references to regions.
      procedure, pass(self) :: names   !< Return the names of what a group holds.
      procedure, pass(self) :: visit   !< Return the path of every object below a group, once each.
      procedure, pass(self) :: virtual => write_virtual !< Write a virtual dataset: parts of other datasets, of this file or of others.
      procedure, pass(self) :: info    !< Return what is known of an object, an attribute, or the file.
      procedure, pass(self) :: open    !< Open a file that exists, to read it.
      generic :: read => &
                 read_box_R8P_0D, &
                 read_box_R8P_1D, &
                 read_box_R8P_2D, &
                 read_box_R8P_3D, &
                 read_box_R8P_4D, &
                 read_box_R8P_5D, &
                 read_box_R8P_6D, &
                 read_box_R8P_7D, &
                 read_box_R4P_0D, &
                 read_box_R4P_1D, &
                 read_box_R4P_2D, &
                 read_box_R4P_3D, &
                 read_box_R4P_4D, &
                 read_box_R4P_5D, &
                 read_box_R4P_6D, &
                 read_box_R4P_7D, &
                 read_box_I8P_0D, &
                 read_box_I8P_1D, &
                 read_box_I8P_2D, &
                 read_box_I8P_3D, &
                 read_box_I8P_4D, &
                 read_box_I8P_5D, &
                 read_box_I8P_6D, &
                 read_box_I8P_7D, &
                 read_box_I4P_0D, &
                 read_box_I4P_1D, &
                 read_box_I4P_2D, &
                 read_box_I4P_3D, &
                 read_box_I4P_4D, &
                 read_box_I4P_5D, &
                 read_box_I4P_6D, &
                 read_box_I4P_7D, &
                 read_box_I2P_0D, &
                 read_box_I2P_1D, &
                 read_box_I2P_2D, &
                 read_box_I2P_3D, &
                 read_box_I2P_4D, &
                 read_box_I2P_5D, &
                 read_box_I2P_6D, &
                 read_box_I2P_7D, &
                 read_box_I1P_0D, &
                 read_box_I1P_1D, &
                 read_box_I1P_2D, &
                 read_box_I1P_3D, &
                 read_box_I1P_4D, &
                 read_box_I1P_5D, &
                 read_box_I1P_6D, &
                 read_box_I1P_7D, &
                 read_R8P_0D, &
                 read_R8P_1D, &
                 read_R8P_2D, &
                 read_R8P_3D, &
                 read_R8P_4D, &
                 read_R8P_5D, &
                 read_R8P_6D, &
                 read_R8P_7D, &
                 read_R4P_0D, &
                 read_R4P_1D, &
                 read_R4P_2D, &
                 read_R4P_3D, &
                 read_R4P_4D, &
                 read_R4P_5D, &
                 read_R4P_6D, &
                 read_R4P_7D, &
                 read_I8P_0D, &
                 read_I8P_1D, &
                 read_I8P_2D, &
                 read_I8P_3D, &
                 read_I8P_4D, &
                 read_I8P_5D, &
                 read_I8P_6D, &
                 read_I8P_7D, &
                 read_I4P_0D, &
                 read_I4P_1D, &
                 read_I4P_2D, &
                 read_I4P_3D, &
                 read_I4P_4D, &
                 read_I4P_5D, &
                 read_I4P_6D, &
                 read_I4P_7D, &
                 read_I2P_0D, &
                 read_I2P_1D, &
                 read_I2P_2D, &
                 read_I2P_3D, &
                 read_I2P_4D, &
                 read_I2P_5D, &
                 read_I2P_6D, &
                 read_I2P_7D, &
                 read_I1P_0D, &
                 read_I1P_1D, &
                 read_I1P_2D, &
                 read_I1P_3D, &
                 read_I1P_4D, &
                 read_I1P_5D, &
                 read_I1P_6D, &
                 read_I1P_7D, &
                 read_text_0D, &
                 read_logical_0D, &
                 read_logical_1D, &
                 read_logical_2D, &
                 read_logical_3D, &
                 read_logical_4D, &
                 read_logical_5D, &
                 read_logical_6D, &
                 read_logical_7D, &
                 read_text_1D !< Read a dataset or an attribute into a variable of its kind and shape.
      generic :: read_allocatable => &
                 read_allocatable_R8P_1D, &
                 read_allocatable_R8P_2D, &
                 read_allocatable_R8P_3D, &
                 read_allocatable_R8P_4D, &
                 read_allocatable_R8P_5D, &
                 read_allocatable_R8P_6D, &
                 read_allocatable_R8P_7D, &
                 read_allocatable_R4P_1D, &
                 read_allocatable_R4P_2D, &
                 read_allocatable_R4P_3D, &
                 read_allocatable_R4P_4D, &
                 read_allocatable_R4P_5D, &
                 read_allocatable_R4P_6D, &
                 read_allocatable_R4P_7D, &
                 read_allocatable_I8P_1D, &
                 read_allocatable_I8P_2D, &
                 read_allocatable_I8P_3D, &
                 read_allocatable_I8P_4D, &
                 read_allocatable_I8P_5D, &
                 read_allocatable_I8P_6D, &
                 read_allocatable_I8P_7D, &
                 read_allocatable_I4P_1D, &
                 read_allocatable_I4P_2D, &
                 read_allocatable_I4P_3D, &
                 read_allocatable_I4P_4D, &
                 read_allocatable_I4P_5D, &
                 read_allocatable_I4P_6D, &
                 read_allocatable_I4P_7D, &
                 read_allocatable_I2P_1D, &
                 read_allocatable_I2P_2D, &
                 read_allocatable_I2P_3D, &
                 read_allocatable_I2P_4D, &
                 read_allocatable_I2P_5D, &
                 read_allocatable_I2P_6D, &
                 read_allocatable_I2P_7D, &
                 read_allocatable_I1P_1D, &
                 read_allocatable_I1P_2D, &
                 read_allocatable_I1P_3D, &
                 read_allocatable_I1P_4D, &
                 read_allocatable_I1P_5D, &
                 read_allocatable_I1P_6D, &
                 read_allocatable_I1P_7D, &
                 read_allocatable_text_0D, &
                 read_allocatable_logical_1D, &
                 read_allocatable_logical_2D, &
                 read_allocatable_logical_3D, &
                 read_allocatable_logical_4D, &
                 read_allocatable_logical_5D, &
                 read_allocatable_logical_6D, &
                 read_allocatable_logical_7D, &
                 read_allocatable_text_1D !< Read a dataset or an attribute into a variable that takes its shape.
      generic :: append => &
                 append_R8P_0D, &
                 append_R8P_1D, &
                 append_R8P_2D, &
                 append_R8P_3D, &
                 append_R8P_4D, &
                 append_R8P_5D, &
                 append_R8P_6D, &
                 append_R8P_7D, &
                 append_R4P_0D, &
                 append_R4P_1D, &
                 append_R4P_2D, &
                 append_R4P_3D, &
                 append_R4P_4D, &
                 append_R4P_5D, &
                 append_R4P_6D, &
                 append_R4P_7D, &
                 append_I8P_0D, &
                 append_I8P_1D, &
                 append_I8P_2D, &
                 append_I8P_3D, &
                 append_I8P_4D, &
                 append_I8P_5D, &
                 append_I8P_6D, &
                 append_I8P_7D, &
                 append_I4P_0D, &
                 append_I4P_1D, &
                 append_I4P_2D, &
                 append_I4P_3D, &
                 append_I4P_4D, &
                 append_I4P_5D, &
                 append_I4P_6D, &
                 append_I4P_7D, &
                 append_I2P_0D, &
                 append_I2P_1D, &
                 append_I2P_2D, &
                 append_I2P_3D, &
                 append_I2P_4D, &
                 append_I2P_5D, &
                 append_I2P_6D, &
                 append_I2P_7D, &
                 append_I1P_0D, &
                 append_I1P_1D, &
                 append_I1P_2D, &
                 append_I1P_3D, &
                 append_I1P_4D, &
                 append_I1P_5D, &
                 append_I1P_6D, &
                 append_I1P_7D, &
                 append_text_1D !< Append to a dataset that grows, along its last dimension.
      generic :: write => &
                 write_box_R8P_0D, &
                 write_box_R8P_1D, &
                 write_box_R8P_2D, &
                 write_box_R8P_3D, &
                 write_box_R8P_4D, &
                 write_box_R8P_5D, &
                 write_box_R8P_6D, &
                 write_box_R8P_7D, &
                 write_box_R4P_0D, &
                 write_box_R4P_1D, &
                 write_box_R4P_2D, &
                 write_box_R4P_3D, &
                 write_box_R4P_4D, &
                 write_box_R4P_5D, &
                 write_box_R4P_6D, &
                 write_box_R4P_7D, &
                 write_box_I8P_0D, &
                 write_box_I8P_1D, &
                 write_box_I8P_2D, &
                 write_box_I8P_3D, &
                 write_box_I8P_4D, &
                 write_box_I8P_5D, &
                 write_box_I8P_6D, &
                 write_box_I8P_7D, &
                 write_box_I4P_0D, &
                 write_box_I4P_1D, &
                 write_box_I4P_2D, &
                 write_box_I4P_3D, &
                 write_box_I4P_4D, &
                 write_box_I4P_5D, &
                 write_box_I4P_6D, &
                 write_box_I4P_7D, &
                 write_box_I2P_0D, &
                 write_box_I2P_1D, &
                 write_box_I2P_2D, &
                 write_box_I2P_3D, &
                 write_box_I2P_4D, &
                 write_box_I2P_5D, &
                 write_box_I2P_6D, &
                 write_box_I2P_7D, &
                 write_box_I1P_0D, &
                 write_box_I1P_1D, &
                 write_box_I1P_2D, &
                 write_box_I1P_3D, &
                 write_box_I1P_4D, &
                 write_box_I1P_5D, &
                 write_box_I1P_6D, &
                 write_box_I1P_7D, &
                 write_R8P_0D, &
                 write_R8P_1D, &
                 write_R8P_2D, &
                 write_R8P_3D, &
                 write_R8P_4D, &
                 write_R8P_5D, &
                 write_R8P_6D, &
                 write_R8P_7D, &
                 write_R4P_0D, &
                 write_R4P_1D, &
                 write_R4P_2D, &
                 write_R4P_3D, &
                 write_R4P_4D, &
                 write_R4P_5D, &
                 write_R4P_6D, &
                 write_R4P_7D, &
                 write_I8P_0D, &
                 write_I8P_1D, &
                 write_I8P_2D, &
                 write_I8P_3D, &
                 write_I8P_4D, &
                 write_I8P_5D, &
                 write_I8P_6D, &
                 write_I8P_7D, &
                 write_I4P_0D, &
                 write_I4P_1D, &
                 write_I4P_2D, &
                 write_I4P_3D, &
                 write_I4P_4D, &
                 write_I4P_5D, &
                 write_I4P_6D, &
                 write_I4P_7D, &
                 write_I2P_0D, &
                 write_I2P_1D, &
                 write_I2P_2D, &
                 write_I2P_3D, &
                 write_I2P_4D, &
                 write_I2P_5D, &
                 write_I2P_6D, &
                 write_I2P_7D, &
                 write_I1P_0D, &
                 write_I1P_1D, &
                 write_I1P_2D, &
                 write_I1P_3D, &
                 write_I1P_4D, &
                 write_I1P_5D, &
                 write_I1P_6D, &
                 write_I1P_7D, &
                 write_text_0D, &
                 write_logical_0D, &
                 write_logical_1D, &
                 write_logical_2D, &
                 write_logical_3D, &
                 write_logical_4D, &
                 write_logical_5D, &
                 write_logical_6D, &
                 write_logical_7D, &
                 write_table, &
                 write_text_1D !< Write a dataset or an attribute.
      procedure, pass(self), private :: locate  !< Find an object and read its header.
      procedure, pass(self), private :: prepare !< Find the data of a dataset or of an attribute.
      procedure, pass(self), private :: read_R8P_0D !< Read, kind R8P, rank 0.
      procedure, pass(self), private :: read_R8P_1D !< Read, kind R8P, rank 1.
      procedure, pass(self), private :: read_R8P_2D !< Read, kind R8P, rank 2.
      procedure, pass(self), private :: read_R8P_3D !< Read, kind R8P, rank 3.
      procedure, pass(self), private :: read_R8P_4D !< Read, kind R8P, rank 4.
      procedure, pass(self), private :: read_R8P_5D !< Read, kind R8P, rank 5.
      procedure, pass(self), private :: read_R8P_6D !< Read, kind R8P, rank 6.
      procedure, pass(self), private :: read_R8P_7D !< Read, kind R8P, rank 7.
      procedure, pass(self), private :: read_R4P_0D !< Read, kind R4P, rank 0.
      procedure, pass(self), private :: read_R4P_1D !< Read, kind R4P, rank 1.
      procedure, pass(self), private :: read_R4P_2D !< Read, kind R4P, rank 2.
      procedure, pass(self), private :: read_R4P_3D !< Read, kind R4P, rank 3.
      procedure, pass(self), private :: read_R4P_4D !< Read, kind R4P, rank 4.
      procedure, pass(self), private :: read_R4P_5D !< Read, kind R4P, rank 5.
      procedure, pass(self), private :: read_R4P_6D !< Read, kind R4P, rank 6.
      procedure, pass(self), private :: read_R4P_7D !< Read, kind R4P, rank 7.
      procedure, pass(self), private :: read_I8P_0D !< Read, kind I8P, rank 0.
      procedure, pass(self), private :: read_I8P_1D !< Read, kind I8P, rank 1.
      procedure, pass(self), private :: read_I8P_2D !< Read, kind I8P, rank 2.
      procedure, pass(self), private :: read_I8P_3D !< Read, kind I8P, rank 3.
      procedure, pass(self), private :: read_I8P_4D !< Read, kind I8P, rank 4.
      procedure, pass(self), private :: read_I8P_5D !< Read, kind I8P, rank 5.
      procedure, pass(self), private :: read_I8P_6D !< Read, kind I8P, rank 6.
      procedure, pass(self), private :: read_I8P_7D !< Read, kind I8P, rank 7.
      procedure, pass(self), private :: read_I4P_0D !< Read, kind I4P, rank 0.
      procedure, pass(self), private :: read_I4P_1D !< Read, kind I4P, rank 1.
      procedure, pass(self), private :: read_I4P_2D !< Read, kind I4P, rank 2.
      procedure, pass(self), private :: read_I4P_3D !< Read, kind I4P, rank 3.
      procedure, pass(self), private :: read_I4P_4D !< Read, kind I4P, rank 4.
      procedure, pass(self), private :: read_I4P_5D !< Read, kind I4P, rank 5.
      procedure, pass(self), private :: read_I4P_6D !< Read, kind I4P, rank 6.
      procedure, pass(self), private :: read_I4P_7D !< Read, kind I4P, rank 7.
      procedure, pass(self), private :: read_I2P_0D !< Read, kind I2P, rank 0.
      procedure, pass(self), private :: read_I2P_1D !< Read, kind I2P, rank 1.
      procedure, pass(self), private :: read_I2P_2D !< Read, kind I2P, rank 2.
      procedure, pass(self), private :: read_I2P_3D !< Read, kind I2P, rank 3.
      procedure, pass(self), private :: read_I2P_4D !< Read, kind I2P, rank 4.
      procedure, pass(self), private :: read_I2P_5D !< Read, kind I2P, rank 5.
      procedure, pass(self), private :: read_I2P_6D !< Read, kind I2P, rank 6.
      procedure, pass(self), private :: read_I2P_7D !< Read, kind I2P, rank 7.
      procedure, pass(self), private :: read_I1P_0D !< Read, kind I1P, rank 0.
      procedure, pass(self), private :: read_I1P_1D !< Read, kind I1P, rank 1.
      procedure, pass(self), private :: read_I1P_2D !< Read, kind I1P, rank 2.
      procedure, pass(self), private :: read_I1P_3D !< Read, kind I1P, rank 3.
      procedure, pass(self), private :: read_I1P_4D !< Read, kind I1P, rank 4.
      procedure, pass(self), private :: read_I1P_5D !< Read, kind I1P, rank 5.
      procedure, pass(self), private :: read_I1P_6D !< Read, kind I1P, rank 6.
      procedure, pass(self), private :: read_I1P_7D !< Read, kind I1P, rank 7.
      procedure, pass(self), private :: read_text_0D !< Read, text, rank 0.
      procedure, pass(self), private :: read_text_1D !< Read, text, rank 1.
      procedure, pass(self), private :: read_allocatable_R8P_1D !< Read into an allocatable, kind R8P, rank 1.
      procedure, pass(self), private :: read_allocatable_R8P_2D !< Read into an allocatable, kind R8P, rank 2.
      procedure, pass(self), private :: read_allocatable_R8P_3D !< Read into an allocatable, kind R8P, rank 3.
      procedure, pass(self), private :: read_allocatable_R8P_4D !< Read into an allocatable, kind R8P, rank 4.
      procedure, pass(self), private :: read_allocatable_R8P_5D !< Read into an allocatable, kind R8P, rank 5.
      procedure, pass(self), private :: read_allocatable_R8P_6D !< Read into an allocatable, kind R8P, rank 6.
      procedure, pass(self), private :: read_allocatable_R8P_7D !< Read into an allocatable, kind R8P, rank 7.
      procedure, pass(self), private :: read_allocatable_R4P_1D !< Read into an allocatable, kind R4P, rank 1.
      procedure, pass(self), private :: read_allocatable_R4P_2D !< Read into an allocatable, kind R4P, rank 2.
      procedure, pass(self), private :: read_allocatable_R4P_3D !< Read into an allocatable, kind R4P, rank 3.
      procedure, pass(self), private :: read_allocatable_R4P_4D !< Read into an allocatable, kind R4P, rank 4.
      procedure, pass(self), private :: read_allocatable_R4P_5D !< Read into an allocatable, kind R4P, rank 5.
      procedure, pass(self), private :: read_allocatable_R4P_6D !< Read into an allocatable, kind R4P, rank 6.
      procedure, pass(self), private :: read_allocatable_R4P_7D !< Read into an allocatable, kind R4P, rank 7.
      procedure, pass(self), private :: read_allocatable_I8P_1D !< Read into an allocatable, kind I8P, rank 1.
      procedure, pass(self), private :: read_allocatable_I8P_2D !< Read into an allocatable, kind I8P, rank 2.
      procedure, pass(self), private :: read_allocatable_I8P_3D !< Read into an allocatable, kind I8P, rank 3.
      procedure, pass(self), private :: read_allocatable_I8P_4D !< Read into an allocatable, kind I8P, rank 4.
      procedure, pass(self), private :: read_allocatable_I8P_5D !< Read into an allocatable, kind I8P, rank 5.
      procedure, pass(self), private :: read_allocatable_I8P_6D !< Read into an allocatable, kind I8P, rank 6.
      procedure, pass(self), private :: read_allocatable_I8P_7D !< Read into an allocatable, kind I8P, rank 7.
      procedure, pass(self), private :: read_allocatable_I4P_1D !< Read into an allocatable, kind I4P, rank 1.
      procedure, pass(self), private :: read_allocatable_I4P_2D !< Read into an allocatable, kind I4P, rank 2.
      procedure, pass(self), private :: read_allocatable_I4P_3D !< Read into an allocatable, kind I4P, rank 3.
      procedure, pass(self), private :: read_allocatable_I4P_4D !< Read into an allocatable, kind I4P, rank 4.
      procedure, pass(self), private :: read_allocatable_I4P_5D !< Read into an allocatable, kind I4P, rank 5.
      procedure, pass(self), private :: read_allocatable_I4P_6D !< Read into an allocatable, kind I4P, rank 6.
      procedure, pass(self), private :: read_allocatable_I4P_7D !< Read into an allocatable, kind I4P, rank 7.
      procedure, pass(self), private :: read_allocatable_I2P_1D !< Read into an allocatable, kind I2P, rank 1.
      procedure, pass(self), private :: read_allocatable_I2P_2D !< Read into an allocatable, kind I2P, rank 2.
      procedure, pass(self), private :: read_allocatable_I2P_3D !< Read into an allocatable, kind I2P, rank 3.
      procedure, pass(self), private :: read_allocatable_I2P_4D !< Read into an allocatable, kind I2P, rank 4.
      procedure, pass(self), private :: read_allocatable_I2P_5D !< Read into an allocatable, kind I2P, rank 5.
      procedure, pass(self), private :: read_allocatable_I2P_6D !< Read into an allocatable, kind I2P, rank 6.
      procedure, pass(self), private :: read_allocatable_I2P_7D !< Read into an allocatable, kind I2P, rank 7.
      procedure, pass(self), private :: read_allocatable_I1P_1D !< Read into an allocatable, kind I1P, rank 1.
      procedure, pass(self), private :: read_allocatable_I1P_2D !< Read into an allocatable, kind I1P, rank 2.
      procedure, pass(self), private :: read_allocatable_I1P_3D !< Read into an allocatable, kind I1P, rank 3.
      procedure, pass(self), private :: read_allocatable_I1P_4D !< Read into an allocatable, kind I1P, rank 4.
      procedure, pass(self), private :: read_allocatable_I1P_5D !< Read into an allocatable, kind I1P, rank 5.
      procedure, pass(self), private :: read_allocatable_I1P_6D !< Read into an allocatable, kind I1P, rank 6.
      procedure, pass(self), private :: read_allocatable_I1P_7D !< Read into an allocatable, kind I1P, rank 7.
      procedure, pass(self), private :: read_allocatable_text_0D !< Read into an allocatable, text, rank 0.
      procedure, pass(self), private :: read_allocatable_text_1D !< Read into an allocatable, text, rank 1.
      procedure, pass(self), private :: write_R8P_0D !< Write, kind R8P, rank 0.
      procedure, pass(self), private :: write_R8P_1D !< Write, kind R8P, rank 1.
      procedure, pass(self), private :: write_R8P_2D !< Write, kind R8P, rank 2.
      procedure, pass(self), private :: write_R8P_3D !< Write, kind R8P, rank 3.
      procedure, pass(self), private :: write_R8P_4D !< Write, kind R8P, rank 4.
      procedure, pass(self), private :: write_R8P_5D !< Write, kind R8P, rank 5.
      procedure, pass(self), private :: write_R8P_6D !< Write, kind R8P, rank 6.
      procedure, pass(self), private :: write_R8P_7D !< Write, kind R8P, rank 7.
      procedure, pass(self), private :: write_R4P_0D !< Write, kind R4P, rank 0.
      procedure, pass(self), private :: write_R4P_1D !< Write, kind R4P, rank 1.
      procedure, pass(self), private :: write_R4P_2D !< Write, kind R4P, rank 2.
      procedure, pass(self), private :: write_R4P_3D !< Write, kind R4P, rank 3.
      procedure, pass(self), private :: write_R4P_4D !< Write, kind R4P, rank 4.
      procedure, pass(self), private :: write_R4P_5D !< Write, kind R4P, rank 5.
      procedure, pass(self), private :: write_R4P_6D !< Write, kind R4P, rank 6.
      procedure, pass(self), private :: write_R4P_7D !< Write, kind R4P, rank 7.
      procedure, pass(self), private :: write_I8P_0D !< Write, kind I8P, rank 0.
      procedure, pass(self), private :: write_I8P_1D !< Write, kind I8P, rank 1.
      procedure, pass(self), private :: write_I8P_2D !< Write, kind I8P, rank 2.
      procedure, pass(self), private :: write_I8P_3D !< Write, kind I8P, rank 3.
      procedure, pass(self), private :: write_I8P_4D !< Write, kind I8P, rank 4.
      procedure, pass(self), private :: write_I8P_5D !< Write, kind I8P, rank 5.
      procedure, pass(self), private :: write_I8P_6D !< Write, kind I8P, rank 6.
      procedure, pass(self), private :: write_I8P_7D !< Write, kind I8P, rank 7.
      procedure, pass(self), private :: write_I4P_0D !< Write, kind I4P, rank 0.
      procedure, pass(self), private :: write_I4P_1D !< Write, kind I4P, rank 1.
      procedure, pass(self), private :: write_I4P_2D !< Write, kind I4P, rank 2.
      procedure, pass(self), private :: write_I4P_3D !< Write, kind I4P, rank 3.
      procedure, pass(self), private :: write_I4P_4D !< Write, kind I4P, rank 4.
      procedure, pass(self), private :: write_I4P_5D !< Write, kind I4P, rank 5.
      procedure, pass(self), private :: write_I4P_6D !< Write, kind I4P, rank 6.
      procedure, pass(self), private :: write_I4P_7D !< Write, kind I4P, rank 7.
      procedure, pass(self), private :: write_I2P_0D !< Write, kind I2P, rank 0.
      procedure, pass(self), private :: write_I2P_1D !< Write, kind I2P, rank 1.
      procedure, pass(self), private :: write_I2P_2D !< Write, kind I2P, rank 2.
      procedure, pass(self), private :: write_I2P_3D !< Write, kind I2P, rank 3.
      procedure, pass(self), private :: write_I2P_4D !< Write, kind I2P, rank 4.
      procedure, pass(self), private :: write_I2P_5D !< Write, kind I2P, rank 5.
      procedure, pass(self), private :: write_I2P_6D !< Write, kind I2P, rank 6.
      procedure, pass(self), private :: write_I2P_7D !< Write, kind I2P, rank 7.
      procedure, pass(self), private :: write_I1P_0D !< Write, kind I1P, rank 0.
      procedure, pass(self), private :: write_I1P_1D !< Write, kind I1P, rank 1.
      procedure, pass(self), private :: write_I1P_2D !< Write, kind I1P, rank 2.
      procedure, pass(self), private :: write_I1P_3D !< Write, kind I1P, rank 3.
      procedure, pass(self), private :: write_I1P_4D !< Write, kind I1P, rank 4.
      procedure, pass(self), private :: write_I1P_5D !< Write, kind I1P, rank 5.
      procedure, pass(self), private :: write_I1P_6D !< Write, kind I1P, rank 6.
      procedure, pass(self), private :: write_I1P_7D !< Write, kind I1P, rank 7.
      procedure, pass(self), private :: write_text_0D !< Write, text, rank 0.
      procedure, pass(self), private :: write_text_1D !< Write, text, rank 1.
      procedure, pass(self), private :: write_table !< Write a table.
      procedure, pass(self), private :: read_sequences_I1P !< Read sequences of variable length.
      procedure, pass(self), private :: read_sequences_I2P !< Read sequences of variable length.
      procedure, pass(self), private :: read_sequences_I4P !< Read sequences of variable length.
      procedure, pass(self), private :: read_sequences_I8P !< Read sequences of variable length.
      procedure, pass(self), private :: read_sequences_R4P !< Read sequences of variable length.
      procedure, pass(self), private :: read_sequences_R8P !< Read sequences of variable length.
      procedure, pass(self), private :: write_sequences_I1P !< Write sequences of variable length.
      procedure, pass(self), private :: write_sequences_I2P !< Write sequences of variable length.
      procedure, pass(self), private :: write_sequences_I4P !< Write sequences of variable length.
      procedure, pass(self), private :: write_sequences_I8P !< Write sequences of variable length.
      procedure, pass(self), private :: write_sequences_R4P !< Write sequences of variable length.
      procedure, pass(self), private :: write_sequences_R8P !< Write sequences of variable length.
      generic :: read_sequences => &
                 read_sequences_I1P, &
                 read_sequences_I2P, &
                 read_sequences_I4P, &
                 read_sequences_I8P, &
                 read_sequences_R4P, &
                 read_sequences_R8P !< Read sequences of variable length: values and starts.
      generic :: write_sequences => &
                 write_sequences_I1P, &
                 write_sequences_I2P, &
                 write_sequences_I4P, &
                 write_sequences_I8P, &
                 write_sequences_R4P, &
                 write_sequences_R8P !< Write sequences of variable length: values and starts.
      procedure, pass(self), private :: read_logical_0D !< Read logicals, rank 0.
      procedure, pass(self), private :: read_logical_1D !< Read logicals, rank 1.
      procedure, pass(self), private :: read_logical_2D !< Read logicals, rank 2.
      procedure, pass(self), private :: read_logical_3D !< Read logicals, rank 3.
      procedure, pass(self), private :: read_logical_4D !< Read logicals, rank 4.
      procedure, pass(self), private :: read_logical_5D !< Read logicals, rank 5.
      procedure, pass(self), private :: read_logical_6D !< Read logicals, rank 6.
      procedure, pass(self), private :: read_logical_7D !< Read logicals, rank 7.
      procedure, pass(self), private :: read_allocatable_logical_1D !< Read logicals, rank 1, taking the shape.
      procedure, pass(self), private :: read_allocatable_logical_2D !< Read logicals, rank 2, taking the shape.
      procedure, pass(self), private :: read_allocatable_logical_3D !< Read logicals, rank 3, taking the shape.
      procedure, pass(self), private :: read_allocatable_logical_4D !< Read logicals, rank 4, taking the shape.
      procedure, pass(self), private :: read_allocatable_logical_5D !< Read logicals, rank 5, taking the shape.
      procedure, pass(self), private :: read_allocatable_logical_6D !< Read logicals, rank 6, taking the shape.
      procedure, pass(self), private :: read_allocatable_logical_7D !< Read logicals, rank 7, taking the shape.
      procedure, pass(self), private :: write_logical_0D !< Write logicals, rank 0.
      procedure, pass(self), private :: write_logical_1D !< Write logicals, rank 1.
      procedure, pass(self), private :: write_logical_2D !< Write logicals, rank 2.
      procedure, pass(self), private :: write_logical_3D !< Write logicals, rank 3.
      procedure, pass(self), private :: write_logical_4D !< Write logicals, rank 4.
      procedure, pass(self), private :: write_logical_5D !< Write logicals, rank 5.
      procedure, pass(self), private :: write_logical_6D !< Write logicals, rank 6.
      procedure, pass(self), private :: write_logical_7D !< Write logicals, rank 7.
      procedure, pass(self), private :: read_C4P_0D !< Read complex numbers of R4P, rank 0.
      procedure, pass(self), private :: read_C4P_1D !< Read complex numbers of R4P, rank 1.
      procedure, pass(self), private :: read_C4P_2D !< Read complex numbers of R4P, rank 2.
      procedure, pass(self), private :: read_C4P_3D !< Read complex numbers of R4P, rank 3.
      procedure, pass(self), private :: read_C4P_4D !< Read complex numbers of R4P, rank 4.
      procedure, pass(self), private :: read_C4P_5D !< Read complex numbers of R4P, rank 5.
      procedure, pass(self), private :: read_C4P_6D !< Read complex numbers of R4P, rank 6.
      procedure, pass(self), private :: read_allocatable_C4P_1D !< Read complex numbers of R4P, rank 1, taking the shape.
      procedure, pass(self), private :: read_allocatable_C4P_2D !< Read complex numbers of R4P, rank 2, taking the shape.
      procedure, pass(self), private :: read_allocatable_C4P_3D !< Read complex numbers of R4P, rank 3, taking the shape.
      procedure, pass(self), private :: read_allocatable_C4P_4D !< Read complex numbers of R4P, rank 4, taking the shape.
      procedure, pass(self), private :: read_allocatable_C4P_5D !< Read complex numbers of R4P, rank 5, taking the shape.
      procedure, pass(self), private :: read_allocatable_C4P_6D !< Read complex numbers of R4P, rank 6, taking the shape.
      procedure, pass(self), private :: write_C4P_0D !< Write complex numbers of R4P, rank 0.
      procedure, pass(self), private :: write_C4P_1D !< Write complex numbers of R4P, rank 1.
      procedure, pass(self), private :: write_C4P_2D !< Write complex numbers of R4P, rank 2.
      procedure, pass(self), private :: write_C4P_3D !< Write complex numbers of R4P, rank 3.
      procedure, pass(self), private :: write_C4P_4D !< Write complex numbers of R4P, rank 4.
      procedure, pass(self), private :: write_C4P_5D !< Write complex numbers of R4P, rank 5.
      procedure, pass(self), private :: write_C4P_6D !< Write complex numbers of R4P, rank 6.
      generic :: read => &
                 read_C4P_0D, &
                 read_C4P_1D, &
                 read_C4P_2D, &
                 read_C4P_3D, &
                 read_C4P_4D, &
                 read_C4P_5D, &
                 read_C4P_6D
      generic :: read_allocatable => &
                 read_allocatable_C4P_1D, &
                 read_allocatable_C4P_2D, &
                 read_allocatable_C4P_3D, &
                 read_allocatable_C4P_4D, &
                 read_allocatable_C4P_5D, &
                 read_allocatable_C4P_6D
      generic :: write => &
                 write_C4P_0D, &
                 write_C4P_1D, &
                 write_C4P_2D, &
                 write_C4P_3D, &
                 write_C4P_4D, &
                 write_C4P_5D, &
                 write_C4P_6D
      procedure, pass(self), private :: read_C8P_0D !< Read complex numbers of R8P, rank 0.
      procedure, pass(self), private :: read_C8P_1D !< Read complex numbers of R8P, rank 1.
      procedure, pass(self), private :: read_C8P_2D !< Read complex numbers of R8P, rank 2.
      procedure, pass(self), private :: read_C8P_3D !< Read complex numbers of R8P, rank 3.
      procedure, pass(self), private :: read_C8P_4D !< Read complex numbers of R8P, rank 4.
      procedure, pass(self), private :: read_C8P_5D !< Read complex numbers of R8P, rank 5.
      procedure, pass(self), private :: read_C8P_6D !< Read complex numbers of R8P, rank 6.
      procedure, pass(self), private :: read_allocatable_C8P_1D !< Read complex numbers of R8P, rank 1, taking the shape.
      procedure, pass(self), private :: read_allocatable_C8P_2D !< Read complex numbers of R8P, rank 2, taking the shape.
      procedure, pass(self), private :: read_allocatable_C8P_3D !< Read complex numbers of R8P, rank 3, taking the shape.
      procedure, pass(self), private :: read_allocatable_C8P_4D !< Read complex numbers of R8P, rank 4, taking the shape.
      procedure, pass(self), private :: read_allocatable_C8P_5D !< Read complex numbers of R8P, rank 5, taking the shape.
      procedure, pass(self), private :: read_allocatable_C8P_6D !< Read complex numbers of R8P, rank 6, taking the shape.
      procedure, pass(self), private :: write_C8P_0D !< Write complex numbers of R8P, rank 0.
      procedure, pass(self), private :: write_C8P_1D !< Write complex numbers of R8P, rank 1.
      procedure, pass(self), private :: write_C8P_2D !< Write complex numbers of R8P, rank 2.
      procedure, pass(self), private :: write_C8P_3D !< Write complex numbers of R8P, rank 3.
      procedure, pass(self), private :: write_C8P_4D !< Write complex numbers of R8P, rank 4.
      procedure, pass(self), private :: write_C8P_5D !< Write complex numbers of R8P, rank 5.
      procedure, pass(self), private :: write_C8P_6D !< Write complex numbers of R8P, rank 6.
      generic :: read => &
                 read_C8P_0D, &
                 read_C8P_1D, &
                 read_C8P_2D, &
                 read_C8P_3D, &
                 read_C8P_4D, &
                 read_C8P_5D, &
                 read_C8P_6D
      generic :: read_allocatable => &
                 read_allocatable_C8P_1D, &
                 read_allocatable_C8P_2D, &
                 read_allocatable_C8P_3D, &
                 read_allocatable_C8P_4D, &
                 read_allocatable_C8P_5D, &
                 read_allocatable_C8P_6D
      generic :: write => &
                 write_C8P_0D, &
                 write_C8P_1D, &
                 write_C8P_2D, &
                 write_C8P_3D, &
                 write_C8P_4D, &
                 write_C8P_5D, &
                 write_C8P_6D
#ifdef PENF_R16P
      procedure, pass(self), private :: read_R16P_0D !< Read reals of 16 bytes, rank 0.
      procedure, pass(self), private :: read_R16P_1D !< Read reals of 16 bytes, rank 1.
      procedure, pass(self), private :: read_R16P_2D !< Read reals of 16 bytes, rank 2.
      procedure, pass(self), private :: read_R16P_3D !< Read reals of 16 bytes, rank 3.
      procedure, pass(self), private :: read_R16P_4D !< Read reals of 16 bytes, rank 4.
      procedure, pass(self), private :: read_R16P_5D !< Read reals of 16 bytes, rank 5.
      procedure, pass(self), private :: read_R16P_6D !< Read reals of 16 bytes, rank 6.
      procedure, pass(self), private :: read_R16P_7D !< Read reals of 16 bytes, rank 7.
      procedure, pass(self), private :: read_allocatable_R16P_1D !< Read reals of 16 bytes, rank 1, taking the shape.
      procedure, pass(self), private :: read_allocatable_R16P_2D !< Read reals of 16 bytes, rank 2, taking the shape.
      procedure, pass(self), private :: read_allocatable_R16P_3D !< Read reals of 16 bytes, rank 3, taking the shape.
      procedure, pass(self), private :: read_allocatable_R16P_4D !< Read reals of 16 bytes, rank 4, taking the shape.
      procedure, pass(self), private :: read_allocatable_R16P_5D !< Read reals of 16 bytes, rank 5, taking the shape.
      procedure, pass(self), private :: read_allocatable_R16P_6D !< Read reals of 16 bytes, rank 6, taking the shape.
      procedure, pass(self), private :: read_allocatable_R16P_7D !< Read reals of 16 bytes, rank 7, taking the shape.
      procedure, pass(self), private :: write_R16P_0D !< Write reals of 16 bytes, rank 0.
      procedure, pass(self), private :: write_R16P_1D !< Write reals of 16 bytes, rank 1.
      procedure, pass(self), private :: write_R16P_2D !< Write reals of 16 bytes, rank 2.
      procedure, pass(self), private :: write_R16P_3D !< Write reals of 16 bytes, rank 3.
      procedure, pass(self), private :: write_R16P_4D !< Write reals of 16 bytes, rank 4.
      procedure, pass(self), private :: write_R16P_5D !< Write reals of 16 bytes, rank 5.
      procedure, pass(self), private :: write_R16P_6D !< Write reals of 16 bytes, rank 6.
      procedure, pass(self), private :: write_R16P_7D !< Write reals of 16 bytes, rank 7.
      generic :: read => &
                 read_R16P_0D, &
                 read_R16P_1D, &
                 read_R16P_2D, &
                 read_R16P_3D, &
                 read_R16P_4D, &
                 read_R16P_5D, &
                 read_R16P_6D, &
                 read_R16P_7D
      generic :: read_allocatable => &
                 read_allocatable_R16P_1D, &
                 read_allocatable_R16P_2D, &
                 read_allocatable_R16P_3D, &
                 read_allocatable_R16P_4D, &
                 read_allocatable_R16P_5D, &
                 read_allocatable_R16P_6D, &
                 read_allocatable_R16P_7D
      generic :: write => &
                 write_R16P_0D, &
                 write_R16P_1D, &
                 write_R16P_2D, &
                 write_R16P_3D, &
                 write_R16P_4D, &
                 write_R16P_5D, &
                 write_R16P_6D, &
                 write_R16P_7D
      procedure, pass(self), private :: read_C16P_0D !< Read complex numbers of R16P, rank 0.
      procedure, pass(self), private :: read_C16P_1D !< Read complex numbers of R16P, rank 1.
      procedure, pass(self), private :: read_C16P_2D !< Read complex numbers of R16P, rank 2.
      procedure, pass(self), private :: read_C16P_3D !< Read complex numbers of R16P, rank 3.
      procedure, pass(self), private :: read_C16P_4D !< Read complex numbers of R16P, rank 4.
      procedure, pass(self), private :: read_C16P_5D !< Read complex numbers of R16P, rank 5.
      procedure, pass(self), private :: read_C16P_6D !< Read complex numbers of R16P, rank 6.
      procedure, pass(self), private :: read_allocatable_C16P_1D !< Read complex numbers of R16P, rank 1, taking the shape.
      procedure, pass(self), private :: read_allocatable_C16P_2D !< Read complex numbers of R16P, rank 2, taking the shape.
      procedure, pass(self), private :: read_allocatable_C16P_3D !< Read complex numbers of R16P, rank 3, taking the shape.
      procedure, pass(self), private :: read_allocatable_C16P_4D !< Read complex numbers of R16P, rank 4, taking the shape.
      procedure, pass(self), private :: read_allocatable_C16P_5D !< Read complex numbers of R16P, rank 5, taking the shape.
      procedure, pass(self), private :: read_allocatable_C16P_6D !< Read complex numbers of R16P, rank 6, taking the shape.
      procedure, pass(self), private :: write_C16P_0D !< Write complex numbers of R16P, rank 0.
      procedure, pass(self), private :: write_C16P_1D !< Write complex numbers of R16P, rank 1.
      procedure, pass(self), private :: write_C16P_2D !< Write complex numbers of R16P, rank 2.
      procedure, pass(self), private :: write_C16P_3D !< Write complex numbers of R16P, rank 3.
      procedure, pass(self), private :: write_C16P_4D !< Write complex numbers of R16P, rank 4.
      procedure, pass(self), private :: write_C16P_5D !< Write complex numbers of R16P, rank 5.
      procedure, pass(self), private :: write_C16P_6D !< Write complex numbers of R16P, rank 6.
      generic :: read => &
                 read_C16P_0D, &
                 read_C16P_1D, &
                 read_C16P_2D, &
                 read_C16P_3D, &
                 read_C16P_4D, &
                 read_C16P_5D, &
                 read_C16P_6D
      generic :: read_allocatable => &
                 read_allocatable_C16P_1D, &
                 read_allocatable_C16P_2D, &
                 read_allocatable_C16P_3D, &
                 read_allocatable_C16P_4D, &
                 read_allocatable_C16P_5D, &
                 read_allocatable_C16P_6D
      generic :: write => &
                 write_C16P_0D, &
                 write_C16P_1D, &
                 write_C16P_2D, &
                 write_C16P_3D, &
                 write_C16P_4D, &
                 write_C16P_5D, &
                 write_C16P_6D
#endif
      procedure, pass(self), private :: read_box_R8P_0D !< Read a box, kind R8P, rank 0.
      procedure, pass(self), private :: write_box_R8P_0D !< Write a box, kind R8P, rank 0.
      procedure, pass(self), private :: read_box_R8P_1D !< Read a box, kind R8P, rank 1.
      procedure, pass(self), private :: write_box_R8P_1D !< Write a box, kind R8P, rank 1.
      procedure, pass(self), private :: read_box_R8P_2D !< Read a box, kind R8P, rank 2.
      procedure, pass(self), private :: write_box_R8P_2D !< Write a box, kind R8P, rank 2.
      procedure, pass(self), private :: read_box_R8P_3D !< Read a box, kind R8P, rank 3.
      procedure, pass(self), private :: write_box_R8P_3D !< Write a box, kind R8P, rank 3.
      procedure, pass(self), private :: read_box_R8P_4D !< Read a box, kind R8P, rank 4.
      procedure, pass(self), private :: write_box_R8P_4D !< Write a box, kind R8P, rank 4.
      procedure, pass(self), private :: read_box_R8P_5D !< Read a box, kind R8P, rank 5.
      procedure, pass(self), private :: write_box_R8P_5D !< Write a box, kind R8P, rank 5.
      procedure, pass(self), private :: read_box_R8P_6D !< Read a box, kind R8P, rank 6.
      procedure, pass(self), private :: write_box_R8P_6D !< Write a box, kind R8P, rank 6.
      procedure, pass(self), private :: read_box_R8P_7D !< Read a box, kind R8P, rank 7.
      procedure, pass(self), private :: write_box_R8P_7D !< Write a box, kind R8P, rank 7.
      procedure, pass(self), private :: read_box_R4P_0D !< Read a box, kind R4P, rank 0.
      procedure, pass(self), private :: write_box_R4P_0D !< Write a box, kind R4P, rank 0.
      procedure, pass(self), private :: read_box_R4P_1D !< Read a box, kind R4P, rank 1.
      procedure, pass(self), private :: write_box_R4P_1D !< Write a box, kind R4P, rank 1.
      procedure, pass(self), private :: read_box_R4P_2D !< Read a box, kind R4P, rank 2.
      procedure, pass(self), private :: write_box_R4P_2D !< Write a box, kind R4P, rank 2.
      procedure, pass(self), private :: read_box_R4P_3D !< Read a box, kind R4P, rank 3.
      procedure, pass(self), private :: write_box_R4P_3D !< Write a box, kind R4P, rank 3.
      procedure, pass(self), private :: read_box_R4P_4D !< Read a box, kind R4P, rank 4.
      procedure, pass(self), private :: write_box_R4P_4D !< Write a box, kind R4P, rank 4.
      procedure, pass(self), private :: read_box_R4P_5D !< Read a box, kind R4P, rank 5.
      procedure, pass(self), private :: write_box_R4P_5D !< Write a box, kind R4P, rank 5.
      procedure, pass(self), private :: read_box_R4P_6D !< Read a box, kind R4P, rank 6.
      procedure, pass(self), private :: write_box_R4P_6D !< Write a box, kind R4P, rank 6.
      procedure, pass(self), private :: read_box_R4P_7D !< Read a box, kind R4P, rank 7.
      procedure, pass(self), private :: write_box_R4P_7D !< Write a box, kind R4P, rank 7.
      procedure, pass(self), private :: read_box_I8P_0D !< Read a box, kind I8P, rank 0.
      procedure, pass(self), private :: write_box_I8P_0D !< Write a box, kind I8P, rank 0.
      procedure, pass(self), private :: read_box_I8P_1D !< Read a box, kind I8P, rank 1.
      procedure, pass(self), private :: write_box_I8P_1D !< Write a box, kind I8P, rank 1.
      procedure, pass(self), private :: read_box_I8P_2D !< Read a box, kind I8P, rank 2.
      procedure, pass(self), private :: write_box_I8P_2D !< Write a box, kind I8P, rank 2.
      procedure, pass(self), private :: read_box_I8P_3D !< Read a box, kind I8P, rank 3.
      procedure, pass(self), private :: write_box_I8P_3D !< Write a box, kind I8P, rank 3.
      procedure, pass(self), private :: read_box_I8P_4D !< Read a box, kind I8P, rank 4.
      procedure, pass(self), private :: write_box_I8P_4D !< Write a box, kind I8P, rank 4.
      procedure, pass(self), private :: read_box_I8P_5D !< Read a box, kind I8P, rank 5.
      procedure, pass(self), private :: write_box_I8P_5D !< Write a box, kind I8P, rank 5.
      procedure, pass(self), private :: read_box_I8P_6D !< Read a box, kind I8P, rank 6.
      procedure, pass(self), private :: write_box_I8P_6D !< Write a box, kind I8P, rank 6.
      procedure, pass(self), private :: read_box_I8P_7D !< Read a box, kind I8P, rank 7.
      procedure, pass(self), private :: write_box_I8P_7D !< Write a box, kind I8P, rank 7.
      procedure, pass(self), private :: read_box_I4P_0D !< Read a box, kind I4P, rank 0.
      procedure, pass(self), private :: write_box_I4P_0D !< Write a box, kind I4P, rank 0.
      procedure, pass(self), private :: read_box_I4P_1D !< Read a box, kind I4P, rank 1.
      procedure, pass(self), private :: write_box_I4P_1D !< Write a box, kind I4P, rank 1.
      procedure, pass(self), private :: read_box_I4P_2D !< Read a box, kind I4P, rank 2.
      procedure, pass(self), private :: write_box_I4P_2D !< Write a box, kind I4P, rank 2.
      procedure, pass(self), private :: read_box_I4P_3D !< Read a box, kind I4P, rank 3.
      procedure, pass(self), private :: write_box_I4P_3D !< Write a box, kind I4P, rank 3.
      procedure, pass(self), private :: read_box_I4P_4D !< Read a box, kind I4P, rank 4.
      procedure, pass(self), private :: write_box_I4P_4D !< Write a box, kind I4P, rank 4.
      procedure, pass(self), private :: read_box_I4P_5D !< Read a box, kind I4P, rank 5.
      procedure, pass(self), private :: write_box_I4P_5D !< Write a box, kind I4P, rank 5.
      procedure, pass(self), private :: read_box_I4P_6D !< Read a box, kind I4P, rank 6.
      procedure, pass(self), private :: write_box_I4P_6D !< Write a box, kind I4P, rank 6.
      procedure, pass(self), private :: read_box_I4P_7D !< Read a box, kind I4P, rank 7.
      procedure, pass(self), private :: write_box_I4P_7D !< Write a box, kind I4P, rank 7.
      procedure, pass(self), private :: read_box_I2P_0D !< Read a box, kind I2P, rank 0.
      procedure, pass(self), private :: write_box_I2P_0D !< Write a box, kind I2P, rank 0.
      procedure, pass(self), private :: read_box_I2P_1D !< Read a box, kind I2P, rank 1.
      procedure, pass(self), private :: write_box_I2P_1D !< Write a box, kind I2P, rank 1.
      procedure, pass(self), private :: read_box_I2P_2D !< Read a box, kind I2P, rank 2.
      procedure, pass(self), private :: write_box_I2P_2D !< Write a box, kind I2P, rank 2.
      procedure, pass(self), private :: read_box_I2P_3D !< Read a box, kind I2P, rank 3.
      procedure, pass(self), private :: write_box_I2P_3D !< Write a box, kind I2P, rank 3.
      procedure, pass(self), private :: read_box_I2P_4D !< Read a box, kind I2P, rank 4.
      procedure, pass(self), private :: write_box_I2P_4D !< Write a box, kind I2P, rank 4.
      procedure, pass(self), private :: read_box_I2P_5D !< Read a box, kind I2P, rank 5.
      procedure, pass(self), private :: write_box_I2P_5D !< Write a box, kind I2P, rank 5.
      procedure, pass(self), private :: read_box_I2P_6D !< Read a box, kind I2P, rank 6.
      procedure, pass(self), private :: write_box_I2P_6D !< Write a box, kind I2P, rank 6.
      procedure, pass(self), private :: read_box_I2P_7D !< Read a box, kind I2P, rank 7.
      procedure, pass(self), private :: write_box_I2P_7D !< Write a box, kind I2P, rank 7.
      procedure, pass(self), private :: read_box_I1P_0D !< Read a box, kind I1P, rank 0.
      procedure, pass(self), private :: write_box_I1P_0D !< Write a box, kind I1P, rank 0.
      procedure, pass(self), private :: read_box_I1P_1D !< Read a box, kind I1P, rank 1.
      procedure, pass(self), private :: write_box_I1P_1D !< Write a box, kind I1P, rank 1.
      procedure, pass(self), private :: read_box_I1P_2D !< Read a box, kind I1P, rank 2.
      procedure, pass(self), private :: write_box_I1P_2D !< Write a box, kind I1P, rank 2.
      procedure, pass(self), private :: read_box_I1P_3D !< Read a box, kind I1P, rank 3.
      procedure, pass(self), private :: write_box_I1P_3D !< Write a box, kind I1P, rank 3.
      procedure, pass(self), private :: read_box_I1P_4D !< Read a box, kind I1P, rank 4.
      procedure, pass(self), private :: write_box_I1P_4D !< Write a box, kind I1P, rank 4.
      procedure, pass(self), private :: read_box_I1P_5D !< Read a box, kind I1P, rank 5.
      procedure, pass(self), private :: write_box_I1P_5D !< Write a box, kind I1P, rank 5.
      procedure, pass(self), private :: read_box_I1P_6D !< Read a box, kind I1P, rank 6.
      procedure, pass(self), private :: write_box_I1P_6D !< Write a box, kind I1P, rank 6.
      procedure, pass(self), private :: read_box_I1P_7D !< Read a box, kind I1P, rank 7.
      procedure, pass(self), private :: write_box_I1P_7D !< Write a box, kind I1P, rank 7.
      procedure, pass(self), private :: append_R8P_0D !< Append, kind R8P, rank 0.
      procedure, pass(self), private :: append_R8P_1D !< Append, kind R8P, rank 1.
      procedure, pass(self), private :: append_R8P_2D !< Append, kind R8P, rank 2.
      procedure, pass(self), private :: append_R8P_3D !< Append, kind R8P, rank 3.
      procedure, pass(self), private :: append_R8P_4D !< Append, kind R8P, rank 4.
      procedure, pass(self), private :: append_R8P_5D !< Append, kind R8P, rank 5.
      procedure, pass(self), private :: append_R8P_6D !< Append, kind R8P, rank 6.
      procedure, pass(self), private :: append_R8P_7D !< Append, kind R8P, rank 7.
      procedure, pass(self), private :: append_R4P_0D !< Append, kind R4P, rank 0.
      procedure, pass(self), private :: append_R4P_1D !< Append, kind R4P, rank 1.
      procedure, pass(self), private :: append_R4P_2D !< Append, kind R4P, rank 2.
      procedure, pass(self), private :: append_R4P_3D !< Append, kind R4P, rank 3.
      procedure, pass(self), private :: append_R4P_4D !< Append, kind R4P, rank 4.
      procedure, pass(self), private :: append_R4P_5D !< Append, kind R4P, rank 5.
      procedure, pass(self), private :: append_R4P_6D !< Append, kind R4P, rank 6.
      procedure, pass(self), private :: append_R4P_7D !< Append, kind R4P, rank 7.
      procedure, pass(self), private :: append_I8P_0D !< Append, kind I8P, rank 0.
      procedure, pass(self), private :: append_I8P_1D !< Append, kind I8P, rank 1.
      procedure, pass(self), private :: append_I8P_2D !< Append, kind I8P, rank 2.
      procedure, pass(self), private :: append_I8P_3D !< Append, kind I8P, rank 3.
      procedure, pass(self), private :: append_I8P_4D !< Append, kind I8P, rank 4.
      procedure, pass(self), private :: append_I8P_5D !< Append, kind I8P, rank 5.
      procedure, pass(self), private :: append_I8P_6D !< Append, kind I8P, rank 6.
      procedure, pass(self), private :: append_I8P_7D !< Append, kind I8P, rank 7.
      procedure, pass(self), private :: append_I4P_0D !< Append, kind I4P, rank 0.
      procedure, pass(self), private :: append_I4P_1D !< Append, kind I4P, rank 1.
      procedure, pass(self), private :: append_I4P_2D !< Append, kind I4P, rank 2.
      procedure, pass(self), private :: append_I4P_3D !< Append, kind I4P, rank 3.
      procedure, pass(self), private :: append_I4P_4D !< Append, kind I4P, rank 4.
      procedure, pass(self), private :: append_I4P_5D !< Append, kind I4P, rank 5.
      procedure, pass(self), private :: append_I4P_6D !< Append, kind I4P, rank 6.
      procedure, pass(self), private :: append_I4P_7D !< Append, kind I4P, rank 7.
      procedure, pass(self), private :: append_I2P_0D !< Append, kind I2P, rank 0.
      procedure, pass(self), private :: append_I2P_1D !< Append, kind I2P, rank 1.
      procedure, pass(self), private :: append_I2P_2D !< Append, kind I2P, rank 2.
      procedure, pass(self), private :: append_I2P_3D !< Append, kind I2P, rank 3.
      procedure, pass(self), private :: append_I2P_4D !< Append, kind I2P, rank 4.
      procedure, pass(self), private :: append_I2P_5D !< Append, kind I2P, rank 5.
      procedure, pass(self), private :: append_I2P_6D !< Append, kind I2P, rank 6.
      procedure, pass(self), private :: append_I2P_7D !< Append, kind I2P, rank 7.
      procedure, pass(self), private :: append_I1P_0D !< Append, kind I1P, rank 0.
      procedure, pass(self), private :: append_I1P_1D !< Append, kind I1P, rank 1.
      procedure, pass(self), private :: append_I1P_2D !< Append, kind I1P, rank 2.
      procedure, pass(self), private :: append_I1P_3D !< Append, kind I1P, rank 3.
      procedure, pass(self), private :: append_I1P_4D !< Append, kind I1P, rank 4.
      procedure, pass(self), private :: append_I1P_5D !< Append, kind I1P, rank 5.
      procedure, pass(self), private :: append_I1P_6D !< Append, kind I1P, rank 6.
      procedure, pass(self), private :: append_I1P_7D !< Append, kind I1P, rank 7.
      procedure, pass(self), private :: append_text_1D !< Append, text of variable length, rank 1.
endtype hdf5_file
contains
   subroutine open(self, filename, error, action, store)
   !< Open a file that exists, to read it; with `action='readwrite'`, to change it: what is written goes after what is there,
   !< the objects there before that change get new headers there too, and the superblock, last, leads to them. A file killed
   !< while it changes is as it was at the last `flush` or `close`, or after. With `store=mpi_store(comm)` (`hdfor_mpi`) the
   !< ranks of `comm` open it together, every rank; changed so, the datasets there before that grow are shared by the ranks.
   !< Read so, rank 0 alone reads its metadata, all of it, and sends it to every rank: then each reads its own data alone.
   class(hdf5_file),  intent(inout)         :: self     !< The file.
   character(*),      intent(in)            :: filename !< Its name.
   type(hdf5_error),  intent(out), optional :: error    !< The error.
   character(*),      intent(in),  optional :: action   !< 'read', by default, or 'readwrite'.
   class(byte_store), intent(in),  optional :: store    !< Where the bytes are; a file of the system by default.
   type(hdf5_error)                        :: failure  !< The error, local var.
   logical                                 :: is_changing !< The file is opened to be changed.

   call self%close(failure)
   is_changing = .false.
   if (present(action)) then
      select case(action)
      case('read')
      case('readwrite')
         is_changing = .true.
      case default
         call failure%set(HDF5_ERROR_ARGUMENT, 'action '//action//': read or readwrite')
         call conclude(failure, error)
         return
      endselect
   endif
   self%filename = filename
   if (present(store)) then
      allocate(self%context%store, source=store)
   else
      allocate(stream_store :: self%context%store)
   endif
   self%context%is_for_change = is_changing
   if (is_changing) then
      call self%context%store%change(filename, failure)
   else
      call self%context%store%open(filename, failure)
   endif
   if (.not.failure%failed()) then
      if (self%context%store%ranks() > 1_I4P .and. .not.is_changing) then
         call read_shared ! the ranks read it together: rank 0 the metadata, for all
      else
         call read_superblock(self%context, failure)
      endif
   endif
   self%state = READING
   if (is_changing .and. .not.failure%failed()) then
      if (self%context%base /= 0_I8P) then
         call failure%set(HDF5_ERROR_UNSUPPORTED, filename//' has a user block: it is not changed')
      else
         call move_alloc(from=self%context%store, to=self%writer%store) ! one store: the reader borrows it when it reads
         call self%writer%start_from(self%context%root, self%writer%store%bytes(), self%context%extension)
         self%is_changing = .true.
         self%state = WRITING
      endif
   endif
   opened = opened + 1_I8P
   self%serial = opened
   if (failure%failed()) call discard(self)
   call conclude(failure, error)
   contains
      subroutine read_shared
      !< Rank 0 reads the superblock and walks the metadata of the file, its store noting what it reads; the store shares that
      !< with every rank, which reads it from memory after. Then the other ranks read the superblock: from memory, or from the
      !< file if rank 0 failed there, with the same error.
      associate(store => self%context%store)
         if (store%rank() == 0_I4P) then
            call store%note_reads(.true.)
            call read_superblock(self%context, failure)
            if (.not.failure%failed()) call walk_metadata(self%context)
            call store%note_reads(.false.)
         endif
         call store%share_reads
         if (store%rank() /= 0_I4P) call read_superblock(self%context, failure)
      endassociate
      endsubroutine read_shared
   endsubroutine open

   subroutine create(self, filename, error, store, track_order, swmr)
   !< Create a file, to write it. An old one of the same name is replaced. A file written by several ranks is created with the
   !< store of its ranks (`hdfor_mpi`), by every rank.
   class(hdf5_file),  intent(inout)         :: self     !< The file.
   character(*),      intent(in)            :: filename !< Its name.
   type(hdf5_error),  intent(out), optional :: error    !< The error.
   class(byte_store), intent(in),  optional :: store    !< Where the bytes go; a file of the system by default.
   logical,           intent(in),  optional :: swmr     !< Read by others while it is written (6.2): every object keeps its
                                                         !< address after its first flush; superblock 3. In a file of one rank.
   logical,           intent(in),  optional :: track_order !< The groups keep the order their links are made in (false by
                                                           !< default): `names(..., order='creation')` lists them in it.
   type(hdf5_error)                         :: failure  !< The error, local var.

   call self%close(failure)
   if (present(store)) then
      allocate(self%writer%store, source=store)
   else
      allocate(stream_store :: self%writer%store)
   endif
   self%filename = filename
   call self%writer%store%create(filename, failure)
   call self%writer%start
   if (present(track_order)) self%writer%nodes(1)%is_ordered = track_order
   if (present(swmr)) self%writer%is_swmr = swmr .and. self%writer%store%ranks() == 1_I4P
   self%state = WRITING
   opened = opened + 1_I8P
   self%serial = opened
   if (failure%failed()) call discard(self)
   call conclude(failure, error)
   endsubroutine create

   subroutine declare(self, path, mold, dims, error, owner, compression, max_dims, unsigned, shared, chunk_dims, variable, &
                      nbit, scale_offset)
   !< Add a dataset whose data are written later by `write`, by the rank `owner` (0 by default). Its kind is that of `mold`, its
   !< dimensions `dims`, the fastest first. In a file written by several ranks every rank declares every dataset, in the same
   !< order and with the same arguments; then the owner alone writes the data, when it likes, and no copy of them is kept.
   !< A dataset declared compressed keeps its chunks, compressed, on its owner until `flush` or `close`.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the dataset.
   class(*),         intent(in)            :: mold        !< A number of the kind of its elements.
   integer(I8P),     intent(in)            :: dims(:)     !< Its dimensions, the fastest first; none for a single number.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   integer(I4P),     intent(in),  optional :: owner       !< The rank that writes its data, 0 by default.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   integer(I8P),     intent(in),  optional :: max_dims(:) !< What the dimensions can grow to: the last one only, up to it or,
                                                          !< `HDF5_UNLIMITED`, without limit; the others as `dims`.
   logical,          intent(in),  optional :: unsigned    !< Integers written unsigned, their bits as they are (VTKHDF).
   logical,          intent(in),  optional :: shared      !< Every rank writes its part, through the handle, together; no owner.
   integer(I8P),     intent(in),  optional :: chunk_dims(:) !< The dimensions of a chunk, the fastest first: those before one
                                                          !< whole, that one divided, those after it of one element.
   logical,          intent(in),  optional :: variable    !< Text of variable length (`mold` a text of any length): with
                                                          !< `max_dims`, of rank 1, it grows by `append`.
   integer(I4P),     intent(in),  optional :: nbit        !< Integers kept in as many bits (n-bit): their values must fit.
   integer(I4P),     intent(in),  optional :: scale_offset !< Scale-offset: reals rounded to as many decimal digits; integers
                                                          !< kept in as many bits, 0 as many as their spread needs.
   type(hdf5_error)                        :: failure     !< The error, local var.
   type(element_type)                      :: element     !< What an element is.
   integer(I4P)                            :: owner_      !< The rank that writes its data, local var.
   integer(I4P)                            :: bits, bits_value !< The filter of the bits, its parameter.

   call check_writing(self, failure, path)
   if (.not.failure%failed()) then
      select type(mold)
      type is(real(R8P))
         element%name = 'R8P'
         element%n = 8_I8P
      type is(real(R4P))
         element%name = 'R4P'
         element%n = 4_I8P
      type is(integer(I8P))
         element%name = 'I8P'
         element%n = 8_I8P
      type is(integer(I4P))
         element%name = 'I4P'
         element%n = 4_I8P
      type is(integer(I2P))
         element%name = 'I2P'
         element%n = 2_I8P
      type is(integer(I1P))
         element%name = 'I1P'
         element%n = 1_I8P
      type is(character(*))
         element%name = 'text'
         element%n = max(1_I8P, len(mold, kind=I8P)) ! HDF5 has no text of no characters
         if (present(variable)) element%is_variable = variable
         if (element%is_variable) then
            element%n = 16_I8P ! its length, the address of its collection and its index
            if (.not.present(max_dims) .or. size(dims) /= 1) call failure%set(HDF5_ERROR_UNSUPPORTED, trim(path)// &
               ': text of variable length is declared to grow, of rank 1 (written whole by write, with variable=.true.)')
         endif
         if (present(compression)) then
            if (compression > 0_I4P) call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': text is declared in one piece, '// &
                                                      'without compression')
         endif
      class default
         call failure%set(HDF5_ERROR_KIND, trim(path)//': a dataset is declared with a number of the kinds R8P, R4P, '// &
                          'I8P, I4P, I2P or I1P, or with a text')
      endselect
      if (present(unsigned)) element%is_unsigned = unsigned
      if (element%is_unsigned .and. element%name(1:1) /= 'I') call failure%set(HDF5_ERROR_ARGUMENT, &
         'unsigned applies to integers, not to '//trim(element%name)//': '//trim(path))
   endif
   if (.not.failure%failed()) then
      owner_ = 0_I4P
      if (present(owner)) owner_ = owner
      if (present(shared)) then
         if (shared .and. present(owner)) then
            call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': a shared dataset has no owner: every rank writes its part')
         elseif (shared) then
            owner_ = SHARED_OWNER
         endif
      endif
      if (shared_text()) call failure%set(HDF5_ERROR_UNSUPPORTED, trim(path)//': text is not shared yet: declare it with '// &
                                          'an owner')
   endif
   bits = 0_I4P
   bits_value = 0_I4P
   if (.not.failure%failed()) call bits_filter(path, element, size(dims), nbit, scale_offset, bits, bits_value, failure)
   if (.not.failure%failed() .and. bits > 0_I4P) then
      call self%writer%declare(path, element, shape_of(dims), owner_, failure, compression, max_dims, chunk_dims, bits, &
                               bits_value)
   elseif (.not.failure%failed()) then
      call self%writer%declare(path, element, shape_of(dims), owner_, failure, compression, max_dims, chunk_dims)
   endif
   call conclude(failure, error)
   contains
      function shared_text()
      !< Return true for a text declared shared.
      logical :: shared_text !< It is.

      shared_text = owner_ == SHARED_OWNER .and. element%name == 'text'
      endfunction shared_text
   endsubroutine declare

   subroutine flush(self, error)
   !< Make what was written so far readable, if the program does not reach `close`.
   class(hdf5_file), intent(inout)         :: self    !< The file.
   type(hdf5_error), intent(out), optional :: error   !< The error.
   type(hdf5_error)                        :: failure !< The error, local var.

   call check_writing(self, failure)
   call self%writer%commit(failure)
   call conclude(failure, error)
   endsubroutine flush

   subroutine wait(self, error)
   !< Complete the writes this rank started with `nonblocking=.true.` (D17): when it returns their data are in the file, as
   !< after a write that is not; the arrays read in place are the caller's again, the copies (`copy=.true.`) are freed. Not
   !< collective: each rank waits for its own. `flush` and `close` do it too. A write that failed is an error here, and the
   !< file is not finished, as when a write fails at once.
   class(hdf5_file), intent(inout)         :: self    !< The file.
   type(hdf5_error), intent(out), optional :: error   !< The error.
   type(hdf5_error)                        :: failure !< The error, local var.

   call check_writing(self, failure)
   if (.not.failure%failed()) then
      call self%writer%store%wait(failure)
      if (failure%failed()) self%writer%is_broken = .true.
   endif
   call conclude(failure, error)
   endsubroutine wait

   function dataset(self, path, error) result(d)
   !< Return the handle of a dataset: its parts are then read, or written, through it. In a file being written, the dataset is one
   !< declared, and its parts are written by the rank that owns it.
   class(hdf5_file),   intent(inout)         :: self    !< The file.
   character(*),       intent(in)            :: path    !< Path of the dataset.
   type(hdf5_error),   intent(out), optional :: error   !< The error.
   type(hdf5_dataset)                        :: d       !< Its handle.
   type(object_header), target               :: header  !< Header of the dataset.
   character(:), allocatable                 :: outside_file, outside_path !< Where an external link leads.
   type(hdf5_error)                          :: failure !< The error, local var.

   d%path = trim(path)
   if (self%state == READING) then
      call self%locate(path, header, failure, outside_file, outside_path)
      if (allocated(outside_file) .and. .not.failure%failed()) then ! through an external link: read there, whole
         call outside_source(self, outside_file, outside_path, d%source, failure)
      else
         if (.not.failure%failed()) call dataset_source(self%context, header, d%source, failure)
         if (.not.failure%failed() .and. (allocated(d%source%virtual) .or. allocated(d%source%external_names))) &
            call assemble(self, d%source, failure) ! the data of other files, or of other datasets, made in memory
      endif
      if (failure%failed()) then
         if (index(failure%message, trim(path)) == 0) failure%message = trim(failure%message)//' ('//trim(path)//')'
      elseif (d%source%shape%is_null) then
         call failure%set(HDF5_ERROR_SHAPE, trim(path)//' has no data')
      endif
   elseif (self%state == WRITING) then
      if (self%is_changing) call adopt_path(self, path, .true., failure)
      d%node = self%writer%find(path)
      if (self%is_changing .and. d%node > 0_I4P .and. .not.failure%failed()) call prepare_growth(self, d%node, failure)
      if (d%node == 0_I4P) then
         call failure%set(HDF5_ERROR_NOT_FOUND, 'no dataset '//trim(path))
      elseif (self%writer%nodes(d%node)%is_group) then
         call failure%set(HDF5_ERROR_NOT_FOUND, 'not a dataset: '//trim(path))
      endif
   else
      call failure%set(HDF5_ERROR_STATE, 'the file is not open')
   endif
   if (.not.failure%failed()) then
      d%serial = self%serial
      d%state = self%state
   endif
   call conclude(failure, error)
   endfunction dataset

   subroutine extend(self, d, dims, error)
   !< Make a declared dataset that grows larger, through its handle: its last dimension, up to what `max_dims` allows. In a file
   !< written by several ranks every rank extends it, with the same dimensions.
   class(hdf5_file),   intent(inout)         :: self    !< The file.
   type(hdf5_dataset), intent(in)            :: d       !< The dataset.
   integer(I8P),       intent(in)            :: dims(:) !< Its new dimensions.
   type(hdf5_error),   intent(out), optional :: error   !< The error.
   type(hdf5_error)                          :: failure !< The error, local var.

   call check_handle(self, d, WRITING, '', failure)
   if (.not.failure%failed()) call self%writer%extend(d%node, dims, failure)
   call conclude(failure, error)
   endsubroutine extend

   subroutine check_handle(self, d, state, kind_, error, convert)
   !< Check that a handle serves this file as it is open now, for reading or for writing, and the kind of its dataset.
   class(hdf5_file),   intent(in)    :: self  !< The file.
   type(hdf5_dataset), intent(in)    :: d     !< The handle.
   integer(I4P),       intent(in)    :: state !< What the file must be open for.
   character(*),       intent(in)    :: kind_ !< Kind of the array.
   type(hdf5_error),   intent(inout) :: error !< The error.
   logical,            intent(in), optional :: convert !< Another kind of number is read also if it is narrower (D5).

   if (self%state /= state) then
      call error%set(HDF5_ERROR_STATE, 'the file is not open to be '//trim(merge('read   ', 'written', state == READING)))
   elseif (d%serial == 0_I8P .or. d%serial /= self%serial .or. d%state /= self%state) then
      if (allocated(d%path)) then
         call error%set(HDF5_ERROR_STATE, 'the handle of '//d%path//' does not serve this file as it is open now')
      else
         call error%set(HDF5_ERROR_STATE, 'a handle that serves no file: make it with dataset')
      endif
   elseif (state == READING) then
      if (d%source%element%is_derived) then
         call error%set(HDF5_ERROR_UNSUPPORTED, d%path//' is made of '//trim(d%source%element%name)// &
                        ': it is read whole, not by parts through a handle')
      elseif (.not.d%source%element%is_known) then
         call error%set(HDF5_ERROR_UNSUPPORTED, d%path//' is of a kind that HDFor does not read: '// &
                        trim(d%source%element%name)//' of '//text_of(d%source%element%n)//' bytes')
      elseif (.not.is_readable_as(d%source%element%name, kind_, convert)) then
         call error%set(HDF5_ERROR_KIND, d%path//' is '//trim(d%source%element%name)//', not '//kind_// &
                        kind_hint(d%source%element%name, kind_))
      endif
   endif
   endsubroutine check_handle

   subroutine abandon(self, error)
   !< Give up a file being written, after a failure that HDFor has not seen: `flush` and `close` then fail on every rank, and
   !< nothing in the file claims to be HDF5. Any rank may call it, alone; `close` is still called by every rank.
   class(hdf5_file), intent(inout)         :: self    !< The file.
   type(hdf5_error), intent(out), optional :: error   !< The error.
   type(hdf5_error)                        :: failure !< The error, local var.

   call check_writing(self, failure)
   if (.not.failure%failed()) then
      self%writer%is_abandoned = .true.
      self%writer%is_broken = .true.
   endif
   call conclude(failure, error)
   endsubroutine abandon

   subroutine check_writing(self, error, path, attribute)
   !< Check that the file is open to be written. In a file changed, read the groups there before along a path, so that what is
   !< written there finds them, and the object itself if an attribute of it is written.
   class(hdf5_file), intent(inout)        :: self      !< The file.
   type(hdf5_error), intent(inout)        :: error     !< The error.
   character(*),     intent(in), optional :: path      !< Path of what is written.
   character(*),     intent(in), optional :: attribute !< Name of the attribute written in its place.

   if (self%state /= WRITING) then
      call error%set(HDF5_ERROR_STATE, 'the file is not open to be written')
      return
   endif
   call drop_image(self)
   if (self%is_changing .and. present(path)) then
      call adopt_path(self, path, present(attribute), error)
      if (present(attribute)) call take_attributes(self, self%writer%find(path), error)
   endif
   endsubroutine check_writing

   pure function is_in_place(nonblocking, copy)
   !< Return true if a write is started on the caller's array, read in place until `wait` (D18 B): `nonblocking`, not `copy`.
   !< Never with nvfortran 26.9: the array it hands on may be a temporary of its own (szaghi/HDFor#3, B15, B16).
   logical, intent(in), optional :: nonblocking !< The write is started only.
   logical, intent(in), optional :: copy        !< The array is copied.
   logical                       :: is_in_place !< It is.

   is_in_place = .false.
#ifndef __NVCOMPILER
   if (present(nonblocking)) is_in_place = nonblocking
   if (present(copy)) is_in_place = is_in_place .and. .not.copy
#else
   if (present(nonblocking) .or. present(copy)) is_in_place = .false. ! copied: its address may be that of a temporary
#endif
   endfunction is_in_place

   subroutine prepare_growth(self, i, error)
   !< Make a dataset there before one that grows, so that its handle extends it and writes its parts: it must be in chunks, with
   !< room along its last dimension, of a kind HDFor writes, its filters none or HDFor's own.
   class(hdf5_file), intent(inout) :: self    !< The file.
   integer(I4P),     intent(in)    :: i       !< The dataset.
   type(hdf5_error), intent(inout) :: error   !< The error.
   type(object_header), target     :: header  !< Its header.
   type(data_source)               :: source  !< Its data.
   type(chunk_list)                :: list    !< Its chunks.
   integer(I1P), allocatable       :: bytes(:) !< The last chunk, filled in part.
   integer(I8P)                    :: edge    !< The last chunk if filled in part.
   integer(I8P)                    :: j       !< Counter.
   integer(I4P)                    :: level   !< Level of compression.
   integer(I4P)                    :: r       !< Rank.
   logical                         :: is_shared !< The file is written by several ranks.

   if (error%failed()) return
   if (.not.self%writer%nodes(i)%is_kept .or. self%writer%nodes(i)%is_declared .or. self%writer%nodes(i)%is_group) return
   is_shared = self%writer%store%ranks() > 1_I4P ! a file of several ranks: the dataset is shared by them
   call drop_image(self)
   call move_alloc(from=self%writer%store, to=self%context%store)
   call self%context%forget
   self%context%n = max(self%context%n, self%writer%n)
   call read_header(self%context, self%writer%nodes(i)%address, header, error)
   if (.not.error%failed()) call dataset_source(self%context, header, source, error)
   if (.not.error%failed()) call check_growth
   if (.not.error%failed()) call list_chunks(self%context, source%chunks, source%shape%dims(1:r), source%element%n, list, &
                                             error)
   if (.not.error%failed()) call self%writer%adopt_growth(i, source%element, source%shape, source%chunks%dims(1:r), level, &
                                                         list%first(:,1:list%n), list%address(1:list%n), &
                                                         list%bytes(1:list%n), list%mask(1:list%n), edge, error, is_shared)
   if (.not.error%failed() .and. edge > 0_I8P .and. self%writer%nodes(i)%owner /= SHARED_OWNER) then
      ! its last chunk, filled in part, is read again to be filled (a shared one is written where it is, by every rank)
      do j = 1_I8P, list%n
         if (list%address(j) /= self%writer%chunks(self%writer%nodes(i)%chunked)%plan%address(edge)) cycle
         call read_chunk(self%context, source%chunks, list, j, &
                         self%writer%chunks(self%writer%nodes(i)%chunked)%plan%elements * source%element%n, &
                         bytes, error)
         if (.not.error%failed()) call self%writer%open_chunk(i, edge, bytes)
         exit
      enddo
   endif
   call move_alloc(from=self%context%store, to=self%writer%store)
   contains
      subroutine check_growth()
      !< Check that the dataset can grow, and find its level of compression. Unsigned integers grow too: what is appended is
      !< written as they are (`unsigned=.true.`).
      r = source%shape%rank
      level = 0_I4P
      if (source%element%name(1:1) == 'U') then ! written as the bits of the signed kind of its width
         source%element%name(1:1) = 'I'
         if (source%element%is_big) source%element%is_known = .false.
      endif
      if (source%layout /= 2_I4P .or. r < 1_I4P) then
         call error%set(HDF5_ERROR_UNSUPPORTED, self%writer%nodes(i)%name//' is not in chunks: it does not grow')
      elseif (source%shape%most(r) /= UNDEFINED_ADDRESS .and. source%shape%most(r) <= source%shape%dims(r)) then
         call error%set(HDF5_ERROR_STATE, self%writer%nodes(i)%name//' has no room to grow along its last dimension')
      elseif (any(source%shape%most(1:r-1) /= source%shape%dims(1:r-1))) then
         call error%set(HDF5_ERROR_UNSUPPORTED, self%writer%nodes(i)%name//' grows along another dimension than the last')
      elseif (.not.source%element%is_known .or. source%element%name == 'text') then
         call error%set(HDF5_ERROR_UNSUPPORTED, self%writer%nodes(i)%name//' is of a kind HDFor does not grow')
      elseif (source%chunks%filters%n == 3_I4P) then
         if (source%chunks%filters%id(1) == 2_I4P .and. source%chunks%filters%id(2) == 1_I4P .and. &
             source%chunks%filters%id(3) == 3_I4P) then
            level = int(source%chunks%filters%value(2), I4P)
         else
            call error%set(HDF5_ERROR_UNSUPPORTED, self%writer%nodes(i)%name//' has filters HDFor does not write')
         endif
      elseif (source%chunks%filters%n /= 0_I4P) then
         call error%set(HDF5_ERROR_UNSUPPORTED, self%writer%nodes(i)%name//' has filters HDFor does not write')
      endif
      source%shape%has_most = .true.
      endsubroutine check_growth
   endsubroutine prepare_growth

   subroutine take_attributes(self, i, error)
   !< Take the attributes of an object there before into the writer, compact, so that they can change.
   class(hdf5_file), intent(inout) :: self     !< The file.
   integer(I4P),     intent(in)    :: i        !< The object, 0 if there is none.
   type(hdf5_error), intent(inout) :: error    !< The error.
   type(object_header), target     :: header   !< Its header.
   type(byte_writer)               :: messages !< Its attribute messages.
   character(:), allocatable       :: names    !< Their names.

   if (error%failed() .or. i == 0_I4P) return
   if (.not.self%writer%nodes(i)%is_kept .or. self%writer%nodes(i)%is_taken) return
   if (self%writer%nodes(i)%link_kind /= 0_I4P) return
   call drop_image(self)
   call move_alloc(from=self%writer%store, to=self%context%store)
   call self%context%forget                             ! the pages read before may end where the file grew since
   self%context%n = max(self%context%n, self%writer%n) ! what was written since, new headers too, is read
   call read_header(self%context, self%writer%nodes(i)%address, header, error)
   if (.not.error%failed()) call attribute_messages(self%context, header, messages, names, error)
   call move_alloc(from=self%context%store, to=self%writer%store)
   if (.not.error%failed()) call self%writer%take(i, messages, names)
   endsubroutine take_attributes

   subroutine copy(self, path, to, error, source)
   !< Copy a dataset to `to`, in the same file: a dataset of its own, its data copied (compressed chunks as they are), its
   !< attributes too, compact. The groups above `to` are made. What was added before is written first, as by `flush`. The
   !< dataset is reached by its own path, not through a soft link. Not yet in a file written through another store than a file
   !< of the system (as by several ranks), nor a group.
   !< With `source`, another file open to be read: the object at `path` there, a dataset or a group with all it holds (its
   !< groups, datasets, soft links and attributes; the order of creation of its groups kept), copied to `to` here.
   class(hdf5_file), intent(inout)         :: self       !< The file.
   character(*),     intent(in)            :: path       !< Path of the dataset.
   character(*),     intent(in)            :: to         !< Path of the copy.
   type(hdf5_error), intent(out), optional :: error      !< The error.
   class(hdf5_file), intent(inout), optional :: source   !< The file copied from, open to be read.
   type(hdf5_error)                        :: failure    !< The error, local var.
   type(object_header), target             :: header     !< Header of the dataset.
   type(data_source)                       :: held     !< Its data.
   type(chunk_list)                        :: list       !< Its chunks.
   type(byte_writer)                       :: messages   !< The messages of the copy.
   type(byte_writer)                       :: attributes !< Its attributes.
   type(byte_writer)                       :: layout     !< Its layout.
   character(:), allocatable               :: names      !< Names of its attributes.
   integer(I8P), allocatable               :: address(:) !< Addresses of the chunks copied.
   integer(I8P), allocatable               :: bytes(:)   !< Their bytes.
   integer(I8P), allocatable               :: mask(:)    !< Their filters left out.
   integer(I8P), allocatable               :: first(:,:) !< Elements before each, along each dimension.
   integer(I8P)                            :: copied     !< Chunks copied.
   integer(I8P), allocatable               :: final(:)   !< A key after every chunk.
   integer(I8P)                            :: end_       !< End of the file, as the data are copied.
   integer(I8P)                            :: n          !< Bytes of the data.
   integer(I8P)                            :: root       !< Root of the B-tree of the chunks copied.
   integer(I8P)                            :: j          !< Counter.
   integer(I4P)                            :: i          !< The dataset.
   integer(I4P)                            :: m          !< A message.
   integer(I4P)                            :: r          !< Rank.

   if (present(source)) then
      call check_writing(self, failure, to)
      if (.not.failure%failed() .and. source%state /= READING) call failure%set(HDF5_ERROR_STATE, 'the file copied from '// &
                                                                               'is not open to be read')
      if (.not.failure%failed()) then
         select type(store => self%writer%store)
         type is(stream_store)
         class default
            call failure%set(HDF5_ERROR_UNSUPPORTED, 'a copy in a file written through another store, as by several ranks: '// &
                             'not yet')
         endselect
      endif
      if (.not.failure%failed()) call copy_across(self, source, trim(path), trim(to), failure)
      call conclude(failure, error)
      return
   endif
   call check_writing(self, failure, to)
   if (.not.failure%failed() .and. self%is_changing) call adopt_path(self, path, .false., failure)
   if (.not.failure%failed()) then ! the data are read back from the file as they are copied: a file of the system, one process
      select type(store => self%writer%store)
      type is(stream_store)
      class default
         call failure%set(HDF5_ERROR_UNSUPPORTED, 'a copy in a file written through another store, as by several ranks: not yet')
      endselect
   endif
   i = 0_I4P
   if (.not.failure%failed()) then
      i = self%writer%find(path)
      if (i == 0_I4P) then
         call failure%set(HDF5_ERROR_NOT_FOUND, 'no dataset '//trim(path))
      elseif (self%writer%nodes(i)%link_kind /= 0_I4P) then
         call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//' is a soft link: copy what it leads to')
      elseif (self%writer%nodes(i)%is_group) then
         call failure%set(HDF5_ERROR_UNSUPPORTED, trim(path)//' is a group: groups are not copied yet')
      elseif (self%writer%find(to) > 0_I4P) then
         call failure%set(HDF5_ERROR_EXISTS, 'there is already '//trim(to))
      endif
   endif
   if (.not.failure%failed()) call self%writer%commit(failure) ! the dataset in the file, as it is now
   if (failure%failed()) then
      call conclude(failure, error)
      return
   endif
   call drop_image(self)
   call move_alloc(from=self%writer%store, to=self%context%store)
   call self%context%forget
   self%context%n = max(self%context%n, self%writer%n)
   end_ = self%writer%n
   call read_header(self%context, self%writer%nodes(i)%address, header, failure)
   if (.not.failure%failed()) call dataset_source(self%context, header, held, failure)
   if (.not.failure%failed() .and. (allocated(held%virtual) .or. allocated(held%external_names))) &
      call failure%set(HDF5_ERROR_UNSUPPORTED, 'a virtual dataset, or one in other files, is read but not kept: it is not changed')
   if (.not.failure%failed()) call attribute_messages(self%context, header, attributes, names, failure)
   if (.not.failure%failed()) call keep_messages
   if (.not.failure%failed()) call check_attributes
   r = held%shape%rank
   copied = 0_I8P
   allocate(address(0), bytes(0), mask(0), first(max(1_I4P, r),0), final(max(1_I4P, r)))
   final = 0_I8P
   if (.not.failure%failed()) then
      select case(held%layout)
      case(0_I4P) ! compact: the data in the layout
         n = size(held%bytes, kind=I8P)
         call layout%put(3_I8P, 1)
         call layout%put(0_I8P, 1)
         call layout%put(n, 2)
         if (n > 0_I8P) call layout%put_bytes(held%bytes, n)
      case(1_I4P) ! one piece
         n = held%element%n * product(held%shape%dims(1:r))
         root = UNDEFINED_ADDRESS
         if (held%address /= UNDEFINED_ADDRESS) call copy_bytes(held%address, n, root)
         call layout%put(3_I8P, 1)
         call layout%put(1_I8P, 1)
         call layout%put(root, 8)
         call layout%put(n, 8)
      case(2_I4P) ! chunks: each copied as it is, a B-tree of version 1 lists them
         call list_chunks(self%context, held%chunks, held%shape%dims(1:r), held%element%n, list, failure)
         if (.not.failure%failed()) then ! the chunks written, those never written (holes) left out
            deallocate(address, bytes, mask, first)
            allocate(address(list%n), bytes(list%n), mask(list%n), first(r,list%n))
            copied = 0_I8P
            do j = 1_I8P, list%n
               if (list%address(j) == UNDEFINED_ADDRESS) cycle
               copied = copied + 1_I8P
               call copy_bytes(list%address(j), list%bytes(j), address(copied))
               bytes(copied) = list%bytes(j)
               mask(copied) = list%mask(j)
               first(:,copied) = list%first(1:r,j)
               final = max(final, list%first(1:r,j) + held%chunks%dims(1:r))
               if (failure%failed()) exit
            enddo
         endif
      endselect
   endif
   call move_alloc(from=self%context%store, to=self%writer%store)
   self%writer%n = max(self%writer%n, end_) ! what was copied is not written over, even after an error
   if (.not.failure%failed() .and. held%layout == 2_I4P) then
      call self%writer%put_chunk_tree(first(:,1:copied), address(1:copied), bytes(1:copied), mask(1:copied), final, root, &
                                      failure)
      call layout%put(3_I8P, 1)
      call layout%put(2_I8P, 1)
      call layout%put(int(r + 1_I4P, I8P), 1)
      call layout%put(root, 8)
      do m = r, 1_I4P, -1_I4P
         call layout%put(held%chunks%dims(m), 4)
      enddo
      call layout%put(held%element%n, 4)
   endif
   if (.not.failure%failed()) then
      call messages%put(int(MESSAGE_LAYOUT, I8P), 1)
      call messages%put(layout%n, 2)
      call messages%put(0_I8P, 1)
      call messages%put_bytes(layout%b, layout%n)
      call self%writer%add_copy(to, messages, attributes, names, failure)
   endif
   call conclude(failure, error)
   contains
      subroutine keep_messages()
      !< Keep the messages of the dataset as they are, but its layout, its attributes and what is of its header alone.
      do m = 1_I4P, header%messages_number
         associate(message => header%messages(m))
            select case(message%kind)
            case(0_I4P, MESSAGE_CONTINUATION, MESSAGE_LAYOUT, MESSAGE_ATTRIBUTE, MESSAGE_ATTRIBUTE_INFO, 22_I4P)
               cycle ! nothing, the header's own blocks, written again, the attributes apart, the count of links to it
            endselect
            if (message%is_shared) then
               call failure%set(HDF5_ERROR_UNSUPPORTED, trim(path)//' has a message shared with other objects: it is not '// &
                                'copied yet')
               return
            endif
            if (message%kind == MESSAGE_DATATYPE .and. message%n > 0_I8P) then
               if (is_linked_type(header%bytes%b(message%at+1))) return
            endif
            if (message%n > 65535_I8P) then
               call failure%set(HDF5_ERROR_UNSUPPORTED, trim(path)//' has a message too large to copy')
               return
            endif
            call messages%put(int(message%kind, I8P), 1)
            call messages%put(message%n, 2)
            call messages%put(int(message%flags, I8P), 1)
            if (message%n > 0_I8P) call messages%put_bytes(header%bytes%b(message%at+1:message%at+message%n), message%n)
         endassociate
      enddo
      endsubroutine keep_messages

      function is_linked_type(head) result(is_linked)
      !< Return true, with the error, for elements that lead elsewhere (variable length, references) or may hold such (compound,
      !< array): copied as they are they would share what they lead to with the dataset copied.
      integer(I1P), intent(in) :: head      !< The first byte of a datatype: its class, and its version.
      logical                  :: is_linked !< They are.

      select case(iand(int(head, I4P), 15_I4P))
      case(6_I4P, 7_I4P, 9_I4P, 10_I4P)
         is_linked = .true.
         call failure%set(HDF5_ERROR_UNSUPPORTED, trim(path)//' has compound, array, variable-length or reference elements, '// &
                          'or an attribute of them: it is not copied yet')
      case default
         is_linked = .false.
      endselect
      endfunction is_linked_type

      subroutine check_attributes()
      !< Refuse attributes whose elements lead elsewhere, or may.
      integer(I8P) :: at, n, name_size, first !< A message: bytes before it, its bytes; its name; bytes before its datatype.

      at = 0_I8P
      do while (at + 4_I8P <= attributes%n)
         n = iand(int(attributes%b(at+2), I8P), 255_I8P) + 256_I8P * iand(int(attributes%b(at+3), I8P), 255_I8P)
         name_size = iand(int(attributes%b(at+7), I8P), 255_I8P) + 256_I8P * iand(int(attributes%b(at+8), I8P), 255_I8P)
         select case(iand(int(attributes%b(at+5), I4P), 255_I4P)) ! the version of the attribute message
         case(1_I4P)
            first = 8_I8P + (name_size + 7_I8P) / 8_I8P * 8_I8P
         case(2_I4P)
            first = 8_I8P + name_size
         case default
            first = 9_I8P + name_size
         endselect
         if (first < n) then
            if (is_linked_type(attributes%b(at+5+first))) return
         endif
         at = at + 4_I8P + n
      enddo
      endsubroutine check_attributes

      subroutine copy_bytes(from, bytes, at)
      !< Copy bytes of the file after its end, aligned to 8, in pieces.
      integer(I8P), intent(in)  :: from     !< Where they are.
      integer(I8P), intent(in)  :: bytes    !< How many.
      integer(I8P), intent(out) :: at       !< Where they are copied.
      integer(I1P), allocatable :: piece(:) !< A piece.
      integer(I8P)              :: done, k  !< Bytes copied, of a piece.

      at = (end_ + 7_I8P) / 8_I8P * 8_I8P
      allocate(piece(min(bytes, 67108864_I8P)))
      done = 0_I8P
      do while (done < bytes .and. .not.failure%failed())
         k = min(bytes - done, size(piece, kind=I8P))
         call self%context%store%read_I1P(from + done, piece, k, failure)
         if (.not.failure%failed()) call self%context%store%write_I1P(at + done, piece, k, failure)
         done = done + k
      enddo
      end_ = at + bytes
      endsubroutine copy_bytes
   endsubroutine copy

   recursive subroutine copy_across(self, source, path, to, error)
   !< Copy the object at `path` of another file open to be read, a dataset or a group with all it holds, to `to` here.
   class(hdf5_file), intent(inout) :: self     !< The file written.
   class(hdf5_file), intent(inout) :: source   !< The file copied from.
   character(*),     intent(in)    :: path     !< Path of the object there.
   character(*),     intent(in)    :: to       !< Path of the copy here.
   type(hdf5_error), intent(inout) :: error    !< The error.
   type(object_header), target     :: header   !< Header of the object.
   type(group_link), allocatable   :: links(:) !< The links of a group.
   type(byte_writer)               :: attributes !< The attribute messages of a group.
   character(:), allocatable       :: names    !< Their names.
   character(:), allocatable       :: list(:)  !< Names of a group, by creation.
   type(hdf5_error)                :: probe    !< The error of a group that does not keep the order of its links.
   integer(I4P), allocatable       :: by(:)    !< The order the links are copied in.
   integer(I4P)                    :: i, j     !< The group copied here; counter.
   logical                         :: ordered  !< The group keeps the order of creation of its links.

   if (error%failed()) return
   call source%locate(path, header, error)
   if (error%failed()) return
   if (self%writer%find(to) > 0_I4P) then
      call error%set(HDF5_ERROR_EXISTS, 'there is already '//to)
      return
   endif
   if (.not.is_group(header)) then
      call copy_dataset_across(self, source, header, path, to, error)
      return
   endif
   call source%names(path, list, probe, order='creation')
   ordered = .not.probe%failed()
   call group_links(source%context, header, links, error)
   if (.not.error%failed()) call attribute_messages(source%context, header, attributes, names, error)
   if (.not.error%failed()) call check_linked_attributes(attributes, path, error)
   if (error%failed()) return
   call self%writer%add_group(to, error, track_order=ordered)
   if (error%failed()) return
   i = self%writer%find(to)
   if (attributes%n > 0_I8P) call self%writer%take(i, attributes, names)
   allocate(by(size(links)))
   by = [(j, j=1, size(links))]
   if (ordered) call sort_by_order(links, by)
   do j = 1_I4P, size(by, kind=I4P)
      associate(link => links(by(j)))
         if (link%kind == LINK_SOFT) then
            call self%writer%add_link(join(to, link%name), link%path, error)
         elseif (link%kind == LINK_EXTERNAL) then ! a link still, to the object of its file
            call self%writer%add_link(join(to, link%name), link%path, error, file=link%file)
         elseif (link%kind == LINK_HARD) then
            call copy_across(self, source, join(path, link%name), join(to, link%name), error)
         else
            call error%set(HDF5_ERROR_UNSUPPORTED, join(path, link%name)//': a link of a kind HDFor does not copy')
         endif
      endassociate
      if (error%failed()) return
   enddo
   contains
      pure function join(group, name) result(joined)
      !< A path in a group.
      character(*), intent(in)  :: group  !< The group.
      character(*), intent(in)  :: name   !< A name in it.
      character(:), allocatable :: joined !< Its path.

      if (group == '/' .or. len(group) == 0) then
         joined = '/'//name
      else
         joined = group//'/'//name
      endif
      endfunction join

      subroutine sort_by_order(links, by)
      !< Sort the links by their order of creation (insertion: a group has few).
      type(group_link), intent(in)    :: links(:) !< The links.
      integer(I4P),     intent(inout) :: by(:)    !< Their indexes, sorted.
      integer(I4P)                    :: a, b, t  !< Counters, a swap.

      do a = 2_I4P, size(by, kind=I4P)
         b = a
         do while (b > 1_I4P)
            if (links(by(b-1))%order <= links(by(b))%order) exit
            t = by(b)
            by(b) = by(b-1)
            by(b-1) = t
            b = b - 1_I4P
         enddo
      enddo
      endsubroutine sort_by_order
   endsubroutine copy_across

   subroutine copy_dataset_across(self, source, header, path, to, error)
   !< Copy a dataset of another file open to be read to `to` here: its messages as they are, but its layout and attributes
   !< (compact); its data copied, compressed chunks as they are, listed by a version 1 B-tree.
   class(hdf5_file),    intent(inout) :: self       !< The file written.
   class(hdf5_file),    intent(inout) :: source     !< The file copied from.
   type(object_header), intent(in)    :: header     !< Header of the dataset there.
   character(*),        intent(in)    :: path       !< Its path there.
   character(*),        intent(in)    :: to         !< Path of the copy here.
   type(hdf5_error),    intent(inout) :: error      !< The error.
   type(data_source)                  :: data       !< Its data.
   type(chunk_list)                   :: list       !< Its chunks.
   type(byte_writer)                  :: messages   !< The messages of the copy.
   type(byte_writer)                  :: attributes !< Its attributes.
   type(byte_writer)                  :: layout     !< Its layout.
   character(:), allocatable          :: names      !< Names of its attributes.
   integer(I8P), allocatable          :: address(:) !< Addresses of the chunks copied.
   integer(I8P), allocatable          :: bytes(:)   !< Their bytes.
   integer(I8P), allocatable          :: mask(:)    !< Their filters left out.
   integer(I8P), allocatable          :: first(:,:) !< Elements before each, along each dimension.
   integer(I8P), allocatable          :: final(:)   !< A key after every chunk.
   integer(I8P)                       :: copied     !< Chunks copied.
   integer(I8P)                       :: n          !< Bytes of the data.
   integer(I8P)                       :: root       !< Address of the data, or root of the B-tree of the chunks.
   integer(I8P)                       :: j          !< Counter.
   integer(I4P)                       :: m, r       !< Counter, rank.

   call dataset_source(source%context, header, data, error)
   if (.not.error%failed() .and. (allocated(data%virtual) .or. allocated(data%external_names))) &
      call error%set(HDF5_ERROR_UNSUPPORTED, 'a virtual dataset, or one in other files, is read but not copied: '//trim(path))
   if (.not.error%failed()) call attribute_messages(source%context, header, attributes, names, error)
   if (.not.error%failed()) call keep_messages(header, path, messages, error)
   if (.not.error%failed()) call check_linked_attributes(attributes, path, error)
   if (error%failed()) return
   r = data%shape%rank
   copied = 0_I8P
   allocate(address(0), bytes(0), mask(0), first(max(1_I4P, r),0), final(max(1_I4P, r)))
   final = 0_I8P
   select case(data%layout)
   case(0_I4P) ! compact: the data in the layout
      n = size(data%bytes, kind=I8P)
      call layout%put(3_I8P, 1)
      call layout%put(0_I8P, 1)
      call layout%put(n, 2)
      if (n > 0_I8P) call layout%put_bytes(data%bytes, n)
   case(1_I4P) ! one piece
      n = data%element%n * product(data%shape%dims(1:r))
      root = UNDEFINED_ADDRESS
      if (data%address /= UNDEFINED_ADDRESS) call copy_bytes(source%context%base + data%address, n, root)
      call layout%put(3_I8P, 1)
      call layout%put(1_I8P, 1)
      call layout%put(root, 8)
      call layout%put(n, 8)
   case(2_I4P) ! chunks: each copied as it is
      call list_chunks(source%context, data%chunks, data%shape%dims(1:r), data%element%n, list, error)
      if (.not.error%failed()) then
         deallocate(address, bytes, mask, first)
         allocate(address(list%n), bytes(list%n), mask(list%n), first(r,list%n))
         do j = 1_I8P, list%n
            if (list%address(j) == UNDEFINED_ADDRESS) cycle
            copied = copied + 1_I8P
            call copy_bytes(source%context%base + list%address(j), list%bytes(j), address(copied))
            bytes(copied) = list%bytes(j)
            mask(copied) = list%mask(j)
            first(:,copied) = list%first(1:r,j)
            final = max(final, list%first(1:r,j) + data%chunks%dims(1:r))
            if (error%failed()) exit
         enddo
      endif
   case default
      call error%set(HDF5_ERROR_UNSUPPORTED, path//': a layout HDFor does not copy')
   endselect
   if (.not.error%failed() .and. data%layout == 2_I4P) then
      call self%writer%put_chunk_tree(first(:,1:copied), address(1:copied), bytes(1:copied), mask(1:copied), final, root, &
                                      error)
      call layout%put(3_I8P, 1)
      call layout%put(2_I8P, 1)
      call layout%put(int(r + 1_I4P, I8P), 1)
      call layout%put(root, 8)
      do m = r, 1_I4P, -1_I4P
         call layout%put(data%chunks%dims(m), 4)
      enddo
      call layout%put(data%element%n, 4)
   endif
   if (.not.error%failed()) then
      call messages%put(int(MESSAGE_LAYOUT, I8P), 1)
      call messages%put(layout%n, 2)
      call messages%put(0_I8P, 1)
      call messages%put_bytes(layout%b, layout%n)
      call self%writer%add_copy(to, messages, attributes, names, error)
   endif
   contains
      subroutine copy_bytes(from, n, at)
      !< Copy bytes of the file copied from after the end of this one, aligned to 8, in pieces.
      integer(I8P), intent(in)  :: from     !< Where they are, in the file copied from.
      integer(I8P), intent(in)  :: n        !< How many.
      integer(I8P), intent(out) :: at       !< Where they are copied.
      integer(I1P), allocatable :: piece(:) !< A piece.
      integer(I8P)              :: done, k  !< Bytes copied, of a piece.

      at = (self%writer%n + 7_I8P) / 8_I8P * 8_I8P
      allocate(piece(min(max(n, 1_I8P), 67108864_I8P)))
      done = 0_I8P
      do while (done < n .and. .not.error%failed())
         k = min(n - done, size(piece, kind=I8P))
         call source%context%store%read_I1P(from + done, piece, k, error)
         if (.not.error%failed()) call self%writer%store%write_I1P(at + done, piece, k, error)
         done = done + k
      enddo
      self%writer%n = at + n
      endsubroutine copy_bytes
   endsubroutine copy_dataset_across

   subroutine keep_messages(header, path, messages, error)
   !< Keep the messages of a dataset as they are, but its layout, its attributes and what is of its header alone.
   type(object_header), intent(in)    :: header   !< Its header.
   character(*),        intent(in)    :: path     !< Its path.
   type(byte_writer),   intent(inout) :: messages !< The messages kept.
   type(hdf5_error),    intent(inout) :: error    !< The error.
   integer(I4P)                       :: m        !< Counter.

   do m = 1_I4P, header%messages_number
      associate(message => header%messages(m))
         select case(message%kind)
         case(0_I4P, MESSAGE_CONTINUATION, MESSAGE_LAYOUT, MESSAGE_ATTRIBUTE, MESSAGE_ATTRIBUTE_INFO, 22_I4P)
            cycle ! nothing, the header's own blocks, written again, the attributes apart, the count of links to it
         endselect
         if (message%is_shared) then
            call error%set(HDF5_ERROR_UNSUPPORTED, trim(path)//' has a message shared with other objects: it is not '// &
                           'copied yet')
            return
         endif
         if (message%kind == MESSAGE_DATATYPE .and. message%n > 0_I8P) then
            if (is_linked_type(header%bytes%b(message%at+1), path, error)) return
         endif
         if (message%n > 65535_I8P) then
            call error%set(HDF5_ERROR_UNSUPPORTED, trim(path)//' has a message too large to copy')
            return
         endif
         call messages%put(int(message%kind, I8P), 1)
         call messages%put(message%n, 2)
         call messages%put(int(message%flags, I8P), 1)
         if (message%n > 0_I8P) call messages%put_bytes(header%bytes%b(message%at+1:message%at+message%n), message%n)
      endassociate
   enddo
   endsubroutine keep_messages

   function is_linked_type(head, path, error) result(is_linked)
   !< Return true, with the error, for elements that lead elsewhere (variable length, references) or may hold such (compound,
   !< array): copied as they are they would share what they lead to with the object copied.
   integer(I1P),     intent(in)    :: head      !< The first byte of a datatype: its class, and its version.
   character(*),     intent(in)    :: path      !< Path of the object.
   type(hdf5_error), intent(inout) :: error     !< The error.
   logical                         :: is_linked !< They are.

   select case(iand(int(head, I4P), 15_I4P))
   case(6_I4P, 7_I4P, 9_I4P, 10_I4P)
      is_linked = .true.
      call error%set(HDF5_ERROR_UNSUPPORTED, trim(path)//' has compound, array, variable-length or reference elements, '// &
                     'or an attribute of them: it is not copied yet')
   case default
      is_linked = .false.
   endselect
   endfunction is_linked_type

   subroutine check_linked_attributes(attributes, path, error)
   !< Refuse attributes whose elements lead elsewhere, or may.
   type(byte_writer), intent(in)    :: attributes !< The attribute messages, with their heads.
   character(*),      intent(in)    :: path       !< Path of the object.
   type(hdf5_error),  intent(inout) :: error      !< The error.
   integer(I8P)                     :: at, n, name_size, first !< A message: bytes before it, its bytes; its name; before its datatype.

   at = 0_I8P
   do while (at + 4_I8P <= attributes%n)
      n = iand(int(attributes%b(at+2), I8P), 255_I8P) + 256_I8P * iand(int(attributes%b(at+3), I8P), 255_I8P)
      name_size = iand(int(attributes%b(at+7), I8P), 255_I8P) + 256_I8P * iand(int(attributes%b(at+8), I8P), 255_I8P)
      select case(iand(int(attributes%b(at+5), I4P), 255_I4P)) ! the version of the attribute message
      case(1_I4P)
         first = 8_I8P + (name_size + 7_I8P) / 8_I8P * 8_I8P
      case(2_I4P)
         first = 8_I8P + name_size
      case default
         first = 9_I8P + name_size
      endselect
      if (first < n) then
         if (is_linked_type(attributes%b(at+5+first), path, error)) return
      endif
      at = at + 4_I8P + n
   enddo
   endsubroutine check_linked_attributes

   subroutine link(self, path, target, error, file)
   !< Add a soft link: `path` stands for `target`, which need not lead anywhere yet; the groups above `path` are made. A relative
   !< target is taken from the group of the link. With `file`, an external link: `target` is a path of that file (found as the
   !< library finds it: from the current directory, else from the directory of this file).
   class(hdf5_file), intent(inout)         :: self    !< The file.
   character(*),     intent(in)            :: path    !< Path of the link.
   character(*),     intent(in)            :: target  !< The path it stands for.
   type(hdf5_error), intent(out), optional :: error   !< The error.
   character(*),     intent(in),  optional :: file    !< The file of an external link.
   type(hdf5_error)                        :: failure !< The error, local var.

   call check_writing(self, failure, path)
   if (.not.failure%failed()) call self%writer%add_link(path, target, failure, file)
   call conclude(failure, error)
   endsubroutine link

   subroutine link_target(self, path, target, error, file)
   !< Return the path a soft link stands for, as it is written: the link itself, not what it leads to; of an external link, the
   !< path in its file, and the file (`file`; blank for a soft link).
   class(hdf5_file),          intent(inout)         :: self     !< The file.
   character(*),              intent(in)            :: path     !< Path of the link.
   character(:), allocatable, intent(out)           :: target   !< The path it stands for; blank if there is none.
   type(hdf5_error),          intent(out), optional :: error    !< The error.
   character(:), allocatable, intent(out), optional :: file     !< The file of an external link, blank for a soft link.
   type(object_header), target                      :: header   !< Header of its group.
   type(group_link), allocatable                    :: links(:) !< The links of the group.
   type(hdf5_error)                                 :: failure  !< The error, local var.
   integer(I4P)                                     :: last     !< Last slash of the path.
   integer(I4P)                                     :: j        !< Counter.

   target = ''
   if (present(file)) file = ''
   last = index(trim(path), '/', back=.true.)
   if (last == 0) then
      call self%locate('/', header, failure)
   else
      call self%locate(path(1:max(1, last-1)), header, failure)
   endif
   if (.not.failure%failed()) then
      if (.not.is_group(header)) call failure%set(HDF5_ERROR_NOT_FOUND, 'not a group: '//path(1:max(1, last-1)))
   endif
   if (.not.failure%failed()) call group_links(self%context, header, links, failure)
   if (.not.failure%failed()) then
      do j = 1_I4P, size(links, kind=I4P)
         if (links(j)%name == path(last+1:len_trim(path))) exit
      enddo
      if (j > size(links, kind=I4P)) then
         call failure%set(HDF5_ERROR_NOT_FOUND, 'no link '//trim(path))
      elseif (links(j)%kind == LINK_SOFT) then
         target = links(j)%path
      elseif (links(j)%kind == LINK_EXTERNAL) then
         target = links(j)%path
         if (present(file)) file = links(j)%file
      else
         call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//' is not a soft link, nor an external one')
      endif
   endif
   call conclude(failure, error)
   endsubroutine link_target


   subroutine adopt_path(self, path, is_whole, error)
   !< Read the groups there before along a path, and the object at its end if `is_whole`.
   class(hdf5_file), intent(inout) :: self     !< The file.
   character(*),     intent(in)    :: path     !< The path.
   logical,          intent(in)    :: is_whole !< The object at the end is read too.
   type(hdf5_error), intent(inout) :: error    !< The error.
   integer(I4P)                    :: i, j     !< Objects along the path.
   integer(I4P)                    :: first    !< First character of a name.
   integer(I4P)                    :: last     !< Its last one.

   i = 1_I4P
   call load(self, i, error)
   first = 1_I4P
   do while (.not.error%failed())
      do while (first <= len(path))
         if (path(first:first) /= '/') exit
         first = first + 1_I4P
      enddo
      if (first > len_trim(path)) return
      last = index(path(first:), '/') - 1_I4P
      if (last < 0_I4P) then
         last = len_trim(path)
      else
         last = first + last - 1_I4P
      endif
      j = self%writer%child(i, path(first:last))
      if (j == 0_I4P) return ! new from here on
      if (last >= len_trim(path) .and. .not.is_whole) return
      call load(self, j, error)
      if (.not.self%writer%nodes(j)%is_group) return ! the writer says what is wrong
      i = j
      first = last + 2_I4P
   enddo
   endsubroutine adopt_path

   subroutine load(self, i, error)
   !< Read the header of an object there before: its messages kept for its new header, and the links of a group as its objects.
   class(hdf5_file), intent(inout)  :: self     !< The file.
   integer(I4P),     intent(in)     :: i        !< The object.
   type(hdf5_error), intent(inout)  :: error    !< The error.
   type(object_header), target      :: header   !< Its header.
   type(group_link), allocatable    :: links(:) !< Its links, if it is a group.
   type(byte_writer)                :: kept     !< The messages kept.
   integer(I8P)                     :: heap, tree !< Where its links are, not used.
   integer(I8P)                     :: largest  !< The largest order of creation of its links.
   logical                          :: is_ordered !< It keeps the order of creation of its links.
   integer(I4P)                     :: j, k     !< Counters.
   logical                          :: is_group_ !< It is a group.

   if (error%failed()) return
   if (.not.self%writer%nodes(i)%is_kept .or. self%writer%nodes(i)%is_loaded) return
   if (self%writer%nodes(i)%link_kind /= 0_I4P) return ! a soft link: nothing to read
   call drop_image(self)
   call move_alloc(from=self%writer%store, to=self%context%store)
   call self%context%forget                             ! the pages read before may end where the file grew since
   self%context%n = max(self%context%n, self%writer%n) ! what was written since, new headers too, is read
   call read_header(self%context, self%writer%nodes(i)%address, header, error)
   is_group_ = .false.
   if (.not.error%failed()) then
      is_group_ = is_group(header)
      is_ordered = .false.
      largest = -1_I8P
      if (is_group_) call link_info(self%context, header, heap, tree, error, is_ordered, largest)
      if (is_group_ .and. .not.error%failed()) call group_links(self%context, header, links, error)
   endif
   call move_alloc(from=self%context%store, to=self%writer%store)
   if (error%failed()) return
   if (is_group_) then
      do j = 1_I4P, size(links, kind=I4P)
         select case(links(j)%kind)
         case(LINK_HARD)
            call self%writer%adopt(i, links(j)%name, 0_I4P, links(j)%address, '', k, error, links(j)%order)
         case(LINK_SOFT)
            call self%writer%adopt(i, links(j)%name, 1_I4P, UNDEFINED_ADDRESS, links(j)%path, k, error, &
                                   links(j)%order)
         case default
            call error%set(HDF5_ERROR_UNSUPPORTED, 'a group with an external link: it is not changed ('// &
                           links(j)%name//')')
         endselect
         if (error%failed()) return
      enddo
   endif
   do j = 1_I4P, header%messages_number
      associate(m => header%messages(j))
         if (m%kind == 0_I4P .or. m%kind == MESSAGE_CONTINUATION) cycle ! the new header has its own blocks
         if (is_group_ .and. (m%kind == MESSAGE_LINK .or. m%kind == MESSAGE_LINK_INFO .or. &
             m%kind == MESSAGE_GROUP_INFO .or. m%kind == MESSAGE_SYMBOL_TABLE)) cycle ! the links are written again
         call kept%put(int(m%kind, I8P), 1)
         call kept%put(m%n, 2)
         call kept%put(int(m%flags, I8P), 1)
         if (m%n > 0_I8P) call kept%put_bytes(header%bytes%b(m%at+1:m%at+m%n), m%n)
      endassociate
   enddo
   if (is_pointed_to()) then ! it keeps its address when it changes: the references to it stay right
      call self%writer%keep(i, kept, is_group_, is_ordered, largest + 1_I8P, header%version, header%first, header%links)
   else
      call self%writer%keep(i, kept, is_group_, is_ordered, largest + 1_I8P)
   endif
   contains
      logical function is_pointed_to()
      !< Return true if other objects point to the object, as far as its attributes tell: a dimension scale (CLASS of value
      !< DIMENSION_SCALE: DIMENSION_LIST of datasets), a dataset with scales (DIMENSION_LIST: the REFERENCE_LIST of its scales),
      !< a scale with datasets (REFERENCE_LIST). Such an object keeps its address when it changes (its first block, rewritten
      !< in place, leads to its new messages); the others get a new header elsewhere, nothing there before written over
      !< (szaghi/HDFor#4: the references of other datasets to an object are not known without reading every dataset).
      integer(I4P)              :: m     !< A message.
      integer(I8P)              :: first, length !< Where the name of an attribute is in its message, its length.
      character(:), allocatable :: name  !< Its name.

      is_pointed_to = .false.
      do m = 1_I4P, header%messages_number
         associate(msg => header%messages(m))
            if (msg%kind /= MESSAGE_ATTRIBUTE .or. msg%n < 9_I8P) cycle
            first = merge(9_I8P, 8_I8P, header%bytes%b(msg%at+1) == 3_I1P) ! version 3 has the encoding before the name
            length = iand(int(header%bytes%b(msg%at+3), I8P), 255_I8P) + 256_I8P * iand(int(header%bytes%b(msg%at+4), I8P), 255_I8P)
            if (length < 2_I8P .or. first + length > msg%n) cycle
            name = text_at(msg%at + first, length - 1_I8P)
            if (name == 'DIMENSION_LIST' .or. name == 'REFERENCE_LIST') is_pointed_to = .true.
            if (name == 'CLASS') is_pointed_to = is_pointed_to .or. index(text_at(msg%at, msg%n), 'DIMENSION_SCALE') > 0
         endassociate
         if (is_pointed_to) return
      enddo
      endfunction is_pointed_to

      function text_at(at, n) result(t)
      !< Return bytes of the header as text.
      integer(I8P), intent(in)  :: at, n !< Bytes before them, their number.
      character(:), allocatable :: t     !< The text.
      integer(I8P)              :: q     !< Counter.

      allocate(character(n) :: t)
      do q = 1_I8P, n
         t(q:q) = achar(iand(int(header%bytes%b(at+q), I4P), 255_I4P))
      enddo
      endfunction text_at
   endsubroutine load

   subroutine create_group(self, path, error, track_order)
   !< Create a group, and those above it. It is not an error if it exists. With `track_order=.true.` the group keeps the order
   !< its links are made in (`names(..., order='creation')` lists them in it), as do the groups made in it later; `.false.`, it
   !< does not; by default, as the group above it. A group that exists must already be as `track_order` says.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the group.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   logical,          intent(in),  optional :: track_order !< The group keeps the order its links are made in.
   type(hdf5_error)                        :: failure     !< The error, local var.

   call check_writing(self, failure, path)
   if (.not.failure%failed()) call self%writer%add_group(path, failure, track_order)
   call conclude(failure, error)
   endsubroutine create_group

   subroutine close(self, error, image)
   !< Close the file. It is not an error if it is closed. The metadata of a file being written are written here. With `image`,
   !< the bytes of the file, as it is closed: of a file built in memory (`memory_store()`) or of any other, one rank's.
   class(hdf5_file),          intent(inout)         :: self     !< The file.
   type(hdf5_error),          intent(out), optional :: error    !< The error.
   integer(I1P), allocatable, intent(out), optional :: image(:) !< The bytes of the file.
   type(hdf5_error)                                 :: failure  !< The error, local var.

   if (self%state == READING) then
      if (present(image)) call take_image(self%context%store)
      call self%context%store%close(failure)
   endif
   if (self%state == WRITING) then
      call self%writer%commit(failure, closing=.true.)
      if (present(image)) call take_image(self%writer%store)
      call self%writer%store%close(failure)
   endif
   if (present(image)) then
      if (.not.allocated(image)) allocate(image(0))
   endif
   call discard(self)
   call conclude(failure, error)
   contains
      subroutine take_image(store)
      !< Read the bytes of the store into the image.
      class(byte_store), intent(inout) :: store !< The store.

      if (failure%failed()) return
      allocate(image(store%bytes()))
      call store%read_I1P(0_I8P, image, size(image, kind=I8P), failure)
      endsubroutine take_image
   endsubroutine close

   subroutine discard(self)
   !< Free what the file holds in memory.
   class(hdf5_file), intent(inout) :: self    !< The file.
   type(hdf5_error)                :: ignored !< An error that nobody needs: the file is given up.

   call self%context%forget
   self%serial = 0_I8P
   self%is_changing = .false.
   self%context%is_for_change = .false.
   self%is_imaged = .false.
   if (allocated(self%context%store)) then
      call self%context%store%close(ignored)
      deallocate(self%context%store)
   endif
   if (allocated(self%writer%store)) then
      call self%writer%store%close(ignored)
      deallocate(self%writer%store)
   endif
   if (allocated(self%writer%nodes)) deallocate(self%writer%nodes)
   self%state = CLOSED
   endsubroutine discard

   function known(self, path) result(i)
   !< Return the object at a path that the writer of a file being written knows itself (not a soft link), 0 if none.
   class(hdf5_file), intent(in) :: self !< The file.
   character(*),     intent(in) :: path !< The path.
   integer(I4P)                 :: i    !< The object.

   i = self%writer%find(path)
   if (i > 0_I4P) then
      if (self%writer%nodes(i)%link_kind /= 0_I4P) i = 0_I4P
   endif
   endfunction known

   subroutine make_image(self, error)
   !< Make the image of a file being written, and read it in place of the file: what a flush would write, written in memory over
   !< the file, from a copy of the writer. Nothing reaches the file, and the writer does not change, but for the writes this rank
   !< started (`nonblocking`): they complete first, as before any read, so that the copy does not take their requests (a request
   !< completed through the copy would be waited for again by the writer). The image is dropped by the next call that writes.
   class(hdf5_file), intent(inout) :: self  !< The file.
   type(hdf5_error), intent(inout) :: error !< The error.
   type(hdf5_writer)               :: copy  !< A copy of the writer, which writes the image.
   type(image_store), allocatable  :: image !< The image.

   call drop_image(self)
   call self%writer%store%wait(error) ! the writes started complete first, as before any read: the copy must not take them
   if (error%failed()) return
   call self%context%forget  ! its blocks in memory are pointers: the context is kept without them
   self%saved = self%context ! a file changed: where its root is; it comes back when the image is dropped
   copy = self%writer
   allocate(image)
   call image%start(copy%store)
   call move_alloc(from=image, to=copy%store)
   call copy%commit(error, image=.true.)
   call move_alloc(from=copy%store, to=self%context%store)
   self%is_imaged = .true.
   if (.not.error%failed()) call read_superblock(self%context, error)
   if (error%failed()) then
      if (index(error%message, 'image') == 0) error%message = trim(error%message)//' (the image of a file being written)'
   endif
   endsubroutine make_image

   subroutine drop_image(self)
   !< Drop the image of a file being written: the context of the file comes back.
   class(hdf5_file), intent(inout) :: self    !< The file.
   type(hdf5_error)                :: ignored !< Nothing can fail: the image is in memory.

   if (.not.self%is_imaged) return
   call self%context%forget
   if (allocated(self%context%store)) then
      call self%context%store%close(ignored)
      deallocate(self%context%store)
   endif
   self%context = self%saved
   self%is_imaged = .false.
   endsubroutine drop_image

   subroutine locate(self, path, header, error, outside_file, outside_path)
   !< Find an object and read its header. Through an external link: if `outside_file` is asked, where the object is (and no
   !< header), else an error.
   class(hdf5_file),    intent(inout) :: self    !< The file.
   character(*),        intent(in)    :: path    !< Path of the object.
   type(object_header), intent(out)   :: header  !< Its header.
   type(hdf5_error),    intent(inout) :: error   !< The error.
   character(:), allocatable, intent(out), optional :: outside_file !< The file an external link leads to.
   character(:), allocatable, intent(out), optional :: outside_path !< The path there.
   integer(I8P)                       :: address !< Address of the header.

   if (self%state == WRITING) then ! what was written so far is read in the image of the file
      call make_image(self, error)
   elseif (self%state /= READING) then
      call error%set(HDF5_ERROR_STATE, 'the file is not open to be read')
   endif
   if (error%failed()) return
   if (present(outside_file) .and. present(outside_path)) then
      call resolve(self%context, path, address, error, outside_file, outside_path)
      if (allocated(outside_file)) return
   else
      call resolve(self%context, path, address, error)
   endif
   if (error%failed()) return
   call read_header(self%context, address, header, error)
   endsubroutine locate

   subroutine prepare(self, path, kind_, rank, source, error, attribute, dims, convert, member, parts)
   !< Find the data of a dataset or of an attribute, and check that they have the kind, the rank and the shape asked. Data of
   !< an array type, opaque data, a member of a compound, complex numbers as two reals (`parts`) are made numbers of one kind
   !< first, with more dimensions (hdfor_types).
   class(hdf5_file),  intent(inout)        :: self      !< The file.
   character(*),      intent(in)           :: path      !< Path of the object.
   character(*),      intent(in)           :: kind_     !< Kind asked, blank for any.
   integer(I4P),      intent(in)           :: rank      !< Rank asked, -1 for any.
   type(data_source), intent(out)          :: source    !< The data.
   type(hdf5_error),  intent(inout)        :: error     !< The error.
   character(*),      intent(in), optional :: attribute !< Name of the attribute.
   integer(I8P),      intent(in), optional :: dims(:)   !< Dimensions asked.
   logical,           intent(in), optional :: convert   !< Another kind of number is read also if it is narrower (D5).
   character(*),      intent(in), optional :: member    !< Path of a member, in compounds.
   logical,           intent(in), optional :: parts     !< A complex number is read as two reals.
   type(object_header), target             :: header    !< Header of the object.
   character(:), allocatable               :: what      !< Name of the data in a message.
   character(:), allocatable               :: outside_file, outside_path !< Where an external link leads.
   integer(I4P)                            :: i         !< Counter.

   what = trim(path)
   if (present(attribute)) what = 'the attribute '//trim(attribute)//' of '//what
   call self%locate(path, header, error, outside_file, outside_path)
   if (allocated(outside_file) .and. .not.error%failed()) then ! through an external link: read there, whole
      call outside_source(self, outside_file, outside_path, source, error, attribute)
   elseif (present(attribute)) then
      call attribute_source(self%context, header, attribute, source, error)
   elseif (.not.error%failed()) then
      call dataset_source(self%context, header, source, error)
      if (.not.error%failed() .and. (allocated(source%virtual) .or. allocated(source%external_names))) &
         call assemble(self, source, error) ! the data of other files, or of other datasets, made in memory
   endif
   if (error%failed()) then
      if (index(error%message, trim(path)) == 0) error%message = trim(error%message)//' ('//what//')'
      return
   endif
   if (kind_ == '') return
   call flatten_source(self%context, source, error, member, parts)
   if (error%failed()) then
      if (index(error%message, trim(path)) == 0) error%message = trim(error%message)//' ('//what//')'
      return
   endif
   if (.not.source%element%is_known) then
      call error%set(HDF5_ERROR_UNSUPPORTED, what//' is of a kind that HDFor does not read: '//trim(source%element%name)// &
                     ' of '//text_of(source%element%n)//' bytes')
   elseif (.not.is_readable_as(source%element%name, kind_, convert)) then
      call error%set(HDF5_ERROR_KIND, what//' is '//trim(source%element%name)//', not '//kind_//kind_hint(source%element%name, &
                     kind_))
   elseif (source%shape%is_null) then
      call error%set(HDF5_ERROR_SHAPE, what//' has no data')
   elseif (rank >= 0_I4P .and. source%shape%rank /= rank) then
      call error%set(HDF5_ERROR_RANK, what//' has rank '//text_of(int(source%shape%rank, I8P))//', not '// &
                     text_of(int(rank, I8P)))
   elseif (present(dims)) then
      do i = 1_I4P, rank
         if (source%shape%dims(i) /= dims(i)) call error%set(HDF5_ERROR_SHAPE, what//' has dimension '// &
            text_of(int(i, I8P))//' of '//text_of(source%shape%dims(i))//', not '//text_of(dims(i)))
      enddo
   endif
   endsubroutine prepare

   pure function is_readable_as(from, to, convert) result(is_)
   !< Return true if data of a kind are read into a variable of another (szaghi/HDFor#4, D5): the same kind; a number into a
   !< number that holds it unchanged; any number into any number with `convert`.
   character(*), intent(in)           :: from    !< The kind of the file.
   character(*), intent(in)           :: to      !< The kind of the variable.
   logical,      intent(in), optional :: convert !< Any number into any number.
   logical                            :: is_     !< It is read.

   is_ = trim(from) == trim(to)
   if (is_ .or. .not.(is_number(from) .and. is_number(to))) return
   is_ = is_widening(from, to)
   if (present(convert)) is_ = is_ .or. convert
   endfunction is_readable_as

   function kind_hint(from, to) result(hint)
   !< Return how numbers of a kind are read into another, if they can be.
   character(*), intent(in)  :: from !< The kind of the file.
   character(*), intent(in)  :: to   !< The kind of the variable.
   character(:), allocatable :: hint !< The hint.

   hint = ''
   if (is_number(from) .and. is_number(to)) hint = ': convert=.true. reads it, a value that does not fit an error'
   endfunction kind_hint

   recursive function has(self, path, error, attribute)
   !< Return true if there is an object at a path, or an attribute of it. A path that leads nowhere is not an error; through an
   !< external link, the object of the other file.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< The path.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute.
   logical                                 :: has       !< It is there.
   type(object_header), target             :: header    !< Header of the object.
   type(data_source)                       :: source    !< Data of the attribute.
   type(hdf5_error)                        :: failure   !< The error, local var.
   integer(I4P)                            :: i         !< The object, if the writer knows it.
   type(hdf5_file)                         :: other     !< The file an external link leads to.
   character(:), allocatable               :: outside_file, outside_path !< Where an external link leads.

   if (self%state == WRITING .and. present(attribute)) then ! the attributes the writer knows, without the image of the file
      i = known(self, path)
      if (i > 0_I4P) then
         if (.not.self%writer%nodes(i)%is_kept .or. self%writer%nodes(i)%is_taken) then
            has = index(self%writer%nodes(i)%attribute_names, achar(0)//trim(attribute)//achar(0)) > 0
            call conclude(failure, error)
            return
         endif
      endif
   endif
   if (self%state == WRITING .and. .not.present(attribute)) then ! what was written, or, in a file changed, what was there
      has = self%writer%find(path) > 0_I4P
      if (has .or. .not.self%is_changing) then
         call conclude(failure, error)
         return
      endif
   endif
   call self%locate(path, header, failure, outside_file, outside_path)
   if (allocated(outside_file) .and. .not.failure%failed()) then ! through an external link: is it there, in the other file
      call open_outside(self, outside_file, other, failure)
      has = .false.
      if (.not.failure%failed()) has = other%has(outside_path, failure, attribute)
      call other%close
      if (failure%code == HDF5_ERROR_NOT_FOUND .or. failure%code == HDF5_ERROR_OPEN) failure = hdf5_error() ! leads nowhere
      call conclude(failure, error)
      return
   endif
   if (present(attribute)) call attribute_source(self%context, header, attribute, source, failure)
   has = .not.failure%failed()
   if (failure%code == HDF5_ERROR_NOT_FOUND) failure = hdf5_error()
   call conclude(failure, error)
   endfunction has

   recursive function kind_of(self, path, error, attribute, member) result(kind_)
   !< Return what an object or an attribute is.
   !<
   !< `group`; for data the kind, `R8P`, `R4P`, `I8P`, `I4P`, `I2P`, `I1P` or `text`, unsigned integers `U1P` to `U8P` (read
   !< into a wider kind), or the name of what HDFor does not read, such as `compound`; blank if there is nothing.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute.
   character(*),     intent(in),  optional :: member    !< Path of a member, in a compound: its kind.
   character(16)                           :: kind_     !< What it is.
   type(object_header), target             :: header    !< Header of the object.
   type(data_source)                       :: source    !< The data.
   type(hdf5_error)                        :: failure   !< The error, local var.
   integer(I4P)                            :: i         !< The object, if the writer knows it.
   type(hdf5_file)                         :: other     !< The file an external link leads to.
   character(:), allocatable               :: outside_file, outside_path !< Where an external link leads.

   kind_ = ''
   if (self%state == WRITING .and. .not.present(attribute) .and. .not.present(member)) then ! what the writer knows
      i = known(self, path)
      if (i > 0_I4P) then
         associate(node => self%writer%nodes(i))
            if (node%is_group) then
               kind_ = 'group'
            elseif (.not.node%is_kept .or. node%is_declared) then
               kind_ = node%element%name
               if (node%element%is_unsigned) kind_(1:1) = 'U' ! as it is read: U1P to U8P
            endif
         endassociate
         if (kind_ /= '') then
            call conclude(failure, error)
            return
         endif
      endif
   endif
   if (.not.present(attribute)) then
      call self%locate(path, header, failure, outside_file, outside_path)
      if (allocated(outside_file) .and. .not.failure%failed()) then ! through an external link: what it is in the other file
         call open_outside(self, outside_file, other, failure)
         if (.not.failure%failed()) kind_ = other%kind_of(outside_path, failure, member=member)
         call other%close
         if (failure%code == HDF5_ERROR_NOT_FOUND .or. failure%code == HDF5_ERROR_OPEN) failure = hdf5_error() ! nothing there
         call conclude(failure, error)
         return
      endif
      if (failure%code == HDF5_OK) then
         if (is_group(header)) kind_ = 'group'
         if (kind_ == '' .and. header%find(MESSAGE_LAYOUT) == 0_I4P) kind_ = 'other'
      endif
   endif
   if (kind_ == '' .and. .not.failure%failed()) then
      call self%prepare(path, '', -1_I4P, source, failure, attribute)
      if (present(member)) call flatten_source(self%context, source, failure, member=member, shape_only=.true.)
      kind_ = source%element%name
      if (failure%code == HDF5_ERROR_UNSUPPORTED) failure = hdf5_error() ! what it is, is known
   endif
   if (failure%code == HDF5_ERROR_NOT_FOUND) failure = hdf5_error()
   if (failure%failed()) kind_ = ''
   call conclude(failure, error)
   endfunction kind_of

   elemental function as_bits(x, unsigned) result(v)
   !< Return a number as n-bit sees it: an integer, of its bits if it is written unsigned (a real is never given n-bit).
   class(*),          intent(in) :: x        !< The number.
   logical, optional, intent(in) :: unsigned !< Written unsigned.
   integer(I8P)                  :: v        !< Its value.
   logical                       :: u        !< Unsigned, local var.

   u = .false.
   if (present(unsigned)) u = unsigned
   v = 0_I8P
   select type(x)
   type is(integer(I1P))
      v = merge(iand(int(x, I8P), 255_I8P), int(x, I8P), u)
   type is(integer(I2P))
      v = merge(iand(int(x, I8P), 65535_I8P), int(x, I8P), u)
   type is(integer(I4P))
      v = merge(iand(int(x, I8P), 4294967295_I8P), int(x, I8P), u)
   type is(integer(I8P))
      v = x
   endselect
   endfunction as_bits

   pure function lowest(bits, unsigned) result(v)
   !< Return the least integer of `bits` bits, signed or not.
   integer(I4P),      intent(in) :: bits     !< The bits.
   logical, optional, intent(in) :: unsigned !< Unsigned.
   integer(I8P)                  :: v        !< The least.

   v = -ishft(1_I8P, bits - 1_I4P)
   if (present(unsigned)) then
      if (unsigned) v = 0_I8P
   endif
   endfunction lowest

   pure function highest(bits, unsigned) result(v)
   !< Return the greatest integer of `bits` bits, signed or not.
   integer(I4P),      intent(in) :: bits     !< The bits.
   logical, optional, intent(in) :: unsigned !< Unsigned.
   integer(I8P)                  :: v        !< The greatest.

   v = ishft(1_I8P, bits - 1_I4P) - 1_I8P
   if (present(unsigned)) then
      if (unsigned) v = ishft(1_I8P, min(bits, 62_I4P)) - 1_I8P
   endif
   endfunction highest

   subroutine refresh(self, error)
   !< Of a file being read: read its superblock again, and forget what was read of it, so that what another program wrote and
   !< flushed since is read (a file written with `swmr=.true.` keeps its objects where they are: the paths and the handles read
   !< again lead to their new state). Not an error in a file being written.
   class(hdf5_file), intent(inout)         :: self    !< The file.
   type(hdf5_error), intent(out), optional :: error   !< The error.
   type(hdf5_error)                        :: failure !< The error, local var.

   if (self%state == READING) then
      call self%context%forget
      select type(store => self%context%store)
      type is(stream_store) ! the file has grown: opened again, its size known again
         call store%close(failure)
         if (.not.failure%failed() .and. allocated(self%filename)) call store%open(self%filename, failure)
      endselect
      if (.not.failure%failed()) call read_superblock(self%context, failure)
      self%context%is_live = .true.
   endif
   call conclude(failure, error)
   endsubroutine refresh

   subroutine bits_filter(path, element, rank, nbit, scale_offset, bits, bits_value, error)
   !< Check the n-bit or scale-offset asked of a dataset (`nbit`, `scale_offset`), and return the filter and its parameter.
   character(*),       intent(in)           :: path         !< Path of the dataset.
   type(element_type), intent(in)           :: element      !< What an element is.
   integer,            intent(in)           :: rank         !< Its rank.
   integer(I4P),       intent(in), optional :: nbit         !< Bits of n-bit.
   integer(I4P),       intent(in), optional :: scale_offset !< Digits, or bits, of scale-offset.
   integer(I4P),       intent(out)          :: bits         !< The filter: 5, n-bit; 6, scale-offset; 0, none.
   integer(I4P),       intent(out)          :: bits_value   !< Its parameter.
   type(hdf5_error),   intent(inout)        :: error        !< The error.

   bits = 0_I4P
   bits_value = 0_I4P
   if (present(nbit) .and. present(scale_offset)) then
      call error%set(HDF5_ERROR_ARGUMENT, trim(path)//': n-bit or scale-offset, not both')
   elseif (present(nbit)) then
      if (element%name(1:1) /= 'I') then
         call error%set(HDF5_ERROR_ARGUMENT, trim(path)//': n-bit keeps the bits of integers, not of '//trim(element%name)// &
                        ' (reals: scale_offset)')
      elseif (nbit < 1_I4P .or. nbit >= 8_I4P * int(element%n, I4P)) then
         call error%set(HDF5_ERROR_ARGUMENT, trim(path)//': n-bit of '//text_of(int(nbit, I8P))//' bits for integers of '// &
                        text_of(8_I8P * element%n)//' (1 to '//text_of(8_I8P * element%n - 1_I8P)//')')
      else
         bits = 5_I4P
         bits_value = nbit
      endif
   elseif (present(scale_offset)) then
      if (element%name(1:1) /= 'I' .and. element%name(1:1) /= 'R') then
         call error%set(HDF5_ERROR_ARGUMENT, trim(path)//': scale-offset is of numbers, not of '//trim(element%name))
      elseif (scale_offset < 0_I4P .or. (element%name(1:1) == 'I' .and. scale_offset >= 8_I4P * int(element%n, I4P)) .or. &
              (element%name(1:1) == 'R' .and. scale_offset > merge(7_I4P, 15_I4P, element%n == 4_I8P))) then
         call error%set(HDF5_ERROR_ARGUMENT, trim(path)//': scale-offset of '//text_of(int(scale_offset, I8P))// &
                        merge(' digits', ' bits  ', element%name(1:1) == 'R')//' for '//trim(element%name))
      else
         bits = 6_I4P
         bits_value = scale_offset
      endif
   endif
   if (bits > 0_I4P .and. rank < 1) call error%set(HDF5_ERROR_ARGUMENT, trim(path)//': n-bit and scale-offset are of '// &
                                                    'arrays, in chunks: not of a single number')
   endsubroutine bits_filter

   subroutine write_table(self, path, t, error, attribute, compression)
   !< Write a table as a compound dataset, or attribute, of one dimension, a row an element: its members packed in the order
   !< they were added (hdfor_compound). In a file of one rank.
   class(hdf5_file), intent(inout)         :: self        !< The file.
   character(*),     intent(in)            :: path        !< Path of the object.
   type(hdf5_table), intent(in)            :: t           !< The table.
   type(hdf5_error), intent(out), optional :: error       !< The error.
   character(*),     intent(in),  optional :: attribute   !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   type(hdf5_error)                        :: failure     !< The error, local var.
   type(element_type)                      :: element     !< What a row is.
   integer(I8P)                            :: rows        !< The rows.
   integer(I1P), allocatable               :: bytes(:)    !< Their bytes.

   call check_writing(self, failure, path, attribute)
   if (.not.failure%failed()) call encode_table(t, element, rows, bytes, failure)
   if (.not.failure%failed()) call self%writer%write_elements(path, element, shape_of([rows]), bytes, failure, attribute, &
                                                              compression)
   call conclude(failure, error)
   endsubroutine write_table

   subroutine members(self, path, list, error, attribute)
   !< Return the paths of the members of a compound, in the order of the file: those of a compound in it as `a/b`; a
   !< complex number is one member. Each is read with `member=`.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   character(:), allocatable, intent(out)           :: list(:)   !< Paths of the members.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute.
   type(data_source)                                :: source    !< The data.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   character(:), allocatable                        :: local(:)  !< The paths, a local first (nvfortran 26.9).

   call self%prepare(path, '', -1_I4P, source, failure, attribute)
   if (.not.failure%failed()) then
      call element_members(source%element, local, failure)
      if (failure%failed()) failure%message = trim(path)//' is '//trim(failure%message)
      call move_alloc(from=local, to=list)
   else
      allocate(character(0) :: list(0))
   endif
   call conclude(failure, error)
   endsubroutine members

   subroutine enumeration(self, path, names, values, error, attribute)
   !< Return the names and the values of the members of an enumeration, in the order of the file; its data are read as the
   !< integers of its base (h5py's booleans are one, FALSE 0 and TRUE 1).
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   character(:), allocatable, intent(out)           :: names(:)  !< Names of the members.
   integer(I8P), allocatable, intent(out)           :: values(:) !< Their values.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute.
   type(data_source)                                :: source    !< The data.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   character(:), allocatable                        :: local(:)  !< The names, a local first (nvfortran 26.9).

   call self%prepare(path, '', -1_I4P, source, failure, attribute)
   if (.not.failure%failed()) then
      call enumeration_of(source%element, local, values, failure)
      if (failure%failed()) failure%message = trim(path)//' is '//trim(failure%message)
      call move_alloc(from=local, to=names)
   else
      allocate(character(0) :: names(0))
      allocate(values(0))
   endif
   call conclude(failure, error)
   endsubroutine enumeration

   pure function boolean_element() result(element)
   !< Return what an element of h5py's booleans is: an enumeration of 1-byte integers, FALSE 0 and TRUE 1 (version 1).
   type(element_type) :: element !< What an element is.

   element%name = 'I1P'
   element%n = 1_I8P
   element%is_known = .true.
   element%is_enum = .true.
   allocate(element%message(38)) ! allocated first: nvfortran 26.9 does not allocate a component of a result on assignment
   element%message = int([24, 2, 0, 0, 1, 0, 0, 0, &                ! version 1, enumeration, 2 members, 1 byte
                          16, 8, 0, 0, 1, 0, 0, 0, 0, 0, 8, 0, &    ! its base: signed integer of 1 byte
                          70, 65, 76, 83, 69, 0, 0, 0, &            ! FALSE, padded to 8 bytes
                          84, 82, 85, 69, 0, 0, 0, 0, &             ! TRUE
                          0, 1], I1P)                              ! their values
   endfunction boolean_element

   subroutine dims(self, path, list, error, attribute, member)
   !< Return the dimensions of a dataset or of an attribute, the fastest first; none for a single value.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   integer(I8P), allocatable, intent(out)           :: list(:)   !< The dimensions.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute.
   character(*),              intent(in),  optional :: member    !< Path of a member, in a compound: its dimensions.
   type(data_source)                                :: source    !< The data.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   integer(I4P)                                     :: i         !< The dataset, if the writer knows it.

   if (self%state == WRITING .and. .not.present(attribute) .and. .not.present(member)) then ! what the writer knows
      i = known(self, path)
      if (i > 0_I4P) then
         associate(node => self%writer%nodes(i))
            if (.not.node%is_group .and. (.not.node%is_kept .or. node%is_declared)) then
               list = node%shape%dims(1:node%shape%rank)
               call conclude(failure, error)
               return
            endif
         endassociate
      endif
   endif
   call self%prepare(path, '', -1_I4P, source, failure, attribute)
   call flatten_source(self%context, source, failure, member=member, shape_only=.true.) ! an array type: its dimensions first
   if (failure%failed()) then
      allocate(list(0))
   else
      list = source%shape%dims(1:source%shape%rank)
   endif
   call conclude(failure, error)
   endsubroutine dims

   subroutine append_text_1D(self, d, x, error)
   !< Append texts to a declared dataset of text of variable length that grows (`declare` with `variable=.true.` and `max_dims`),
   !< each without its trailing blanks. In a file of one rank.
   class(hdf5_file),   intent(inout)         :: self    !< The file.
   type(hdf5_dataset), intent(in)            :: d       !< The dataset.
   character(*),       intent(in)            :: x(:)    !< The texts.
   type(hdf5_error),   intent(out), optional :: error   !< The error.
   type(hdf5_error)                          :: failure !< The error, local var.

   call check_handle(self, d, WRITING, 'text', failure)
   if (.not.failure%failed()) call self%writer%append_texts(d%node, x, failure)
   call conclude(failure, error)
   endsubroutine append_text_1D

   subroutine chunk_dims(self, path, list, error)
   !< Return the dimensions of a chunk of a dataset, the fastest first; none for a dataset that is not in chunks.
   class(hdf5_file),          intent(inout)         :: self    !< The file.
   character(*),              intent(in)            :: path    !< Path of the dataset.
   integer(I8P), allocatable, intent(out)           :: list(:) !< The dimensions of a chunk.
   type(hdf5_error),          intent(out), optional :: error   !< The error.
   type(data_source)                                :: source  !< The data.
   type(hdf5_error)                                 :: failure !< The error, local var.
   integer(I4P)                                     :: first   !< The first dimension of the dataset in the chunk.

   call self%prepare(path, '', -1_I4P, source, failure)
   if (failure%failed() .or. source%layout /= 2_I4P) then
      allocate(list(0))
   else
      first = 1_I4P
      if (source%chunks%is_text) first = 2_I4P ! the characters of a text are a dimension of its chunks
      list = source%chunks%dims(first:first+source%shape%rank-1_I4P)
   endif
   call conclude(failure, error)
   endsubroutine chunk_dims

   recursive subroutine file_attribute_names(self, path, list, error)
   !< Return the names of the attributes of an object, sorted; through an external link, of the object of the other file.
   class(hdf5_file),          intent(inout)         :: self    !< The file.
   character(*),              intent(in)            :: path    !< Path of the object.
   character(:), allocatable, intent(out)           :: list(:) !< The names.
   type(hdf5_error),          intent(out), optional :: error   !< The error.
   type(object_header), target                      :: header  !< Header of the object.
   type(hdf5_error)                                 :: failure !< The error, local var.
   type(hdf5_file)                                  :: other   !< The file an external link leads to.
   character(:), allocatable                        :: outside_file, outside_path !< Where an external link leads.

   call self%locate(path, header, failure, outside_file, outside_path)
   if (allocated(outside_file) .and. .not.failure%failed()) then
      call open_outside(self, outside_file, other, failure)
      if (.not.failure%failed()) call other%attribute_names(outside_path, list, failure)
      call other%close
   elseif (.not.failure%failed()) then
      call attribute_names(self%context, header, list, failure)
   endif
   if (.not.allocated(list)) allocate(character(1) :: list(0))
   call conclude(failure, error)
   endsubroutine file_attribute_names

   recursive subroutine names(self, path, list, error, order)
   !< Return the names of what a group holds, sorted; with `order='creation'`, in the order they were made, if the group keeps it.
   !< Through an external link, of the group of the other file.
   class(hdf5_file),          intent(inout)         :: self    !< The file.
   character(*),              intent(in)            :: path    !< Path of the group.
   character(:), allocatable, intent(out)           :: list(:) !< The names.
   type(hdf5_error),          intent(out), optional :: error   !< The error.
   character(*),              intent(in),  optional :: order   !< 'name' (the default) or 'creation'.
   type(object_header), target                      :: header  !< Header of the group.
   type(hdf5_error)                                 :: failure !< The error, local var.
   logical                                          :: by_creation !< In the order of creation.
   type(hdf5_file)                                  :: other   !< The file an external link leads to.
   character(:), allocatable                        :: outside_file, outside_path !< Where an external link leads.

   by_creation = .false.
   if (present(order)) then
      select case(trim(order))
      case('name')
      case('creation')
         by_creation = .true.
      case default
         call failure%set(HDF5_ERROR_ARGUMENT, "an order is 'name' or 'creation', not '"//trim(order)//"'")
      endselect
   endif
   if (.not.failure%failed()) call self%locate(path, header, failure, outside_file, outside_path)
   if (allocated(outside_file) .and. .not.failure%failed()) then
      call open_outside(self, outside_file, other, failure)
      if (.not.failure%failed()) call other%names(outside_path, list, failure, order)
      call other%close
   elseif (.not.failure%failed()) then
      if (is_group(header) .and. by_creation) then
         call names_by_creation(self%context, header, list, failure)
      elseif (is_group(header)) then
         call link_names(self%context, header, list, failure)
      else
         call failure%set(HDF5_ERROR_NOT_FOUND, 'not a group: '//trim(path))
      endif
   endif
   if (.not.allocated(list)) allocate(character(1) :: list(0))
   call conclude(failure, error)
   endsubroutine names

   subroutine names_by_creation(context, header, list, error)
   !< Return the names of the links of a group in the order they were made; an error if the group does not keep it.
   type(hdf5_context),        intent(inout)      :: context    !< The file.
   type(object_header),       intent(in), target :: header     !< Header of the group.
   character(:), allocatable, intent(out)        :: list(:)    !< The names.
   type(hdf5_error),          intent(inout)      :: error      !< The error.
   type(group_link), allocatable                 :: links(:)   !< The links.
   integer(I4P), allocatable                     :: by(:)      !< The links, by order of creation.
   integer(I8P)                                  :: heap, tree !< Where the links are, not used.
   logical                                       :: is_ordered !< The group keeps the order.
   integer(I4P)                                  :: longest    !< The longest name.
   integer(I4P)                                  :: i, j, k    !< Counters.

   call link_info(context, header, heap, tree, error, is_ordered)
   if (error%failed()) return
   if (.not.is_ordered) then
      call error%set(HDF5_ERROR_UNSUPPORTED, 'the group does not keep the order its links were made in')
      return
   endif
   call group_links(context, header, links, error)
   if (error%failed()) return
   allocate(by(size(links)))
   longest = 1_I4P
   do i = 1_I4P, size(links, kind=I4P) ! insertion: the links come almost in order
      longest = max(longest, len(links(i)%name, kind=I4P))
      k = i
      do j = i - 1_I4P, 1_I4P, -1_I4P
         if (links(by(j))%order <= links(i)%order) exit
         by(j+1) = by(j)
         k = j
      enddo
      by(k) = i
   enddo
   allocate(character(longest) :: list(size(links)))
   do i = 1_I4P, size(links, kind=I4P)
      list(i) = links(by(i))%name
   enddo
   endsubroutine names_by_creation

   ! text
   subroutine prepare_text(self, path, rank, source, texts, error, attribute, member)
   !< Read text, its padding taken off.
   class(hdf5_file),          intent(inout)        :: self      !< The file.
   character(*),              intent(in)           :: path      !< Path of the object.
   integer(I4P),              intent(in)           :: rank      !< Rank asked.
   type(data_source),         intent(out)          :: source    !< The data.
   character(:), allocatable, intent(out)          :: texts(:)  !< The texts, padded with blanks.
   type(hdf5_error),          intent(inout)        :: error     !< The error.
   character(*),              intent(in), optional :: attribute !< Name of the attribute.
   character(*),              intent(in), optional :: member    !< Path of a member, in a compound.
   integer(I1P), allocatable                       :: bytes(:)  !< The data.
   integer(I8P)                                    :: n         !< Bytes of a text.
   integer(I8P)                                    :: i, j      !< Counters.
   integer(I4P)                                    :: stat      !< Status of the allocation.

   call self%prepare(path, 'text', rank, source, error, attribute, member=member)
   if (error%failed()) return
   call source_bytes(self%context, source, bytes, error)
   if (error%failed()) return
   if (source%element%is_variable) then
      call variable_texts(self%context, source, bytes, texts, error)
      return
   endif
   n = source%element%n
   allocate(character(n) :: texts(source%shape%n), stat=stat)
   if (stat /= 0_I4P) then
      call error%set(HDF5_ERROR_MEMORY, 'no memory for '//trim(path))
      return
   endif
   do j = 1_I8P, source%shape%n
      texts(j) = ''
      do i = 1_I8P, n
         if (bytes((j-1)*n+i) == 0_I1P) exit ! the text ends at the first zero, whatever the padding
         texts(j)(i:i) = achar(iand(int(bytes((j-1)*n+i), I4P), 255_I4P))
      enddo
   enddo
   endsubroutine prepare_text

   subroutine variable_texts(context, source, bytes, texts, error)
   !< Read text of variable length: each element, its length, a collection of the global heap and an object in it; the text
   !< ends at its length, or at a zero before it. The texts are padded with blanks to the longest.
   type(hdf5_context),        intent(inout) :: context  !< The file.
   type(data_source),         intent(in)    :: source   !< The data.
   integer(I1P),              intent(in)    :: bytes(:) !< The elements.
   character(:), allocatable, intent(out)   :: texts(:) !< The texts.
   type(hdf5_error),          intent(inout) :: error    !< The error.
   type(global_heap)                        :: heap     !< The last collection read.
   type(bytes_of), allocatable              :: parts(:) !< The bytes of each text.
   integer(I8P)                             :: width    !< Bytes of an element.
   integer(I8P)                             :: length   !< Bytes of a text, as the element tells.
   integer(I8P)                             :: address  !< Its collection.
   integer(I8P)                             :: index    !< Its object.
   integer(I8P)                             :: longest  !< Bytes of the longest text.
   integer(I8P)                             :: at       !< Bytes before an element.
   integer(I8P)                             :: i, k     !< Counters.
   integer(I4P)                             :: stat     !< Status of the allocation.

   width = 4_I8P + context%osize + 4_I8P
   if (source%element%n /= width .or. size(bytes, kind=I8P) < source%shape%n * width) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: text of variable length of '//text_of(source%element%n)//' bytes')
      return
   endif
   allocate(parts(source%shape%n))
   longest = 0_I8P
   do i = 1_I8P, source%shape%n
      at = (i - 1_I8P) * width
      length = number(at, 4_I8P)
      address = number(at + 4_I8P, int(context%osize, I8P))
      index = number(at + 4_I8P + context%osize, 4_I8P)
      if (length == 0_I8P .or. address == 0_I8P .or. address == UNDEFINED_ADDRESS) then ! nothing written: no text
         allocate(parts(i)%b(0))
         cycle
      endif
      call heap_bytes(context, heap, address, index, parts(i)%b, error)
      if (error%failed()) return
      if (size(parts(i)%b, kind=I8P) < length) then
         call error%set(HDF5_ERROR_FORMAT, 'damaged file: a text of variable length shorter than it tells', address)
         return
      endif
      do k = 1_I8P, length ! the text ends at a zero, if there is one
         if (parts(i)%b(k) == 0_I1P) exit
      enddo
      parts(i)%b = parts(i)%b(1:k-1)
      longest = max(longest, k - 1_I8P)
   enddo
   allocate(character(max(1_I8P, longest)) :: texts(source%shape%n), stat=stat)
   if (stat /= 0_I4P) then
      call error%set(HDF5_ERROR_MEMORY, 'no memory for the texts')
      return
   endif
   do i = 1_I8P, source%shape%n
      texts(i) = ''
      do k = 1_I8P, size(parts(i)%b, kind=I8P)
         texts(i)(k:k) = achar(iand(int(parts(i)%b(k), I4P), 255_I4P))
      enddo
   enddo
   contains
      function number(first, n) result(value_)
      !< Return a number of the elements, little-endian.
      integer(I8P), intent(in) :: first  !< Bytes before it.
      integer(I8P), intent(in) :: n      !< Its bytes.
      integer(I8P)             :: value_ !< The number.
      integer(I8P)             :: j      !< Counter.

      value_ = 0_I8P
      do j = n, 1_I8P, -1_I8P
         value_ = ishft(value_, 8) + iand(int(bytes(first+j), I8P), 255_I8P)
      enddo
      if (n == 8_I8P .and. value_ == -1_I8P) value_ = UNDEFINED_ADDRESS
      endfunction number
   endsubroutine variable_texts

   subroutine read_text_0D(self, path, x, error, attribute, member)
   !< Read a text.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   character(*),     intent(inout)         :: x         !< The text.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   character(*),     intent(in),  optional :: member    !< Path of a member, in a compound.
   type(data_source)                       :: source    !< The data.
   character(:), allocatable               :: texts(:)  !< The text, as an array.
   type(hdf5_error)                        :: failure   !< The error, local var.

   call prepare_text(self, path, 0_I4P, source, texts, failure, attribute, member)
   if (.not.failure%failed()) then
      if (len_trim(texts(1)) > len(x)) then
         call failure%set(HDF5_ERROR_SHAPE, 'the text of '//trim(path)//' has '// &
                          text_of(len_trim(texts(1), kind=I8P))//' characters')
      else
         x = texts(1)
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_text_0D

   subroutine read_text_1D(self, path, x, error, attribute, member)
   !< Read an array of text.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   character(*),     intent(inout)         :: x(:)      !< The texts.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   character(*),     intent(in),  optional :: member    !< Path of a member, in a compound.
   type(data_source)                       :: source    !< The data.
   character(:), allocatable               :: texts(:)  !< The texts.
   type(hdf5_error)                        :: failure   !< The error, local var.
   integer(I8P)                            :: longest   !< Characters of the longest text.
   integer(I8P)                            :: i         !< Counter.

   call prepare_text(self, path, 1_I4P, source, texts, failure, attribute, member)
   if (.not.failure%failed()) then
      longest = 0_I8P
      do i = 1_I8P, size(texts, kind=I8P)
         longest = max(longest, len_trim(texts(i), kind=I8P))
      enddo
      if (size(texts, kind=I8P) /= size(x, kind=I8P) .or. longest > len(x)) then
         call failure%set(HDF5_ERROR_SHAPE, trim(path)//' has '//text_of(size(texts, kind=I8P))//' texts of '// &
                          text_of(longest)//' characters')
      else
         do i = 1_I8P, size(texts, kind=I8P)
            x(i) = texts(i)
         enddo
      endif
   endif
   call conclude(failure, error)
   endsubroutine read_text_1D

   subroutine read_allocatable_text_0D(self, path, x, error, attribute, member)
   !< Read a text into a variable that takes its length, trailing blanks apart.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   character(:), allocatable, intent(inout)         :: x         !< The text.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   character(*),              intent(in),  optional :: member    !< Path of a member, in a compound.
   type(data_source)                                :: source    !< The data.
   character(:), allocatable                        :: texts(:)  !< The text, as an array.
   type(hdf5_error)                                 :: failure   !< The error, local var.

   call prepare_text(self, path, 0_I4P, source, texts, failure, attribute, member)
   if (.not.failure%failed()) x = trim(texts(1))
   call conclude(failure, error)
   endsubroutine read_allocatable_text_0D

   subroutine read_allocatable_text_1D(self, path, x, error, attribute, member)
   !< Read an array of text into a variable that takes its shape and length.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   character(:), allocatable, intent(inout)         :: x(:)      !< The texts.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   character(*),              intent(in),  optional :: member    !< Path of a member, in a compound.
   type(data_source)                                :: source    !< The data.
   character(:), allocatable                        :: texts(:)  !< The texts.
   type(hdf5_error)                                 :: failure   !< The error, local var.

   call prepare_text(self, path, 1_I4P, source, texts, failure, attribute, member)
   if (.not.failure%failed()) call move_alloc(from=texts, to=x)
   call conclude(failure, error)
   endsubroutine read_allocatable_text_1D
#define KIND_NAME "R8P"
#define VARTYPE real(R8P)
#define SOURCE_VALUES source_values_R8P
#define CONVERTED_VALUES converted_values_R8P
#define READ_0D read_R8P_0D
#define READ_1D read_R8P_1D
#define READ_2D read_R8P_2D
#define READ_3D read_R8P_3D
#define READ_4D read_R8P_4D
#define READ_5D read_R8P_5D
#define READ_6D read_R8P_6D
#define READ_7D read_R8P_7D
#define READ_ALLOCATABLE_1D read_allocatable_R8P_1D
#define READ_ALLOCATABLE_2D read_allocatable_R8P_2D
#define READ_ALLOCATABLE_3D read_allocatable_R8P_3D
#define READ_ALLOCATABLE_4D read_allocatable_R8P_4D
#define READ_ALLOCATABLE_5D read_allocatable_R8P_5D
#define READ_ALLOCATABLE_6D read_allocatable_R8P_6D
#define READ_ALLOCATABLE_7D read_allocatable_R8P_7D
#include "hdfor_file_read.INC"
#define KIND_NAME "R4P"
#define VARTYPE real(R4P)
#define SOURCE_VALUES source_values_R4P
#define CONVERTED_VALUES converted_values_R4P
#define READ_0D read_R4P_0D
#define READ_1D read_R4P_1D
#define READ_2D read_R4P_2D
#define READ_3D read_R4P_3D
#define READ_4D read_R4P_4D
#define READ_5D read_R4P_5D
#define READ_6D read_R4P_6D
#define READ_7D read_R4P_7D
#define READ_ALLOCATABLE_1D read_allocatable_R4P_1D
#define READ_ALLOCATABLE_2D read_allocatable_R4P_2D
#define READ_ALLOCATABLE_3D read_allocatable_R4P_3D
#define READ_ALLOCATABLE_4D read_allocatable_R4P_4D
#define READ_ALLOCATABLE_5D read_allocatable_R4P_5D
#define READ_ALLOCATABLE_6D read_allocatable_R4P_6D
#define READ_ALLOCATABLE_7D read_allocatable_R4P_7D
#include "hdfor_file_read.INC"
#define KIND_NAME "I8P"
#define VARTYPE integer(I8P)
#define SOURCE_VALUES source_values_I8P
#define CONVERTED_VALUES converted_values_I8P
#define READ_0D read_I8P_0D
#define READ_1D read_I8P_1D
#define READ_2D read_I8P_2D
#define READ_3D read_I8P_3D
#define READ_4D read_I8P_4D
#define READ_5D read_I8P_5D
#define READ_6D read_I8P_6D
#define READ_7D read_I8P_7D
#define READ_ALLOCATABLE_1D read_allocatable_I8P_1D
#define READ_ALLOCATABLE_2D read_allocatable_I8P_2D
#define READ_ALLOCATABLE_3D read_allocatable_I8P_3D
#define READ_ALLOCATABLE_4D read_allocatable_I8P_4D
#define READ_ALLOCATABLE_5D read_allocatable_I8P_5D
#define READ_ALLOCATABLE_6D read_allocatable_I8P_6D
#define READ_ALLOCATABLE_7D read_allocatable_I8P_7D
#include "hdfor_file_read.INC"
#define KIND_NAME "I4P"
#define VARTYPE integer(I4P)
#define SOURCE_VALUES source_values_I4P
#define CONVERTED_VALUES converted_values_I4P
#define READ_0D read_I4P_0D
#define READ_1D read_I4P_1D
#define READ_2D read_I4P_2D
#define READ_3D read_I4P_3D
#define READ_4D read_I4P_4D
#define READ_5D read_I4P_5D
#define READ_6D read_I4P_6D
#define READ_7D read_I4P_7D
#define READ_ALLOCATABLE_1D read_allocatable_I4P_1D
#define READ_ALLOCATABLE_2D read_allocatable_I4P_2D
#define READ_ALLOCATABLE_3D read_allocatable_I4P_3D
#define READ_ALLOCATABLE_4D read_allocatable_I4P_4D
#define READ_ALLOCATABLE_5D read_allocatable_I4P_5D
#define READ_ALLOCATABLE_6D read_allocatable_I4P_6D
#define READ_ALLOCATABLE_7D read_allocatable_I4P_7D
#include "hdfor_file_read.INC"
#define KIND_NAME "I2P"
#define VARTYPE integer(I2P)
#define SOURCE_VALUES source_values_I2P
#define CONVERTED_VALUES converted_values_I2P
#define READ_0D read_I2P_0D
#define READ_1D read_I2P_1D
#define READ_2D read_I2P_2D
#define READ_3D read_I2P_3D
#define READ_4D read_I2P_4D
#define READ_5D read_I2P_5D
#define READ_6D read_I2P_6D
#define READ_7D read_I2P_7D
#define READ_ALLOCATABLE_1D read_allocatable_I2P_1D
#define READ_ALLOCATABLE_2D read_allocatable_I2P_2D
#define READ_ALLOCATABLE_3D read_allocatable_I2P_3D
#define READ_ALLOCATABLE_4D read_allocatable_I2P_4D
#define READ_ALLOCATABLE_5D read_allocatable_I2P_5D
#define READ_ALLOCATABLE_6D read_allocatable_I2P_6D
#define READ_ALLOCATABLE_7D read_allocatable_I2P_7D
#include "hdfor_file_read.INC"
#define KIND_NAME "I1P"
#define VARTYPE integer(I1P)
#define SOURCE_VALUES source_values_I1P
#define CONVERTED_VALUES converted_values_I1P
#define READ_0D read_I1P_0D
#define READ_1D read_I1P_1D
#define READ_2D read_I1P_2D
#define READ_3D read_I1P_3D
#define READ_4D read_I1P_4D
#define READ_5D read_I1P_5D
#define READ_6D read_I1P_6D
#define READ_7D read_I1P_7D
#define READ_ALLOCATABLE_1D read_allocatable_I1P_1D
#define READ_ALLOCATABLE_2D read_allocatable_I1P_2D
#define READ_ALLOCATABLE_3D read_allocatable_I1P_3D
#define READ_ALLOCATABLE_4D read_allocatable_I1P_4D
#define READ_ALLOCATABLE_5D read_allocatable_I1P_5D
#define READ_ALLOCATABLE_6D read_allocatable_I1P_6D
#define READ_ALLOCATABLE_7D read_allocatable_I1P_7D
#include "hdfor_file_read.INC"

   subroutine write_text_0D(self, path, x, error, attribute, compression, variable, encoding)
   !< Write a text.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   character(*),     intent(in)            :: x         !< The text.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   logical,          intent(in),  optional :: variable  !< Text of variable length, without its trailing blanks.
   character(*),     intent(in),  optional :: encoding  !< 'ascii' (the default) or 'utf-8'.
   type(hdf5_error)                        :: failure   !< The error, local var.
   integer(I4P)                            :: code      !< The encoding, as a number.

   call check_writing(self, failure, path, attribute)
   call encoding_of(encoding, code, failure)
   if (.not.failure%failed()) call self%writer%write_text(path, shape_of([integer(I8P) ::]), [x], failure, attribute, &
                                                          compression, variable, code)
   call conclude(failure, error)
   endsubroutine write_text_0D

   subroutine write_text_1D(self, path, x, error, attribute, compression, variable, encoding)
   !< Write an array of text.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   character(*),     intent(in)            :: x(:)      !< The texts.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   integer(I4P),     intent(in),  optional :: compression !< Level of compression, 0 (none) to 9.
   logical,          intent(in),  optional :: variable  !< Texts of variable length, each without its trailing blanks.
   character(*),     intent(in),  optional :: encoding  !< 'ascii' (the default) or 'utf-8'.
   type(hdf5_error)                        :: failure   !< The error, local var.
   integer(I4P)                            :: code      !< The encoding, as a number.

   call check_writing(self, failure, path, attribute)
   call encoding_of(encoding, code, failure)
   if (.not.failure%failed()) call self%writer%write_text(path, shape_of(shape(x, kind=I8P)), x, failure, attribute, &
                                                          compression, variable, code)
   call conclude(failure, error)
   endsubroutine write_text_1D

   subroutine encoding_of(encoding, code, error)
   !< Return the number of an encoding of text: 0, ASCII; 1, UTF-8.
   character(*),     intent(in), optional :: encoding !< 'ascii' or 'utf-8'; ASCII if absent.
   integer(I4P),     intent(out)          :: code     !< Its number.
   type(hdf5_error), intent(inout)        :: error    !< The error.

   code = 0_I4P
   if (.not.present(encoding)) return
   select case(trim(encoding))
   case('ascii', 'ASCII')
   case('utf-8', 'UTF-8', 'utf8', 'UTF8')
      code = 1_I4P
   case default
      call error%set(HDF5_ERROR_ARGUMENT, "an encoding of text is 'ascii' or 'utf-8', not '"//trim(encoding)//"'")
   endselect
   endsubroutine encoding_of

   pure function shape_of(dims) result(shape_)
   !< Return the shape of given dimensions.
   integer(I8P), intent(in) :: dims(:) !< The dimensions.
   type(data_shape)         :: shape_  !< The shape.

   shape_%rank = size(dims, kind=I4P)
   shape_%dims(1:shape_%rank) = dims
   shape_%n = product(dims)
   endfunction shape_of
#define VARTYPE real(R8P)
#define WRITER_WRITE write_R8P
#define WRITE_0D write_R8P_0D
#define WRITE_1D write_R8P_1D
#define WRITE_2D write_R8P_2D
#define WRITE_3D write_R8P_3D
#define WRITE_4D write_R8P_4D
#define WRITE_5D write_R8P_5D
#define WRITE_6D write_R8P_6D
#define WRITE_7D write_R8P_7D
#include "hdfor_file_write.INC"
#define VARTYPE real(R4P)
#define WRITER_WRITE write_R4P
#define WRITE_0D write_R4P_0D
#define WRITE_1D write_R4P_1D
#define WRITE_2D write_R4P_2D
#define WRITE_3D write_R4P_3D
#define WRITE_4D write_R4P_4D
#define WRITE_5D write_R4P_5D
#define WRITE_6D write_R4P_6D
#define WRITE_7D write_R4P_7D
#include "hdfor_file_write.INC"
#define VARTYPE integer(I8P)
#define WRITER_WRITE write_I8P
#define WRITE_0D write_I8P_0D
#define WRITE_1D write_I8P_1D
#define WRITE_2D write_I8P_2D
#define WRITE_3D write_I8P_3D
#define WRITE_4D write_I8P_4D
#define WRITE_5D write_I8P_5D
#define WRITE_6D write_I8P_6D
#define WRITE_7D write_I8P_7D
#include "hdfor_file_write.INC"
#define VARTYPE integer(I4P)
#define WRITER_WRITE write_I4P
#define WRITE_0D write_I4P_0D
#define WRITE_1D write_I4P_1D
#define WRITE_2D write_I4P_2D
#define WRITE_3D write_I4P_3D
#define WRITE_4D write_I4P_4D
#define WRITE_5D write_I4P_5D
#define WRITE_6D write_I4P_6D
#define WRITE_7D write_I4P_7D
#include "hdfor_file_write.INC"
#define VARTYPE integer(I2P)
#define WRITER_WRITE write_I2P
#define WRITE_0D write_I2P_0D
#define WRITE_1D write_I2P_1D
#define WRITE_2D write_I2P_2D
#define WRITE_3D write_I2P_3D
#define WRITE_4D write_I2P_4D
#define WRITE_5D write_I2P_5D
#define WRITE_6D write_I2P_6D
#define WRITE_7D write_I2P_7D
#include "hdfor_file_write.INC"
#define VARTYPE integer(I1P)
#define WRITER_WRITE write_I1P
#define WRITE_0D write_I1P_0D
#define WRITE_1D write_I1P_1D
#define WRITE_2D write_I1P_2D
#define WRITE_3D write_I1P_3D
#define WRITE_4D write_I1P_4D
#define WRITE_5D write_I1P_5D
#define WRITE_6D write_I1P_6D
#define WRITE_7D write_I1P_7D
#include "hdfor_file_write.INC"
#include "hdfor_file_logical.INC"
#ifdef PENF_R16P
#include "hdfor_file_quad.INC"
#endif
#include "hdfor_file_complex.INC"
#include "hdfor_file_sequences.INC"
#include "hdfor_file_references.INC"
#include "hdfor_file_scales.INC"
#include "hdfor_file_virtual.INC"
#include "hdfor_file_walk.INC"
#include "hdfor_file_elsewhere.INC"
#include "hdfor_file_change.INC"
#define KIND_NAME "R8P"
#define VARTYPE real(R8P)
#define BOX_VALUES box_values_R8P
#define CONVERTED_BOX converted_box_R8P
#define WRITER_BOX box_R8P
#define APPEND_0D append_R8P_0D
#define APPEND_1D append_R8P_1D
#define APPEND_2D append_R8P_2D
#define APPEND_3D append_R8P_3D
#define APPEND_4D append_R8P_4D
#define APPEND_5D append_R8P_5D
#define APPEND_6D append_R8P_6D
#define APPEND_7D append_R8P_7D
#define READ_BOX_0D read_box_R8P_0D
#define WRITE_BOX_0D write_box_R8P_0D
#define READ_BOX_1D read_box_R8P_1D
#define WRITE_BOX_1D write_box_R8P_1D
#define READ_BOX_2D read_box_R8P_2D
#define WRITE_BOX_2D write_box_R8P_2D
#define READ_BOX_3D read_box_R8P_3D
#define WRITE_BOX_3D write_box_R8P_3D
#define READ_BOX_4D read_box_R8P_4D
#define WRITE_BOX_4D write_box_R8P_4D
#define READ_BOX_5D read_box_R8P_5D
#define WRITE_BOX_5D write_box_R8P_5D
#define READ_BOX_6D read_box_R8P_6D
#define WRITE_BOX_6D write_box_R8P_6D
#define READ_BOX_7D read_box_R8P_7D
#define WRITE_BOX_7D write_box_R8P_7D
#include "hdfor_file_box.INC"
#define KIND_NAME "R4P"
#define VARTYPE real(R4P)
#define BOX_VALUES box_values_R4P
#define CONVERTED_BOX converted_box_R4P
#define WRITER_BOX box_R4P
#define APPEND_0D append_R4P_0D
#define APPEND_1D append_R4P_1D
#define APPEND_2D append_R4P_2D
#define APPEND_3D append_R4P_3D
#define APPEND_4D append_R4P_4D
#define APPEND_5D append_R4P_5D
#define APPEND_6D append_R4P_6D
#define APPEND_7D append_R4P_7D
#define READ_BOX_0D read_box_R4P_0D
#define WRITE_BOX_0D write_box_R4P_0D
#define READ_BOX_1D read_box_R4P_1D
#define WRITE_BOX_1D write_box_R4P_1D
#define READ_BOX_2D read_box_R4P_2D
#define WRITE_BOX_2D write_box_R4P_2D
#define READ_BOX_3D read_box_R4P_3D
#define WRITE_BOX_3D write_box_R4P_3D
#define READ_BOX_4D read_box_R4P_4D
#define WRITE_BOX_4D write_box_R4P_4D
#define READ_BOX_5D read_box_R4P_5D
#define WRITE_BOX_5D write_box_R4P_5D
#define READ_BOX_6D read_box_R4P_6D
#define WRITE_BOX_6D write_box_R4P_6D
#define READ_BOX_7D read_box_R4P_7D
#define WRITE_BOX_7D write_box_R4P_7D
#include "hdfor_file_box.INC"
#define KIND_NAME "I8P"
#define VARTYPE integer(I8P)
#define BOX_VALUES box_values_I8P
#define CONVERTED_BOX converted_box_I8P
#define WRITER_BOX box_I8P
#define APPEND_0D append_I8P_0D
#define APPEND_1D append_I8P_1D
#define APPEND_2D append_I8P_2D
#define APPEND_3D append_I8P_3D
#define APPEND_4D append_I8P_4D
#define APPEND_5D append_I8P_5D
#define APPEND_6D append_I8P_6D
#define APPEND_7D append_I8P_7D
#define READ_BOX_0D read_box_I8P_0D
#define WRITE_BOX_0D write_box_I8P_0D
#define READ_BOX_1D read_box_I8P_1D
#define WRITE_BOX_1D write_box_I8P_1D
#define READ_BOX_2D read_box_I8P_2D
#define WRITE_BOX_2D write_box_I8P_2D
#define READ_BOX_3D read_box_I8P_3D
#define WRITE_BOX_3D write_box_I8P_3D
#define READ_BOX_4D read_box_I8P_4D
#define WRITE_BOX_4D write_box_I8P_4D
#define READ_BOX_5D read_box_I8P_5D
#define WRITE_BOX_5D write_box_I8P_5D
#define READ_BOX_6D read_box_I8P_6D
#define WRITE_BOX_6D write_box_I8P_6D
#define READ_BOX_7D read_box_I8P_7D
#define WRITE_BOX_7D write_box_I8P_7D
#include "hdfor_file_box.INC"
#define KIND_NAME "I4P"
#define VARTYPE integer(I4P)
#define BOX_VALUES box_values_I4P
#define CONVERTED_BOX converted_box_I4P
#define WRITER_BOX box_I4P
#define APPEND_0D append_I4P_0D
#define APPEND_1D append_I4P_1D
#define APPEND_2D append_I4P_2D
#define APPEND_3D append_I4P_3D
#define APPEND_4D append_I4P_4D
#define APPEND_5D append_I4P_5D
#define APPEND_6D append_I4P_6D
#define APPEND_7D append_I4P_7D
#define READ_BOX_0D read_box_I4P_0D
#define WRITE_BOX_0D write_box_I4P_0D
#define READ_BOX_1D read_box_I4P_1D
#define WRITE_BOX_1D write_box_I4P_1D
#define READ_BOX_2D read_box_I4P_2D
#define WRITE_BOX_2D write_box_I4P_2D
#define READ_BOX_3D read_box_I4P_3D
#define WRITE_BOX_3D write_box_I4P_3D
#define READ_BOX_4D read_box_I4P_4D
#define WRITE_BOX_4D write_box_I4P_4D
#define READ_BOX_5D read_box_I4P_5D
#define WRITE_BOX_5D write_box_I4P_5D
#define READ_BOX_6D read_box_I4P_6D
#define WRITE_BOX_6D write_box_I4P_6D
#define READ_BOX_7D read_box_I4P_7D
#define WRITE_BOX_7D write_box_I4P_7D
#include "hdfor_file_box.INC"
#define KIND_NAME "I2P"
#define VARTYPE integer(I2P)
#define BOX_VALUES box_values_I2P
#define CONVERTED_BOX converted_box_I2P
#define WRITER_BOX box_I2P
#define APPEND_0D append_I2P_0D
#define APPEND_1D append_I2P_1D
#define APPEND_2D append_I2P_2D
#define APPEND_3D append_I2P_3D
#define APPEND_4D append_I2P_4D
#define APPEND_5D append_I2P_5D
#define APPEND_6D append_I2P_6D
#define APPEND_7D append_I2P_7D
#define READ_BOX_0D read_box_I2P_0D
#define WRITE_BOX_0D write_box_I2P_0D
#define READ_BOX_1D read_box_I2P_1D
#define WRITE_BOX_1D write_box_I2P_1D
#define READ_BOX_2D read_box_I2P_2D
#define WRITE_BOX_2D write_box_I2P_2D
#define READ_BOX_3D read_box_I2P_3D
#define WRITE_BOX_3D write_box_I2P_3D
#define READ_BOX_4D read_box_I2P_4D
#define WRITE_BOX_4D write_box_I2P_4D
#define READ_BOX_5D read_box_I2P_5D
#define WRITE_BOX_5D write_box_I2P_5D
#define READ_BOX_6D read_box_I2P_6D
#define WRITE_BOX_6D write_box_I2P_6D
#define READ_BOX_7D read_box_I2P_7D
#define WRITE_BOX_7D write_box_I2P_7D
#include "hdfor_file_box.INC"
#define KIND_NAME "I1P"
#define VARTYPE integer(I1P)
#define BOX_VALUES box_values_I1P
#define CONVERTED_BOX converted_box_I1P
#define WRITER_BOX box_I1P
#define APPEND_0D append_I1P_0D
#define APPEND_1D append_I1P_1D
#define APPEND_2D append_I1P_2D
#define APPEND_3D append_I1P_3D
#define APPEND_4D append_I1P_4D
#define APPEND_5D append_I1P_5D
#define APPEND_6D append_I1P_6D
#define APPEND_7D append_I1P_7D
#define READ_BOX_0D read_box_I1P_0D
#define WRITE_BOX_0D write_box_I1P_0D
#define READ_BOX_1D read_box_I1P_1D
#define WRITE_BOX_1D write_box_I1P_1D
#define READ_BOX_2D read_box_I1P_2D
#define WRITE_BOX_2D write_box_I1P_2D
#define READ_BOX_3D read_box_I1P_3D
#define WRITE_BOX_3D write_box_I1P_3D
#define READ_BOX_4D read_box_I1P_4D
#define WRITE_BOX_4D write_box_I1P_4D
#define READ_BOX_5D read_box_I1P_5D
#define WRITE_BOX_5D write_box_I1P_5D
#define READ_BOX_6D read_box_I1P_6D
#define WRITE_BOX_6D write_box_I1P_6D
#define READ_BOX_7D read_box_I1P_7D
#define WRITE_BOX_7D write_box_I1P_7D
#include "hdfor_file_box.INC"
endmodule hdfor_file

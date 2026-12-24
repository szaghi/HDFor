!< HDFor, what is known of an object, an attribute, or the file: `f%info(path, information)` (szaghi/HDFor#4, 6.3).
module hdfor_info
!< One type, `hdf5_info`: what `H5Oget_info`, `H5Dget_storage_size`, `H5Dget_offset`, `H5Aget_info` and `H5Fget_info` tell,
!< in one value. A value, with nothing to free.
use penf, only : I8P
implicit none
private
public :: hdf5_info

type :: hdf5_info
   !< What is known of an object, or of an attribute (`attribute=`); of the root, of the file too.
   character(16)              :: kind = ''           !< What it is, as `kind_of` tells it.
   integer(I8P)               :: address = -1_I8P    !< Address of its header: the same object has the same address.
   integer(I8P)               :: links = 0_I8P       !< Hard links to it.
   integer(I8P)               :: attributes = 0_I8P  !< Its attributes.
   character(16)              :: layout = ''         !< Of a dataset: 'contiguous', 'chunked', 'compact', 'virtual' or
                                                     !< 'external' (its data in other files); of an attribute, 'compact'.
   integer(I8P)               :: storage = 0_I8P     !< Bytes of its data in this file (compressed, if they are).
   integer(I8P)               :: offset = -1_I8P     !< Where its data start, if they are one piece of this file: a byte
                                                     !< of the file, a user block counted (as H5Dget_offset).
   logical                    :: is_allocated = .false. !< Its data have room in the file (all or part of it).
   character(16), allocatable :: filters(:)          !< The filters of its chunks, in the order they are applied.
   integer(I8P)               :: mtime = -1_I8P      !< When it was changed last, seconds from 1970, if the file keeps it.
   integer(I8P)               :: file_size = -1_I8P  !< Of the root: bytes of the file.
   integer(I8P)               :: superblock = -1_I8P !< Of the root: the version of the superblock.
endtype hdf5_info
endmodule hdfor_info

!< HDFor, Hierarchical Data Format in Fortran: the library's entry point.
module hdfor
!< HDFor, Hierarchical Data Format in Fortran: the library's entry point.
!<
!< A client needs `use hdfor` only. The kinds of PENF are not re-exported, on purpose: a client that uses PENF too
!< takes them from there.
use hdfor_error, only : hdf5_error, HDF5_OK, &
                        HDF5_ERROR_OPEN, HDF5_ERROR_IO, HDF5_ERROR_SIGNATURE, HDF5_ERROR_FORMAT, HDF5_ERROR_CHECKSUM, &
                        HDF5_ERROR_UNSUPPORTED, HDF5_ERROR_NOT_FOUND, HDF5_ERROR_KIND, HDF5_ERROR_RANK, HDF5_ERROR_SHAPE, &
                        HDF5_ERROR_STATE, HDF5_ERROR_ARGUMENT, HDF5_ERROR_EXISTS, HDF5_ERROR_MEMORY
use hdfor_compound, only : hdf5_table
use hdfor_file, only : compact, hdf5_dataset, hdf5_file, HDF5_UNLIMITED
use hdfor_info, only : hdf5_info
use hdfor_reference, only : hdf5_region
use hdfor_signature, only : is_hdf5
use hdfor_store_memory, only : memory_store
implicit none
private
public :: compact
public :: hdf5_dataset
public :: hdf5_error
public :: hdf5_file
public :: hdf5_info
public :: hdf5_region
public :: hdf5_table
public :: is_hdf5
public :: memory_store
public :: HDF5_UNLIMITED
public :: HDF5_OK
public :: HDF5_ERROR_OPEN, HDF5_ERROR_IO, HDF5_ERROR_SIGNATURE, HDF5_ERROR_FORMAT, HDF5_ERROR_CHECKSUM
public :: HDF5_ERROR_UNSUPPORTED, HDF5_ERROR_NOT_FOUND, HDF5_ERROR_KIND, HDF5_ERROR_RANK, HDF5_ERROR_SHAPE
public :: HDF5_ERROR_STATE, HDF5_ERROR_ARGUMENT, HDF5_ERROR_EXISTS, HDF5_ERROR_MEMORY
endmodule hdfor

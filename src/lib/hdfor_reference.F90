!< HDFor, references to objects and to regions of datasets.
module hdfor_reference
!< HDFor, references to objects and to regions of datasets (HDF5 File Format Specification 3.0, IV.A.2.d, class 7, and the
!< selections of HDF5's dataspaces as the library serializes them).
!<
!< A region is a list of boxes of a dataset, `start` and `count` of each, the fastest dimension first and counting from 1,
!< as Fortran sees them: a hyperslab, regular or not, is its blocks; points are boxes of one element; all of the dataset one
!< box. `decode_selection` reads a selection as the library writes it (hyperslabs of versions 1 to 3, points of versions 1
!< and 2, all, none); `encode_selection` writes boxes as a hyperslab of version 1, which every version of the library reads.
use hdfor_bytes, only : byte_cursor, byte_writer
use hdfor_error, only : hdf5_error, text_of, HDF5_ERROR_FORMAT, HDF5_ERROR_UNSUPPORTED
use penf, only : I1P, I4P, I8P
implicit none
private
public :: decode_selection
public :: encode_selection
public :: hdf5_region

integer(I8P), parameter :: SELECTION_NONE   = 0_I8P !< No element.
integer(I8P), parameter :: SELECTION_POINTS = 1_I8P !< Points.
integer(I8P), parameter :: SELECTION_BLOCKS = 2_I8P !< A hyperslab.
integer(I8P), parameter :: SELECTION_ALL    = 3_I8P !< All of the dataset.
integer(I8P), parameter :: BOXES_MAX = 2_I8P**24    !< Most boxes of a region read: more is a damaged file.

type :: hdf5_region
   !< A region of a dataset: its path and its boxes.
   character(:), allocatable :: path       !< Path of the dataset.
   integer(I8P), allocatable :: start(:,:) !< First element of each box, (rank, boxes), the fastest dimension first, from 1.
   integer(I8P), allocatable :: count(:,:) !< Elements of each box along each dimension, (rank, boxes).
   logical                   :: is_all = .false. !< The whole dataset (its one box is its shape, when the dataset is known).
endtype hdf5_region
contains
   subroutine decode_selection(c, region, error)
   !< Decode a selection as the library serializes it into boxes, the fastest dimension first, from 1.
   type(byte_cursor), intent(inout) :: c       !< Reader of the selection.
   type(hdf5_region), intent(inout) :: region  !< The region: its boxes.
   type(hdf5_error),  intent(inout) :: error   !< The error.
   integer(I8P)                     :: kind    !< What is selected.
   integer(I8P)                     :: version !< Version of the encoding.
   integer(I8P)                     :: flags   !< Its flags.
   integer(I4P)                     :: width   !< Bytes of a number of it.
   integer(I8P)                     :: rank    !< Rank of the dataset.
   integer(I8P)                     :: n       !< Boxes, or points.
   integer(I8P), allocatable        :: first(:), last(:), stride(:), count(:), block(:) !< One box, or a regular hyperslab.
   integer(I8P)                     :: k, d    !< Counters.

   kind = c%get(4)
   version = c%get(4)
   allocate(region%start(0,0), region%count(0,0))
   select case(kind)
   case(SELECTION_NONE, SELECTION_ALL)
      call c%skip(8_I8P) ! padding and length, both nothing
      region%is_all = kind == SELECTION_ALL
      return
   case(SELECTION_POINTS)
      if (version == 1_I8P) then
         call c%skip(8_I8P) ! padding and length
         width = 4_I4P
      else
         width = int(c%get(1), I4P)
      endif
      rank = c%get(4)
      n = c%get(width)
      if (bad(rank, n)) return
      deallocate(region%start, region%count)
      allocate(region%start(rank, n), region%count(rank, n))
      do k = 1_I8P, n
         do d = rank, 1_I8P, -1_I8P ! the slowest first in the file
            region%start(d, k) = c%get(width) + 1_I8P
         enddo
      enddo
      region%count = 1_I8P
   case(SELECTION_BLOCKS)
      flags = 0_I8P
      width = 4_I4P
      select case(version)
      case(1_I8P)
         call c%skip(8_I8P) ! padding and length
      case(2_I8P)
         flags = c%get(1)
         call c%skip(4_I8P) ! length
         width = 8_I4P
      case(3_I8P)
         flags = c%get(1)
         width = int(c%get(1), I4P)
      case default
         call error%set(HDF5_ERROR_UNSUPPORTED, 'a hyperslab of version '//text_of(version), c%address)
         return
      endselect
      rank = c%get(4)
      if (bad(rank, 1_I8P)) return
      allocate(first(rank), last(rank), stride(rank), count(rank), block(rank))
      if (btest(flags, 0)) then ! regular: start, stride, count and block along each dimension, the slowest first
         do d = rank, 1_I8P, -1_I8P
            first(d) = c%get(width)
            stride(d) = c%get(width)
            count(d) = c%get(width)
            block(d) = c%get(width)
         enddo
         n = product(count)
         if (bad(rank, n)) return
         deallocate(region%start, region%count)
         allocate(region%start(rank, n), region%count(rank, n))
         do k = 1_I8P, n ! the blocks, the fastest dimension first
            call place(k - 1_I8P)
         enddo
      else ! blocks, each its first and its last element
         if (version == 1_I8P) then
            n = c%get(4)
         else
            n = c%get(width)
         endif
         if (bad(rank, n)) return
         deallocate(region%start, region%count)
         allocate(region%start(rank, n), region%count(rank, n))
         do k = 1_I8P, n
            do d = rank, 1_I8P, -1_I8P
               first(d) = c%get(width)
            enddo
            do d = rank, 1_I8P, -1_I8P
               last(d) = c%get(width)
            enddo
            region%start(:, k) = first + 1_I8P
            region%count(:, k) = last - first + 1_I8P
         enddo
      endif
   case default
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: a selection of kind '//text_of(kind), c%address)
      return
   endselect
   if (c%short) call error%set(HDF5_ERROR_FORMAT, 'damaged file: a selection', c%address)
   contains
      function bad(r, m) result(is_bad)
      !< Return true, the error set, if a rank or a number of boxes cannot be.
      integer(I8P), intent(in) :: r      !< The rank.
      integer(I8P), intent(in) :: m      !< The boxes.
      logical                  :: is_bad !< They cannot be.

      is_bad = c%short .or. r < 1_I8P .or. r > 32_I8P .or. m < 0_I8P .or. m > BOXES_MAX
      if (is_bad) call error%set(HDF5_ERROR_FORMAT, 'damaged file: a selection', c%address)
      endfunction bad

      subroutine place(j)
      !< Place the block j (from 0, the fastest dimension first) of a regular hyperslab.
      integer(I8P), intent(in) :: j    !< The block.
      integer(I8P)             :: rest !< What is left of j.
      integer(I8P)             :: q    !< Counter.

      rest = j
      do q = 1_I8P, rank
         region%start(q, j + 1_I8P) = first(q) + mod(rest, count(q)) * stride(q) + 1_I8P
         region%count(q, j + 1_I8P) = block(q)
         rest = rest / count(q)
      enddo
      endsubroutine place
   endsubroutine decode_selection

   subroutine encode_selection(w, region)
   !< Append the boxes of a region as a hyperslab of version 1 (every version of the library reads it), or all of the dataset.
   type(byte_writer), intent(inout) :: w      !< The bytes.
   type(hdf5_region), intent(in)    :: region !< The region.
   integer(I8P)                     :: rank   !< Its rank.
   integer(I8P)                     :: n      !< Its boxes.
   integer(I8P)                     :: k, d   !< Counters.

   if (region%is_all .or. .not.allocated(region%start)) then
      call w%put(SELECTION_ALL, 4)
      call w%put(1_I8P, 4)
      call w%put(0_I8P, 8)
      return
   endif
   rank = size(region%start, 1, kind=I8P)
   n = size(region%start, 2, kind=I8P)
   call w%put(SELECTION_BLOCKS, 4)
   call w%put(1_I8P, 4)                       ! version 1
   call w%put(0_I8P, 4)                       ! padding
   call w%put(4_I8P + 4_I8P + 8_I8P * rank * n, 4) ! length of what follows
   call w%put(rank, 4)
   call w%put(n, 4)
   do k = 1_I8P, n
      do d = rank, 1_I8P, -1_I8P ! the slowest first, from 0
         call w%put(region%start(d, k) - 1_I8P, 4)
      enddo
      do d = rank, 1_I8P, -1_I8P
         call w%put(region%start(d, k) + region%count(d, k) - 2_I8P, 4)
      enddo
   enddo
   endsubroutine encode_selection
endmodule hdfor_reference

!< HDFor, a box of a dataset: the part that a read or a write reaches.
module hdfor_selection
!< HDFor, a box of a dataset: the part that a read or a write reaches.
!<
!< A box is where it starts, in each dimension, how many elements it takes and the step between two of them. The caller gives
!< `start` from 1, as Fortran counts; here it is kept from 0, as the file counts. The elements of the box are taken in the
!< order of Fortran, the fastest dimension first, and go to or come from the array of the caller in that order.
use hdfor_error, only : hdf5_error, text_of, HDF5_ERROR_ARGUMENT, HDF5_ERROR_SHAPE
use penf, only : I4P, I8P
implicit none
private
public :: box_of
public :: data_box
public :: BOX_RANK_MAX

integer(I4P), parameter :: BOX_RANK_MAX = 7_I4P !< Largest rank of a dataset written or read by boxes.

type :: data_box
   !< A box of a dataset.
   integer(I4P) :: rank = 0_I4P              !< Rank of the dataset.
   integer(I8P) :: start(BOX_RANK_MAX) = 0_I8P  !< First element, from 0, each way.
   integer(I8P) :: count(BOX_RANK_MAX) = 1_I8P  !< Elements, each way.
   integer(I8P) :: stride(BOX_RANK_MAX) = 1_I8P !< Step between two elements, each way.
   integer(I8P) :: n = 1_I8P                    !< Elements of the box.
endtype data_box

contains
   subroutine box_of(dims, held, box, error, start, count, stride)
   !< Make the box of a dataset of dimensions `dims` that an array of `held` elements reads or writes.
   !<
   !< Without `count`, the box has the shape of the array, with 1 in the dimensions of the dataset that the array has not: an array
   !< of rank 2 reads a plane of a dataset of rank 3. With `count`, the array holds as many elements as the box, in any shape.
   integer(I8P),     intent(in)           :: dims(:)   !< Dimensions of the dataset, the fastest first.
   integer(I8P),     intent(in)           :: held(:)   !< Shape of the array.
   type(data_box),   intent(out)          :: box       !< The box.
   type(hdf5_error), intent(inout)        :: error     !< The error.
   integer(I8P),     intent(in), optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),     intent(in), optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),     intent(in), optional :: stride(:) !< Step between two elements, each way; 1 by default.
   integer(I4P)                           :: r         !< Rank of the dataset.
   integer(I4P)                           :: k         !< Counter.

   r = size(dims, kind=I4P)
   box%rank = r
   if (r < 1_I4P .or. r > BOX_RANK_MAX) then
      call error%set(HDF5_ERROR_ARGUMENT, 'a box of a dataset of rank '//text_of(int(r, I8P))//': ranks 1 to '// &
                     text_of(int(BOX_RANK_MAX, I8P))//' have boxes')
      return
   endif
   if (.not.has_rank(start, 'start') .or. .not.has_rank(count, 'count') .or. .not.has_rank(stride, 'stride')) return
   if (present(start)) box%start(1:r) = start - 1_I8P
   if (present(stride)) box%stride(1:r) = stride
   if (present(count)) then
      box%count(1:r) = count
      if (any(count < 0_I8P)) then
         call error%set(HDF5_ERROR_ARGUMENT, 'a box with a negative count')
         return
      endif
      if (product(count) /= product(held)) then
         call error%set(HDF5_ERROR_SHAPE, 'a box of '//text_of(product(count))//' elements for an array of '// &
                        text_of(product(held)))
         return
      endif
   else
      if (size(held) > r) then
         call error%set(HDF5_ERROR_SHAPE, 'an array of rank '//text_of(size(held, kind=I8P))//' for a dataset of rank '// &
                        text_of(int(r, I8P))//': give count')
         return
      endif
      box%count(1:size(held)) = held
   endif
   box%n = product(box%count(1:r))
   if (any(box%start(1:r) < 0_I8P)) then
      call error%set(HDF5_ERROR_ARGUMENT, 'a box that starts before the first element: start goes from 1')
      return
   endif
   if (any(box%stride(1:r) < 1_I8P)) then
      call error%set(HDF5_ERROR_ARGUMENT, 'a box with a stride below 1')
      return
   endif
   if (box%n == 0_I8P) return ! nothing to reach: a rank with nothing to write
   do k = 1_I4P, r
      if (box%start(k) + (box%count(k) - 1_I8P) * box%stride(k) >= dims(k)) then
         call error%set(HDF5_ERROR_SHAPE, 'a box beyond the dataset in its dimension '//text_of(int(k, I8P))//', of '// &
                        text_of(dims(k))//' elements')
         return
      endif
   enddo
   contains
      function has_rank(list, name)
      !< Return true if a list given has an entry for each dimension of the dataset.
      integer(I8P), intent(in), optional :: list(:)  !< The list.
      character(*), intent(in)           :: name     !< Its name.
      logical                            :: has_rank !< It has.

      has_rank = .true.
      if (.not.present(list)) return
      if (size(list) == r) return
      has_rank = .false.
      call error%set(HDF5_ERROR_ARGUMENT, name//' has '//text_of(size(list, kind=I8P))//' entries for a dataset of rank '// &
                     text_of(int(r, I8P)))
      endfunction has_rank
   endsubroutine box_of
endmodule hdfor_selection

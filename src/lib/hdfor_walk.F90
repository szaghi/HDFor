!< HDFor, a walk through the metadata of a file being read.
module hdfor_walk
!< HDFor, a walk through the metadata of a file being read.
!<
!< `walk_metadata` reads, once each, the structures of every object a file holds from its root group on: the headers, the links
!< of the groups, the attributes and the indexes of the chunks of the datasets; not the data. It reads what the reads of any
!< object would read before its data: rank 0 walks a file opened by all the ranks (`hdfor_mpi`), with the store noting what it
!< reads, and shares that with the others. An object found again by another link is not walked twice; a damaged object ends
!< the walk there, with no error: the reads of the object, later, give it.
use hdfor_bytes, only : UNDEFINED_ADDRESS
use hdfor_chunk, only : chunk_list, list_chunks
use hdfor_context, only : hdf5_context
use hdfor_dataset, only : attribute_names, attribute_source, data_source, dataset_source, CHUNKED
use hdfor_error, only : hdf5_error
use hdfor_group, only : group_link, group_links, is_group, LINK_HARD
use hdfor_header, only : object_header, read_header, MESSAGE_LAYOUT
use penf, only : I4P, I8P
implicit none
private
public :: walk_metadata

type :: address_set
   !< A set of addresses, by open addressing.
   integer(I8P), allocatable :: slot(:)      !< The addresses; UNDEFINED_ADDRESS where none.
   integer(I8P)              :: n = 0_I8P    !< Addresses held.
endtype address_set
contains
   subroutine walk_metadata(context)
   !< Read the metadata of every object of a file, from its root group on. Errors end the walk, silently.
   type(hdf5_context), intent(inout) :: context !< The file, its superblock read.
   type(address_set)                 :: seen    !< The objects walked.
   type(hdf5_error)                  :: error   !< The error of the walk, dropped.

   if (context%root == UNDEFINED_ADDRESS) return
   allocate(seen%slot(0:1023))
   seen%slot = UNDEFINED_ADDRESS
   call walk_object(context, context%root, seen, error)
   endsubroutine walk_metadata

   recursive subroutine walk_object(context, address, seen, error)
   !< Read the metadata of an object, and of what it holds if it is a group.
   type(hdf5_context), intent(inout) :: context  !< The file.
   integer(I8P),       intent(in)    :: address  !< Address of its header.
   type(address_set),  intent(inout) :: seen     !< The objects walked.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   type(object_header)               :: header   !< Its header.
   type(group_link), allocatable     :: links(:) !< The links of a group.
   type(data_source)                 :: source   !< The data of a dataset, or of an attribute.
   type(chunk_list)                  :: list     !< The chunks of a dataset.
   character(:), allocatable         :: names(:) !< Names of the attributes.
   integer(I8P)                      :: k        !< Counter.

   if (error%failed() .or. address == UNDEFINED_ADDRESS) return
   if (.not.add(seen, address)) return ! walked already, through another link
   call read_header(context, address, header, error)
   if (error%failed()) return
   call attribute_names(context, header, names, error)
   if (error%failed()) return
   do k = 1_I8P, size(names, kind=I8P)
      call attribute_source(context, header, trim(names(k)), source, error)
      if (error%failed()) return
   enddo
   if (is_group(header)) then
      call group_links(context, header, links, error)
      if (error%failed()) return
      do k = 1_I8P, size(links, kind=I8P)
         if (links(k)%kind == LINK_HARD) call walk_object(context, links(k)%address, seen, error)
         if (error%failed()) return
      enddo
   elseif (header%find(MESSAGE_LAYOUT) > 0_I4P) then
      call dataset_source(context, header, source, error)
      if (error%failed()) return
      if (source%layout == CHUNKED) call list_chunks(context, source%chunks, source%shape%dims(1:source%shape%rank), &
                                                     source%element%n, list, error)
   endif
   endsubroutine walk_object

   function add(set, address) result(is_new)
   !< Add an address to a set; return false if it was there.
   type(address_set), intent(inout) :: set     !< The set.
   integer(I8P),      intent(in)    :: address !< The address.
   logical                          :: is_new  !< It was not there.
   integer(I8P), allocatable        :: old(:)  !< The slots before the set grows.
   integer(I8P)                     :: k       !< Counter.

   if (2_I8P * (set%n + 1_I8P) > size(set%slot, kind=I8P)) then ! half full: twice the room
      call move_alloc(from=set%slot, to=old)
      allocate(set%slot(0:2_I8P*size(old, kind=I8P)-1_I8P))
      set%slot = UNDEFINED_ADDRESS
      do k = lbound(old, 1, kind=I8P), ubound(old, 1, kind=I8P)
         if (old(k) /= UNDEFINED_ADDRESS) set%slot(free_slot(set, old(k))) = old(k)
      enddo
   endif
   k = free_slot(set, address)
   is_new = set%slot(k) /= address
   if (.not.is_new) return
   set%slot(k) = address
   set%n = set%n + 1_I8P
   endfunction add

   pure function free_slot(set, address) result(k)
   !< Return the slot of an address in a set: where it is, or the free one where it goes.
   type(address_set), intent(in) :: set     !< The set.
   integer(I8P),      intent(in) :: address !< The address.
   integer(I8P)                  :: k       !< The slot.

   k = modulo(ieor(ishft(address, -3), ishft(address, -17)), size(set%slot, kind=I8P))
   do while (set%slot(k) /= UNDEFINED_ADDRESS .and. set%slot(k) /= address)
      k = modulo(k + 1_I8P, size(set%slot, kind=I8P))
   enddo
   endfunction free_slot
endmodule hdfor_walk

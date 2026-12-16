!< HDFor, the B-trees: how names and chunks are found.
module hdfor_btree
!< HDFor, the B-trees: how names and chunks are found (HDF5 File Format Specification 3.0, section III.A).
!<
!< A version 2 B-tree keeps records sorted by a key; those of links and attributes are sorted by the hash of the name. A
!< version 1 B-tree keeps keys between its children: the groups of the old style and the chunks use it.
use hdfor_bytes, only : byte_cursor, UNDEFINED_ADDRESS
use hdfor_context, only : hdf5_context
use hdfor_error, only : hdf5_error, text_of, HDF5_ERROR_FORMAT, HDF5_ERROR_MEMORY
use penf, only : I1P, I4P, I8P
implicit none
private
public :: btree1_leaves
public :: btree1_node
public :: btree2_all
public :: btree2_open
public :: btree2_tree
public :: btree2_with_hash

integer(I4P), parameter :: DEPTH_MAX = 32_I4P !< Most levels of a B-tree.

type :: btree2_tree
   !< A version 2 B-tree.
   integer(I8P) :: address = UNDEFINED_ADDRESS !< Address of its header.
   integer(I8P) :: node_size = 0_I8P           !< Bytes of a node.
   integer(I8P) :: record = 0_I8P              !< Bytes of a record.
   integer(I4P) :: depth = 0_I4P               !< Levels above the leaves.
   integer(I8P) :: root = UNDEFINED_ADDRESS    !< Address of the first node.
   integer(I8P) :: root_records = 0_I8P        !< Its records.
   integer(I8P) :: records = 0_I8P             !< Records of the tree.
   integer(I4P) :: count_size = 0_I4P          !< Bytes of a node's number of records.
   integer(I4P) :: total_size(0:DEPTH_MAX) = 0_I4P !< Bytes of a subtree's number of records, by level.
endtype btree2_tree
contains
   ! version 1
   subroutine btree1_node(context, address, kind, key, level, cursor, used, error)
   !< Read a node of a version 1 B-tree: the cursor comes back at the first key.
   type(hdf5_context), intent(inout) :: context !< The file.
   integer(I8P),       intent(in)    :: address !< Address of the node.
   integer(I4P),       intent(in)    :: kind    !< 0 for groups, 1 for chunks.
   integer(I8P),       intent(in)    :: key     !< Bytes of a key.
   integer(I4P),       intent(inout) :: level   !< Level the node must have, or -1; its level.
   type(byte_cursor),  intent(out)   :: cursor  !< Reader of the keys and children.
   integer(I8P),       intent(out)   :: used    !< Children.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   integer(I8P)                      :: head    !< Bytes before the first key.
   integer(I8P)                      :: found   !< What the node is for.
   integer(I8P)                      :: at      !< Its level.
   logical                           :: is_tree !< It has the signature.

   used = 0_I8P
   head = 8_I8P + 2_I8P * context%osize
   call context%load(address, head, cursor, error)
   if (error%failed()) return
   is_tree = cursor%is_text('TREE')
   found = cursor%get(1)
   at = cursor%get(1)
   used = cursor%get(2)
   if (.not.is_tree .or. found /= kind .or. (level >= 0_I4P .and. at /= level) .or. at > DEPTH_MAX) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the B-tree node at address '//text_of(address), address)
      return
   endif
   level = int(at, I4P)
   call context%load(address, head + used * (key + context%osize) + key, cursor, error)
   cursor%at = head
   endsubroutine btree1_node

   recursive subroutine btree1_leaves(context, address, kind, key, level, children, n, error)
   !< Append to a list the children of the leaves of a version 1 B-tree, in order.
   type(hdf5_context),        intent(inout) :: context     !< The file.
   integer(I8P),              intent(in)    :: address     !< Address of the node.
   integer(I4P),              intent(in)    :: kind        !< 0 for groups, 1 for chunks.
   integer(I8P),              intent(in)    :: key         !< Bytes of a key.
   integer(I4P),              intent(in)    :: level       !< Level the node must have, or -1.
   integer(I8P), allocatable, intent(inout) :: children(:) !< The list.
   integer(I8P),              intent(inout) :: n           !< Its length.
   type(hdf5_error),          intent(inout) :: error       !< The error.
   type(byte_cursor)                        :: c           !< Reader of the node.
   integer(I8P), allocatable                :: below(:)    !< Children of this node.
   integer(I8P), allocatable                :: grown(:)    !< The longer list.
   integer(I8P)                             :: used        !< Their number.
   integer(I8P)                             :: i           !< Counter.
   integer(I4P)                             :: at          !< Level of the node.

   at = level
   call btree1_node(context, address, kind, key, at, c, used, error)
   if (error%failed()) return
   allocate(below(used))
   do i = 1_I8P, used
      call c%skip(key)
      below(i) = c%get_address(context%osize)
   enddo
   if (at > 0_I4P) then
      do i = 1_I8P, used
         call btree1_leaves(context, below(i), kind, key, at - 1_I4P, children, n, error)
         if (error%failed()) return
      enddo
      return
   endif
   if (.not.allocated(children)) allocate(children(max(64_I8P, used)))
   if (n + used > size(children, kind=I8P)) then
      if (n > context%n) then ! more children than bytes: the nodes form a loop
         call error%set(HDF5_ERROR_FORMAT, 'damaged file: the B-tree node at address '//text_of(address), address)
         return
      endif
      allocate(grown(2_I8P * (n + used)))
      grown(1:n) = children(1:n)
      call move_alloc(from=grown, to=children)
   endif
   children(n+1:n+used) = below
   n = n + used
   endsubroutine btree1_leaves

   ! version 2
   subroutine btree2_open(context, address, kind, record, tree, error)
   !< Read the header of a version 2 B-tree.
   type(hdf5_context), intent(inout) :: context !< The file.
   integer(I8P),       intent(in)    :: address !< Address of the header.
   integer(I4P),       intent(in)    :: kind    !< What its records must be.
   integer(I8P),       intent(in)    :: record  !< Bytes a record must have.
   type(btree2_tree),  intent(out)   :: tree    !< The tree.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   type(byte_cursor)                 :: c       !< Reader of the header.
   integer(I8P)                      :: n       !< Bytes of the header.
   integer(I8P)                      :: version !< Its version.
   integer(I8P)                      :: found   !< What its records are.
   integer(I8P)                      :: depth   !< Its levels.
   integer(I8P)                      :: pointer_ !< Bytes of a pointer to a node.
   integer(I8P)                      :: most    !< Most records of a node.
   integer(I8P)                      :: total   !< Most records of a subtree.
   integer(I4P)                      :: level   !< Counter.
   logical                           :: is_tree !< It has the signature.

   if (error%failed()) return
   tree%address = address
   n = 18_I8P + context%osize + context%lsize
   call context%load(address, n + 4_I8P, c, error)
   if (error%failed()) return
   is_tree = c%is_text('BTHD')
   if (.not.is_tree) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: no B-tree at address '//text_of(address), address)
      return
   endif
   call context%verify(c, n, 'B-tree', error)
   if (error%failed()) return
   version = c%get(1)
   found = c%get(1)
   tree%node_size = c%get(4)
   tree%record = c%get(2)
   depth = c%get(2)
   call c%skip(2_I8P)
   tree%root = c%get_address(context%osize)
   tree%root_records = c%get(2)
   tree%records = c%get(context%lsize)
   if (version /= 0_I8P .or. found /= kind .or. tree%record /= record .or. depth > DEPTH_MAX .or. &
       tree%node_size < 10_I8P + record .or. tree%records < 0_I8P) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the B-tree at address '//text_of(address), address)
      return
   endif
   tree%depth = int(depth, I4P)
   ! the numbers of records take as many bytes as the fullest node, or subtree, needs
   most = (tree%node_size - 10_I8P) / record
   total = most
   tree%count_size = bytes_for(most)
   tree%total_size(0) = 0_I4P
   do level = 1_I4P, tree%depth
      pointer_ = context%osize + tree%count_size + tree%total_size(level-1)
      most = (tree%node_size - 10_I8P - pointer_) / (record + pointer_)
      if (total > huge(1_I8P) / (most + 2_I8P)) then
         total = huge(1_I8P)
      else
         total = (most + 1_I8P) * total + most
      endif
      tree%total_size(level) = bytes_for(total)
   enddo
   endsubroutine btree2_open

   subroutine btree2_node(context, tree, address, level, n, cursor, error)
   !< Read a node of a version 2 B-tree: the cursor comes back at the first record.
   type(hdf5_context), intent(inout) :: context !< The file.
   type(btree2_tree),  intent(in)    :: tree    !< The tree.
   integer(I8P),       intent(in)    :: address !< Address of the node.
   integer(I4P),       intent(in)    :: level   !< Its level.
   integer(I8P),       intent(in)    :: n       !< Its records.
   type(byte_cursor),  intent(out)   :: cursor  !< Reader of the node.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   integer(I8P)                      :: bytes   !< Bytes in use.
   logical                           :: is_node !< It has the signature.

   bytes = 6_I8P + n * tree%record
   if (level > 0_I4P) bytes = bytes + (n + 1_I8P) * (context%osize + tree%count_size + tree%total_size(level-1))
   if (n < 0_I8P .or. bytes + 4_I8P > tree%node_size) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: a node of the B-tree at address '//text_of(tree%address), address)
      return
   endif
   call context%load(address, bytes + 4_I8P, cursor, error)
   if (error%failed()) return
   if (level > 0_I4P) then
      is_node = cursor%is_text('BTIN')
   else
      is_node = cursor%is_text('BTLF')
   endif
   if (.not.is_node) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: a node of the B-tree at address '//text_of(tree%address), address)
      return
   endif
   call context%verify(cursor, bytes, 'node of a B-tree', error)
   cursor%at = 6_I8P
   endsubroutine btree2_node

   subroutine btree2_all(context, tree, records, error)
   !< Return every record of a version 2 B-tree, in order.
   type(hdf5_context),        intent(inout) :: context      !< The file.
   type(btree2_tree),         intent(in)    :: tree         !< The tree.
   integer(I1P), allocatable, intent(out)   :: records(:,:) !< The records, [bytes, records].
   type(hdf5_error),          intent(inout) :: error        !< The error.
   integer(I8P)                             :: n            !< Records found.
   integer(I4P)                             :: stat         !< Status of the allocation.

   if (error%failed()) return
   if (tree%records > context%n / tree%record) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the B-tree at address '//text_of(tree%address), tree%address)
      return
   endif
   allocate(records(tree%record,tree%records), stat=stat)
   if (stat /= 0_I4P) then
      call error%set(HDF5_ERROR_MEMORY, 'no memory for the records of a B-tree', tree%address)
      return
   endif
   n = 0_I8P
   if (tree%records > 0_I8P) call node_records(context, tree, tree%root, tree%depth, tree%root_records, records, n, error)
   if (n /= tree%records) call error%set(HDF5_ERROR_FORMAT, 'damaged file: the B-tree at address '// &
                                         text_of(tree%address), tree%address)
   endsubroutine btree2_all

   recursive subroutine node_records(context, tree, address, level, n, records, done, error)
   !< Append the records of a node and of what is below it, in order.
   type(hdf5_context), intent(inout) :: context      !< The file.
   type(btree2_tree),  intent(in)    :: tree         !< The tree.
   integer(I8P),       intent(in)    :: address      !< Address of the node.
   integer(I4P),       intent(in)    :: level        !< Its level.
   integer(I8P),       intent(in)    :: n            !< Its records.
   integer(I1P),       intent(inout) :: records(:,:) !< The records.
   integer(I8P),       intent(inout) :: done         !< Records appended.
   type(hdf5_error),   intent(inout) :: error        !< The error.
   type(byte_cursor)                 :: c            !< Reader of the node.
   integer(I1P), allocatable         :: own(:,:)     !< Records of this node.
   integer(I8P), allocatable         :: below(:,:)   !< Address and records of each child.
   integer(I8P)                      :: i            !< Counter.

   call btree2_node(context, tree, address, level, n, c, error)
   if (error%failed()) return
   allocate(own(tree%record,n))
   do i = 1_I8P, n
      own(:,i) = c%b(c%at+1:c%at+tree%record)
      call c%skip(tree%record)
   enddo
   if (level > 0_I4P) then
      allocate(below(2,0:n))
      do i = 0_I8P, n
         below(1,i) = c%get_address(context%osize)
         below(2,i) = c%get(tree%count_size)
         call c%skip(int(tree%total_size(level-1), I8P))
      enddo
   endif
   do i = 0_I8P, n
      if (level > 0_I4P) then
         call node_records(context, tree, below(1,i), level - 1_I4P, below(2,i), records, done, error)
         if (error%failed()) return
      endif
      if (i == n) exit
      if (done >= size(records, dim=2, kind=I8P)) then
         call error%set(HDF5_ERROR_FORMAT, 'damaged file: the B-tree at address '//text_of(tree%address), address)
         return
      endif
      done = done + 1_I8P
      records(:,done) = own(:,i+1)
   enddo
   endsubroutine node_records

   subroutine btree2_with_hash(context, tree, hash, at, records, n, error)
   !< Return the records of a version 2 B-tree with a hash, which takes 4 bytes after the first `at`.
   type(hdf5_context),        intent(inout) :: context      !< The file.
   type(btree2_tree),         intent(in)    :: tree         !< The tree.
   integer(I8P),              intent(in)    :: hash         !< The hash.
   integer(I8P),              intent(in)    :: at           !< Bytes before the hash in a record.
   integer(I1P), allocatable, intent(out)   :: records(:,:) !< The records, [bytes, records], the first `n` in use.
   integer(I8P),              intent(out)   :: n            !< Records found.
   type(hdf5_error),          intent(inout) :: error        !< The error.

   n = 0_I8P
   allocate(records(tree%record,4))
   if (error%failed() .or. tree%records == 0_I8P) return
   call node_with_hash(context, tree, tree%root, tree%depth, tree%root_records, hash, at, records, n, error)
   endsubroutine btree2_with_hash

   recursive subroutine node_with_hash(context, tree, address, level, n_node, hash, at, records, n, error)
   !< Append the records with a hash of a node and of what is below it.
   type(hdf5_context),        intent(inout) :: context      !< The file.
   type(btree2_tree),         intent(in)    :: tree         !< The tree.
   integer(I8P),              intent(in)    :: address      !< Address of the node.
   integer(I4P),              intent(in)    :: level        !< Its level.
   integer(I8P),              intent(in)    :: n_node       !< Its records.
   integer(I8P),              intent(in)    :: hash         !< The hash.
   integer(I8P),              intent(in)    :: at           !< Bytes before the hash in a record.
   integer(I1P), allocatable, intent(inout) :: records(:,:) !< The records.
   integer(I8P),              intent(inout) :: n            !< Records found.
   type(hdf5_error),          intent(inout) :: error        !< The error.
   type(byte_cursor)                        :: c            !< Reader of the node.
   integer(I1P), allocatable                :: grown(:,:)   !< More records.
   integer(I8P), allocatable                :: below(:,:)   !< Address and records of the children to visit.
   integer(I8P)                             :: first        !< Records before those with the hash.
   integer(I8P)                             :: last         !< Records up to the last one with the hash.
   integer(I8P)                             :: high, middle !< Bounds of the search.
   integer(I8P)                             :: i            !< Counter.

   call btree2_node(context, tree, address, level, n_node, c, error)
   if (error%failed()) return
   first = 0_I8P
   high = n_node
   do while (first < high)
      middle = (first + high) / 2_I8P
      if (hash_of(middle + 1_I8P) < hash) then
         first = middle + 1_I8P
      else
         high = middle
      endif
   enddo
   last = first
   do while (last < n_node)
      if (hash_of(last + 1_I8P) /= hash) exit
      last = last + 1_I8P
   enddo
   do i = first + 1_I8P, last
      if (n == size(records, dim=2, kind=I8P)) then
         allocate(grown(tree%record,2_I8P*n))
         grown(:,1:n) = records(:,1:n)
         call move_alloc(from=grown, to=records)
      endif
      n = n + 1_I8P
      records(:,n) = c%b(6+(i-1)*tree%record+1:6+i*tree%record)
   enddo
   if (level == 0_I4P) return
   allocate(below(2,first:last))
   c%at = 6_I8P + n_node * tree%record + first * (context%osize + tree%count_size + tree%total_size(level-1))
   do i = first, last
      below(1,i) = c%get_address(context%osize)
      below(2,i) = c%get(tree%count_size)
      call c%skip(int(tree%total_size(level-1), I8P))
   enddo
   do i = first, last
      call node_with_hash(context, tree, below(1,i), level - 1_I4P, below(2,i), hash, at, records, n, error)
      if (error%failed()) return
   enddo
   contains
      function hash_of(i) result(h)
      !< Return the hash of a record of the node.
      integer(I8P), intent(in) :: i !< Index of the record.
      integer(I8P)             :: h !< Its hash.

      c%at = 6_I8P + (i - 1_I8P) * tree%record + at
      h = c%get(4)
      endfunction hash_of
   endsubroutine node_with_hash

   pure function bytes_for(n)
   !< Return the bytes that hold the numbers up to `n`.
   integer(I8P), intent(in) :: n         !< The largest number.
   integer(I4P)             :: bytes_for !< Bytes.

   bytes_for = (63_I4P - leadz(max(1_I8P, n))) / 8_I4P + 1_I4P
   endfunction bytes_for
endmodule hdfor_btree

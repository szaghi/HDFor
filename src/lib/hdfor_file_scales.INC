   ! HDFor, dimension scales (HDF5's H5DS model; netCDF-4's dimensions): which dataset gives the coordinates of a dimension
   !
   ! A scale is a dataset with the attributes CLASS ("DIMENSION_SCALE") and NAME; a dataset tells the scale of each dimension
   ! by its attribute DIMENSION_LIST: a sequence of references to objects for each dimension (the slowest first), empty for a
   ! dimension without one. The library also lists, in an attribute REFERENCE_LIST of the scale, the datasets it is attached
   ! to: HDFor reads the scales by DIMENSION_LIST, and writes REFERENCE_LIST too in a file of one rank (the library's
   ! H5DSis_attached needs it; h5py's `dims` and netCDF do not).
   subroutine scales(self, path, list, error)
   !< Return the path of the scale of each dimension of a dataset, the fastest first; blank for a dimension without one, and for
   !< every dimension of a dataset without DIMENSION_LIST.
   class(hdf5_file),          intent(inout)         :: self    !< The file.
   character(*),              intent(in)            :: path    !< Path of the dataset.
   character(:), allocatable, intent(out)           :: list(:) !< Paths of the scales.
   type(hdf5_error),          intent(out), optional :: error   !< The error.
   type(hdf5_error)                                 :: failure !< The error, local var.
   type(data_source)                                :: source  !< The attribute DIMENSION_LIST.
   type(global_heap)                                :: heap    !< The last collection read.
   integer(I1P), allocatable                        :: bytes(:) !< Its elements.
   integer(I1P), allocatable                        :: blob(:) !< An object of the heap: the references of a dimension.
   integer(I8P), allocatable                        :: dims(:) !< Dimensions of the dataset.
   integer(I8P), allocatable                        :: addresses(:) !< Addresses of the objects of the file.
   character(:), allocatable                        :: paths(:)     !< Their paths.
   character(1024), allocatable                     :: found(:)     !< The scales, slowest first (of a fixed length: `found = ''`
                                                                    !< on a deferred length reallocates it to 0, as ifx does).
   integer(I8P)                                     :: collection, index, count_, address !< Of an element.
   integer(I8P)                                     :: rank, width, k, q, o !< Counters and sizes.
   integer(I4P)                                     :: longest !< Longest path.

   call self%dims(path, dims, failure)
   rank = 0_I8P
   if (allocated(dims)) rank = size(dims, kind=I8P)
   allocate(found(rank))
   found = ''
   if (.not.failure%failed()) then
      if (len_trim(self%kind_of(path, attribute='DIMENSION_LIST')) > 0) then
         call self%prepare(path, '', -1_I4P, source, failure, 'DIMENSION_LIST')
         if (.not.failure%failed()) then
            o = self%context%osize
            width = source%element%n
            if ((trim(source%element%name) /= 'sequence' .and. trim(source%element%name) /= 'variable-length') .or. &
                width /= 8_I8P + o .or. source%shape%n /= rank) &
               call failure%set(HDF5_ERROR_FORMAT, trim(path)//': an attribute DIMENSION_LIST that is not a sequence of '// &
                                'references for each dimension')
         endif
         if (.not.failure%failed()) call source_bytes(self%context, source, bytes, failure)
         if (.not.failure%failed()) call object_map(self, addresses, paths, failure)
         do k = 1_I8P, rank
            if (failure%failed()) exit
            count_ = little(bytes((k-1_I8P)*width+1:(k-1_I8P)*width+4_I8P))
            collection = little(bytes((k-1_I8P)*width+5_I8P:(k-1_I8P)*width+4_I8P+o))
            index = little(bytes((k-1_I8P)*width+5_I8P+o:k*width))
            if (count_ == 0_I8P .or. collection == 0_I8P .or. collection == UNDEFINED_ADDRESS) cycle
            call heap_bytes(self%context, heap, collection, index, blob, failure)
            if (failure%failed()) exit
            if (size(blob, kind=I8P) < o) then
               call failure%set(HDF5_ERROR_FORMAT, trim(path)//': a reference of DIMENSION_LIST too short')
               exit
            endif
            address = little(blob(1:o)) ! the first scale of the dimension
            do q = 1_I8P, size(addresses, kind=I8P)
               if (addresses(q) == address) then
                  found(k) = trim(paths(q))
                  exit
               endif
            enddo
         enddo
      endif
   endif
   longest = 0_I4P
   do k = 1_I8P, rank
      longest = max(longest, len_trim(found(k)))
   enddo
   allocate(character(longest) :: list(rank))
   do k = 1_I8P, rank
      list(k) = found(rank + 1_I8P - k) ! the fastest first, as `dims`
   enddo
   call conclude(failure, error)
   contains
      pure function little(b) result(v)
      !< Return a number, little-endian.
      integer(I1P), intent(in) :: b(:) !< Its bytes.
      integer(I8P)             :: v    !< The number.
      integer                  :: p    !< Counter.

      v = 0_I8P
      do p = size(b), 1, -1
         v = ior(ishft(v, 8), iand(int(b(p), I8P), 255_I8P))
      enddo
      endfunction little
   endsubroutine scales

   subroutine set_scale(self, path, error, name)
   !< Make a dataset of rank 1, written or declared before, a dimension scale: its attributes CLASS ("DIMENSION_SCALE") and
   !< NAME (`name`, else the last part of its path), as HDF5's H5DSset_scale writes them.
   class(hdf5_file), intent(inout)         :: self    !< The file.
   character(*),     intent(in)            :: path    !< Path of the dataset.
   type(hdf5_error), intent(out), optional :: error   !< The error.
   character(*),     intent(in),  optional :: name    !< Name of the scale.
   type(hdf5_error)                        :: failure !< The error, local var.
   integer(I8P), allocatable               :: dims(:) !< Its dimensions.
   character(:), allocatable               :: name_   !< Name of the scale, local var.

   call check_writing(self, failure, path)
   if (.not.failure%failed()) call self%dims(path, dims, failure)
   if (.not.failure%failed()) then
      if (size(dims) /= 1) call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': a scale has rank 1, not '// &
                                             text_of(size(dims, kind=I8P)))
   endif
   if (present(name)) then
      name_ = trim(name)
   else
      name_ = path(index(path, '/', back=.true.)+1:)
   endif
   if (.not.failure%failed()) call put_text_attribute(self, path, 'CLASS', 'DIMENSION_SCALE', failure)
   if (.not.failure%failed()) call put_text_attribute(self, path, 'NAME', name_, failure)
   call conclude(failure, error)
   endsubroutine set_scale

   subroutine attach_scales(self, path, list, error)
   !< Give the dimensions of a dataset their scales: the path of the scale of each dimension, the fastest first, as `dims`;
   !< blank for a dimension without one. The dataset and the scales are written or declared before, in this file; the scales
   !< are made so by `set_scale`. Written once for a dataset: its attribute DIMENSION_LIST; in a file of one rank each scale also
   !< lists the dataset in its REFERENCE_LIST, as H5DSattach_scale does (at most 4000 datasets for a scale: one message).
   class(hdf5_file), intent(inout)         :: self    !< The file.
   character(*),     intent(in)            :: path    !< Path of the dataset.
   character(*),     intent(in)            :: list(:) !< Paths of the scales.
   type(hdf5_error), intent(out), optional :: error   !< The error.
   type(hdf5_error)                        :: failure !< The error, local var.
   type(element_type)                      :: element !< A sequence of references.
   type(data_shape)                        :: shape_  !< One for each dimension.
   integer(I8P), allocatable               :: dims(:) !< Dimensions of the dataset.
   integer(I8P), allocatable               :: sizes(:) !< Bytes of each object of the heap.
   integer(I8P), allocatable               :: places(:) !< Where each is.
   integer(I1P), allocatable               :: data(:)  !< Their bytes, the references written at every flush.
   integer(I1P), allocatable               :: bytes(:) !< The elements of the attribute.
   integer(I8P)                            :: rank, k  !< Rank, counter.
   integer(I8P)                            :: o        !< Bytes of an address.
   logical                                 :: is_listed !< The scales list their datasets (one rank).
   integer(I8P), parameter                 :: ENTRIES_MAX = 4000_I8P !< Most datasets of a scale: REFERENCE_LIST in one message.

   call check_writing(self, failure, path)
   if (.not.failure%failed()) call self%dims(path, dims, failure)
   if (.not.failure%failed()) then
      rank = size(dims, kind=I8P)
      if (size(list, kind=I8P) /= rank) call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': '// &
         text_of(size(list, kind=I8P))//' scales for '//text_of(rank)//' dimensions')
   endif
   do k = 1_I8P, size(list, kind=I8P)
      if (failure%failed()) exit
      if (len_trim(list(k)) == 0) cycle
      call check_target(self, list(k), failure)
      if (.not.failure%failed()) then
         if (len_trim(self%kind_of(trim(list(k)), attribute='CLASS')) == 0) call failure%set(HDF5_ERROR_ARGUMENT, trim(list(k))// &
            ' is not a scale: set_scale makes it one')
      endif
   enddo
   is_listed = .false.
   if (.not.failure%failed()) is_listed = self%writer%store%ranks() == 1_I4P
   if (is_listed) then
      do k = 1_I8P, size(list, kind=I8P)
         if (failure%failed()) exit
         if (len_trim(list(k)) == 0) cycle
         call check_writing(self, failure, trim(list(k)), attribute='REFERENCE_LIST') ! a scale there before: its attributes
         if (.not.failure%failed()) call keep_listed(trim(list(k)))
         if (.not.failure%failed() .and. self%writer%scale_entries(trim(list(k))) + 1_I8P > ENTRIES_MAX) &
            call failure%set(HDF5_ERROR_ARGUMENT, trim(list(k))//': a scale of more than '//text_of(ENTRIES_MAX)//' datasets')
      enddo
   endif
   if (failure%failed()) then
      call conclude(failure, error)
      return
   endif
   o = self%context%osize
   allocate(sizes(rank), places(rank), data(o * count(len_trim(list) > 0)))
   data = 0_I1P
   do k = 1_I8P, rank ! the slowest first, as the library lists them
      sizes(k) = merge(o, 0_I8P, len_trim(list(rank + 1_I8P - k)) > 0)
   enddo
   if (size(data) == 0) then
      allocate(bytes(16_I8P * rank))
      bytes = 0_I1P
   else
      call self%writer%put_objects(data, sizes, sizes / max(o, 1_I8P), bytes, failure, places)
   endif
   if (.not.failure%failed()) then
      element%name = 'variable-length'
      element%n = 8_I8P + o
      element%is_known = .false.
      allocate(element%message(16))
      element%message = to_bytes([25_I8P, 0_I8P, 0_I8P, 0_I8P, 8_I8P + o, 0_I8P, 0_I8P, 0_I8P, & ! a sequence, of 16 bytes
                                  23_I8P, 0_I8P, 0_I8P, 0_I8P, o, 0_I8P, 0_I8P, 0_I8P])        ! of references to objects
      shape_ = shape_of([rank])
      call self%writer%add_attribute(path, 'DIMENSION_LIST', element, shape_, bytes, failure)
   endif
   if (.not.failure%failed()) then
      do k = 1_I8P, rank
         if (sizes(k) > 0_I8P) call self%writer%add_fixup(places(k), trim(list(rank + 1_I8P - k)))
      enddo
   endif
   if (.not.failure%failed() .and. is_listed) then
      do k = 1_I8P, rank ! list(k), the fastest first; the library counts the slowest 0
         if (len_trim(list(k)) > 0) call self%writer%add_scale_entry(trim(list(k)), trim(path), rank - k)
      enddo
   endif
   call conclude(failure, error)
   contains
      subroutine keep_listed(scale)
      !< Keep the entries of the REFERENCE_LIST of a scale there before, the first time it is attached: by the path of each
      !< dataset, else by its address.
      character(*), intent(in)  :: scale     !< Path of the scale.
      type(data_source)         :: source    !< The attribute.
      integer(I1P), allocatable :: entries(:) !< Its bytes.
      integer(I8P), allocatable :: addresses(:) !< Addresses of the objects of the file.
      character(:), allocatable :: paths(:)  !< Their paths.
      integer(I8P)              :: address, dim, e, q !< An entry, counters.
      integer(I4P)              :: i         !< The scale.
      logical                   :: is_named  !< A path names its dataset.

      if (.not.self%is_changing .or. self%writer%scale_entries(scale) > 0_I8P) return
      i = self%writer%find(scale)
      if (i == 0_I4P) return
      if (.not.self%writer%nodes(i)%is_kept) return
      if (index(self%writer%nodes(i)%attribute_names, achar(0)//'REFERENCE_LIST'//achar(0)) == 0) return
      call self%prepare(scale, '', -1_I4P, source, failure, 'REFERENCE_LIST')
      if (failure%failed()) return
      if (trim(source%element%name) /= 'compound' .or. source%element%n < 12_I8P) then
         call failure%set(HDF5_ERROR_UNSUPPORTED, scale//': a REFERENCE_LIST that is not a list of a reference and a dimension')
         return
      endif
      call source_bytes(self%context, source, entries, failure)
      if (.not.failure%failed()) call object_map(self, addresses, paths, failure)
      if (failure%failed()) return
      do e = 0_I8P, source%shape%n - 1_I8P
         address = number(entries(e*source%element%n+1:e*source%element%n+self%context%osize)) ! the reference, then the
         dim = number(entries(e*source%element%n+8_I8P+1:e*source%element%n+8_I8P+4))            ! dimension at 8, as written
         is_named = .false.
         do q = 1_I8P, size(addresses, kind=I8P)
            if (addresses(q) == address) then
               if (self%writer%find(trim(paths(q))) == 0_I4P) call check_writing(self, failure, trim(paths(q))) ! its groups read
               if (failure%failed()) return
               call self%writer%add_scale_entry(scale, trim(paths(q)), dim)
               is_named = .true.
               exit
            endif
         enddo
         if (.not.is_named) call self%writer%add_scale_entry(scale, '', dim, address)
      enddo
      endsubroutine keep_listed

      pure function number(b) result(v)
      !< Return a number, little-endian.
      integer(I1P), intent(in) :: b(:) !< Its bytes.
      integer(I8P)             :: v    !< The number.
      integer                  :: p    !< Counter.

      v = 0_I8P
      do p = size(b), 1, -1
         v = ior(ishft(v, 8), iand(int(b(p), I8P), 255_I8P))
      enddo
      endfunction number
   endsubroutine attach_scales

   subroutine put_text_attribute(self, path, name, text, error)
   !< Write an attribute of text, null-terminated, its length that of the text and the null (as the library's H5DS writes CLASS
   !< and NAME).
   class(hdf5_file), intent(inout) :: self    !< The file.
   character(*),     intent(in)    :: path    !< Path of the object.
   character(*),     intent(in)    :: name    !< Name of the attribute.
   character(*),     intent(in)    :: text    !< The text.
   type(hdf5_error), intent(inout) :: error   !< The error.
   type(element_type)              :: element !< Text of fixed length.
   integer(I1P), allocatable       :: bytes(:) !< Its bytes.
   integer(I8P)                    :: n, k    !< Bytes, counter.

   n = len(text, kind=I8P) + 1_I8P
   element%name = 'text'
   element%n = n
   allocate(element%message(8))
   element%message = to_bytes([19_I8P, 0_I8P, 0_I8P, 0_I8P, ibits(n, 0, 8), ibits(n, 8, 8), ibits(n, 16, 8), ibits(n, 24, 8)])
   allocate(bytes(n))
   do k = 1_I8P, n - 1_I8P
      bytes(k) = int(ichar(text(k:k)) - merge(256, 0, ichar(text(k:k)) > 127), I1P)
   enddo
   bytes(n) = 0_I1P
   call self%writer%add_attribute(path, name, element, shape_of([integer(I8P) ::]), bytes, error)
   endsubroutine put_text_attribute

   pure function to_bytes(v) result(b)
   !< Return integers of 0 to 255 as bytes.
   integer(I8P), intent(in) :: v(:)        !< The integers.
   integer(I1P)             :: b(size(v))  !< The bytes.
   integer                  :: k           !< Counter.

   do k = 1, size(v)
      b(k) = int(v(k) - merge(256_I8P, 0_I8P, v(k) > 127_I8P), I1P)
   enddo
   endfunction to_bytes

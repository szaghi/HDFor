   ! HDFor, the data of a dataset kept elsewhere: in other files, raw (external storage), or as parts of other datasets
   ! (a virtual dataset). Read, they are made in memory, whole, and the dataset is then read as one held in its header.
   subroutine assemble_source(context, filename, source, error)
   !< Make in memory the data of a dataset in other files, or virtual, of a file read by the modules of the library (the
   !< tools), as `read` does.
   type(hdf5_context), intent(inout) :: context  !< The file.
   character(*),       intent(in)    :: filename !< Its name.
   type(data_source),  intent(inout) :: source   !< The dataset.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   type(hdf5_file)                   :: f        !< The file, around its context.

   if (.not.(allocated(source%virtual) .or. allocated(source%external_names))) return
   call move_alloc(from=context%store, to=f%context%store)
   f%context%root = context%root
   f%context%osize = context%osize
   f%context%lsize = context%lsize
   f%context%base = context%base
   f%context%n = context%n
   f%filename = filename
   f%state = READING
   call assemble(f, source, error)
   call move_alloc(from=f%context%store, to=context%store)
   f%state = CLOSED
   endsubroutine assemble_source

   subroutine assemble(self, source, error)
   !< Make in memory the data of a dataset in other files, or virtual; then its layout is that of data in memory.
   class(hdf5_file),  intent(inout) :: self   !< The file.
   type(data_source), intent(inout) :: source !< The dataset.
   type(hdf5_error),  intent(inout) :: error  !< The error.
   integer(I8P)                     :: total  !< Bytes of the data.
   integer(I8P)                     :: k      !< Counter.

   total = source%shape%n * source%element%n
   if (total < 0_I8P .or. total > 2147483647_I8P) then
      call error%set(HDF5_ERROR_UNSUPPORTED, 'a dataset kept in other files or virtual, of more than 2 GB')
      return
   endif
   if (allocated(source%bytes)) deallocate(source%bytes)
   allocate(source%bytes(total))
   source%bytes = 0_I1P
   if (allocated(source%fill) .and. source%element%n > 0_I8P) then
      if (size(source%fill, kind=I8P) == source%element%n) then
         do k = 0_I8P, source%shape%n - 1_I8P
            source%bytes(k*source%element%n+1:(k+1)*source%element%n) = source%fill
         enddo
      endif
   endif
   if (allocated(source%external_names)) then
      call read_external_data(self, source, total, error)
   elseif (allocated(source%virtual)) then
      call read_virtual_data(self, source, error)
   endif
   source%layout = IN_MEMORY
   endsubroutine assemble

   function located(self, name) result(path)
   !< Return where a file named by another is: the name as it is if a file is there (absolute, or from the current directory),
   !< else in the directory of the file that names it; blank if neither.
   class(hdf5_file), intent(in) :: self !< The file that names it.
   character(*),     intent(in) :: name !< The name.
   character(:), allocatable    :: path !< Where it is.
   logical                      :: is_there !< A file is there.
   integer                      :: slash    !< Last slash of the name of this file.

   path = trim(name)
   inquire(file=path, exist=is_there)
   if (is_there) return
   path = ''
   if (.not.allocated(self%filename) .or. index(name, '/') == 1) return
   slash = index(self%filename, '/', back=.true.)
   if (slash == 0) return
   path = self%filename(1:slash)//trim(name)
   inquire(file=path, exist=is_there)
   if (.not.is_there) path = ''
   endfunction located

   subroutine read_external_data(self, source, total, error)
   !< Read the data of a dataset from its other files, one after the other, each from its byte as far as its size says.
   class(hdf5_file),  intent(inout) :: self   !< The file.
   type(data_source), intent(inout) :: source !< The dataset.
   integer(I8P),      intent(in)    :: total  !< Bytes of the data.
   type(hdf5_error),  intent(inout) :: error  !< The error.
   character(:), allocatable        :: path   !< Where a file is.
   integer(I8P)                     :: done   !< Bytes read.
   integer(I8P)                     :: m      !< Bytes from a file.
   integer(I8P)                     :: there  !< Bytes of a file.
   integer(I4P)                     :: unit, k, status !< Logical unit, counter, status.

   done = 0_I8P
   do k = 1_I4P, size(source%external_names)
      if (done >= total) exit
      m = total - done
      if (source%external_size(k) >= 0_I8P) m = min(m, source%external_size(k)) ! all bits set: as far as the data go
      path = located(self, source%external_names(k))
      if (len(path) == 0) then
         call error%set(HDF5_ERROR_OPEN, 'the data of a dataset are in a file not found: '//trim(source%external_names(k)))
         return
      endif
      inquire(file=path, size=there)
      open(newunit=unit, file=path, access='stream', form='unformatted', status='old', action='read', iostat=status)
      if (status /= 0) then
         call error%set(HDF5_ERROR_OPEN, 'cannot open '//path//', where the data of a dataset are')
         return
      endif
      if (source%external_offset(k) + m > there) then ! a file shorter than the data: the rest is the fill value
         m = max(0_I8P, there - source%external_offset(k))
      endif
      if (m > 0_I8P) read(unit, pos=source%external_offset(k) + 1_I8P, iostat=status) source%bytes(done+1:done+m)
      close(unit)
      if (status /= 0) then
         call error%set(HDF5_ERROR_IO, 'cannot read '//path//', where the data of a dataset are')
         return
      endif
      done = done + merge(source%external_size(k), m, source%external_size(k) >= 0_I8P .and. source%external_size(k) <= total)
   enddo
   endsubroutine read_external_data

   subroutine read_virtual_data(self, source, error)
   !< Do the mappings of a virtual dataset: each copies the elements of a selection of a source dataset (in this file, `.`, or
   !< in another) to those of a selection of the virtual one, in the order of their places (the slowest dimension first).
   class(hdf5_file),  intent(inout) :: self    !< The file.
   type(data_source), intent(inout) :: source  !< The virtual dataset.
   type(hdf5_error),  intent(inout) :: error   !< The error.
   type(byte_cursor)                :: c       !< Reader of the mappings.
   type(hdf5_region)                :: from, to !< The selections of a mapping.
   type(data_source)                :: origin  !< A source dataset.
   integer(I1P), allocatable, target :: blob(:) !< The mappings.
   integer(I1P), allocatable        :: bytes(:) !< The data of a source.
   integer(I8P), allocatable        :: places_from(:), places_to(:) !< The elements selected, in order.
   integer(I8P), allocatable        :: dims(:)  !< Dimensions of the source.
   character(:), allocatable        :: file, name !< Source file and dataset.
   integer(I8P)                     :: entries, k, e, w !< Counters, bytes of an element.

   blob = source%virtual
   c%b => blob
   c%n = size(blob, kind=I8P)
   if (c%get(1) /= 0_I8P) then
      call error%set(HDF5_ERROR_UNSUPPORTED, 'a virtual dataset of a version of its mappings other than 0')
      return
   endif
   entries = c%get(self%context%lsize)
   w = source%element%n
   do k = 1_I8P, entries
      file = until_null(c)
      name = until_null(c)
      from = hdf5_region()
      to = hdf5_region()
      call decode_selection(c, from, error)
      if (.not.error%failed()) call decode_selection(c, to, error)
      if (error%failed() .or. c%short) then
         if (.not.error%failed()) call error%set(HDF5_ERROR_FORMAT, 'damaged file: the mappings of a virtual dataset')
         return
      endif
      call source_data(self, file, name, origin, bytes, dims, error)
      if (error%failed()) return
      if (origin%element%n /= w) then
         call error%set(HDF5_ERROR_KIND, 'a virtual dataset whose source '//name//' has elements of another size')
         return
      endif
      call places(from, dims, places_from, error)
      if (.not.error%failed()) call places(to, source%shape%dims(1:source%shape%rank), places_to, error)
      if (error%failed()) return
      if (size(places_from) /= size(places_to)) then
         call error%set(HDF5_ERROR_FORMAT, 'a mapping of a virtual dataset whose two selections differ in size')
         return
      endif
      do e = 1_I8P, size(places_from, kind=I8P)
         source%bytes(places_to(e)*w+1:(places_to(e)+1)*w) = bytes(places_from(e)*w+1:(places_from(e)+1)*w)
      enddo
   enddo
   contains
      function until_null(cursor) result(text)
      !< Return the next text, up to and without its null; the cursor after the null.
      type(byte_cursor), intent(inout) :: cursor !< The cursor.
      character(:), allocatable        :: text   !< The text.
      integer(I8P)                     :: last   !< Bytes up to the null.

      last = cursor%at
      do while (last < cursor%n)
         if (cursor%b(last+1) == 0_I1P) exit
         last = last + 1_I8P
      enddo
      text = cursor%get_text(last - cursor%at)
      if (cursor%at < cursor%n) then
         cursor%at = cursor%at + 1_I8P
      else
         cursor%short = .true.
      endif
      endfunction until_null
   endsubroutine read_virtual_data

   subroutine source_data(self, file, name, origin, bytes, dims, error)
   !< Read whole a source dataset of a virtual one: in this file (`.`) or in another, found as other files are.
   class(hdf5_file),          intent(inout) :: self    !< The file.
   character(*),              intent(in)    :: file    !< Its file.
   character(*),              intent(in)    :: name    !< Its path.
   type(data_source),         intent(out)   :: origin  !< It.
   integer(I1P), allocatable, intent(out)   :: bytes(:) !< Its data.
   integer(I8P), allocatable, intent(out)   :: dims(:)  !< Its dimensions, the fastest first.
   type(hdf5_error),          intent(inout) :: error   !< The error.
   type(hdf5_context)                       :: other   !< Another file.
   type(object_header), target              :: header  !< Header of the source.
   character(:), allocatable                :: path    !< Where the other file is.
   integer(I8P)                             :: address !< Address of the header.

   if (file == '.') then
      call resolve(self%context, name, address, error)
      if (.not.error%failed()) call read_header(self%context, address, header, error)
      if (.not.error%failed()) call dataset_source(self%context, header, origin, error)
      if (.not.error%failed()) call refuse_nested
      if (.not.error%failed()) call source_bytes(self%context, origin, bytes, error)
   else
      path = located(self, file)
      if (len(path) == 0) then
         call error%set(HDF5_ERROR_OPEN, 'the source of a virtual dataset is in a file not found: '//file)
         return
      endif
      allocate(stream_store :: other%store)
      call other%store%open(path, error)
      if (.not.error%failed()) call read_superblock(other, error)
      if (.not.error%failed()) call resolve(other, name, address, error)
      if (.not.error%failed()) call read_header(other, address, header, error)
      if (.not.error%failed()) call dataset_source(other, header, origin, error)
      if (.not.error%failed()) call refuse_nested
      if (.not.error%failed()) call source_bytes(other, origin, bytes, error)
      call other%store%close(error)
   endif
   if (error%failed()) return
   dims = origin%shape%dims(1:origin%shape%rank)
   contains
      subroutine refuse_nested()
      !< A source that is itself virtual, or in other files, is refused: its data would be made again for each mapping.

      if (allocated(origin%virtual) .or. allocated(origin%external_names)) &
         call error%set(HDF5_ERROR_UNSUPPORTED, 'a virtual dataset whose source '//name//' is virtual or in other files')
      endsubroutine refuse_nested
   endsubroutine source_data

   subroutine places(region, dims, list, error)
   !< Return the places (from 0, the slowest dimension first, as the elements lie) of the elements of a selection, in order.
   type(hdf5_region),         intent(in)    :: region  !< The selection: its boxes, the fastest dimension first, from 1.
   integer(I8P),              intent(in)    :: dims(:) !< Dimensions of the dataset, the fastest first.
   integer(I8P), allocatable, intent(out)   :: list(:) !< The places.
   type(hdf5_error),          intent(inout) :: error   !< The error.
   logical, allocatable                     :: chosen(:) !< Each element: selected.
   integer(I8P)                             :: n, b, r, i, place, k !< Counters.
   integer(I8P)                             :: at(size(dims)) !< An element of a box, from 0.

   n = product(dims)
   r = size(dims, kind=I8P)
   allocate(chosen(0:n-1_I8P))
   chosen = region%is_all
   if (.not.region%is_all) then
      do b = 1_I8P, size(region%start, 2, kind=I8P)
         if (size(region%start, 1, kind=I8P) /= r) then
            call error%set(HDF5_ERROR_FORMAT, 'a selection of a virtual dataset of another rank than its dataset')
            return
         endif
         if (any(region%count(:,b) < 0_I8P) .or. any(region%start(:,b) < 1_I8P) .or. &
             any(region%start(:,b) - 1_I8P + region%count(:,b) > dims)) then
            call error%set(HDF5_ERROR_UNSUPPORTED, 'a selection of a virtual dataset beyond its dataset, or without limit')
            return
         endif
         if (any(region%count(:,b) == 0_I8P)) cycle
         at = 0_I8P
         do
            place = 0_I8P ! the fastest dimension first: the place is the sum of each coordinate times the elements before it
            do i = r, 1_I8P, -1_I8P
               place = place * dims(i) + region%start(i,b) - 1_I8P + at(i)
            enddo
            chosen(place) = .true.
            k = 1_I8P
            do ! the next element of the box, the fastest dimension first
               if (k > r) exit
               at(k) = at(k) + 1_I8P
               if (at(k) < region%count(k,b)) exit
               at(k) = 0_I8P
               k = k + 1_I8P
            enddo
            if (k > r) exit
         enddo
      enddo
   endif
   list = pack([(i, i=0_I8P, n - 1_I8P)], chosen)
   endsubroutine places

   subroutine open_outside(self, file, other, error)
   !< Open, to read it, the file an external link leads to, found as the other files of a file are: to answer there for a path
   !< through the link (`has`, `kind_of`, `names`, `attribute_names`). 8 external links at most on the way.
   class(hdf5_file), intent(in)    :: self  !< The file of the link.
   character(*),     intent(in)    :: file  !< The file it leads to.
   type(hdf5_file),  intent(inout) :: other !< That file, open.
   type(hdf5_error), intent(inout) :: error !< The error.
   character(:), allocatable       :: where !< Where it is.

   if (self%hops >= 8_I4P) then
      call error%set(HDF5_ERROR_NOT_FOUND, 'more than 8 external links on the way to '//file)
      return
   endif
   where = located(self, file)
   if (len(where) == 0) then
      call error%set(HDF5_ERROR_OPEN, 'an external link to a file not found: '//file)
      return
   endif
   call other%open(where, error)
   other%hops = self%hops + 1_I4P
   endsubroutine open_outside

   subroutine outside_source(self, file, path, source, error, attribute)
   !< Read whole, into memory, a dataset or an attribute that an external link leads to: in another file, found as the other
   !< files of a file are, through other external links on the way (8 at most).
   class(hdf5_file),  intent(inout)        :: self      !< The file of the link.
   character(*),      intent(in)           :: file      !< The file it leads to.
   character(*),      intent(in)           :: path      !< The path there.
   type(data_source), intent(out)          :: source    !< The data.
   type(hdf5_error),  intent(inout)        :: error     !< The error.
   character(*),      intent(in), optional :: attribute !< Name of the attribute.
   type(hdf5_context)                      :: other     !< The other file.
   type(object_header), target             :: header    !< Header of the object.
   integer(I1P), allocatable               :: bytes(:)  !< Its data.
   character(:), allocatable               :: here, there, next_file, next_path, where !< The way.
   integer(I8P)                            :: address   !< Address of the header.
   integer(I4P)                            :: hops      !< External links followed.

   here = file
   there = path
   do hops = 1_I4P, 8_I4P
      where = located(self, here)
      if (len(where) == 0) then
         call error%set(HDF5_ERROR_OPEN, 'an external link to a file not found: '//here)
         return
      endif
      allocate(stream_store :: other%store)
      call other%store%open(where, error)
      if (.not.error%failed()) call read_superblock(other, error)
      if (.not.error%failed()) call resolve(other, there, address, error, next_file, next_path)
      if (error%failed() .or. .not.allocated(next_file)) exit
      call other%store%close(error)
      deallocate(other%store)
      call other%forget
      here = next_file
      there = next_path
   enddo
   if (allocated(next_file) .and. .not.error%failed()) then
      call error%set(HDF5_ERROR_NOT_FOUND, 'more than 8 external links on the way to '//path)
   endif
   if (.not.error%failed()) call read_header(other, address, header, error)
   if (present(attribute)) then
      if (.not.error%failed()) call attribute_source(other, header, attribute, source, error)
   else
      if (.not.error%failed()) call dataset_source(other, header, source, error)
   endif
   if (.not.error%failed()) then
      if (source%element%is_variable .or. allocated(source%virtual) .or. allocated(source%external_names)) &
         call error%set(HDF5_ERROR_UNSUPPORTED, 'through an external link, text of variable length, a virtual dataset or '// &
                        'data in other files')
   endif
   if (.not.error%failed() .and. source%layout /= IN_MEMORY) then
      call source_bytes(other, source, bytes, error)
      if (.not.error%failed()) then
         call move_alloc(from=bytes, to=source%bytes)
         source%layout = IN_MEMORY
      endif
   endif
   if (allocated(other%store)) call other%store%close(error)
   endsubroutine outside_source

   ! HDFor, datasets whose data are elsewhere, written (szaghi/HDFor#4, 6.5): in another file, raw, as `H5Pset_external` keeps
   ! them (`write(path, x, external=name)`); made of parts of other datasets, of this file or of others (`virtual`). In a file
   ! of one rank.
   subroutine write_virtual(self, path, mold, dims, sources, places, error, files)
   !< Write a virtual dataset of the kind of `mold` and of dimensions `dims`: the box of each source (a dataset of this file, or
   !< of `files(k)`, and one box of it) is seen at the box of the same place in `places` (its path not used), with as many
   !< elements; what no source covers reads as the fill value (0). Sources need not be there when it is written: they are read
   !< when it is.
   class(hdf5_file),  intent(inout)        :: self       !< The file.
   character(*),      intent(in)           :: path       !< Path of the dataset.
   class(*),          intent(in)           :: mold       !< A number of the kind of its elements.
   integer(I8P),      intent(in)           :: dims(:)    !< Its dimensions, the fastest first.
   type(hdf5_region), intent(in)           :: sources(:) !< The source of each part: its dataset and its box there.
   type(hdf5_region), intent(in)           :: places(:)  !< Where each is seen: its box in this dataset.
   type(hdf5_error),  intent(out), optional :: error     !< The error.
   character(*),      intent(in), optional :: files(:)   !< The file of each source; blank or '.', this file.
   type(hdf5_error)                        :: failure    !< The error, local var.
   type(element_type)                      :: element    !< What an element is.
   type(byte_writer)                       :: blob       !< The mappings, as the global heap keeps them.
   type(byte_writer)                       :: layout     !< The layout message.
   type(byte_writer)                       :: extra      !< No other message.
   integer(I1P), allocatable               :: elements(:) !< The element of the global heap that leads to the mappings.
   integer(I8P)                            :: k          !< Counter.
   character(:), allocatable               :: file       !< The file of a source.

   call check_writing(self, failure, path)
   if (.not.failure%failed()) element = element_of(mold, path, failure)
   if (.not.failure%failed() .and. self%writer%store%ranks() > 1_I4P) call failure%set(HDF5_ERROR_UNSUPPORTED, trim(path)// &
      ': a virtual dataset in a file of several ranks')
   if (.not.failure%failed() .and. size(sources) /= size(places)) call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': '// &
      text_of(size(sources, kind=I8P))//' sources for '//text_of(size(places, kind=I8P))//' places')
   if (.not.failure%failed() .and. present(files)) then
      if (size(files) /= size(sources)) call failure%set(HDF5_ERROR_ARGUMENT, trim(path)//': '// &
         text_of(size(files, kind=I8P))//' files for '//text_of(size(sources, kind=I8P))//' sources')
   endif
   do k = 1_I8P, size(sources, kind=I8P)
      if (failure%failed()) exit
      call check_mapping(sources(k), places(k), k)
   enddo
   if (.not.failure%failed()) then
      call blob%put(0_I8P, 1)                                   ! version
      call blob%put(size(sources, kind=I8P), int(self%context%lsize))
      do k = 1_I8P, size(sources, kind=I8P)
         file = '.'
         if (present(files)) then
            if (len_trim(files(k)) > 0) file = trim(files(k))
         endif
         call blob%put_text(file//achar(0))
         call blob%put_text(trim(sources(k)%path)//achar(0))
         call encode_selection(blob, sources(k))
         call encode_selection(blob, places(k))
      enddo
      call blob%put(lookup3(blob%b(1:blob%n), blob%n), 4)
      call self%writer%put_objects(blob%b(1:blob%n), [blob%n], [blob%n], elements, failure)
   endif
   if (.not.failure%failed()) then
      call layout%put(4_I8P, 1)                    ! version 4
      call layout%put(3_I8P, 1)                    ! virtual
      call layout%put_bytes(elements(5:12), 8_I8P) ! the collection
      call layout%put_bytes(elements(13:16), 4_I8P) ! the index of the object
      call self%writer%add_elsewhere(path, element, shape_of(dims), layout, extra, failure)
   endif
   call conclude(failure, error)
   contains
      subroutine check_mapping(source, place, k)
      !< Check a source and its place: one box each, of as many elements, the place within the dataset.
      type(hdf5_region), intent(in) :: source, place !< The source, its place.
      integer(I8P),      intent(in) :: k             !< Which.
      character(:), allocatable     :: which         !< Its name in a message.

      which = trim(path)//': the mapping '//text_of(k)
      if (len_trim(source%path) == 0) then
         call failure%set(HDF5_ERROR_ARGUMENT, which//' has no source dataset')
      elseif (.not.allocated(source%start) .or. .not.allocated(source%count) .or. &
              .not.allocated(place%start) .or. .not.allocated(place%count)) then
         call failure%set(HDF5_ERROR_ARGUMENT, which//': a box of its source and of its place')
      elseif (size(source%start, 2) /= 1 .or. size(place%start, 2) /= 1) then
         call failure%set(HDF5_ERROR_ARGUMENT, which//': one box of its source and one of its place')
      elseif (size(place%start, 1) /= size(dims)) then
         call failure%set(HDF5_ERROR_ARGUMENT, which//': a place of rank '//text_of(size(place%start, 1, kind=I8P))// &
                          ' in a dataset of rank '//text_of(size(dims, kind=I8P)))
      elseif (any(place%start(:,1) < 1_I8P) .or. any(place%start(:,1) + place%count(:,1) - 1_I8P > dims)) then
         call failure%set(HDF5_ERROR_SHAPE, which//': a place beyond the dataset')
      elseif (product(source%count(:,1)) /= product(place%count(:,1))) then
         call failure%set(HDF5_ERROR_SHAPE, which//': '//text_of(product(source%count(:,1)))//' elements of its source for '//&
                          text_of(product(place%count(:,1)))//' of its place')
      endif
      endsubroutine check_mapping
   endsubroutine write_virtual

   subroutine external_data(self, path, mold, dims, bytes, file, error)
   !< Write a dataset whose data, raw, are in another file (created, or replaced), next to this one if its name is relative: as
   !< `H5Pset_external` keeps them, the name as given.
   class(hdf5_file), intent(inout) :: self     !< The file.
   character(*),     intent(in)    :: path     !< Path of the dataset.
   class(*),         intent(in)    :: mold     !< A number of the kind of its elements.
   integer(I8P),     intent(in)    :: dims(:)  !< Its dimensions, the fastest first.
   integer(I1P),     intent(in)    :: bytes(:) !< Its data, as they are in memory.
   character(*),     intent(in)    :: file     !< The other file.
   type(hdf5_error), intent(inout) :: error    !< The error.
   type(element_type)              :: element  !< What an element is.
   type(byte_writer)               :: heap     !< The heap of the name.
   type(byte_writer)               :: layout   !< The layout message.
   type(byte_writer)               :: extra    !< The list of the other files.
   character(:), allocatable       :: where    !< Where the other file goes.
   integer(I8P)                    :: at       !< Address of the heap.
   integer(I8P)                    :: segment  !< Bytes of its data.
   integer                         :: unit, ios !< Logical unit, status.

   element = element_of(mold, path, error)
   if (.not.error%failed() .and. self%writer%store%ranks() > 1_I4P) call error%set(HDF5_ERROR_UNSUPPORTED, trim(path)// &
      ': data in another file, in a file of several ranks')
   if (.not.error%failed() .and. .not.is_host_little()) call error%set(HDF5_ERROR_UNSUPPORTED, trim(path)// &
      ': data in another file, written raw: on a machine of the higher byte first')
   if (.not.error%failed() .and. len_trim(file) == 0) call error%set(HDF5_ERROR_ARGUMENT, trim(path)//': no other file')
   if (error%failed()) return
   where = trim(file)
   if (where(1:1) /= '/' .and. allocated(self%filename)) then
      if (index(self%filename, '/', back=.true.) > 0) where = self%filename(1:index(self%filename, '/', back=.true.))//where
   endif
   open(newunit=unit, file=where, access='stream', form='unformatted', status='replace', iostat=ios)
   if (ios == 0) write(unit, iostat=ios) bytes
   if (ios == 0) close(unit, iostat=ios)
   if (ios /= 0) then
      call error%set(HDF5_ERROR_IO, trim(path)//': the other file '//where//' cannot be written')
      return
   endif
   segment = 8_I8P + (len_trim(file, kind=I8P) + 1_I8P + 7_I8P) / 8_I8P * 8_I8P ! the name at 8: offset 0 is the empty name
   call heap%put_text('HEAP')
   call heap%put(0_I8P, 1)               ! version
   call heap%put(0_I8P, 3)
   call heap%put(segment, 8)             ! bytes of its data
   call heap%put(1_I8P, 8)               ! no free block (the library's H5HL_FREE_NULL)
   call heap%put(0_I8P, 8)               ! the address of its data, set below: right after
   call heap%pad(heap%n + 8_I8P)         ! the empty name, at 0
   call heap%put_text(trim(file)//achar(0))
   call heap%pad(32_I8P + segment)
   call self%writer%put_block(heap%b(1:heap%n), at, error)
   if (error%failed()) return
   call heap%patch(24_I8P, at + 32_I8P, 8) ! now that it is placed
   call self%writer%store%write_I1P(at, heap%b, heap%n, error)
   if (error%failed()) return
   call extra%put(int(MESSAGE_EXTERNAL, I8P), 1)
   call extra%put(4_I8P + 4_I8P + 8_I8P + 24_I8P, 2) ! its bytes: version, 3, slots, slots used, the heap, one slot
   call extra%put(1_I8P, 1)                         ! constant
   call extra%put(1_I8P, 1)                         ! version
   call extra%put(0_I8P, 3)
   call extra%put(1_I8P, 2)                         ! slots
   call extra%put(1_I8P, 2)                         ! in use
   call extra%put(at, 8)                            ! the heap of the names
   call extra%put(8_I8P, 8)                         ! the name, at 8 in it
   call extra%put(0_I8P, 8)                         ! from the first byte of the file
   call extra%put(size(bytes, kind=I8P), 8)         ! its bytes
   call layout%put(3_I8P, 1)                        ! version 3
   call layout%put(1_I8P, 1)                        ! contiguous, in no place of this file
   call layout%put(UNDEFINED_ADDRESS, 8)
   call layout%put(size(bytes, kind=I8P), 8)
   call self%writer%add_elsewhere(path, element, shape_of(dims), layout, extra, error)
   endsubroutine external_data

   function element_of(mold, path, error) result(element)
   !< Return what an element of the kind of a number is (of the six kinds HDFor writes).
   class(*),         intent(in)    :: mold    !< The number.
   character(*),     intent(in)    :: path    !< Path of the dataset, for a message.
   type(hdf5_error), intent(inout) :: error   !< The error.
   type(element_type)              :: element !< What an element is.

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
   class default
      call error%set(HDF5_ERROR_KIND, trim(path)//': a number of the kinds R8P, R4P, I8P, I4P, I2P or I1P')
   endselect
   endfunction element_of

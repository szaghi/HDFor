   ! HDFor, sequences of variable length (h5py's vlen_dtype), for each kind: read and written as their values one after the
   ! other and where each starts, as a ragged array is kept in compressed rows: sequence i is values(starts(i):starts(i+1)-1).
   subroutine read_sequences_I1P(self, path, values, starts, error, attribute, convert)
   !< Read sequences of variable length of numbers, kind I1P: their values one after the other, where each starts (n + 1 of
   !< them for n sequences, the last one after the end), the sequences in the order of Fortran.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   integer(I1P)             , allocatable, intent(inout) :: values(:) !< Their values; untouched if there is an error.
   integer(I8P), allocatable, intent(inout)         :: starts(:) !< Where each starts in values.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read them also into a narrower kind, or another class.
   type(data_source)                                :: numbers   !< The values, gathered.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   integer(I1P)             , allocatable              :: v(:)      !< The values, local var.
   integer(I8P), allocatable                        :: s(:)      !< Where each starts, local var.

   call sequence_source(self, path, 'I1P', numbers, s, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(v(numbers%shape%n))
      call converted_values_I1P(self%context, numbers, v, numbers%shape%n, failure)
   endif
   if (.not.failure%failed()) then
      call move_alloc(from=v, to=values)
      call move_alloc(from=s, to=starts)
   endif
   call conclude(failure, error)
   endsubroutine read_sequences_I1P

   subroutine write_sequences_I1P(self, path, values, starts, error, attribute)
   !< Write sequences of variable length of numbers, kind I1P: their values one after the other, and where each starts (n + 1
   !< of them for n sequences: the first 1, the last size(values) + 1); a dataset, or an attribute, of rank 1.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   integer(I1P)    , intent(in)            :: values(:) !< Their values.
   integer(I8P),     intent(in)            :: starts(:) !< Where each starts.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   type(hdf5_error)                        :: failure   !< The error, local var.
   type(element_type)                      :: base      !< What a number is.
   integer(I1P), allocatable               :: data(:)   !< The values, little-endian.
   integer(I1P)                            :: b(1)      !< The bytes of one.
   integer(I8P)                            :: i         !< Counter.

   base%name = 'I1P'
   base%n = 1_I8P
   allocate(data(1_I8P * size(values, kind=I8P)))
   do i = 1_I8P, size(values, kind=I8P)
      b = transfer(values(i), b)
      if (.not.is_host_little()) b = b(1:1:-1)
      data((i-1)*1+1:i*1) = b
   enddo
   call check_writing(self, failure, path, attribute)
   call write_sequences(self, path, base, data, starts, size(values, kind=I8P), failure, attribute)
   call conclude(failure, error)
   endsubroutine write_sequences_I1P

   subroutine read_sequences_I2P(self, path, values, starts, error, attribute, convert)
   !< Read sequences of variable length of numbers, kind I2P: their values one after the other, where each starts (n + 1 of
   !< them for n sequences, the last one after the end), the sequences in the order of Fortran.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   integer(I2P)             , allocatable, intent(inout) :: values(:) !< Their values; untouched if there is an error.
   integer(I8P), allocatable, intent(inout)         :: starts(:) !< Where each starts in values.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read them also into a narrower kind, or another class.
   type(data_source)                                :: numbers   !< The values, gathered.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   integer(I2P)             , allocatable              :: v(:)      !< The values, local var.
   integer(I8P), allocatable                        :: s(:)      !< Where each starts, local var.

   call sequence_source(self, path, 'I2P', numbers, s, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(v(numbers%shape%n))
      call converted_values_I2P(self%context, numbers, v, numbers%shape%n, failure)
   endif
   if (.not.failure%failed()) then
      call move_alloc(from=v, to=values)
      call move_alloc(from=s, to=starts)
   endif
   call conclude(failure, error)
   endsubroutine read_sequences_I2P

   subroutine write_sequences_I2P(self, path, values, starts, error, attribute)
   !< Write sequences of variable length of numbers, kind I2P: their values one after the other, and where each starts (n + 1
   !< of them for n sequences: the first 1, the last size(values) + 1); a dataset, or an attribute, of rank 1.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   integer(I2P)    , intent(in)            :: values(:) !< Their values.
   integer(I8P),     intent(in)            :: starts(:) !< Where each starts.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   type(hdf5_error)                        :: failure   !< The error, local var.
   type(element_type)                      :: base      !< What a number is.
   integer(I1P), allocatable               :: data(:)   !< The values, little-endian.
   integer(I1P)                            :: b(2)      !< The bytes of one.
   integer(I8P)                            :: i         !< Counter.

   base%name = 'I2P'
   base%n = 2_I8P
   allocate(data(2_I8P * size(values, kind=I8P)))
   do i = 1_I8P, size(values, kind=I8P)
      b = transfer(values(i), b)
      if (.not.is_host_little()) b = b(2:1:-1)
      data((i-1)*2+1:i*2) = b
   enddo
   call check_writing(self, failure, path, attribute)
   call write_sequences(self, path, base, data, starts, size(values, kind=I8P), failure, attribute)
   call conclude(failure, error)
   endsubroutine write_sequences_I2P

   subroutine read_sequences_I4P(self, path, values, starts, error, attribute, convert)
   !< Read sequences of variable length of numbers, kind I4P: their values one after the other, where each starts (n + 1 of
   !< them for n sequences, the last one after the end), the sequences in the order of Fortran.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   integer(I4P)             , allocatable, intent(inout) :: values(:) !< Their values; untouched if there is an error.
   integer(I8P), allocatable, intent(inout)         :: starts(:) !< Where each starts in values.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read them also into a narrower kind, or another class.
   type(data_source)                                :: numbers   !< The values, gathered.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   integer(I4P)             , allocatable              :: v(:)      !< The values, local var.
   integer(I8P), allocatable                        :: s(:)      !< Where each starts, local var.

   call sequence_source(self, path, 'I4P', numbers, s, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(v(numbers%shape%n))
      call converted_values_I4P(self%context, numbers, v, numbers%shape%n, failure)
   endif
   if (.not.failure%failed()) then
      call move_alloc(from=v, to=values)
      call move_alloc(from=s, to=starts)
   endif
   call conclude(failure, error)
   endsubroutine read_sequences_I4P

   subroutine write_sequences_I4P(self, path, values, starts, error, attribute)
   !< Write sequences of variable length of numbers, kind I4P: their values one after the other, and where each starts (n + 1
   !< of them for n sequences: the first 1, the last size(values) + 1); a dataset, or an attribute, of rank 1.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   integer(I4P)    , intent(in)            :: values(:) !< Their values.
   integer(I8P),     intent(in)            :: starts(:) !< Where each starts.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   type(hdf5_error)                        :: failure   !< The error, local var.
   type(element_type)                      :: base      !< What a number is.
   integer(I1P), allocatable               :: data(:)   !< The values, little-endian.
   integer(I1P)                            :: b(4)      !< The bytes of one.
   integer(I8P)                            :: i         !< Counter.

   base%name = 'I4P'
   base%n = 4_I8P
   allocate(data(4_I8P * size(values, kind=I8P)))
   do i = 1_I8P, size(values, kind=I8P)
      b = transfer(values(i), b)
      if (.not.is_host_little()) b = b(4:1:-1)
      data((i-1)*4+1:i*4) = b
   enddo
   call check_writing(self, failure, path, attribute)
   call write_sequences(self, path, base, data, starts, size(values, kind=I8P), failure, attribute)
   call conclude(failure, error)
   endsubroutine write_sequences_I4P

   subroutine read_sequences_I8P(self, path, values, starts, error, attribute, convert)
   !< Read sequences of variable length of numbers, kind I8P: their values one after the other, where each starts (n + 1 of
   !< them for n sequences, the last one after the end), the sequences in the order of Fortran.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   integer(I8P)             , allocatable, intent(inout) :: values(:) !< Their values; untouched if there is an error.
   integer(I8P), allocatable, intent(inout)         :: starts(:) !< Where each starts in values.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read them also into a narrower kind, or another class.
   type(data_source)                                :: numbers   !< The values, gathered.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   integer(I8P)             , allocatable              :: v(:)      !< The values, local var.
   integer(I8P), allocatable                        :: s(:)      !< Where each starts, local var.

   call sequence_source(self, path, 'I8P', numbers, s, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(v(numbers%shape%n))
      call converted_values_I8P(self%context, numbers, v, numbers%shape%n, failure)
   endif
   if (.not.failure%failed()) then
      call move_alloc(from=v, to=values)
      call move_alloc(from=s, to=starts)
   endif
   call conclude(failure, error)
   endsubroutine read_sequences_I8P

   subroutine write_sequences_I8P(self, path, values, starts, error, attribute)
   !< Write sequences of variable length of numbers, kind I8P: their values one after the other, and where each starts (n + 1
   !< of them for n sequences: the first 1, the last size(values) + 1); a dataset, or an attribute, of rank 1.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   integer(I8P)    , intent(in)            :: values(:) !< Their values.
   integer(I8P),     intent(in)            :: starts(:) !< Where each starts.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   type(hdf5_error)                        :: failure   !< The error, local var.
   type(element_type)                      :: base      !< What a number is.
   integer(I1P), allocatable               :: data(:)   !< The values, little-endian.
   integer(I1P)                            :: b(8)      !< The bytes of one.
   integer(I8P)                            :: i         !< Counter.

   base%name = 'I8P'
   base%n = 8_I8P
   allocate(data(8_I8P * size(values, kind=I8P)))
   do i = 1_I8P, size(values, kind=I8P)
      b = transfer(values(i), b)
      if (.not.is_host_little()) b = b(8:1:-1)
      data((i-1)*8+1:i*8) = b
   enddo
   call check_writing(self, failure, path, attribute)
   call write_sequences(self, path, base, data, starts, size(values, kind=I8P), failure, attribute)
   call conclude(failure, error)
   endsubroutine write_sequences_I8P

   subroutine read_sequences_R4P(self, path, values, starts, error, attribute, convert)
   !< Read sequences of variable length of numbers, kind R4P: their values one after the other, where each starts (n + 1 of
   !< them for n sequences, the last one after the end), the sequences in the order of Fortran.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   real(R4P)                , allocatable, intent(inout) :: values(:) !< Their values; untouched if there is an error.
   integer(I8P), allocatable, intent(inout)         :: starts(:) !< Where each starts in values.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read them also into a narrower kind, or another class.
   type(data_source)                                :: numbers   !< The values, gathered.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   real(R4P)                , allocatable              :: v(:)      !< The values, local var.
   integer(I8P), allocatable                        :: s(:)      !< Where each starts, local var.

   call sequence_source(self, path, 'R4P', numbers, s, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(v(numbers%shape%n))
      call converted_values_R4P(self%context, numbers, v, numbers%shape%n, failure)
   endif
   if (.not.failure%failed()) then
      call move_alloc(from=v, to=values)
      call move_alloc(from=s, to=starts)
   endif
   call conclude(failure, error)
   endsubroutine read_sequences_R4P

   subroutine write_sequences_R4P(self, path, values, starts, error, attribute)
   !< Write sequences of variable length of numbers, kind R4P: their values one after the other, and where each starts (n + 1
   !< of them for n sequences: the first 1, the last size(values) + 1); a dataset, or an attribute, of rank 1.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   real(R4P)       , intent(in)            :: values(:) !< Their values.
   integer(I8P),     intent(in)            :: starts(:) !< Where each starts.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   type(hdf5_error)                        :: failure   !< The error, local var.
   type(element_type)                      :: base      !< What a number is.
   integer(I1P), allocatable               :: data(:)   !< The values, little-endian.
   integer(I1P)                            :: b(4)      !< The bytes of one.
   integer(I8P)                            :: i         !< Counter.

   base%name = 'R4P'
   base%n = 4_I8P
   allocate(data(4_I8P * size(values, kind=I8P)))
   do i = 1_I8P, size(values, kind=I8P)
      b = transfer(values(i), b)
      if (.not.is_host_little()) b = b(4:1:-1)
      data((i-1)*4+1:i*4) = b
   enddo
   call check_writing(self, failure, path, attribute)
   call write_sequences(self, path, base, data, starts, size(values, kind=I8P), failure, attribute)
   call conclude(failure, error)
   endsubroutine write_sequences_R4P

   subroutine read_sequences_R8P(self, path, values, starts, error, attribute, convert)
   !< Read sequences of variable length of numbers, kind R8P: their values one after the other, where each starts (n + 1 of
   !< them for n sequences, the last one after the end), the sequences in the order of Fortran.
   class(hdf5_file),          intent(inout)         :: self      !< The file.
   character(*),              intent(in)            :: path      !< Path of the object.
   real(R8P)                , allocatable, intent(inout) :: values(:) !< Their values; untouched if there is an error.
   integer(I8P), allocatable, intent(inout)         :: starts(:) !< Where each starts in values.
   type(hdf5_error),          intent(out), optional :: error     !< The error.
   character(*),              intent(in),  optional :: attribute !< Name of the attribute to read in its place.
   logical,                   intent(in),  optional :: convert   !< Read them also into a narrower kind, or another class.
   type(data_source)                                :: numbers   !< The values, gathered.
   type(hdf5_error)                                 :: failure   !< The error, local var.
   real(R8P)                , allocatable              :: v(:)      !< The values, local var.
   integer(I8P), allocatable                        :: s(:)      !< Where each starts, local var.

   call sequence_source(self, path, 'R8P', numbers, s, failure, attribute, convert)
   if (.not.failure%failed()) then
      allocate(v(numbers%shape%n))
      call converted_values_R8P(self%context, numbers, v, numbers%shape%n, failure)
   endif
   if (.not.failure%failed()) then
      call move_alloc(from=v, to=values)
      call move_alloc(from=s, to=starts)
   endif
   call conclude(failure, error)
   endsubroutine read_sequences_R8P

   subroutine write_sequences_R8P(self, path, values, starts, error, attribute)
   !< Write sequences of variable length of numbers, kind R8P: their values one after the other, and where each starts (n + 1
   !< of them for n sequences: the first 1, the last size(values) + 1); a dataset, or an attribute, of rank 1.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   real(R8P)       , intent(in)            :: values(:) !< Their values.
   integer(I8P),     intent(in)            :: starts(:) !< Where each starts.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute to write in its place.
   type(hdf5_error)                        :: failure   !< The error, local var.
   type(element_type)                      :: base      !< What a number is.
   integer(I1P), allocatable               :: data(:)   !< The values, little-endian.
   integer(I1P)                            :: b(8)      !< The bytes of one.
   integer(I8P)                            :: i         !< Counter.

   base%name = 'R8P'
   base%n = 8_I8P
   allocate(data(8_I8P * size(values, kind=I8P)))
   do i = 1_I8P, size(values, kind=I8P)
      b = transfer(values(i), b)
      if (.not.is_host_little()) b = b(8:1:-1)
      data((i-1)*8+1:i*8) = b
   enddo
   call check_writing(self, failure, path, attribute)
   call write_sequences(self, path, base, data, starts, size(values, kind=I8P), failure, attribute)
   call conclude(failure, error)
   endsubroutine write_sequences_R8P

   subroutine sequence_source(self, path, kind_, numbers, starts, error, attribute, convert)
   !< Find sequences of variable length, gather their values from the global heap into one source of their base, and tell
   !< where each starts.
   class(hdf5_file),          intent(inout)        :: self      !< The file.
   character(*),              intent(in)           :: path      !< Path of the object.
   character(*),              intent(in)           :: kind_     !< Kind they are read into.
   type(data_source),         intent(out)          :: numbers   !< The values, in memory.
   integer(I8P), allocatable, intent(out)          :: starts(:) !< Where each starts.
   type(hdf5_error),          intent(inout)        :: error     !< The error.
   character(*),              intent(in), optional :: attribute !< Name of the attribute.
   logical,                   intent(in), optional :: convert   !< Read them also into a narrower kind, or another class.
   type(data_source)                               :: source    !< The sequences.
   type(element_type)                              :: base      !< What a number is.
   type(global_heap)                               :: heap      !< The last collection read.
   type(bytes_of), allocatable                     :: parts(:)  !< The bytes of each sequence.
   integer(I1P), allocatable                       :: bytes(:)  !< The elements.
   integer(I8P)                                    :: width     !< Bytes of an element.
   integer(I8P)                                    :: length    !< Numbers of a sequence.
   integer(I8P)                                    :: address   !< Its collection.
   integer(I8P)                                    :: index     !< Its object.
   integer(I8P)                                    :: total     !< Numbers of all.
   integer(I8P)                                    :: i         !< Counter.

   allocate(starts(0))
   call self%prepare(path, '', -1_I4P, source, error, attribute)
   if (error%failed()) return
   call sequence_base(source%element, base, error)
   if (error%failed()) then
      error%message = trim(path)//' is '//trim(error%message)
      return
   endif
   if (.not.is_readable_as(base%name, kind_, convert)) then
      call error%set(HDF5_ERROR_KIND, trim(path)//' is sequences of '//trim(base%name)//', not of '//kind_// &
                     kind_hint(base%name, kind_))
      return
   endif
   width = 4_I8P + self%context%osize + 4_I8P
   if (source%element%n /= width) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: sequences of variable length of '//text_of(source%element%n)//' bytes')
      return
   endif
   call source_bytes(self%context, source, bytes, error)
   if (error%failed()) return
   allocate(parts(source%shape%n))
   deallocate(starts)
   allocate(starts(source%shape%n + 1_I8P))
   total = 0_I8P
   do i = 1_I8P, source%shape%n
      starts(i) = total + 1_I8P
      length = number_of(bytes((i-1)*width+1:(i-1)*width+4))
      address = number_of(bytes((i-1)*width+5:(i-1)*width+4+self%context%osize))
      index = number_of(bytes((i-1)*width+5+self%context%osize:i*width))
      if (length == 0_I8P .or. address == 0_I8P .or. address == UNDEFINED_ADDRESS) then ! an empty sequence
         allocate(parts(i)%b(0))
         cycle
      endif
      call heap_bytes(self%context, heap, address, index, parts(i)%b, error)
      if (error%failed()) return
      if (size(parts(i)%b, kind=I8P) < length * base%n) then
         call error%set(HDF5_ERROR_FORMAT, 'damaged file: a sequence shorter than it tells', address)
         return
      endif
      parts(i)%b = parts(i)%b(1:length*base%n)
      total = total + length
   enddo
   starts(source%shape%n + 1_I8P) = total + 1_I8P
   numbers%element = base
   numbers%shape%rank = 1_I4P
   numbers%shape%dims(1) = total
   numbers%shape%most(1) = total
   numbers%shape%n = total
   allocate(numbers%bytes(total * base%n))
   do i = 1_I8P, source%shape%n
      numbers%bytes((starts(i)-1)*base%n+1:(starts(i+1)-1)*base%n) = parts(i)%b
   enddo
   contains
      pure function number_of(b) result(n)
      !< Return a number of the element, little-endian.
      integer(I1P), intent(in) :: b(:) !< Its bytes.
      integer(I8P)             :: n    !< The number.
      integer                  :: k    !< Counter.

      n = 0_I8P
      do k = size(b), 1, -1
         n = ior(ishft(n, 8), iand(int(b(k), I8P), 255_I8P))
      enddo
      if (size(b) == 8 .and. n == -1_I8P) n = UNDEFINED_ADDRESS
      endfunction number_of
   endsubroutine sequence_source

   subroutine write_sequences(self, path, base, data, starts, n, error, attribute)
   !< Write sequences of variable length: their values in the global heap, their elements a dataset or an attribute.
   class(hdf5_file),   intent(inout)        :: self      !< The file.
   character(*),       intent(in)           :: path      !< Path of the object.
   type(element_type), intent(in)           :: base      !< What a number is.
   integer(I1P),       intent(in)           :: data(:)   !< The values, little-endian.
   integer(I8P),       intent(in)           :: starts(:) !< Where each sequence starts.
   integer(I8P),       intent(in)           :: n         !< Values.
   type(hdf5_error),   intent(inout)        :: error     !< The error.
   character(*),       intent(in), optional :: attribute !< Name of the attribute.
   type(element_type)                       :: element   !< What an element is.
   type(byte_writer)                        :: w         !< Its datatype message.
   integer(I1P), allocatable                :: bytes(:)  !< The elements.
   integer(I8P)                             :: m         !< Sequences.

   if (error%failed()) return
   m = size(starts, kind=I8P) - 1_I8P
   if (m < 0_I8P) then
      call error%set(HDF5_ERROR_ARGUMENT, trim(path)//': starts has one more than the sequences, the first 1')
      return
   endif
   if (starts(1) /= 1_I8P .or. starts(m+1) /= n + 1_I8P .or. any(starts(2:m+1) < starts(1:m))) then
      call error%set(HDF5_ERROR_ARGUMENT, trim(path)//': starts must go from 1 to size(values) + 1, never back')
      return
   endif
   if (self%writer%store%ranks() > 1_I4P) then
      call error%set(HDF5_ERROR_STATE, trim(path)//': sequences are not written in a file written by several ranks')
      return
   endif
   call w%put(25_I8P, 1) ! version 1, class 9: variable length
   call w%put(0_I8P, 3)  ! a sequence
   call w%put(16_I8P, 4)
   call encode_type(w, base)
   element%name = 'sequence'
   element%n = 16_I8P
   element%is_known = .true.
   allocate(element%message(w%n)) ! allocated first: nvfortran 26.9 does not allocate a component on assignment here
   element%message = w%b(1:w%n)
   call self%writer%put_objects(data, (starts(2:m+1) - starts(1:m)) * base%n, starts(2:m+1) - starts(1:m), bytes, error)
   if (.not.error%failed()) call self%writer%write_elements(path, element, shape_of([m]), bytes, error, attribute)
   endsubroutine write_sequences

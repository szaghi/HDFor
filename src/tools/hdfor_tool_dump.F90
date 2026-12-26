!< HDFor tool: read every dataset of a file and write its bytes, for scripts/compare_h5py.py.
program hdfor_tool_dump
!< HDFor tool: read every dataset of a file and write its bytes, for scripts/compare_h5py.py.
!<
!< Usage: hdfor_tool_dump FILE OUTPUT [attributes]
!<
!< The bytes of each dataset go to OUTPUT, one dataset after the other, as they are in memory. A line of the standard output
!< tells each: kind, dimensions (C order), path; or `refused`, the message, path. A dataset is told as `read` gives it: the
!< numbers of an array element are its first dimensions (the last in C order), an enumeration is its integers. With `attributes` every attribute is read too,
!< and those that HDFor refuses are told. A dataset above 1 GB is refused by this tool, not by HDFor: scripts/fuzz.py runs it on
!< files that say anything.
use hdfor_context, only : hdf5_context
use hdfor_dataset, only : attribute_names, attribute_source, data_source, dataset_source, flatten_source, source_bytes, &
                          source_values_I1P, source_values_I2P, source_values_I4P, &
                          source_values_I8P, source_values_R4P, source_values_R8P
use hdfor_error, only : hdf5_error
use hdfor_file, only : assemble_source
use hdfor_group, only : is_group, link_names, resolve
use hdfor_header, only : object_header, read_header
use hdfor_store, only : stream_store
use hdfor_superblock, only : read_superblock
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
type(hdf5_context) :: context  !< The file.
type(stream_store) :: output   !< The bytes of the datasets.
type(hdf5_error)   :: error    !< The error.
character(1024)    :: argument !< An argument.
character(:), allocatable :: filename !< The file.
integer(I8P)       :: done = 0_I8P !< Bytes written.
logical            :: with_attributes !< Read the attributes too.
integer(I8P), allocatable :: visited(:) !< Addresses of the groups visited.

allocate(stream_store :: context%store)
call get_command_argument(1, argument)
filename = trim(argument)
call context%store%open(trim(argument), error)
if (.not.error%failed()) call read_superblock(context, error)
call get_command_argument(2, argument)
call output%create(trim(argument), error)
call get_command_argument(3, argument)
with_attributes = argument == 'attributes'
call stop_if_failed
visited = [context%root]
call visit('')
call output%close(error)
call stop_if_failed
contains
   subroutine stop_if_failed()
   !< Stop if there is an error.

   if (.not.error%failed()) return
   print '(A)', trim(error%message)
   error stop 1
   endsubroutine stop_if_failed

   recursive subroutine visit(path)
   !< Write the datasets of a group, and of those below it.
   character(*), intent(in)    :: path       !< Path of the group.
   type(object_header), target :: header     !< Header of an object.
   character(:), allocatable   :: names(:)   !< What the group holds.
   character(:), allocatable   :: below      !< Path of an object.
   type(data_source)           :: source     !< Data of a dataset.
   type(data_source)           :: stored     !< The same, as stored, before it is flattened.
   type(hdf5_error)            :: failure    !< The error.
   character(200)              :: dims       !< Dimensions.
   integer(I8P)                :: address    !< Address of an object.
   integer(I8P)                :: i          !< Counter.
   integer(I4P)                :: j          !< Counter.

   call resolve(context, path, address, error)
   call read_header(context, address, header, error)
   call stop_if_failed
   if (with_attributes) call read_attributes(header, path)
   call link_names(context, header, names, error)
   call stop_if_failed
   do i = 1_I8P, size(names, kind=I8P)
      below = path//'/'//trim(names(i))
      failure = hdf5_error()
      call resolve(context, below, address, failure)
      if (.not.failure%failed()) call read_header(context, address, header, failure)
      if (.not.failure%failed()) then
         if (is_group(header)) then
            if (is_new(address)) call visit(below) ! links can make a group hold itself
            cycle
         endif
         if (with_attributes) call read_attributes(header, below)
         call dataset_source(context, header, source, failure)
         if (.not.failure%failed()) call assemble_source(context, filename, source, failure) ! virtual, other files
         ! as `read` sees it: an array element's numbers as the first dimensions, an enumeration as its integers
         if (.not.failure%failed()) then
            stored = source
            call flatten_source(context, source, failure)
            if (failure%failed()) call check_stored(stored, failure) ! refused by name: its bytes read all the same
         endif
      endif
      if (.not.failure%failed()) call copy(source, failure)
      if (failure%failed()) then
         print '(A)', 'refused'//achar(9)//trim(failure%message)//achar(9)//below
      else
         dims = ''
         if (source%shape%is_null) dims = 'null'
         if (source%shape%rank > 0_I4P) write(dims, '(7(I0,1X))') (source%shape%dims(j), j=source%shape%rank, 1, -1)
         print '(A)', trim(source%element%name)//achar(9)//trim(dims)//achar(9)//below
      endif
   enddo
   endsubroutine visit

   subroutine check_stored(source, failure)
   !< Read the data of a dataset refused by name (an array of compounds...), as they are stored, so that the index of its
   !< chunks and their checksums are checked all the same (scripts/fuzz.py): damage found is told before the refusal.
   type(data_source), intent(in)    :: source  !< The data, as stored.
   type(hdf5_error),  intent(inout) :: failure !< The refusal; the damage, if any.
   type(hdf5_error)                 :: damage  !< What reading the bytes finds.
   integer(I1P), allocatable        :: bytes(:) !< The bytes.

   if (source%shape%n > 1000000000_I8P / max(source%element%n, 1_I8P) .and. &
       source%shape%n * source%element%n > 10_I8P * context%n) return ! too large for this tool, as in copy
   call source_bytes(context, source, bytes, damage)
   if (damage%failed()) failure = damage
   endsubroutine check_stored

   function is_new(address)
   !< Return true if a group was visited less than three times, and count this one: soft links lead to a group again.
   integer(I8P), intent(in) :: address !< Address of the group.
   logical                  :: is_new  !< It is to visit.

   is_new = count(visited == address) < 3
   if (is_new) visited = [visited, address]
   endfunction is_new

   subroutine read_attributes(header, path)
   !< Read the attributes of an object, and tell those refused.
   type(object_header), intent(in), target :: header   !< Header of the object.
   character(*),        intent(in)         :: path     !< Its path.
   character(:), allocatable               :: names(:) !< Names of the attributes.
   integer(I1P), allocatable               :: bytes(:) !< Data of one.
   type(data_source)                       :: source   !< What they are.
   type(hdf5_error)                        :: failure  !< The error.
   integer(I4P)                            :: i        !< Counter.

   call attribute_names(context, header, names, failure)
   if (failure%failed()) print '(A)', 'refused'//achar(9)//trim(failure%message)//achar(9)//path//' attributes'
   do i = 1, size(names)
      failure = hdf5_error()
      call attribute_source(context, header, trim(names(i)), source, failure)
      if (.not.failure%failed() .and. source%element%is_known) call source_bytes(context, source, bytes, failure)
      if (failure%failed()) print '(A)', 'refused'//achar(9)//trim(failure%message)//achar(9)//path//' '//trim(names(i))
   enddo
   endsubroutine read_attributes

   subroutine copy(source, failure)
   !< Read a dataset and append its bytes to the output.
   type(data_source), intent(in)    :: source  !< Its data.
   type(hdf5_error),  intent(inout) :: failure !< The error.
   integer(I1P), allocatable        :: i1(:)   !< Integers.
   integer(I2P), allocatable        :: i2(:)   !< Integers.
   integer(I4P), allocatable        :: i4(:)   !< Integers.
   integer(I8P), allocatable        :: i8(:)   !< Integers.
   real(R4P), allocatable           :: r4(:)   !< Reals.
   real(R8P), allocatable           :: r8(:)   !< Reals.
   integer(I8P)                     :: n       !< Elements.

   n = source%shape%n
   if (n > 1000000000_I8P / source%element%n .and. n * source%element%n > 10_I8P * context%n) then
      call failure%set(14_I4P, 'a dataset too large for this tool')
      return
   endif
   select case(trim(source%element%name))
   case('I1P')
      allocate(i1(n))
      call source_values_I1P(context, source, i1, n, failure)
      if (.not.failure%failed()) call output%write_I1P(done, i1, n, error)
   case('I2P')
      allocate(i2(n))
      call source_values_I2P(context, source, i2, n, failure)
      if (.not.failure%failed()) call output%write_I2P(done, i2, n, error)
   case('I4P')
      allocate(i4(n))
      call source_values_I4P(context, source, i4, n, failure)
      if (.not.failure%failed()) call output%write_I4P(done, i4, n, error)
   case('I8P')
      allocate(i8(n))
      call source_values_I8P(context, source, i8, n, failure)
      if (.not.failure%failed()) call output%write_I8P(done, i8, n, error)
   case('R4P')
      allocate(r4(n))
      call source_values_R4P(context, source, r4, n, failure)
      if (.not.failure%failed()) call output%write_R4P(done, r4, n, error)
   case('R8P')
      allocate(r8(n))
      call source_values_R8P(context, source, r8, n, failure)
      if (.not.failure%failed()) call output%write_R8P(done, r8, n, error)
   case('text')
      call source_bytes(context, source, i1, failure) ! read, but not compared: h5py trims it in its own way
      call failure%set(6_I4P, 'kind text')
   case default
      ! read as stored, whatever the kind, but not compared: the index of its chunks and their checksums are checked
      ! (scripts/fuzz.py)
      call source_bytes(context, source, i1, failure)
      if (.not.failure%failed()) call failure%set(6_I4P, 'kind '//trim(source%element%name))
   endselect
   if (.not.failure%failed()) done = done + n * source%element%n
   endsubroutine copy
endprogram hdfor_tool_dump

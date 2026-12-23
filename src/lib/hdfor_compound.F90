!< HDFor, tables: compound datasets written from one array per member.
module hdfor_compound
!< HDFor, tables: compound datasets written from one array per member (szaghi/HDFor#4, D7 option A).
!<
!< A table is made member by member, `call t%add(name, values)`, each the values of its rows: a number a row, an array a row
!< (the first dimension of a rank-2 array, a column a row), a text a row. `f%write(path, t)` writes it as a compound
!< dataset, or attribute, of version 3, its members packed in the order they were added; h5py reads it as a structured
!< array. Members are read back one at a time, `f%read(path, x, member=name)`.
use hdfor_bytes, only : byte_writer, is_host_little, to_i1p
use hdfor_datatype, only : element_type, encode_type
use hdfor_error, only : hdf5_error, text_of, HDF5_ERROR_ARGUMENT, HDF5_ERROR_EXISTS, HDF5_ERROR_SHAPE
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
private
public :: hdf5_table
public :: encode_table ! for hdfor_file only: hdfor does not export it

type :: table_column
   !< A member of a table.
   character(:), allocatable :: name           !< Its name.
   type(element_type)        :: element        !< What one of its numbers, or its text, is.
   integer(I8P)              :: per_row = 1_I8P !< Numbers a row: more than one, an array.
   integer(I1P), allocatable :: bytes(:)       !< Its values, row after row, little-endian.
endtype table_column

type :: hdf5_table
   !< A table: compound data made from one array per member.
   private
   type(table_column), allocatable :: columns(:)       !< Its members.
   integer(I4P)                    :: n = 0_I4P         !< Members in use.
   integer(I8P)                    :: rows = -1_I8P     !< Its rows, told by the first member.
   type(hdf5_error)                :: failure          !< The first error met by `add`, told by `write`.
   contains
      procedure, pass(self), private :: add_I1P_1D !< Add a member.
      procedure, pass(self), private :: add_I1P_2D !< Add a member.
      procedure, pass(self), private :: add_I2P_1D !< Add a member.
      procedure, pass(self), private :: add_I2P_2D !< Add a member.
      procedure, pass(self), private :: add_I4P_1D !< Add a member.
      procedure, pass(self), private :: add_I4P_2D !< Add a member.
      procedure, pass(self), private :: add_I8P_1D !< Add a member.
      procedure, pass(self), private :: add_I8P_2D !< Add a member.
      procedure, pass(self), private :: add_R4P_1D !< Add a member.
      procedure, pass(self), private :: add_R4P_2D !< Add a member.
      procedure, pass(self), private :: add_R8P_1D !< Add a member.
      procedure, pass(self), private :: add_R8P_2D !< Add a member.
      procedure, pass(self), private :: add_text_1D !< Add a member.
      procedure, pass(self), private :: add_column !< Add a member, its bytes made.
      procedure, pass(self), private :: encode !< Return the element of the table and the bytes of its rows.
      generic :: add => &
                 add_I1P_1D, &
                 add_I1P_2D, &
                 add_I2P_1D, &
                 add_I2P_2D, &
                 add_I4P_1D, &
                 add_I4P_2D, &
                 add_I8P_1D, &
                 add_I8P_2D, &
                 add_R4P_1D, &
                 add_R4P_2D, &
                 add_R8P_1D, &
                 add_R8P_2D, &
                 add_text_1D !< Add a member: its name, an array of its values a row.
endtype hdf5_table
contains
   subroutine add_column(self, name, element, per_row, rows, bytes)
   !< Add a member, its values made bytes; a name twice, or another number of rows than the first member, is an error,
   !< told when the table is written.
   class(hdf5_table),  intent(inout) :: self      !< The table.
   character(*),       intent(in)    :: name      !< Its name.
   type(element_type), intent(in)    :: element   !< What one number, or text, is.
   integer(I8P),       intent(in)    :: per_row   !< Numbers a row.
   integer(I8P),       intent(in)    :: rows      !< Rows.
   integer(I1P),       intent(in)    :: bytes(:)  !< The values.
   type(table_column), allocatable   :: grown(:)  !< More members.
   integer(I4P)                      :: k         !< Counter.

   if (self%failure%failed()) return
   if (len_trim(name) == 0 .or. index(name, '/') > 0) then
      call self%failure%set(HDF5_ERROR_ARGUMENT, 'a member of a table named "'//name//'": a name, without slashes')
      return
   endif
   do k = 1_I4P, self%n
      if (self%columns(k)%name == trim(name)) then
         call self%failure%set(HDF5_ERROR_EXISTS, 'the table has already a member '//trim(name))
         return
      endif
   enddo
   if (self%rows >= 0_I8P .and. rows /= self%rows) then
      call self%failure%set(HDF5_ERROR_SHAPE, 'the member '//trim(name)//' has '//text_of(rows)//' rows, the table '// &
                            text_of(self%rows))
      return
   endif
   self%rows = rows
   if (.not.allocated(self%columns)) allocate(self%columns(4))
   if (self%n == size(self%columns)) then
      allocate(grown(2 * size(self%columns)))
      grown(1:self%n) = self%columns(1:self%n)
      call move_alloc(from=grown, to=self%columns)
   endif
   self%n = self%n + 1_I4P
   self%columns(self%n)%name = trim(name)
   self%columns(self%n)%element = element
   self%columns(self%n)%per_row = per_row
   self%columns(self%n)%bytes = bytes
   endsubroutine add_column

   subroutine encode_table(table, element, rows, bytes, error)
   !< Return the element of a table and the bytes of its rows (for `hdfor_file`: its arguments are of types of the library's
   !< insides, not exported).
   type(hdf5_table),          intent(in)    :: table    !< The table.
   type(element_type),        intent(out)   :: element  !< What a row is.
   integer(I8P),              intent(out)   :: rows     !< Its rows.
   integer(I1P), allocatable, intent(out)   :: bytes(:) !< The rows.
   type(hdf5_error),          intent(inout) :: error    !< The error.

   call table%encode(element, rows, bytes, error)
   endsubroutine encode_table

   subroutine encode(self, element, rows, bytes, error)
   !< Return the element of the table (a compound of version 3, its members packed) and the bytes of its rows.
   class(hdf5_table),         intent(in)    :: self     !< The table.
   type(element_type),        intent(out)   :: element  !< What a row is.
   integer(I8P),              intent(out)   :: rows     !< Its rows.
   integer(I1P), allocatable, intent(out)   :: bytes(:) !< The rows.
   type(hdf5_error),          intent(inout) :: error    !< The error.
   type(byte_writer)                        :: w        !< The datatype message.
   integer(I8P)                             :: size_    !< Bytes of a row.
   integer(I8P)                             :: offset   !< Place of a member in a row.
   integer(I8P)                             :: m        !< Bytes of a member in a row.
   integer(I8P)                             :: r        !< Counter.
   integer(I4P)                             :: width    !< Bytes of the place of a member.
   integer(I4P)                             :: k        !< Counter.

   rows = 0_I8P
   allocate(bytes(0))
   if (self%failure%failed()) then
      error = self%failure
      return
   endif
   if (self%n == 0_I4P) then
      call error%set(HDF5_ERROR_ARGUMENT, 'a table without members')
      return
   endif
   size_ = 0_I8P
   do k = 1_I4P, self%n
      size_ = size_ + self%columns(k)%element%n * self%columns(k)%per_row
   enddo
   width = 1_I4P
   do while (width < 4_I4P .and. size_ >= ishft(1_I8P, 8 * width))
      width = width + 1_I4P
   enddo
   call w%put(54_I8P, 1)                     ! version 3, class 6: compound
   call w%put(int(self%n, I8P), 3)           ! its members
   call w%put(size_, 4)
   offset = 0_I8P
   do k = 1_I4P, self%n
      associate(col => self%columns(k))
         call w%put_text(col%name//achar(0))
         call w%put(offset, width)
         if (col%per_row > 1_I8P) then        ! an array, version 3, of one dimension
            call w%put(58_I8P, 1)
            call w%put(0_I8P, 3)
            call w%put(col%element%n * col%per_row, 4)
            call w%put(1_I8P, 1)
            call w%put(col%per_row, 4)
         endif
         call encode_type(w, col%element)
         offset = offset + col%element%n * col%per_row
      endassociate
   enddo
   rows = self%rows
   deallocate(bytes)
   allocate(bytes(size_ * rows))
   offset = 0_I8P
   do k = 1_I4P, self%n
      associate(col => self%columns(k))
         m = col%element%n * col%per_row
         do r = 0_I8P, rows - 1_I8P
            bytes(r*size_+offset+1:r*size_+offset+m) = col%bytes(r*m+1:(r+1)*m)
         enddo
         offset = offset + m
      endassociate
   enddo
   element%name = 'compound'
   element%n = size_
   element%is_known = .true.
   allocate(element%message(w%n)) ! allocated first: nvfortran 26.9 does not allocate a component on assignment here
   element%message = w%b(1:w%n)
   endsubroutine encode

   subroutine add_I1P_1D(self, name, x, unsigned)
   !< Add a member to the table, kind I1P: a number a row.
   class(hdf5_table), intent(inout)        :: self     !< The table.
   character(*),      intent(in)           :: name     !< Name of the member.
   integer(I1P)     , intent(in)           :: x(:)     !< Its values.
   logical,           intent(in), optional :: unsigned !< Integers written unsigned, their bits as they are.
   type(element_type)                      :: element  !< What a number is.
   integer(I1P), allocatable               :: bytes(:) !< The values, little-endian.
   integer(I1P)                              :: y(size(x)) !< The values, in a row.
   integer(I1P)                            :: b(1)     !< The bytes of one.
   integer(I8P)                            :: i        !< Counter.

   element%name = 'I1P'
   element%n = 1_I8P
   element%is_known = .true.
   if (present(unsigned)) element%is_unsigned = unsigned
   y = x
   allocate(bytes(1 * size(y, kind=I8P)))
   do i = 1_I8P, size(y, kind=I8P)
      b = transfer(y(i), b)
      if (.not.is_host_little()) b = b(1:1:-1)
      bytes((i-1)*1+1:i*1) = b
   enddo
   call self%add_column(name, element, 1_I8P, size(x, kind=I8P), bytes)
   endsubroutine add_I1P_1D
   subroutine add_I1P_2D(self, name, x, unsigned)
   !< Add a member to the table, kind I1P: an array a row: its numbers along the first dimension, a column a row.
   class(hdf5_table), intent(inout)        :: self     !< The table.
   character(*),      intent(in)           :: name     !< Name of the member.
   integer(I1P)     , intent(in)           :: x(:,:)     !< Its values.
   logical,           intent(in), optional :: unsigned !< Integers written unsigned, their bits as they are.
   type(element_type)                      :: element  !< What a number is.
   integer(I1P), allocatable               :: bytes(:) !< The values, little-endian.
   integer(I1P)                              :: y(size(x)) !< The values, in a row.
   integer(I1P)                            :: b(1)     !< The bytes of one.
   integer(I8P)                            :: i        !< Counter.

   element%name = 'I1P'
   element%n = 1_I8P
   element%is_known = .true.
   if (present(unsigned)) element%is_unsigned = unsigned
   y = reshape(x, [size(x)])
   allocate(bytes(1 * size(y, kind=I8P)))
   do i = 1_I8P, size(y, kind=I8P)
      b = transfer(y(i), b)
      if (.not.is_host_little()) b = b(1:1:-1)
      bytes((i-1)*1+1:i*1) = b
   enddo
   call self%add_column(name, element, size(x, 1, kind=I8P), size(x, 2, kind=I8P), bytes)
   endsubroutine add_I1P_2D
   subroutine add_I2P_1D(self, name, x, unsigned)
   !< Add a member to the table, kind I2P: a number a row.
   class(hdf5_table), intent(inout)        :: self     !< The table.
   character(*),      intent(in)           :: name     !< Name of the member.
   integer(I2P)     , intent(in)           :: x(:)     !< Its values.
   logical,           intent(in), optional :: unsigned !< Integers written unsigned, their bits as they are.
   type(element_type)                      :: element  !< What a number is.
   integer(I1P), allocatable               :: bytes(:) !< The values, little-endian.
   integer(I2P)                              :: y(size(x)) !< The values, in a row.
   integer(I1P)                            :: b(2)     !< The bytes of one.
   integer(I8P)                            :: i        !< Counter.

   element%name = 'I2P'
   element%n = 2_I8P
   element%is_known = .true.
   if (present(unsigned)) element%is_unsigned = unsigned
   y = x
   allocate(bytes(2 * size(y, kind=I8P)))
   do i = 1_I8P, size(y, kind=I8P)
      b = transfer(y(i), b)
      if (.not.is_host_little()) b = b(2:1:-1)
      bytes((i-1)*2+1:i*2) = b
   enddo
   call self%add_column(name, element, 1_I8P, size(x, kind=I8P), bytes)
   endsubroutine add_I2P_1D
   subroutine add_I2P_2D(self, name, x, unsigned)
   !< Add a member to the table, kind I2P: an array a row: its numbers along the first dimension, a column a row.
   class(hdf5_table), intent(inout)        :: self     !< The table.
   character(*),      intent(in)           :: name     !< Name of the member.
   integer(I2P)     , intent(in)           :: x(:,:)     !< Its values.
   logical,           intent(in), optional :: unsigned !< Integers written unsigned, their bits as they are.
   type(element_type)                      :: element  !< What a number is.
   integer(I1P), allocatable               :: bytes(:) !< The values, little-endian.
   integer(I2P)                              :: y(size(x)) !< The values, in a row.
   integer(I1P)                            :: b(2)     !< The bytes of one.
   integer(I8P)                            :: i        !< Counter.

   element%name = 'I2P'
   element%n = 2_I8P
   element%is_known = .true.
   if (present(unsigned)) element%is_unsigned = unsigned
   y = reshape(x, [size(x)])
   allocate(bytes(2 * size(y, kind=I8P)))
   do i = 1_I8P, size(y, kind=I8P)
      b = transfer(y(i), b)
      if (.not.is_host_little()) b = b(2:1:-1)
      bytes((i-1)*2+1:i*2) = b
   enddo
   call self%add_column(name, element, size(x, 1, kind=I8P), size(x, 2, kind=I8P), bytes)
   endsubroutine add_I2P_2D
   subroutine add_I4P_1D(self, name, x, unsigned)
   !< Add a member to the table, kind I4P: a number a row.
   class(hdf5_table), intent(inout)        :: self     !< The table.
   character(*),      intent(in)           :: name     !< Name of the member.
   integer(I4P)     , intent(in)           :: x(:)     !< Its values.
   logical,           intent(in), optional :: unsigned !< Integers written unsigned, their bits as they are.
   type(element_type)                      :: element  !< What a number is.
   integer(I1P), allocatable               :: bytes(:) !< The values, little-endian.
   integer(I4P)                              :: y(size(x)) !< The values, in a row.
   integer(I1P)                            :: b(4)     !< The bytes of one.
   integer(I8P)                            :: i        !< Counter.

   element%name = 'I4P'
   element%n = 4_I8P
   element%is_known = .true.
   if (present(unsigned)) element%is_unsigned = unsigned
   y = x
   allocate(bytes(4 * size(y, kind=I8P)))
   do i = 1_I8P, size(y, kind=I8P)
      b = transfer(y(i), b)
      if (.not.is_host_little()) b = b(4:1:-1)
      bytes((i-1)*4+1:i*4) = b
   enddo
   call self%add_column(name, element, 1_I8P, size(x, kind=I8P), bytes)
   endsubroutine add_I4P_1D
   subroutine add_I4P_2D(self, name, x, unsigned)
   !< Add a member to the table, kind I4P: an array a row: its numbers along the first dimension, a column a row.
   class(hdf5_table), intent(inout)        :: self     !< The table.
   character(*),      intent(in)           :: name     !< Name of the member.
   integer(I4P)     , intent(in)           :: x(:,:)     !< Its values.
   logical,           intent(in), optional :: unsigned !< Integers written unsigned, their bits as they are.
   type(element_type)                      :: element  !< What a number is.
   integer(I1P), allocatable               :: bytes(:) !< The values, little-endian.
   integer(I4P)                              :: y(size(x)) !< The values, in a row.
   integer(I1P)                            :: b(4)     !< The bytes of one.
   integer(I8P)                            :: i        !< Counter.

   element%name = 'I4P'
   element%n = 4_I8P
   element%is_known = .true.
   if (present(unsigned)) element%is_unsigned = unsigned
   y = reshape(x, [size(x)])
   allocate(bytes(4 * size(y, kind=I8P)))
   do i = 1_I8P, size(y, kind=I8P)
      b = transfer(y(i), b)
      if (.not.is_host_little()) b = b(4:1:-1)
      bytes((i-1)*4+1:i*4) = b
   enddo
   call self%add_column(name, element, size(x, 1, kind=I8P), size(x, 2, kind=I8P), bytes)
   endsubroutine add_I4P_2D
   subroutine add_I8P_1D(self, name, x, unsigned)
   !< Add a member to the table, kind I8P: a number a row.
   class(hdf5_table), intent(inout)        :: self     !< The table.
   character(*),      intent(in)           :: name     !< Name of the member.
   integer(I8P)     , intent(in)           :: x(:)     !< Its values.
   logical,           intent(in), optional :: unsigned !< Integers written unsigned, their bits as they are.
   type(element_type)                      :: element  !< What a number is.
   integer(I1P), allocatable               :: bytes(:) !< The values, little-endian.
   integer(I8P)                              :: y(size(x)) !< The values, in a row.
   integer(I1P)                            :: b(8)     !< The bytes of one.
   integer(I8P)                            :: i        !< Counter.

   element%name = 'I8P'
   element%n = 8_I8P
   element%is_known = .true.
   if (present(unsigned)) element%is_unsigned = unsigned
   y = x
   allocate(bytes(8 * size(y, kind=I8P)))
   do i = 1_I8P, size(y, kind=I8P)
      b = transfer(y(i), b)
      if (.not.is_host_little()) b = b(8:1:-1)
      bytes((i-1)*8+1:i*8) = b
   enddo
   call self%add_column(name, element, 1_I8P, size(x, kind=I8P), bytes)
   endsubroutine add_I8P_1D
   subroutine add_I8P_2D(self, name, x, unsigned)
   !< Add a member to the table, kind I8P: an array a row: its numbers along the first dimension, a column a row.
   class(hdf5_table), intent(inout)        :: self     !< The table.
   character(*),      intent(in)           :: name     !< Name of the member.
   integer(I8P)     , intent(in)           :: x(:,:)     !< Its values.
   logical,           intent(in), optional :: unsigned !< Integers written unsigned, their bits as they are.
   type(element_type)                      :: element  !< What a number is.
   integer(I1P), allocatable               :: bytes(:) !< The values, little-endian.
   integer(I8P)                              :: y(size(x)) !< The values, in a row.
   integer(I1P)                            :: b(8)     !< The bytes of one.
   integer(I8P)                            :: i        !< Counter.

   element%name = 'I8P'
   element%n = 8_I8P
   element%is_known = .true.
   if (present(unsigned)) element%is_unsigned = unsigned
   y = reshape(x, [size(x)])
   allocate(bytes(8 * size(y, kind=I8P)))
   do i = 1_I8P, size(y, kind=I8P)
      b = transfer(y(i), b)
      if (.not.is_host_little()) b = b(8:1:-1)
      bytes((i-1)*8+1:i*8) = b
   enddo
   call self%add_column(name, element, size(x, 1, kind=I8P), size(x, 2, kind=I8P), bytes)
   endsubroutine add_I8P_2D
   subroutine add_R4P_1D(self, name, x)
   !< Add a member to the table, kind R4P: a number a row.
   class(hdf5_table), intent(inout)        :: self     !< The table.
   character(*),      intent(in)           :: name     !< Name of the member.
   real(R4P)        , intent(in)           :: x(:)     !< Its values.
   type(element_type)                      :: element  !< What a number is.
   integer(I1P), allocatable               :: bytes(:) !< The values, little-endian.
   real(R4P)                                 :: y(size(x)) !< The values, in a row.
   integer(I1P)                            :: b(4)     !< The bytes of one.
   integer(I8P)                            :: i        !< Counter.

   element%name = 'R4P'
   element%n = 4_I8P
   element%is_known = .true.
   y = x
   allocate(bytes(4 * size(y, kind=I8P)))
   do i = 1_I8P, size(y, kind=I8P)
      b = transfer(y(i), b)
      if (.not.is_host_little()) b = b(4:1:-1)
      bytes((i-1)*4+1:i*4) = b
   enddo
   call self%add_column(name, element, 1_I8P, size(x, kind=I8P), bytes)
   endsubroutine add_R4P_1D
   subroutine add_R4P_2D(self, name, x)
   !< Add a member to the table, kind R4P: an array a row: its numbers along the first dimension, a column a row.
   class(hdf5_table), intent(inout)        :: self     !< The table.
   character(*),      intent(in)           :: name     !< Name of the member.
   real(R4P)        , intent(in)           :: x(:,:)     !< Its values.
   type(element_type)                      :: element  !< What a number is.
   integer(I1P), allocatable               :: bytes(:) !< The values, little-endian.
   real(R4P)                                 :: y(size(x)) !< The values, in a row.
   integer(I1P)                            :: b(4)     !< The bytes of one.
   integer(I8P)                            :: i        !< Counter.

   element%name = 'R4P'
   element%n = 4_I8P
   element%is_known = .true.
   y = reshape(x, [size(x)])
   allocate(bytes(4 * size(y, kind=I8P)))
   do i = 1_I8P, size(y, kind=I8P)
      b = transfer(y(i), b)
      if (.not.is_host_little()) b = b(4:1:-1)
      bytes((i-1)*4+1:i*4) = b
   enddo
   call self%add_column(name, element, size(x, 1, kind=I8P), size(x, 2, kind=I8P), bytes)
   endsubroutine add_R4P_2D
   subroutine add_R8P_1D(self, name, x)
   !< Add a member to the table, kind R8P: a number a row.
   class(hdf5_table), intent(inout)        :: self     !< The table.
   character(*),      intent(in)           :: name     !< Name of the member.
   real(R8P)        , intent(in)           :: x(:)     !< Its values.
   type(element_type)                      :: element  !< What a number is.
   integer(I1P), allocatable               :: bytes(:) !< The values, little-endian.
   real(R8P)                                 :: y(size(x)) !< The values, in a row.
   integer(I1P)                            :: b(8)     !< The bytes of one.
   integer(I8P)                            :: i        !< Counter.

   element%name = 'R8P'
   element%n = 8_I8P
   element%is_known = .true.
   y = x
   allocate(bytes(8 * size(y, kind=I8P)))
   do i = 1_I8P, size(y, kind=I8P)
      b = transfer(y(i), b)
      if (.not.is_host_little()) b = b(8:1:-1)
      bytes((i-1)*8+1:i*8) = b
   enddo
   call self%add_column(name, element, 1_I8P, size(x, kind=I8P), bytes)
   endsubroutine add_R8P_1D
   subroutine add_R8P_2D(self, name, x)
   !< Add a member to the table, kind R8P: an array a row: its numbers along the first dimension, a column a row.
   class(hdf5_table), intent(inout)        :: self     !< The table.
   character(*),      intent(in)           :: name     !< Name of the member.
   real(R8P)        , intent(in)           :: x(:,:)     !< Its values.
   type(element_type)                      :: element  !< What a number is.
   integer(I1P), allocatable               :: bytes(:) !< The values, little-endian.
   real(R8P)                                 :: y(size(x)) !< The values, in a row.
   integer(I1P)                            :: b(8)     !< The bytes of one.
   integer(I8P)                            :: i        !< Counter.

   element%name = 'R8P'
   element%n = 8_I8P
   element%is_known = .true.
   y = reshape(x, [size(x)])
   allocate(bytes(8 * size(y, kind=I8P)))
   do i = 1_I8P, size(y, kind=I8P)
      b = transfer(y(i), b)
      if (.not.is_host_little()) b = b(8:1:-1)
      bytes((i-1)*8+1:i*8) = b
   enddo
   call self%add_column(name, element, size(x, 1, kind=I8P), size(x, 2, kind=I8P), bytes)
   endsubroutine add_R8P_2D
   subroutine add_text_1D(self, name, x)
   !< Add a member to the table: a text a row, of fixed length (that of x), padded with blanks.
   class(hdf5_table), intent(inout) :: self     !< The table.
   character(*),      intent(in)    :: name     !< Name of the member.
   character(*),      intent(in)    :: x(:)     !< Its texts.
   type(element_type)               :: element  !< What a text is.
   integer(I1P), allocatable        :: bytes(:) !< The texts.
   integer(I8P)                     :: i, j, n  !< Counters, characters of a text.

   n = max(1_I8P, len(x, kind=I8P)) ! HDF5 has no text of no characters
   element%name = 'text'
   element%n = n
   element%is_known = .true.
   allocate(bytes(n * size(x, kind=I8P)))
   bytes = 32_I1P
   do j = 1_I8P, size(x, kind=I8P)
      do i = 1_I8P, len(x, kind=I8P)
         bytes((j-1)*n+i) = to_i1p(int(iand(ichar(x(j)(i:i)), 255), I8P))
      enddo
   enddo
   call self%add_column(name, element, 1_I8P, size(x, kind=I8P), bytes)
   endsubroutine add_text_1D
endmodule hdfor_compound

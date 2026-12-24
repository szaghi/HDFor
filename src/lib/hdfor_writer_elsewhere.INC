   ! HDFor, datasets whose data are elsewhere (szaghi/HDFor#4, 6.5): in other files, raw (`H5Pset_external`), or made of parts
   ! of other datasets (virtual). Their layout and their other messages are encoded by hdfor_file; here they are added.
   subroutine add_elsewhere(self, path, element, shape_, layout, extra, error)
   !< Add a dataset whose data are not in this file: its layout message, and other messages of its header (with their heads).
   class(hdf5_writer), intent(inout) :: self    !< The file.
   character(*),       intent(in)    :: path    !< Path of the dataset.
   type(element_type), intent(in)    :: element !< What an element is.
   type(data_shape),   intent(in)    :: shape_  !< Its shape.
   type(byte_writer),  intent(in)    :: layout  !< Its layout message.
   type(byte_writer),  intent(in)    :: extra   !< Other messages, with their heads.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   integer(I4P)                      :: i       !< The dataset.

   call self%add_dataset(path, element, shape_, i, error)
   if (error%failed()) return
   self%nodes(i)%layout = layout
   self%nodes(i)%extra = extra
   endsubroutine add_elsewhere

   subroutine put_block(self, block, at, error)
   !< Put a block after the end of the file, aligned to 8 bytes; return its address.
   class(hdf5_writer), intent(inout) :: self     !< The file.
   integer(I1P),       intent(in)    :: block(:) !< Its bytes.
   integer(I8P),       intent(out)   :: at       !< Its address.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   integer(I8P)                      :: n        !< Its bytes: a variable (nvfortran 26.9 crashes when `size(block, kind=I8P)` is
                                                 !< given to `place` itself: szaghi/HDFor#3, B21).

   n = size(block, kind=I8P)
   at = self%store%place((self%n + 7_I8P) / 8_I8P * 8_I8P, n)
   call self%store%write_I1P(at, block, n, error)
   self%n = at + n
   endsubroutine put_block

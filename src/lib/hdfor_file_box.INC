   ! HDFor, the reads and writes of a box of a dataset through its handle, for one kind (VARTYPE, KIND_NAME, BOX_VALUES,
   ! WRITER_BOX) and each rank of the array
   !
   ! The array has the elements of the box in the order of Fortran; its shape is that of the box unless `count` is given.

   subroutine READ_BOX_0D(self, d, x, error, start, count, stride, convert)
   !< Read a box of a dataset through its handle into an array of rank 0.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(inout)         :: x !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   logical,            intent(in),  optional :: convert   !< Read it also if it is narrower, or another class.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.
   VARTYPE                                   :: one(1)    !< The element, as an array.

   call check_handle(self, d, READING, KIND_NAME, failure, convert)
   if (.not.failure%failed()) call box_of(d%source%shape%dims(1:d%source%shape%rank), [integer(I8P) ::], &
                                          box, failure, start, count, stride)
   if (.not.failure%failed()) call CONVERTED_BOX(self%context, d%source, box, one, failure)
   if (.not.failure%failed()) x = one(1)
   call conclude(failure, error)
   endsubroutine READ_BOX_0D

   subroutine WRITE_BOX_0D(self, d, x, error, start, count, stride)
   !< Write a box of a declared dataset through its handle from an array of rank 0.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(in)            :: x !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, WRITING, KIND_NAME, failure)
   if (.not.failure%failed()) then
      associate(node => self%writer%nodes(d%node))
         call box_of(node%shape%dims(1:node%shape%rank), [integer(I8P) ::], box, failure, start, count, stride)
      endassociate
   endif
   if (.not.failure%failed()) then
      call self%writer%WRITER_BOX(d%node, d%path, box, [x], failure)
   elseif (self%state == WRITING .and. d%serial == self%serial) then
      if (self%writer%is_shared(d%node)) call self%writer%shared_idle(failure) ! the others write: this rank joins them
   endif
   call conclude(failure, error)
   endsubroutine WRITE_BOX_0D

   subroutine READ_BOX_1D(self, d, x, error, start, count, stride, convert)
   !< Read a box of a dataset through its handle into an array of rank 1.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(inout)         :: x(:) !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   logical,            intent(in),  optional :: convert   !< Read it also if it is narrower, or another class.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, READING, KIND_NAME, failure, convert)
   if (.not.failure%failed()) call box_of(d%source%shape%dims(1:d%source%shape%rank), shape(x, kind=I8P), &
                                          box, failure, start, count, stride)
   if (.not.failure%failed()) call CONVERTED_BOX(self%context, d%source, box, x, failure)
   call conclude(failure, error)
   endsubroutine READ_BOX_1D

   subroutine WRITE_BOX_1D(self, d, x, error, start, count, stride)
   !< Write a box of a declared dataset through its handle from an array of rank 1.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(in)            :: x(:) !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, WRITING, KIND_NAME, failure)
   if (.not.failure%failed()) then
      associate(node => self%writer%nodes(d%node))
         call box_of(node%shape%dims(1:node%shape%rank), shape(x, kind=I8P), box, failure, start, count, stride)
      endassociate
   endif
   if (.not.failure%failed()) then
      call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
   elseif (self%state == WRITING .and. d%serial == self%serial) then
      if (self%writer%is_shared(d%node)) call self%writer%shared_idle(failure) ! the others write: this rank joins them
   endif
   call conclude(failure, error)
   endsubroutine WRITE_BOX_1D

   subroutine READ_BOX_2D(self, d, x, error, start, count, stride, convert)
   !< Read a box of a dataset through its handle into an array of rank 2.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(inout)         :: x(:,:) !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   logical,            intent(in),  optional :: convert   !< Read it also if it is narrower, or another class.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, READING, KIND_NAME, failure, convert)
   if (.not.failure%failed()) call box_of(d%source%shape%dims(1:d%source%shape%rank), shape(x, kind=I8P), &
                                          box, failure, start, count, stride)
   if (.not.failure%failed()) call CONVERTED_BOX(self%context, d%source, box, x, failure)
   call conclude(failure, error)
   endsubroutine READ_BOX_2D

   subroutine WRITE_BOX_2D(self, d, x, error, start, count, stride)
   !< Write a box of a declared dataset through its handle from an array of rank 2.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(in)            :: x(:,:) !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, WRITING, KIND_NAME, failure)
   if (.not.failure%failed()) then
      associate(node => self%writer%nodes(d%node))
         call box_of(node%shape%dims(1:node%shape%rank), shape(x, kind=I8P), box, failure, start, count, stride)
      endassociate
   endif
   if (.not.failure%failed()) then
      call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
   elseif (self%state == WRITING .and. d%serial == self%serial) then
      if (self%writer%is_shared(d%node)) call self%writer%shared_idle(failure) ! the others write: this rank joins them
   endif
   call conclude(failure, error)
   endsubroutine WRITE_BOX_2D

   subroutine READ_BOX_3D(self, d, x, error, start, count, stride, convert)
   !< Read a box of a dataset through its handle into an array of rank 3.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(inout)         :: x(:,:,:) !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   logical,            intent(in),  optional :: convert   !< Read it also if it is narrower, or another class.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, READING, KIND_NAME, failure, convert)
   if (.not.failure%failed()) call box_of(d%source%shape%dims(1:d%source%shape%rank), shape(x, kind=I8P), &
                                          box, failure, start, count, stride)
   if (.not.failure%failed()) call CONVERTED_BOX(self%context, d%source, box, x, failure)
   call conclude(failure, error)
   endsubroutine READ_BOX_3D

   subroutine WRITE_BOX_3D(self, d, x, error, start, count, stride)
   !< Write a box of a declared dataset through its handle from an array of rank 3.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(in)            :: x(:,:,:) !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, WRITING, KIND_NAME, failure)
   if (.not.failure%failed()) then
      associate(node => self%writer%nodes(d%node))
         call box_of(node%shape%dims(1:node%shape%rank), shape(x, kind=I8P), box, failure, start, count, stride)
      endassociate
   endif
   if (.not.failure%failed()) then
      call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
   elseif (self%state == WRITING .and. d%serial == self%serial) then
      if (self%writer%is_shared(d%node)) call self%writer%shared_idle(failure) ! the others write: this rank joins them
   endif
   call conclude(failure, error)
   endsubroutine WRITE_BOX_3D

   subroutine READ_BOX_4D(self, d, x, error, start, count, stride, convert)
   !< Read a box of a dataset through its handle into an array of rank 4.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(inout)         :: x(:,:,:,:) !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   logical,            intent(in),  optional :: convert   !< Read it also if it is narrower, or another class.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, READING, KIND_NAME, failure, convert)
   if (.not.failure%failed()) call box_of(d%source%shape%dims(1:d%source%shape%rank), shape(x, kind=I8P), &
                                          box, failure, start, count, stride)
   if (.not.failure%failed()) call CONVERTED_BOX(self%context, d%source, box, x, failure)
   call conclude(failure, error)
   endsubroutine READ_BOX_4D

   subroutine WRITE_BOX_4D(self, d, x, error, start, count, stride)
   !< Write a box of a declared dataset through its handle from an array of rank 4.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(in)            :: x(:,:,:,:) !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, WRITING, KIND_NAME, failure)
   if (.not.failure%failed()) then
      associate(node => self%writer%nodes(d%node))
         call box_of(node%shape%dims(1:node%shape%rank), shape(x, kind=I8P), box, failure, start, count, stride)
      endassociate
   endif
   if (.not.failure%failed()) then
      call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
   elseif (self%state == WRITING .and. d%serial == self%serial) then
      if (self%writer%is_shared(d%node)) call self%writer%shared_idle(failure) ! the others write: this rank joins them
   endif
   call conclude(failure, error)
   endsubroutine WRITE_BOX_4D

   subroutine READ_BOX_5D(self, d, x, error, start, count, stride, convert)
   !< Read a box of a dataset through its handle into an array of rank 5.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(inout)         :: x(:,:,:,:,:) !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   logical,            intent(in),  optional :: convert   !< Read it also if it is narrower, or another class.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, READING, KIND_NAME, failure, convert)
   if (.not.failure%failed()) call box_of(d%source%shape%dims(1:d%source%shape%rank), shape(x, kind=I8P), &
                                          box, failure, start, count, stride)
   if (.not.failure%failed()) call CONVERTED_BOX(self%context, d%source, box, x, failure)
   call conclude(failure, error)
   endsubroutine READ_BOX_5D

   subroutine WRITE_BOX_5D(self, d, x, error, start, count, stride)
   !< Write a box of a declared dataset through its handle from an array of rank 5.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(in)            :: x(:,:,:,:,:) !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, WRITING, KIND_NAME, failure)
   if (.not.failure%failed()) then
      associate(node => self%writer%nodes(d%node))
         call box_of(node%shape%dims(1:node%shape%rank), shape(x, kind=I8P), box, failure, start, count, stride)
      endassociate
   endif
   if (.not.failure%failed()) then
      call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
   elseif (self%state == WRITING .and. d%serial == self%serial) then
      if (self%writer%is_shared(d%node)) call self%writer%shared_idle(failure) ! the others write: this rank joins them
   endif
   call conclude(failure, error)
   endsubroutine WRITE_BOX_5D

   subroutine READ_BOX_6D(self, d, x, error, start, count, stride, convert)
   !< Read a box of a dataset through its handle into an array of rank 6.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(inout)         :: x(:,:,:,:,:,:) !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   logical,            intent(in),  optional :: convert   !< Read it also if it is narrower, or another class.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, READING, KIND_NAME, failure, convert)
   if (.not.failure%failed()) call box_of(d%source%shape%dims(1:d%source%shape%rank), shape(x, kind=I8P), &
                                          box, failure, start, count, stride)
   if (.not.failure%failed()) call CONVERTED_BOX(self%context, d%source, box, x, failure)
   call conclude(failure, error)
   endsubroutine READ_BOX_6D

   subroutine WRITE_BOX_6D(self, d, x, error, start, count, stride)
   !< Write a box of a declared dataset through its handle from an array of rank 6.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(in)            :: x(:,:,:,:,:,:) !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, WRITING, KIND_NAME, failure)
   if (.not.failure%failed()) then
      associate(node => self%writer%nodes(d%node))
         call box_of(node%shape%dims(1:node%shape%rank), shape(x, kind=I8P), box, failure, start, count, stride)
      endassociate
   endif
   if (.not.failure%failed()) then
      call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
   elseif (self%state == WRITING .and. d%serial == self%serial) then
      if (self%writer%is_shared(d%node)) call self%writer%shared_idle(failure) ! the others write: this rank joins them
   endif
   call conclude(failure, error)
   endsubroutine WRITE_BOX_6D

   subroutine READ_BOX_7D(self, d, x, error, start, count, stride, convert)
   !< Read a box of a dataset through its handle into an array of rank 7.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(inout)         :: x(:,:,:,:,:,:,:) !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   logical,            intent(in),  optional :: convert   !< Read it also if it is narrower, or another class.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, READING, KIND_NAME, failure, convert)
   if (.not.failure%failed()) call box_of(d%source%shape%dims(1:d%source%shape%rank), shape(x, kind=I8P), &
                                          box, failure, start, count, stride)
   if (.not.failure%failed()) call CONVERTED_BOX(self%context, d%source, box, x, failure)
   call conclude(failure, error)
   endsubroutine READ_BOX_7D

   subroutine WRITE_BOX_7D(self, d, x, error, start, count, stride)
   !< Write a box of a declared dataset through its handle from an array of rank 7.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(in)            :: x(:,:,:,:,:,:,:) !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, WRITING, KIND_NAME, failure)
   if (.not.failure%failed()) then
      associate(node => self%writer%nodes(d%node))
         call box_of(node%shape%dims(1:node%shape%rank), shape(x, kind=I8P), box, failure, start, count, stride)
      endassociate
   endif
   if (.not.failure%failed()) then
      call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
   elseif (self%state == WRITING .and. d%serial == self%serial) then
      if (self%writer%is_shared(d%node)) call self%writer%shared_idle(failure) ! the others write: this rank joins them
   endif
   call conclude(failure, error)
   endsubroutine WRITE_BOX_7D
   subroutine APPEND_0D(self, d, x, error, start)
   !< Append an array of rank 0 to a declared dataset that grows: one slice of it if the array has one dimension less, as many as
   !< its last dimension says if it has as many. Every rank of the file appends (the dataset grows on every rank); the owner's
   !< array is written.
   class(hdf5_file),   intent(inout)         :: self    !< The file.
   type(hdf5_dataset), intent(in)            :: d       !< The dataset.
   VARTYPE,            intent(in)            :: x !< The elements appended.
   type(hdf5_error),   intent(out), optional :: error   !< The error.
   integer(I8P)                              :: held(0) !< Shape of the array.
   integer(I8P)                              :: dims(7) !< The dimensions of the dataset.
   integer(I8P),       intent(in),  optional :: start(:) !< Of a shared dataset: where the box of this rank goes, the
                                                       !< dimensions that do not grow, as many.
   integer(I8P)                              :: first(7) !< Where the array goes.
   type(data_box)                            :: box     !< The box.
   type(hdf5_error)                          :: failure !< The error, local var.
   integer(I4P)                              :: r       !< Rank of the dataset.

   held = [integer(I8P) ::]
   call check_handle(self, d, WRITING, KIND_NAME, failure)
   if (.not.failure%failed()) then
      r = self%writer%nodes(d%node)%shape%rank
      dims(1:r) = self%writer%nodes(d%node)%shape%dims(1:r)
      if (0 /= r .and. 0 /= r - 1) then
         call failure%set(HDF5_ERROR_RANK, 'an array of rank 0 appended to '//d%path//', of rank '//text_of(int(r, I8P)))
      else
         first(1:r) = 1_I8P
         if (present(start)) then ! where the box of this rank goes: of a shared dataset, the dimensions that do not grow
            if (.not.self%writer%is_shared(d%node)) then
               call failure%set(HDF5_ERROR_ARGUMENT, 'start given to append to '//d%path//', not shared: it has no boxes')
            elseif (size(start, kind=I8P) /= int(r - 1, I8P)) then
               call failure%set(HDF5_ERROR_ARGUMENT, 'start has '//text_of(size(start, kind=I8P))//' entries to append to '// &
                                d%path//', of '//text_of(int(r - 1, I8P))//' dimensions that do not grow')
            else
               first(1:r-1) = start
            endif
         endif
         first(r) = dims(r) + 1_I8P
         if (0 == r) then
            dims(r) = dims(r) + 1_I8P
         else
            dims(r) = dims(r) + 1_I8P
         endif
         if (.not.failure%failed()) call self%writer%extend(d%node, dims(1:r), failure)
      endif
   endif
   if (self%state == WRITING .and. d%serial == self%serial .and. self%writer%is_shared(d%node)) then ! every rank its box
      if (.not.failure%failed()) call box_of(dims(1:r), held, box, failure, start=first(1:r))
      if (.not.failure%failed()) then
         call self%writer%WRITER_BOX(d%node, d%path, box, [x], failure)
      else
         call self%writer%shared_idle(failure)
      endif
   elseif (.not.failure%failed() .and. self%writer%store%rank() == self%writer%nodes(d%node)%owner) then
      call box_of(dims(1:r), held, box, failure, start=first(1:r))
      if (.not.failure%failed()) call self%writer%WRITER_BOX(d%node, d%path, box, [x], failure)
   endif
   call conclude(failure, error)
   endsubroutine APPEND_0D

   subroutine APPEND_1D(self, d, x, error, start)
   !< Append an array of rank 1 to a declared dataset that grows: one slice of it if the array has one dimension less, as many as
   !< its last dimension says if it has as many. Every rank of the file appends (the dataset grows on every rank); the owner's
   !< array is written.
   class(hdf5_file),   intent(inout)         :: self    !< The file.
   type(hdf5_dataset), intent(in)            :: d       !< The dataset.
   VARTYPE,            intent(in)            :: x(:) !< The elements appended.
   type(hdf5_error),   intent(out), optional :: error   !< The error.
   integer(I8P)                              :: held(1) !< Shape of the array.
   integer(I8P)                              :: dims(7) !< The dimensions of the dataset.
   integer(I8P),       intent(in),  optional :: start(:) !< Of a shared dataset: where the box of this rank goes, the
                                                       !< dimensions that do not grow, as many.
   integer(I8P)                              :: first(7) !< Where the array goes.
   type(data_box)                            :: box     !< The box.
   type(hdf5_error)                          :: failure !< The error, local var.
   integer(I4P)                              :: r       !< Rank of the dataset.

   held = shape(x, kind=I8P)
   call check_handle(self, d, WRITING, KIND_NAME, failure)
   if (.not.failure%failed()) then
      r = self%writer%nodes(d%node)%shape%rank
      dims(1:r) = self%writer%nodes(d%node)%shape%dims(1:r)
      if (1 /= r .and. 1 /= r - 1) then
         call failure%set(HDF5_ERROR_RANK, 'an array of rank 1 appended to '//d%path//', of rank '//text_of(int(r, I8P)))
      else
         first(1:r) = 1_I8P
         if (present(start)) then ! where the box of this rank goes: of a shared dataset, the dimensions that do not grow
            if (.not.self%writer%is_shared(d%node)) then
               call failure%set(HDF5_ERROR_ARGUMENT, 'start given to append to '//d%path//', not shared: it has no boxes')
            elseif (size(start, kind=I8P) /= int(r - 1, I8P)) then
               call failure%set(HDF5_ERROR_ARGUMENT, 'start has '//text_of(size(start, kind=I8P))//' entries to append to '// &
                                d%path//', of '//text_of(int(r - 1, I8P))//' dimensions that do not grow')
            else
               first(1:r-1) = start
            endif
         endif
         first(r) = dims(r) + 1_I8P
         if (1 == r) then
            dims(r) = dims(r) + held(1)
         else
            dims(r) = dims(r) + 1_I8P
         endif
         if (.not.failure%failed()) call self%writer%extend(d%node, dims(1:r), failure)
      endif
   endif
   if (self%state == WRITING .and. d%serial == self%serial .and. self%writer%is_shared(d%node)) then ! every rank its box
      if (.not.failure%failed()) call box_of(dims(1:r), held, box, failure, start=first(1:r))
      if (.not.failure%failed()) then
         call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
      else
         call self%writer%shared_idle(failure)
      endif
   elseif (.not.failure%failed() .and. self%writer%store%rank() == self%writer%nodes(d%node)%owner) then
      call box_of(dims(1:r), held, box, failure, start=first(1:r))
      if (.not.failure%failed()) call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
   endif
   call conclude(failure, error)
   endsubroutine APPEND_1D

   subroutine APPEND_2D(self, d, x, error, start)
   !< Append an array of rank 2 to a declared dataset that grows: one slice of it if the array has one dimension less, as many as
   !< its last dimension says if it has as many. Every rank of the file appends (the dataset grows on every rank); the owner's
   !< array is written.
   class(hdf5_file),   intent(inout)         :: self    !< The file.
   type(hdf5_dataset), intent(in)            :: d       !< The dataset.
   VARTYPE,            intent(in)            :: x(:,:) !< The elements appended.
   type(hdf5_error),   intent(out), optional :: error   !< The error.
   integer(I8P)                              :: held(2) !< Shape of the array.
   integer(I8P)                              :: dims(7) !< The dimensions of the dataset.
   integer(I8P),       intent(in),  optional :: start(:) !< Of a shared dataset: where the box of this rank goes, the
                                                       !< dimensions that do not grow, as many.
   integer(I8P)                              :: first(7) !< Where the array goes.
   type(data_box)                            :: box     !< The box.
   type(hdf5_error)                          :: failure !< The error, local var.
   integer(I4P)                              :: r       !< Rank of the dataset.

   held = shape(x, kind=I8P)
   call check_handle(self, d, WRITING, KIND_NAME, failure)
   if (.not.failure%failed()) then
      r = self%writer%nodes(d%node)%shape%rank
      dims(1:r) = self%writer%nodes(d%node)%shape%dims(1:r)
      if (2 /= r .and. 2 /= r - 1) then
         call failure%set(HDF5_ERROR_RANK, 'an array of rank 2 appended to '//d%path//', of rank '//text_of(int(r, I8P)))
      else
         first(1:r) = 1_I8P
         if (present(start)) then ! where the box of this rank goes: of a shared dataset, the dimensions that do not grow
            if (.not.self%writer%is_shared(d%node)) then
               call failure%set(HDF5_ERROR_ARGUMENT, 'start given to append to '//d%path//', not shared: it has no boxes')
            elseif (size(start, kind=I8P) /= int(r - 1, I8P)) then
               call failure%set(HDF5_ERROR_ARGUMENT, 'start has '//text_of(size(start, kind=I8P))//' entries to append to '// &
                                d%path//', of '//text_of(int(r - 1, I8P))//' dimensions that do not grow')
            else
               first(1:r-1) = start
            endif
         endif
         first(r) = dims(r) + 1_I8P
         if (2 == r) then
            dims(r) = dims(r) + held(2)
         else
            dims(r) = dims(r) + 1_I8P
         endif
         if (.not.failure%failed()) call self%writer%extend(d%node, dims(1:r), failure)
      endif
   endif
   if (self%state == WRITING .and. d%serial == self%serial .and. self%writer%is_shared(d%node)) then ! every rank its box
      if (.not.failure%failed()) call box_of(dims(1:r), held, box, failure, start=first(1:r))
      if (.not.failure%failed()) then
         call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
      else
         call self%writer%shared_idle(failure)
      endif
   elseif (.not.failure%failed() .and. self%writer%store%rank() == self%writer%nodes(d%node)%owner) then
      call box_of(dims(1:r), held, box, failure, start=first(1:r))
      if (.not.failure%failed()) call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
   endif
   call conclude(failure, error)
   endsubroutine APPEND_2D

   subroutine APPEND_3D(self, d, x, error, start)
   !< Append an array of rank 3 to a declared dataset that grows: one slice of it if the array has one dimension less, as many as
   !< its last dimension says if it has as many. Every rank of the file appends (the dataset grows on every rank); the owner's
   !< array is written.
   class(hdf5_file),   intent(inout)         :: self    !< The file.
   type(hdf5_dataset), intent(in)            :: d       !< The dataset.
   VARTYPE,            intent(in)            :: x(:,:,:) !< The elements appended.
   type(hdf5_error),   intent(out), optional :: error   !< The error.
   integer(I8P)                              :: held(3) !< Shape of the array.
   integer(I8P)                              :: dims(7) !< The dimensions of the dataset.
   integer(I8P),       intent(in),  optional :: start(:) !< Of a shared dataset: where the box of this rank goes, the
                                                       !< dimensions that do not grow, as many.
   integer(I8P)                              :: first(7) !< Where the array goes.
   type(data_box)                            :: box     !< The box.
   type(hdf5_error)                          :: failure !< The error, local var.
   integer(I4P)                              :: r       !< Rank of the dataset.

   held = shape(x, kind=I8P)
   call check_handle(self, d, WRITING, KIND_NAME, failure)
   if (.not.failure%failed()) then
      r = self%writer%nodes(d%node)%shape%rank
      dims(1:r) = self%writer%nodes(d%node)%shape%dims(1:r)
      if (3 /= r .and. 3 /= r - 1) then
         call failure%set(HDF5_ERROR_RANK, 'an array of rank 3 appended to '//d%path//', of rank '//text_of(int(r, I8P)))
      else
         first(1:r) = 1_I8P
         if (present(start)) then ! where the box of this rank goes: of a shared dataset, the dimensions that do not grow
            if (.not.self%writer%is_shared(d%node)) then
               call failure%set(HDF5_ERROR_ARGUMENT, 'start given to append to '//d%path//', not shared: it has no boxes')
            elseif (size(start, kind=I8P) /= int(r - 1, I8P)) then
               call failure%set(HDF5_ERROR_ARGUMENT, 'start has '//text_of(size(start, kind=I8P))//' entries to append to '// &
                                d%path//', of '//text_of(int(r - 1, I8P))//' dimensions that do not grow')
            else
               first(1:r-1) = start
            endif
         endif
         first(r) = dims(r) + 1_I8P
         if (3 == r) then
            dims(r) = dims(r) + held(3)
         else
            dims(r) = dims(r) + 1_I8P
         endif
         if (.not.failure%failed()) call self%writer%extend(d%node, dims(1:r), failure)
      endif
   endif
   if (self%state == WRITING .and. d%serial == self%serial .and. self%writer%is_shared(d%node)) then ! every rank its box
      if (.not.failure%failed()) call box_of(dims(1:r), held, box, failure, start=first(1:r))
      if (.not.failure%failed()) then
         call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
      else
         call self%writer%shared_idle(failure)
      endif
   elseif (.not.failure%failed() .and. self%writer%store%rank() == self%writer%nodes(d%node)%owner) then
      call box_of(dims(1:r), held, box, failure, start=first(1:r))
      if (.not.failure%failed()) call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
   endif
   call conclude(failure, error)
   endsubroutine APPEND_3D

   subroutine APPEND_4D(self, d, x, error, start)
   !< Append an array of rank 4 to a declared dataset that grows: one slice of it if the array has one dimension less, as many as
   !< its last dimension says if it has as many. Every rank of the file appends (the dataset grows on every rank); the owner's
   !< array is written.
   class(hdf5_file),   intent(inout)         :: self    !< The file.
   type(hdf5_dataset), intent(in)            :: d       !< The dataset.
   VARTYPE,            intent(in)            :: x(:,:,:,:) !< The elements appended.
   type(hdf5_error),   intent(out), optional :: error   !< The error.
   integer(I8P)                              :: held(4) !< Shape of the array.
   integer(I8P)                              :: dims(7) !< The dimensions of the dataset.
   integer(I8P),       intent(in),  optional :: start(:) !< Of a shared dataset: where the box of this rank goes, the
                                                       !< dimensions that do not grow, as many.
   integer(I8P)                              :: first(7) !< Where the array goes.
   type(data_box)                            :: box     !< The box.
   type(hdf5_error)                          :: failure !< The error, local var.
   integer(I4P)                              :: r       !< Rank of the dataset.

   held = shape(x, kind=I8P)
   call check_handle(self, d, WRITING, KIND_NAME, failure)
   if (.not.failure%failed()) then
      r = self%writer%nodes(d%node)%shape%rank
      dims(1:r) = self%writer%nodes(d%node)%shape%dims(1:r)
      if (4 /= r .and. 4 /= r - 1) then
         call failure%set(HDF5_ERROR_RANK, 'an array of rank 4 appended to '//d%path//', of rank '//text_of(int(r, I8P)))
      else
         first(1:r) = 1_I8P
         if (present(start)) then ! where the box of this rank goes: of a shared dataset, the dimensions that do not grow
            if (.not.self%writer%is_shared(d%node)) then
               call failure%set(HDF5_ERROR_ARGUMENT, 'start given to append to '//d%path//', not shared: it has no boxes')
            elseif (size(start, kind=I8P) /= int(r - 1, I8P)) then
               call failure%set(HDF5_ERROR_ARGUMENT, 'start has '//text_of(size(start, kind=I8P))//' entries to append to '// &
                                d%path//', of '//text_of(int(r - 1, I8P))//' dimensions that do not grow')
            else
               first(1:r-1) = start
            endif
         endif
         first(r) = dims(r) + 1_I8P
         if (4 == r) then
            dims(r) = dims(r) + held(4)
         else
            dims(r) = dims(r) + 1_I8P
         endif
         if (.not.failure%failed()) call self%writer%extend(d%node, dims(1:r), failure)
      endif
   endif
   if (self%state == WRITING .and. d%serial == self%serial .and. self%writer%is_shared(d%node)) then ! every rank its box
      if (.not.failure%failed()) call box_of(dims(1:r), held, box, failure, start=first(1:r))
      if (.not.failure%failed()) then
         call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
      else
         call self%writer%shared_idle(failure)
      endif
   elseif (.not.failure%failed() .and. self%writer%store%rank() == self%writer%nodes(d%node)%owner) then
      call box_of(dims(1:r), held, box, failure, start=first(1:r))
      if (.not.failure%failed()) call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
   endif
   call conclude(failure, error)
   endsubroutine APPEND_4D

   subroutine APPEND_5D(self, d, x, error, start)
   !< Append an array of rank 5 to a declared dataset that grows: one slice of it if the array has one dimension less, as many as
   !< its last dimension says if it has as many. Every rank of the file appends (the dataset grows on every rank); the owner's
   !< array is written.
   class(hdf5_file),   intent(inout)         :: self    !< The file.
   type(hdf5_dataset), intent(in)            :: d       !< The dataset.
   VARTYPE,            intent(in)            :: x(:,:,:,:,:) !< The elements appended.
   type(hdf5_error),   intent(out), optional :: error   !< The error.
   integer(I8P)                              :: held(5) !< Shape of the array.
   integer(I8P)                              :: dims(7) !< The dimensions of the dataset.
   integer(I8P),       intent(in),  optional :: start(:) !< Of a shared dataset: where the box of this rank goes, the
                                                       !< dimensions that do not grow, as many.
   integer(I8P)                              :: first(7) !< Where the array goes.
   type(data_box)                            :: box     !< The box.
   type(hdf5_error)                          :: failure !< The error, local var.
   integer(I4P)                              :: r       !< Rank of the dataset.

   held = shape(x, kind=I8P)
   call check_handle(self, d, WRITING, KIND_NAME, failure)
   if (.not.failure%failed()) then
      r = self%writer%nodes(d%node)%shape%rank
      dims(1:r) = self%writer%nodes(d%node)%shape%dims(1:r)
      if (5 /= r .and. 5 /= r - 1) then
         call failure%set(HDF5_ERROR_RANK, 'an array of rank 5 appended to '//d%path//', of rank '//text_of(int(r, I8P)))
      else
         first(1:r) = 1_I8P
         if (present(start)) then ! where the box of this rank goes: of a shared dataset, the dimensions that do not grow
            if (.not.self%writer%is_shared(d%node)) then
               call failure%set(HDF5_ERROR_ARGUMENT, 'start given to append to '//d%path//', not shared: it has no boxes')
            elseif (size(start, kind=I8P) /= int(r - 1, I8P)) then
               call failure%set(HDF5_ERROR_ARGUMENT, 'start has '//text_of(size(start, kind=I8P))//' entries to append to '// &
                                d%path//', of '//text_of(int(r - 1, I8P))//' dimensions that do not grow')
            else
               first(1:r-1) = start
            endif
         endif
         first(r) = dims(r) + 1_I8P
         if (5 == r) then
            dims(r) = dims(r) + held(5)
         else
            dims(r) = dims(r) + 1_I8P
         endif
         if (.not.failure%failed()) call self%writer%extend(d%node, dims(1:r), failure)
      endif
   endif
   if (self%state == WRITING .and. d%serial == self%serial .and. self%writer%is_shared(d%node)) then ! every rank its box
      if (.not.failure%failed()) call box_of(dims(1:r), held, box, failure, start=first(1:r))
      if (.not.failure%failed()) then
         call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
      else
         call self%writer%shared_idle(failure)
      endif
   elseif (.not.failure%failed() .and. self%writer%store%rank() == self%writer%nodes(d%node)%owner) then
      call box_of(dims(1:r), held, box, failure, start=first(1:r))
      if (.not.failure%failed()) call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
   endif
   call conclude(failure, error)
   endsubroutine APPEND_5D

   subroutine APPEND_6D(self, d, x, error, start)
   !< Append an array of rank 6 to a declared dataset that grows: one slice of it if the array has one dimension less, as many as
   !< its last dimension says if it has as many. Every rank of the file appends (the dataset grows on every rank); the owner's
   !< array is written.
   class(hdf5_file),   intent(inout)         :: self    !< The file.
   type(hdf5_dataset), intent(in)            :: d       !< The dataset.
   VARTYPE,            intent(in)            :: x(:,:,:,:,:,:) !< The elements appended.
   type(hdf5_error),   intent(out), optional :: error   !< The error.
   integer(I8P)                              :: held(6) !< Shape of the array.
   integer(I8P)                              :: dims(7) !< The dimensions of the dataset.
   integer(I8P),       intent(in),  optional :: start(:) !< Of a shared dataset: where the box of this rank goes, the
                                                       !< dimensions that do not grow, as many.
   integer(I8P)                              :: first(7) !< Where the array goes.
   type(data_box)                            :: box     !< The box.
   type(hdf5_error)                          :: failure !< The error, local var.
   integer(I4P)                              :: r       !< Rank of the dataset.

   held = shape(x, kind=I8P)
   call check_handle(self, d, WRITING, KIND_NAME, failure)
   if (.not.failure%failed()) then
      r = self%writer%nodes(d%node)%shape%rank
      dims(1:r) = self%writer%nodes(d%node)%shape%dims(1:r)
      if (6 /= r .and. 6 /= r - 1) then
         call failure%set(HDF5_ERROR_RANK, 'an array of rank 6 appended to '//d%path//', of rank '//text_of(int(r, I8P)))
      else
         first(1:r) = 1_I8P
         if (present(start)) then ! where the box of this rank goes: of a shared dataset, the dimensions that do not grow
            if (.not.self%writer%is_shared(d%node)) then
               call failure%set(HDF5_ERROR_ARGUMENT, 'start given to append to '//d%path//', not shared: it has no boxes')
            elseif (size(start, kind=I8P) /= int(r - 1, I8P)) then
               call failure%set(HDF5_ERROR_ARGUMENT, 'start has '//text_of(size(start, kind=I8P))//' entries to append to '// &
                                d%path//', of '//text_of(int(r - 1, I8P))//' dimensions that do not grow')
            else
               first(1:r-1) = start
            endif
         endif
         first(r) = dims(r) + 1_I8P
         if (6 == r) then
            dims(r) = dims(r) + held(6)
         else
            dims(r) = dims(r) + 1_I8P
         endif
         if (.not.failure%failed()) call self%writer%extend(d%node, dims(1:r), failure)
      endif
   endif
   if (self%state == WRITING .and. d%serial == self%serial .and. self%writer%is_shared(d%node)) then ! every rank its box
      if (.not.failure%failed()) call box_of(dims(1:r), held, box, failure, start=first(1:r))
      if (.not.failure%failed()) then
         call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
      else
         call self%writer%shared_idle(failure)
      endif
   elseif (.not.failure%failed() .and. self%writer%store%rank() == self%writer%nodes(d%node)%owner) then
      call box_of(dims(1:r), held, box, failure, start=first(1:r))
      if (.not.failure%failed()) call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
   endif
   call conclude(failure, error)
   endsubroutine APPEND_6D

   subroutine APPEND_7D(self, d, x, error, start)
   !< Append an array of rank 7 to a declared dataset that grows: one slice of it if the array has one dimension less, as many as
   !< its last dimension says if it has as many. Every rank of the file appends (the dataset grows on every rank); the owner's
   !< array is written.
   class(hdf5_file),   intent(inout)         :: self    !< The file.
   type(hdf5_dataset), intent(in)            :: d       !< The dataset.
   VARTYPE,            intent(in)            :: x(:,:,:,:,:,:,:) !< The elements appended.
   type(hdf5_error),   intent(out), optional :: error   !< The error.
   integer(I8P)                              :: held(7) !< Shape of the array.
   integer(I8P)                              :: dims(7) !< The dimensions of the dataset.
   integer(I8P),       intent(in),  optional :: start(:) !< Of a shared dataset: where the box of this rank goes, the
                                                       !< dimensions that do not grow, as many.
   integer(I8P)                              :: first(7) !< Where the array goes.
   type(data_box)                            :: box     !< The box.
   type(hdf5_error)                          :: failure !< The error, local var.
   integer(I4P)                              :: r       !< Rank of the dataset.

   held = shape(x, kind=I8P)
   call check_handle(self, d, WRITING, KIND_NAME, failure)
   if (.not.failure%failed()) then
      r = self%writer%nodes(d%node)%shape%rank
      dims(1:r) = self%writer%nodes(d%node)%shape%dims(1:r)
      if (7 /= r .and. 7 /= r - 1) then
         call failure%set(HDF5_ERROR_RANK, 'an array of rank 7 appended to '//d%path//', of rank '//text_of(int(r, I8P)))
      else
         first(1:r) = 1_I8P
         if (present(start)) then ! where the box of this rank goes: of a shared dataset, the dimensions that do not grow
            if (.not.self%writer%is_shared(d%node)) then
               call failure%set(HDF5_ERROR_ARGUMENT, 'start given to append to '//d%path//', not shared: it has no boxes')
            elseif (size(start, kind=I8P) /= int(r - 1, I8P)) then
               call failure%set(HDF5_ERROR_ARGUMENT, 'start has '//text_of(size(start, kind=I8P))//' entries to append to '// &
                                d%path//', of '//text_of(int(r - 1, I8P))//' dimensions that do not grow')
            else
               first(1:r-1) = start
            endif
         endif
         first(r) = dims(r) + 1_I8P
         if (7 == r) then
            dims(r) = dims(r) + held(7)
         else
            dims(r) = dims(r) + 1_I8P
         endif
         if (.not.failure%failed()) call self%writer%extend(d%node, dims(1:r), failure)
      endif
   endif
   if (self%state == WRITING .and. d%serial == self%serial .and. self%writer%is_shared(d%node)) then ! every rank its box
      if (.not.failure%failed()) call box_of(dims(1:r), held, box, failure, start=first(1:r))
      if (.not.failure%failed()) then
         call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
      else
         call self%writer%shared_idle(failure)
      endif
   elseif (.not.failure%failed() .and. self%writer%store%rank() == self%writer%nodes(d%node)%owner) then
      call box_of(dims(1:r), held, box, failure, start=first(1:r))
      if (.not.failure%failed()) call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
   endif
   call conclude(failure, error)
   endsubroutine APPEND_7D

#undef KIND_NAME
#undef APPEND_0D
#undef APPEND_1D
#undef APPEND_2D
#undef APPEND_3D
#undef APPEND_4D
#undef APPEND_5D
#undef APPEND_6D
#undef APPEND_7D
#undef VARTYPE
#undef BOX_VALUES
#undef CONVERTED_BOX
#undef WRITER_BOX
#undef READ_BOX_0D
#undef WRITE_BOX_0D
#undef READ_BOX_1D
#undef WRITE_BOX_1D
#undef READ_BOX_2D
#undef WRITE_BOX_2D
#undef READ_BOX_3D
#undef WRITE_BOX_3D
#undef READ_BOX_4D
#undef WRITE_BOX_4D
#undef READ_BOX_5D
#undef WRITE_BOX_5D
#undef READ_BOX_6D
#undef WRITE_BOX_6D
#undef READ_BOX_7D
#undef WRITE_BOX_7D

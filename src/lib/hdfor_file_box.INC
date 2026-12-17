   ! HDFor, the reads and writes of a box of a dataset through its handle, for one kind (VARTYPE, KIND_NAME, BOX_VALUES,
   ! WRITER_BOX) and each rank of the array
   !
   ! The array has the elements of the box in the order of Fortran; its shape is that of the box unless `count` is given.

   subroutine READ_BOX_0D(self, d, x, error, start, count, stride)
   !< Read a box of a dataset through its handle into an array of rank 0.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(inout)         :: x !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.
   VARTYPE                                   :: one(1)    !< The element, as an array.

   call check_handle(self, d, READING, KIND_NAME, failure)
   if (.not.failure%failed()) call box_of(d%source%shape%dims(1:d%source%shape%rank), [integer(I8P) ::], &
                                          box, failure, start, count, stride)
   if (.not.failure%failed()) call BOX_VALUES(self%context, d%source, box, one, failure)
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
   if (.not.failure%failed()) call self%writer%WRITER_BOX(d%node, d%path, box, [x], failure)
   call conclude(failure, error)
   endsubroutine WRITE_BOX_0D

   subroutine READ_BOX_1D(self, d, x, error, start, count, stride)
   !< Read a box of a dataset through its handle into an array of rank 1.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(inout)         :: x(:) !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, READING, KIND_NAME, failure)
   if (.not.failure%failed()) call box_of(d%source%shape%dims(1:d%source%shape%rank), shape(x, kind=I8P), &
                                          box, failure, start, count, stride)
   if (.not.failure%failed()) call BOX_VALUES(self%context, d%source, box, x, failure)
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
   if (.not.failure%failed()) call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
   call conclude(failure, error)
   endsubroutine WRITE_BOX_1D

   subroutine READ_BOX_2D(self, d, x, error, start, count, stride)
   !< Read a box of a dataset through its handle into an array of rank 2.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(inout)         :: x(:,:) !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, READING, KIND_NAME, failure)
   if (.not.failure%failed()) call box_of(d%source%shape%dims(1:d%source%shape%rank), shape(x, kind=I8P), &
                                          box, failure, start, count, stride)
   if (.not.failure%failed()) call BOX_VALUES(self%context, d%source, box, x, failure)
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
   if (.not.failure%failed()) call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
   call conclude(failure, error)
   endsubroutine WRITE_BOX_2D

   subroutine READ_BOX_3D(self, d, x, error, start, count, stride)
   !< Read a box of a dataset through its handle into an array of rank 3.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(inout)         :: x(:,:,:) !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, READING, KIND_NAME, failure)
   if (.not.failure%failed()) call box_of(d%source%shape%dims(1:d%source%shape%rank), shape(x, kind=I8P), &
                                          box, failure, start, count, stride)
   if (.not.failure%failed()) call BOX_VALUES(self%context, d%source, box, x, failure)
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
   if (.not.failure%failed()) call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
   call conclude(failure, error)
   endsubroutine WRITE_BOX_3D

   subroutine READ_BOX_4D(self, d, x, error, start, count, stride)
   !< Read a box of a dataset through its handle into an array of rank 4.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(inout)         :: x(:,:,:,:) !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, READING, KIND_NAME, failure)
   if (.not.failure%failed()) call box_of(d%source%shape%dims(1:d%source%shape%rank), shape(x, kind=I8P), &
                                          box, failure, start, count, stride)
   if (.not.failure%failed()) call BOX_VALUES(self%context, d%source, box, x, failure)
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
   if (.not.failure%failed()) call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
   call conclude(failure, error)
   endsubroutine WRITE_BOX_4D

   subroutine READ_BOX_5D(self, d, x, error, start, count, stride)
   !< Read a box of a dataset through its handle into an array of rank 5.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(inout)         :: x(:,:,:,:,:) !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, READING, KIND_NAME, failure)
   if (.not.failure%failed()) call box_of(d%source%shape%dims(1:d%source%shape%rank), shape(x, kind=I8P), &
                                          box, failure, start, count, stride)
   if (.not.failure%failed()) call BOX_VALUES(self%context, d%source, box, x, failure)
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
   if (.not.failure%failed()) call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
   call conclude(failure, error)
   endsubroutine WRITE_BOX_5D

   subroutine READ_BOX_6D(self, d, x, error, start, count, stride)
   !< Read a box of a dataset through its handle into an array of rank 6.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(inout)         :: x(:,:,:,:,:,:) !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, READING, KIND_NAME, failure)
   if (.not.failure%failed()) call box_of(d%source%shape%dims(1:d%source%shape%rank), shape(x, kind=I8P), &
                                          box, failure, start, count, stride)
   if (.not.failure%failed()) call BOX_VALUES(self%context, d%source, box, x, failure)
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
   if (.not.failure%failed()) call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
   call conclude(failure, error)
   endsubroutine WRITE_BOX_6D

   subroutine READ_BOX_7D(self, d, x, error, start, count, stride)
   !< Read a box of a dataset through its handle into an array of rank 7.
   class(hdf5_file),   intent(inout)         :: self      !< The file.
   type(hdf5_dataset), intent(in)            :: d         !< The dataset.
   VARTYPE,            intent(inout)         :: x(:,:,:,:,:,:,:) !< The elements of the box.
   type(hdf5_error),   intent(out), optional :: error     !< The error.
   integer(I8P),       intent(in),  optional :: start(:)  !< First element, from 1, each way; 1 by default.
   integer(I8P),       intent(in),  optional :: count(:)  !< Elements, each way; the shape of the array by default.
   integer(I8P),       intent(in),  optional :: stride(:) !< Step between two elements, each way; 1 by default.
   type(data_box)                            :: box       !< The box.
   type(hdf5_error)                          :: failure   !< The error, local var.

   call check_handle(self, d, READING, KIND_NAME, failure)
   if (.not.failure%failed()) call box_of(d%source%shape%dims(1:d%source%shape%rank), shape(x, kind=I8P), &
                                          box, failure, start, count, stride)
   if (.not.failure%failed()) call BOX_VALUES(self%context, d%source, box, x, failure)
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
   if (.not.failure%failed()) call self%writer%WRITER_BOX(d%node, d%path, box, x, failure)
   call conclude(failure, error)
   endsubroutine WRITE_BOX_7D
#undef KIND_NAME
#undef VARTYPE
#undef BOX_VALUES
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

   ! HDFor, deleting and moving objects, renaming attributes, and a file written again without the space nothing uses
   ! (szaghi/HDFor#4, 6.1). An object deleted, or the old copy of what changes, leaves space that no object uses: HDFor never
   ! writes over what the last flush or close left (a program killed while it changes a file leaves it whole), and so does
   ! not use that space again; `compact` writes the file again without it, as h5repack does.
   subroutine delete(self, path, error, attribute)
   !< Delete an object (its link; a group with all it holds), or with `attribute`, an attribute of it. In a file of one rank.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute.
   type(hdf5_error)                        :: failure   !< The error, local var.

   if (present(attribute)) then
      call check_writing(self, failure, path, attribute)
      if (.not.failure%failed()) call self%writer%delete_attribute(path, attribute, failure)
   else
      call check_writing(self, failure, path)
      if (.not.failure%failed() .and. self%writer%store%ranks() > 1_I4P) call failure%set(HDF5_ERROR_UNSUPPORTED, &
         trim(path)//': an object deleted in a file of several ranks')
      if (.not.failure%failed()) call self%writer%remove_node(trim(path), failure)
   endif
   call conclude(failure, error)
   endsubroutine delete

   subroutine move(self, path, to, error, attribute)
   !< Move an object to another path (the groups above it made), with all it holds; it keeps its header, and its address: the
   !< references to it stay right. With `attribute`, rename the attribute `attribute` of the object to `to`. In a file of one
   !< rank.
   class(hdf5_file), intent(inout)         :: self      !< The file.
   character(*),     intent(in)            :: path      !< Path of the object.
   character(*),     intent(in)            :: to        !< Its new path; with `attribute`, the new name of the attribute.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   character(*),     intent(in),  optional :: attribute !< Name of the attribute renamed.
   type(hdf5_error)                        :: failure   !< The error, local var.

   if (present(attribute)) then
      call check_writing(self, failure, path, attribute)
      if (.not.failure%failed()) call self%writer%rename_attribute(trim(path), trim(attribute), trim(to), failure)
   else
      call check_writing(self, failure, path)
      if (.not.failure%failed()) call check_writing(self, failure, to)
      if (.not.failure%failed() .and. self%writer%store%ranks() > 1_I4P) call failure%set(HDF5_ERROR_UNSUPPORTED, &
         trim(path)//': an object moved in a file of several ranks')
      if (.not.failure%failed()) call self%writer%move_node(absolute(path), absolute(to), failure)
   endif
   call conclude(failure, error)
   contains
      function absolute(p) result(a)
      !< Return a path from the root.
      character(*), intent(in)  :: p !< The path.
      character(:), allocatable :: a !< From the root.

      a = trim(p)
      if (len(a) == 0) then
         a = '/'
      elseif (a(1:1) /= '/') then
         a = '/'//a
      endif
      endfunction absolute
   endsubroutine move

   subroutine compact(filename, compacted, error)
   !< Write a file again into another, without the space that no object uses: every object copied, its data and attributes, as
   !< `copy` copies them from another file (a group with all it holds; datasets compressed as they are); the links of the root,
   !< soft and external, as links; its attributes. As h5repack, `filename` is not changed: rename `compacted` over it.
   character(*),     intent(in)            :: filename  !< The file.
   character(*),     intent(in)            :: compacted !< The file written, created or replaced.
   type(hdf5_error), intent(out), optional :: error     !< The error.
   type(hdf5_file)                         :: source    !< The file, read.
   type(hdf5_file)                         :: target    !< The file written.
   type(hdf5_error)                        :: failure   !< The error, local var.
   type(hdf5_error)                        :: probe     !< The error of a root that does not keep the order of its links.
   type(object_header), target             :: header    !< Header of the root.
   type(group_link), allocatable           :: links(:)  !< Its links.
   type(byte_writer)                       :: attributes !< Its attribute messages.
   character(:), allocatable               :: names     !< Their names.
   character(:), allocatable               :: list(:)   !< Its links, by creation.
   integer(I4P), allocatable               :: by(:)     !< The order they are copied in.
   integer(I4P)                            :: j, a, b, t !< Counters.
   logical                                 :: ordered   !< The root keeps the order of creation of its links.

   call source%open(filename, failure)
   if (.not.failure%failed()) call source%locate('/', header, failure)
   if (.not.failure%failed()) then
      call source%names('/', list, probe, order='creation')
      ordered = .not.probe%failed()
      call group_links(source%context, header, links, failure)
   endif
   if (.not.failure%failed()) call attribute_messages(source%context, header, attributes, names, failure)
   if (.not.failure%failed()) call target%create(compacted, failure, track_order=ordered)
   if (.not.failure%failed() .and. attributes%n > 0_I8P) call target%writer%take(1_I4P, attributes, names)
   if (.not.failure%failed()) then
      allocate(by(size(links)))
      by = [(j, j=1, size(links))]
      if (ordered) then ! by order of creation (insertion: a group has few)
         do a = 2_I4P, size(by, kind=I4P)
            b = a
            do while (b > 1_I4P)
               if (links(by(b-1))%order <= links(by(b))%order) exit
               t = by(b)
               by(b) = by(b-1)
               by(b-1) = t
               b = b - 1_I4P
            enddo
         enddo
      endif
      do j = 1_I4P, size(by, kind=I4P)
         associate(link => links(by(j)))
            select case(link%kind)
            case(LINK_SOFT)
               call target%writer%add_link('/'//link%name, link%path, failure)
            case(LINK_EXTERNAL)
               call target%writer%add_link('/'//link%name, link%path, failure, file=link%file)
            case default
               call copy_across(target, source, '/'//link%name, '/'//link%name, failure)
            endselect
         endassociate
         if (failure%failed()) exit
      enddo
   endif
   call target%close(probe)
   if (.not.failure%failed() .and. probe%failed()) failure = probe
   call source%close
   call conclude(failure, error)
   endsubroutine compact

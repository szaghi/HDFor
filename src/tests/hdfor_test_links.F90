!< HDFor test: soft links, copies, creation order.
program hdfor_test_links
!< HDFor test: soft links, copies, creation order.
!<
!< Soft links written: absolute, relative, to a group, dangling, with the groups above them made; read back through them, and
!< their paths read as they are written; added to a file changed. Groups that keep the order of creation of their links,
!< compact and dense, written by HDFor and by the library (src/tests/files/ordered.h5), listed in it, changed. With
!< HDFOR_TEST_OUTPUT the files go to that directory and stay there, for scripts/check_links.py, which resolves the links and
!< lists the groups in the order of creation with every judge. Datasets copied: of a file of HDFor (contiguous, compressed,
!< growing, text, a number, with attributes) and of five files of the library (every layout and index of chunks); each copy is
!< compared with its source by check_links.py.
use hdfor
use penf, only : I4P, I8P, R4P, R8P
implicit none
character(*), parameter  :: REFERENCE = 'src/tests/files/' !< The reference files of the library.
character(4), parameter  :: MADE(6) = ['zeta', 'alph', 'mu  ', 'beta', 'omeg', 'delt'] !< Names made in this order.
character(512)            :: argument     !< Value of an environment variable.
character(:), allocatable :: output       !< Directory of the files.
logical                   :: is_kept      !< The files stay.
integer(I4P)              :: checks = 0   !< Checks done.
integer(I4P)              :: failures = 0 !< Checks failed.

call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
is_kept = argument /= ''
output = ''
if (is_kept) output = trim(argument)//'/'
call test_soft(output//'hdfor_written_links.h5')
call test_order(output//'hdfor_written_ordered.h5')
call test_library_order(output//'hdfor_changed_ordered.h5')
call test_copy(output//'hdfor_written_copies.h5')
call test_library_copy('superblock0', [character(32) :: 'kinds/le/R8P_3', 'kinds/be/I4P_2', 'kinds/le/I8P_0', 'layout/compact', &
                       'layout/empty', 'layout/never_written', 'layout/null', 'many_attributes', 'text/array', &
                       'text/scalar_null', 'nest/a/b/c/deep', 'outside/compound', 'outside/text_variable'])
call test_library_copy('superblock3', [character(32) :: 'kinds/le/R8P_3', 'kinds/be/I4P_2', 'kinds/le/I8P_0', 'layout/compact', &
                       'layout/empty', 'layout/never_written', 'layout/null', 'many_attributes', 'text/array', &
                       'text/scalar_null', 'nest/a/b/c/deep', 'outside/compound', 'outside/virtual'])
call test_library_copy('chunks_superblock0', [character(32) :: 'all/R8P_3', 'all/holes', 'all/nothing', 'all/one_chunk', &
                       'all/many', 'deflate/R4P_7', 'fletcher/big_endian', 'shuffle/text', 'plain/early', 'refused/lzf'])
call test_library_copy('chunks_superblock3', [character(32) :: 'all/R8P_3', 'all/holes', 'all/nothing', 'all/one_chunk', &
                       'all/many', 'deflate/R4P_7', 'fletcher/big_endian', 'shuffle/text', 'plain/early', 'plain/many', &
                       'refused/grows_both_ways', 'refused/grows_one_way', 'refused/lzf', 'refused/scaleoffset'])
call test_library_copy('chunks_limits', [character(32) :: 'array', 'early', 'filtered', 'pages', 'text'])
if (failures > 0) error stop 'hdfor_test_links: failed'
print '(A,I0,A)', 'hdfor_test_links: ok (', checks, ' checks)'
contains
   subroutine check(passed, what)
   !< Count a check, and tell which one failed.
   logical,      intent(in) :: passed !< The check passed.
   character(*), intent(in) :: what   !< What was checked.

   checks = checks + 1_I4P
   if (.not.passed) then
      failures = failures + 1_I4P
      print '(A)', 'FAILED: '//what
   endif
   endsubroutine check

   subroutine test_soft(filename)
   !< Soft links written, read back, added to a file changed.
   character(*), intent(in)  :: filename !< The file.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   character(:), allocatable :: target   !< The path of a link.
   real(R8P)                 :: x(3)     !< A dataset.
   integer(I4P)              :: i        !< Counter.
   logical                   :: is_right !< Every link is made.

   call f%create(filename, error)
   call f%write('/data/x', [1._R8P, 2._R8P, 3._R8P], error)
   is_right = .not.error%failed()
   call f%link('/links/absolute', '/data/x', error)
   is_right = is_right .and. .not.error%failed()
   call f%link('/links/relative', 'absolute', error)
   is_right = is_right .and. .not.error%failed()
   call f%link('/links/group', '/data', error)
   is_right = is_right .and. .not.error%failed()
   call f%link('/links/dangling', '/not/here', error)
   is_right = is_right .and. .not.error%failed()
   call f%link('/deep/made/link', '/data/x', error)
   is_right = is_right .and. .not.error%failed()
   call check(is_right, 'soft links made '//trim(error%message))
   call f%link('/links/absolute', '/data', error)
   call check(error%code == HDF5_ERROR_EXISTS, 'a link made twice: '//trim(error%message))
   call f%link('/links/empty', '', error)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'a link to no path: '//trim(error%message))
   call f%close(error)
   call check(.not.error%failed(), 'closed '//trim(error%message))
   call f%open(filename, error)
   do i = 1, 4
      x = 0._R8P
      select case(i)
      case(1)
         call f%read('/links/absolute', x, error)
      case(2)
         call f%read('/links/relative', x, error)
      case(3)
         call f%read('/links/group/x', x, error)
      case(4)
         call f%read('/deep/made/link', x, error)
      endselect
      call check(.not.error%failed() .and. all(x == [1._R8P, 2._R8P, 3._R8P]), 'read through a link '//trim(error%message))
   enddo
   call check(.not.f%has('/links/dangling'), 'a dangling link leads nowhere')
   call f%link_target('/links/relative', target, error)
   call check(.not.error%failed() .and. target == 'absolute', 'the path of a relative link: '//target)
   call f%link_target('/links/dangling', target, error)
   call check(.not.error%failed() .and. target == '/not/here', 'the path of a dangling link: '//target)
   call f%link_target('/data/x', target, error)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'not a soft link: '//trim(error%message))
   call f%link_target('/links/none', target, error)
   call check(error%code == HDF5_ERROR_NOT_FOUND, 'no link: '//trim(error%message))
   call f%close(error)
   call f%open(filename, error, action='readwrite')
   call f%link('/links/later', '/data/x', error)
   call check(.not.error%failed(), 'a link added to a file changed '//trim(error%message))
   call f%close(error)
   call f%open(filename, error)
   call f%read('/links/later', x, error)
   call check(.not.error%failed() .and. all(x == [1._R8P, 2._R8P, 3._R8P]), 'read through the link added '// &
              trim(error%message))
   call f%link_target('/links/absolute', target, error)
   call check(.not.error%failed() .and. target == '/data/x', 'the links there before kept: '//target)
   call f%close(error)
   if (.not.is_kept) call delete(filename)
   endsubroutine test_soft

   function scrambled(i) result(name)
   !< The name of the i-th dataset of a dense group: made in an order that is not that of the names.
   integer(I4P), intent(in) :: i    !< Its order of creation, from 0.
   character(3)             :: name !< Its name.

   write(name, '(A,I2.2)') 'n', mod(37_I4P * i, 40_I4P)
   endfunction scrambled

   function is_list(list, expected) result(is_equal)
   !< Return true if a list of names is the one expected.
   character(*), intent(in) :: list(:)     !< The names.
   character(*), intent(in) :: expected(:) !< Those expected.
   logical                  :: is_equal    !< They are.
   integer(I4P)             :: i           !< Counter.

   is_equal = size(list) == size(expected)
   if (.not.is_equal) return
   do i = 1_I4P, size(list, kind=I4P)
      is_equal = is_equal .and. trim(list(i)) == trim(expected(i))
   enddo
   endfunction is_list

   subroutine test_order(filename)
   !< Groups of a file of HDFor that keep the order their links are made in: compact and dense, written, listed, changed.
   character(*), intent(in)  :: filename !< The file.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   character(:), allocatable :: list(:)  !< Names of a group.
   character(5)              :: dense(42) !< Names of the dense group, in the order they are made, then those added.
   integer(I4P)              :: i        !< Counter.

   call f%create(filename, error, track_order=.true.)
   do i = 1, size(MADE)
      call f%write('/compact/'//trim(MADE(i)), i, error)
   enddo
   call f%link('/compact/soft', '/compact/alph', error)
   do i = 0, 39
      dense(i+1) = scrambled(i)
      call f%write('/dense/'//trim(dense(i+1)), i, error)
   enddo
   call f%create_group('/dense/sub/inner', error)
   call check(.not.error%failed(), 'written with the order of creation kept '//trim(error%message))
   call f%close(error)
   call f%open(filename, error)
   call f%names('/compact', list, error, order='creation')
   call check(.not.error%failed() .and. is_list(list, [character(5) :: MADE, 'soft']), 'compact, by creation')
   call f%names('/compact', list, error)
   call check(.not.error%failed() .and. is_list(list, ['alph', 'beta', 'delt', 'mu  ', 'omeg', 'soft', 'zeta']), &
              'a compact group, by name')
   call f%names('/dense', list, error, order='creation')
   dense(41) = 'sub'
   dense(42) = 'added'
   call check(.not.error%failed() .and. is_list(list, dense(1:41)), 'dense, by creation')
   call f%names('/', list, error, order='creation')
   call check(.not.error%failed() .and. is_list(list, ['compact', 'dense  ']), 'the root, in the order of creation')
   call f%names('/dense/sub', list, error, order='creation')
   call check(.not.error%failed() .and. is_list(list, ['inner']), 'a group made inside keeps the order too')
   call f%names('/compact', list, error, order='age')
   call check(error%code == HDF5_ERROR_ARGUMENT, 'an order that is not one: '//trim(error%message))
   call f%close(error)
   call f%open(filename, error, action='readwrite')
   call f%write('/compact/added', 7, error)
   call f%write('/dense/added', 7, error)
   call check(.not.error%failed(), 'added to the groups that keep the order '//trim(error%message))
   call f%close(error)
   call f%open(filename, error)
   call f%names('/compact', list, error, order='creation')
   call check(.not.error%failed() .and. is_list(list, [character(5) :: MADE, 'soft', 'added']), 'compact changed, by creation')
   call f%names('/dense', list, error, order='creation')
   call check(.not.error%failed() .and. is_list(list, dense), 'dense changed, by creation')
   call f%close(error)
   call f%create(filename//'.plain.h5', error)
   call f%write('/x', 1, error)
   call f%create_group('/assembly', error, track_order=.true.) ! one group that keeps the order, in a file that does not
   do i = 1, size(MADE)
      call f%create_group('/assembly/'//trim(MADE(i)), error)
   enddo
   call f%create_group('/assembly/zeta/flat', error, track_order=.false.)
   call f%write('/assembly/zeta/flat/b', 1, error)
   call f%write('/assembly/zeta/flat/a', 1, error)
   call check(.not.error%failed(), 'a group that keeps the order, in a file that does not '//trim(error%message))
   call f%create_group('/assembly', error, track_order=.true.)
   call check(.not.error%failed(), 'a group that keeps the order, made again as it is '//trim(error%message))
   call f%create_group('/assembly', error, track_order=.false.)
   call check(error%code == HDF5_ERROR_EXISTS, 'a group that keeps the order, made again not to: '//trim(error%message))
   call f%close(error)
   call f%open(filename//'.plain.h5', error)
   call f%names('/', list, error, order='creation')
   call check(error%code == HDF5_ERROR_UNSUPPORTED, 'a group that does not keep the order: '//trim(error%message))
   call f%names('/assembly', list, error, order='creation')
   call check(.not.error%failed() .and. is_list(list, MADE), 'the group made to keep the order, by creation')
   call f%names('/assembly/zeta', list, error, order='creation')
   call check(.not.error%failed() .and. is_list(list, ['flat']), 'a group made inside it keeps the order too')
   call f%names('/assembly/zeta/flat', list, error, order='creation')
   call check(error%code == HDF5_ERROR_UNSUPPORTED, 'a group made inside it not to keep the order: '//trim(error%message))
   call f%close(error)
   if (.not.is_kept) call delete(filename//'.plain.h5')
   if (.not.is_kept) call delete(filename)
   endsubroutine test_order

   subroutine test_library_order(filename)
   !< The groups of the library that keep the order of creation (src/tests/files/ordered.h5): listed in it, then changed.
   character(*), intent(in)  :: filename !< The copy changed.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   character(:), allocatable :: list(:)  !< Names of a group.
   character(5), parameter   :: LIBRARY(7) = ['zeta ', 'alpha', 'mu   ', 'beta ', 'omega', 'delta', 'soft '] !< Its order.
   character(5)              :: dense(41) !< Names of its dense group, in the order they were made, then the one added.
   integer(I4P)              :: status   !< Exit status of the copy.
   integer(I4P)              :: i        !< Counter.

   do i = 0, 39
      dense(i+1) = scrambled(i)
   enddo
   call f%open(REFERENCE//'ordered.h5', error)
   call f%names('/compact', list, error, order='creation')
   call check(.not.error%failed() .and. is_list(list, LIBRARY), 'a compact group of the library, in the order')
   call f%names('/dense', list, error, order='creation')
   call check(.not.error%failed() .and. is_list(list, dense(1:40)), 'a dense group of the library, in the order')
   call f%names('/plain', list, error, order='creation')
   call check(error%code == HDF5_ERROR_UNSUPPORTED, 'a group of the library that does not keep it')
   call f%close(error)
   call execute_command_line('cp '//REFERENCE//'ordered.h5 '//filename, exitstat=status)
   call f%open(filename, error, action='readwrite')
   call f%write('/compact/added', 7, error)
   call f%write('/dense/added', 7, error)
   call f%write('/plain/added', 7, error)
   call check(status == 0_I4P .and. .not.error%failed(), 'added to the groups of the library '//trim(error%message))
   call f%close(error)
   call f%open(filename, error)
   call f%names('/compact', list, error, order='creation')
   call check(.not.error%failed() .and. is_list(list, [character(5) :: LIBRARY, 'added']), 'library compact changed')
   call f%names('/dense', list, error, order='creation')
   dense(41) = 'added'
   call check(.not.error%failed() .and. is_list(list, dense), 'library dense changed')
   call f%names('/plain', list, error)
   call check(.not.error%failed() .and. is_list(list, ['added', 'x    ']), 'a group of the library changed, by name')
   call f%close(error)
   if (.not.is_kept) call delete(filename)
   endsubroutine test_library_order

   function flat(path) result(name)
   !< The name of the copy of a dataset: its path, the slashes made double underscores.
   character(*), intent(in)  :: path !< Path of the dataset.
   character(:), allocatable :: name !< Name of its copy.
   integer(I4P)              :: i    !< Counter.

   name = ''
   do i = 1_I4P, len_trim(path, kind=I4P)
      if (path(i:i) == '/') then
         name = name//'__'
      else
         name = name//path(i:i)
      endif
   enddo
   endfunction flat

   subroutine same_object(f, path, copy, what)
   !< Check that a copy has the kind, the dimensions and the attributes of its source.
   type(hdf5_file), intent(inout) :: f        !< The file.
   character(*),    intent(in)    :: path     !< Path of the source.
   character(*),    intent(in)    :: copy     !< Path of the copy.
   character(*),    intent(in)    :: what     !< What is checked.
   type(hdf5_error)               :: error    !< The error.
   integer(I8P), allocatable      :: dims(:), dims_copy(:) !< Their dimensions.
   character(:), allocatable      :: names(:), names_copy(:) !< Names of their attributes.
   logical                        :: is_same  !< They are the same.

   is_same = f%kind_of(path) == f%kind_of(copy)
   call f%dims(path, dims, error)
   call f%dims(copy, dims_copy, error)
   if (allocated(dims) .and. allocated(dims_copy)) then
      is_same = is_same .and. size(dims) == size(dims_copy)
      if (is_same) is_same = all(dims == dims_copy)
   endif
   call f%attribute_names(path, names, error)
   call f%attribute_names(copy, names_copy, error)
   is_same = is_same .and. is_list(names_copy, names)
   call check(is_same, what//': '//path//' as '//copy)
   endsubroutine same_object

   subroutine test_copy(filename)
   !< Datasets of a file of HDFor copied: contiguous, compressed, growing, text, a number; while it is written, then changed.
   character(*), intent(in)  :: filename !< The file.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_dataset)        :: d        !< A dataset that grows.
   type(hdf5_error)          :: error    !< The error.
   real(R8P)                 :: x(3,4), y(3,4) !< A dataset, its copy.
   real(R8P)                 :: series(3,7) !< A dataset that grows.
   real(R4P)                 :: packed(40,30), packed_copy(40,30) !< A dataset compressed, its copy.
   character(5)              :: words(3) !< A dataset of text.
   integer(I4P)              :: one      !< A number.
   integer(I4P)              :: i, j     !< Counters.
   logical                   :: is_right !< Every copy is made.
   character(8), parameter   :: SOURCES(5) = ['plain   ', 'packed  ', 'series  ', 'words   ', 'one     '] !< What is copied.

   x = reshape([(real(i, R8P), i=1, 12)], [3, 4])
   packed = reshape([(real(mod(i, 17), R4P), i=1, 1200)], [40, 30])
   call f%create(filename, error)
   call f%write('/src/plain', x, error)
   call f%write('/src/plain', 'metres', error, attribute='units')
   call f%write('/src/plain', 2.5_R8P, error, attribute='scale')
   call f%write('/src/packed', packed, error, compression=6_I4P)
   call f%declare('/src/series', 0._R8P, [3_I8P, 0_I8P], error, max_dims=[3_I8P, HDF5_UNLIMITED])
   d = f%dataset('/src/series', error)
   do j = 1, 7
      series(:,j) = [1._R8P, 2._R8P, 3._R8P] * j
      call f%append(d, series(:,j), error)
   enddo
   call f%write('/src/words', ['alpha', 'beta ', 'gamma'], error)
   call f%write('/src/one', 42_I4P, error)
   call f%link('/src/soft', '/src/plain', error)
   is_right = .not.error%failed()
   do i = 1, size(SOURCES)
      call f%copy('/src/'//trim(SOURCES(i)), '/copies/'//trim(SOURCES(i)), error)
      is_right = is_right .and. .not.error%failed()
      if (error%failed()) print '(A)', trim(error%message)
   enddo
   call f%copy('/copies/plain', '/copies/of/a/copy', error)
   call check(is_right .and. .not.error%failed(), 'copies made while the file is written '//trim(error%message))
   call f%copy('/src/plain', '/copies/plain', error)
   call check(error%code == HDF5_ERROR_EXISTS, 'a copy where there is one: '//trim(error%message))
   call f%copy('/src/none', '/copies/none', error)
   call check(error%code == HDF5_ERROR_NOT_FOUND, 'a copy of nothing: '//trim(error%message))
   call f%copy('/src', '/copies/group', error)
   call check(error%code == HDF5_ERROR_UNSUPPORTED, 'a copy of a group: '//trim(error%message))
   call f%copy('/src/soft', '/copies/soft', error)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'a copy of a soft link: '//trim(error%message))
   call f%write('/src/later', 1_I4P, error)
   call check(.not.error%failed(), 'written after the copies '//trim(error%message))
   call f%close(error)
   call check(.not.error%failed(), 'closed '//trim(error%message))
   call f%open(filename, error, action='readwrite')
   call f%copy('/src/plain', '/changed/plain', error)
   call check(.not.error%failed(), 'a copy in a file changed '//trim(error%message))
   call f%copy('/copies/packed', '/changed/packed', error)
   call check(.not.error%failed(), 'a copy of a copy in a file changed '//trim(error%message))
   call f%close(error)
   call f%open(filename, error)
   y = 0._R8P
   call f%read('/copies/plain', y, error)
   call check(.not.error%failed() .and. all(y == x), 'the copy of a dataset')
   y = 0._R8P
   call f%read('/copies/of/a/copy', y, error)
   call check(.not.error%failed() .and. all(y == x), 'the copy of a copy')
   y = 0._R8P
   call f%read('/changed/plain', y, error)
   call check(.not.error%failed() .and. all(y == x), 'the copy in a file changed')
   packed_copy = 0._R4P
   call f%read('/copies/packed', packed_copy, error)
   call check(.not.error%failed() .and. all(packed_copy == packed), 'the copy of a compressed dataset')
   packed_copy = 0._R4P
   call f%read('/changed/packed', packed_copy, error)
   call check(.not.error%failed() .and. all(packed_copy == packed), 'the copy of a copy in a file changed')
   y(:,1:3) = 0._R8P
   call f%read('/copies/series', series, error)
   call check(.not.error%failed() .and. all(series(:,7) == [7._R8P, 14._R8P, 21._R8P]), 'the copy of a dataset that grows')
   words = ''
   call f%read('/copies/words', words, error)
   call check(.not.error%failed() .and. words(3) == 'gamma', 'the copy of a text')
   one = 0_I4P
   call f%read('/copies/one', one, error)
   call check(.not.error%failed() .and. one == 42_I4P, 'the copy of a number')
   do i = 1, size(SOURCES)
      call same_object(f, '/src/'//trim(SOURCES(i)), '/copies/'//trim(SOURCES(i)), 'the copy is the same')
   enddo
   call f%close(error)
   if (.not.is_kept) call delete(filename)
   endsubroutine test_copy

   subroutine test_library_copy(label, sources)
   !< Datasets of a reference file of the library copied in a copy of the file, to /copies/<their path, flat>: HDFor reads both
   !< alike; check_links.py compares their data and attributes. What HDFor does not read (outside/, refused/) may be refused.
   character(*), intent(in)  :: label      !< The file, without .h5.
   character(*), intent(in)  :: sources(:) !< The datasets copied.
   character(:), allocatable :: filename   !< The copy of the file.
   type(hdf5_file)           :: f          !< The file.
   type(hdf5_error)          :: error      !< The error.
   integer(I4P)              :: status     !< Exit status of the copy of the file.
   integer(I4P)              :: copied     !< Datasets copied.
   integer(I4P)              :: refused    !< Datasets refused.
   integer(I4P)              :: i          !< Counter.
   logical                   :: may_refuse !< HDFor may refuse to copy it.

   filename = output//'hdfor_copied_'//label//'.h5'
   call execute_command_line('cp '//REFERENCE//label//'.h5 '//filename, exitstat=status)
   call f%open(filename, error, action='readwrite')
   call check(status == 0_I4P .and. .not.error%failed(), 'opened to copy: '//label)
   copied = 0_I4P
   refused = 0_I4P
   do i = 1, size(sources)
      may_refuse = index(sources(i), 'outside/') == 1 .or. index(sources(i), 'refused/') == 1
      call f%copy(trim(sources(i)), '/copies/'//flat(sources(i)), error)
      if (error%failed() .and. may_refuse .and. error%code == HDF5_ERROR_UNSUPPORTED) then
         refused = refused + 1_I4P
      else
         call check(.not.error%failed(), label//': copied '//trim(sources(i))//' '//trim(error%message))
         copied = copied + 1_I4P
      endif
   enddo
   call f%close(error)
   call check(.not.error%failed(), label//': closed '//trim(error%message))
   call f%open(filename, error)
   do i = 1, size(sources)
      if (.not.f%has('/copies/'//flat(sources(i)))) cycle
      call same_object(f, trim(sources(i)), '/copies/'//flat(sources(i)), label)
   enddo
   call f%close(error)
   print '(A,I0,A,I0,A)', 'hdfor_test_links: '//label//': ', copied, ' copied, ', refused, ' refused by name'
   if (.not.is_kept) call delete(filename)
   endsubroutine test_library_copy

   subroutine delete(filename)
   !< Delete a file.
   character(*), intent(in) :: filename !< The file.
   integer(I4P)             :: unit, ios !< Its unit, status.

   open(newunit=unit, file=filename, status='old', iostat=ios)
   if (ios == 0_I4P) close(unit, status='delete')
   endsubroutine delete
endprogram hdfor_test_links

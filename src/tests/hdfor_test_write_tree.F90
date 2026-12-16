!< HDFor test: groups, attributes and `flush` of a file being written.
program hdfor_test_write_tree
!< HDFor test: groups, attributes and `flush` of a file being written.
!<
!< With the environment variable HDFOR_TEST_OUTPUT the files go to that directory and stay there, for scripts/judge.py.
use hdfor
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
character(:), allocatable :: output       !< Directory of the files.
character(512)            :: argument     !< Value of the environment variable.
logical                   :: is_kept      !< The files stay.
integer(I4P)              :: checks = 0   !< Checks done.
integer(I4P)              :: failures = 0 !< Checks failed.

call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
is_kept = argument /= ''
output = ''
if (is_kept) output = trim(argument)//'/'
call test_tree(output//'hdfor_written_tree.h5')
call test_attributes(output//'hdfor_written_attributes.h5')
call test_flush(output//'hdfor_written_flush.h5')
if (failures > 0) error stop 'hdfor_test_write_tree: failed'
print '(A,I0,A)', 'hdfor_test_write_tree: ok (', checks, ' checks)'
contains
   subroutine check(passed, what)
   !< Count a check, and tell which one failed.
   logical,      intent(in) :: passed !< The check holds.
   character(*), intent(in) :: what   !< What is checked.

   checks = checks + 1
   if (passed) return
   failures = failures + 1
   print '(A)', 'failed: '//what
   endsubroutine check

   subroutine delete(filename)
   !< Delete a file, unless the files are to stay.
   character(*), intent(in) :: filename !< Its name.
   integer(I4P)             :: unit     !< Logical unit.

   if (is_kept) return
   open(newunit=unit, file=filename, status='old')
   close(unit, status='delete')
   endsubroutine delete

   function path_of(a, b, c, d) result(path)
   !< Return the path of a dataset of the tree.
   integer(I4P), intent(in) :: a, b, c, d !< Place at each level.
   character(29)            :: path       !< The path.

   write(path, '(3(A,I2.2),A,I4.4)') '/zone', a, '/block', b, '/patch', c, '/q', d
   endfunction path_of

   subroutine test_tree(filename)
   !< Four levels, 1 to 1000 objects in a group.
   character(*), intent(in)  :: filename !< Name of the file.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   character(:), allocatable :: list(:)  !< Names.
   integer(I4P), parameter   :: LEAVES(3) = [1, 10, 1000] !< Datasets of a group.
   integer(I4P)              :: a, b, c, d !< Counters.
   integer(I4P)              :: x        !< Data.
   logical                   :: is_right !< Everything is right.

   call f%create(filename, error)
   is_right = .not.error%failed()
   do a = 1, 2
      do b = 1, 9
         do c = 1, 3
            do d = 1, LEAVES(c)
               if (c == 3 .and. (a > 1 .or. b > 1)) cycle ! the large group once
               call f%write(path_of(a, b, c, d), 1000000*a + 100000*b + 10000*c + d, error)
               is_right = is_right .and. .not.error%failed()
            enddo
         enddo
      enddo
   enddo
   call check(is_right, 'a tree written '//trim(error%message))
   call f%create_group('/empty/group/', error)
   call check(.not.error%failed(), 'an empty group '//trim(error%message))
   call f%create_group('/empty/group', error)
   call check(.not.error%failed(), 'a group that exists is not an error')
   call f%create_group('/zone01/block01/patch01/q0001', error)
   call check(error%code == HDF5_ERROR_EXISTS, 'a group in the place of a dataset')
   call f%create_group('/', error)
   call check(.not.error%failed(), 'the root is always there')
   call check(f%has('/zone02/block09') .and. .not.f%has('/zone03'), 'what the file holds')
   call f%write('/empty', 'nothing here', error, attribute='note')
   call f%write('/', 2, error, attribute='zones')
   call check(.not.error%failed(), 'attributes of groups '//trim(error%message))
   call f%close(error)
   call check(.not.error%failed(), 'the tree closed '//trim(error%message))
   call f%open(filename, error)
   is_right = .not.error%failed()
   do a = 1, 2
      do b = 1, 9
         do c = 1, 3
            do d = 1, LEAVES(c)
               if (c == 3 .and. (a > 1 .or. b > 1)) cycle
               call f%read(path_of(a, b, c, d), x, error)
               is_right = is_right .and. .not.error%failed() .and. x == 1000000*a + 100000*b + 10000*c + d
            enddo
         enddo
      enddo
   enddo
   call check(is_right, 'the tree read back '//trim(error%message))
   call f%names('/', list, error)
   call check(size(list) == 3, 'the root listed')
   call f%names('/zone01', list, error)
   call check(size(list) == 9, 'a group of 9 listed')
   call f%names('/zone01/block01/patch03', list, error)
   call check(size(list) == 1000, 'a group of 1000 listed')
   call f%names('/empty/group', list, error)
   call check(size(list) == 0 .and. .not.error%failed(), 'an empty group listed')
   call f%read('/', x, error, attribute='zones')
   call check(.not.error%failed() .and. x == 2, 'an attribute of the root')
   call f%close
   call delete(filename)
   endsubroutine test_tree

   subroutine test_attributes(filename)
   !< Attributes of every kind, many, and as large as the format allows.
   character(*), intent(in)  :: filename !< Name of the file.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   integer(I1P), allocatable :: large(:) !< An attribute of 64 kB.
   integer(I1P), allocatable :: i1(:)    !< Integers.
   integer(I2P), allocatable :: i2(:)    !< Integers.
   integer(I4P), allocatable :: i4(:)    !< Integers.
   integer(I8P), allocatable :: i8(:)    !< Integers.
   real(R4P), allocatable    :: r4(:)    !< Reals.
   real(R8P), allocatable    :: r8(:)    !< Reals.
   character(:), allocatable :: t(:)     !< Texts.
   character(:), allocatable :: list(:)  !< Names.
   character(4)              :: name     !< Name of an attribute.
   integer(I4P)              :: x        !< Data.
   integer(I4P)              :: i        !< Counter.
   logical                   :: is_right !< Everything is right.

   allocate(large(65495)) ! with name, kind and shape, 65535 bytes: the most a message holds
   do i = 1, size(large)
      large(i) = int(mod(i, 127), I1P)
   enddo
   call f%create(filename, error)
   call f%write('/q', [1._R8P, 2._R8P], error)
   call f%write('/q', [1_I1P, -2_I1P], error, attribute='I1P')
   call f%write('/q', [1_I2P, -2_I2P], error, attribute='I2P')
   call f%write('/q', [1_I4P, -2_I4P], error, attribute='I4P')
   call f%write('/q', [1_I8P, -2_I8P], error, attribute='I8P')
   call f%write('/q', [1._R4P, -0.1_R4P], error, attribute='R4P')
   call f%write('/q', [1._R8P, -0.1_R8P], error, attribute='R8P')
   call f%write('/q', ['x ', 'yz'], error, attribute='text')
   call check(.not.error%failed(), 'attributes of every kind '//trim(error%message))
   call f%write('/many', 0, error)
   do i = 1, 100
      write(name, '(A,I3.3)') 'a', i
      call f%write('/many', i, error, attribute=name)
   enddo
   call check(.not.error%failed(), 'a hundred attributes '//trim(error%message))
   call f%write('/large', 0, error)
   call f%write('/large', large, error, attribute='large1')
   call check(.not.error%failed(), 'an attribute of 64 kB '//trim(error%message))
   call f%write('/large', large, error, attribute='large2')
   call check(.not.error%failed(), 'and another '//trim(error%message))
   call f%write('/large', [large, 0_I1P], error, attribute='large3')
   call check(error%code == HDF5_ERROR_ARGUMENT, 'one byte more is an error: '//trim(error%message))
   call f%write('/large', [(1._R8P, i=1, 70000)], error, attribute='large3')
   call check(error%code == HDF5_ERROR_ARGUMENT, 'and so is half a megabyte')
   call f%close(error)
   call check(.not.error%failed(), 'the attributes closed '//trim(error%message))
   call f%open(filename, error)
   call f%read_allocatable('/q', i1, error, attribute='I1P')
   is_right = .not.error%failed() .and. all(i1 == [1_I1P, -2_I1P])
   call f%read_allocatable('/q', i2, error, attribute='I2P')
   is_right = is_right .and. .not.error%failed() .and. all(i2 == [1_I2P, -2_I2P])
   call f%read_allocatable('/q', i4, error, attribute='I4P')
   is_right = is_right .and. .not.error%failed() .and. all(i4 == [1_I4P, -2_I4P])
   call f%read_allocatable('/q', i8, error, attribute='I8P')
   is_right = is_right .and. .not.error%failed() .and. all(i8 == [1_I8P, -2_I8P])
   call f%read_allocatable('/q', r4, error, attribute='R4P')
   is_right = is_right .and. .not.error%failed() .and. all(r4 == [1._R4P, -0.1_R4P])
   call f%read_allocatable('/q', r8, error, attribute='R8P')
   is_right = is_right .and. .not.error%failed() .and. all(r8 == [1._R8P, -0.1_R8P])
   call f%read_allocatable('/q', t, error, attribute='text')
   is_right = is_right .and. .not.error%failed() .and. t(1) == 'x' .and. t(2) == 'yz'
   call check(is_right, 'attributes of every kind read back '//trim(error%message))
   call f%attribute_names('/many', list, error)
   call check(size(list) == 100, 'a hundred attributes listed')
   is_right = .true.
   do i = 1, 100
      write(name, '(A,I3.3)') 'a', i
      call f%read('/many', x, error, attribute=name)
      is_right = is_right .and. .not.error%failed() .and. x == i
   enddo
   call check(is_right, 'and read back')
   call f%read_allocatable('/large', i1, error, attribute='large2')
   call check(.not.error%failed() .and. size(i1) == size(large), 'an attribute of 64 kB read back')
   call check(all(i1 == large), 'and its values')
   call check(.not.f%has('/large', attribute='large3'), 'what was refused is not there')
   call f%close
   call delete(filename)
   endsubroutine test_attributes

   subroutine test_flush(filename)
   !< A file flushed twice, then closed: each time it holds what was written so far.
   character(*), intent(in)  :: filename !< Name of the file.
   type(hdf5_file)           :: f        !< The file being written.
   type(hdf5_file)           :: g        !< The same, being read.
   type(hdf5_error)          :: error    !< The error.
   character(:), allocatable :: list(:)  !< Names.
   character(5)              :: name     !< Name of a dataset.
   real(R8P)                 :: x(100)   !< Data.
   integer(I4P)              :: i, k     !< Counters.
   logical                   :: is_right !< Everything is right.

   call f%create(filename, error)
   do k = 1, 3
      do i = 1, 7
         write(name, '(A,I1,A,I1)') 'q', k, '_', i
         x = real(100 * k + 10 * i, R8P)
         call f%write('/data/'//name, x, error)
      enddo
      call f%write('/data/'//name, k, error, attribute='step')
      if (k < 3) then
         call f%flush(error)
      else
         call f%close(error)
      endif
      call check(.not.error%failed(), 'flushed, or closed '//trim(error%message))
      ! a copy is read: a file cannot be open twice in a Fortran program
      call execute_command_line('cp '//filename//' '//filename//'.copy')
      call g%open(filename//'.copy', error)
      call g%names('/data', list, error)
      call check(size(list) == 7 * k .and. .not.error%failed(), 'what was written so far is there')
      is_right = .true.
      do i = 1, size(list)
         call g%read('/data/'//list(i), x, error)
         is_right = is_right .and. .not.error%failed() .and. all(x == x(1))
         is_right = is_right .and. nint(x(1)) == 100 * ((i-1)/7 + 1) + 10 * (mod(i-1, 7) + 1)
      enddo
      call check(is_right, 'and right')
      call g%close
      open(newunit=i, file=filename//'.copy', status='old')
      close(i, status='delete')
   enddo
   call f%flush(error)
   call check(error%code == HDF5_ERROR_STATE, 'a file that is closed cannot be flushed')
   call delete(filename)
   endsubroutine test_flush
endprogram hdfor_test_write_tree

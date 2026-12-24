!< HDFor test: 1000 random changes of a file, then the file written again without the space nothing uses (szaghi/HDFor#4 6.1).
program hdfor_test_changes_random
!< HDFor test: 1000 random changes of a file, then the file written again without the space nothing uses (szaghi/HDFor#4 6.1).
!<
!< A model in memory (datasets of integers under four groups, each with an attribute or none) and a file changed with it, in
!< 100 sessions of 10 changes, each session the file opened to change it: a dataset added, deleted or moved (to another group,
!< another name), a group deleted with all it holds, an attribute added (replaced) or renamed. Then `compact` writes it again:
!< both files hold what the model holds, no more (`visit`), every value and attribute; the file compacted is no larger than
!< 1.2 times the same content written once. The random numbers are fixed (a linear congruential generator): the same changes
!< every run. With HDFOR_TEST_OUTPUT the files stay (hdfor_changed_random.h5, hdfor_changed_random_compact.h5,
!< hdfor_changed_random_once.h5) for the judges.
use hdfor
use penf, only : I4P, I8P
implicit none
integer, parameter        :: MOST = 400            !< Most datasets of the model.
integer, parameter        :: GROUPS = 4            !< Its groups.
character(64)             :: paths(MOST)           !< The path of each dataset of the model, blank if gone.
integer(I4P)              :: lengths(MOST)         !< Its elements.
integer(I4P)              :: seeds(MOST)           !< The seed of its values.
character(16)             :: attributes(MOST)      !< The name of its attribute, blank if none.
integer(I4P)              :: attribute_values(MOST) !< Its value.
logical                   :: groups_there(GROUPS)  !< The group is there.
integer(I8P)              :: state = 12345_I8P      !< The random generator.
character(512)            :: argument              !< HDFOR_TEST_OUTPUT.
character(:), allocatable :: dir                   !< Where the files go.
character(:), allocatable :: changed, compacted, once !< The files.
type(hdf5_file)           :: f                     !< The file.
type(hdf5_error)          :: error                 !< The error.
integer(I4P)              :: checks = 0            !< Checks done.
integer(I4P)              :: failures = 0          !< Checks failed.
integer(I4P)              :: session, change, n, counts(6) !< Counters, the changes of each kind.
integer(I8P)              :: size_changed, size_compacted, size_once !< Bytes of the files.

call get_environment_variable('HDFOR_TEST_OUTPUT', argument)
dir = ''
if (argument /= '') dir = trim(argument)//'/'
changed = dir//'hdfor_changed_random.h5'
compacted = dir//'hdfor_changed_random_compact.h5'
once = dir//'hdfor_changed_random_once.h5'
paths = ''
attributes = ''
groups_there = .false.
counts = 0
n = 0
call f%create(changed, error)
call f%close(error)
do session = 1, 100
   call f%open(changed, error, action='readwrite')
   call check(.not.error%failed(), 'opened to change, session '//text(session)//' '//trim(error%message))
   do change = 1, 10
      call one_change()
   enddo
   call f%close(error)
   call check(.not.error%failed(), 'closed, session '//text(session)//' '//trim(error%message))
   if (failures > 0) exit
enddo
print '(A,6(I0,A))', 'hdfor_test_changes_random: ', counts(1), ' added, ', counts(2), ' deleted, ', counts(3), ' moved, ', &
      counts(4), ' groups deleted, ', counts(5), ' attributes written, ', counts(6), ' renamed'
call verify(changed, 'the file changed')
call compact(changed, compacted, error)
call check(.not.error%failed(), 'compacted '//trim(error%message))
call verify(compacted, 'the file compacted')
call write_once(once)
call test_errors(dir//'hdfor_changed_random_errors.h5')
inquire(file=changed, size=size_changed)
inquire(file=compacted, size=size_compacted)
inquire(file=once, size=size_once)
print '(A,3(I0,A))', 'hdfor_test_changes_random: ', size_changed, ' bytes changed, ', size_compacted, ' compacted, ', &
      size_once, ' written once'
call check(real(size_compacted) <= 1.2 * real(size_once), 'the file compacted no larger than 1.2 times written once')
if (argument == '') then
   call delete_file(changed)
   call delete_file(compacted)
   call delete_file(once)
endif
if (failures > 0) error stop 'hdfor_test_changes_random: failed'
print '(A,I0,A)', 'hdfor_test_changes_random: ok (', checks, ' checks)'
contains
   subroutine one_change()
   !< Do one change at random, to the file and to the model.
   integer(I4P)              :: what, k, g     !< The change, a dataset, a group.
   integer(I4P), allocatable :: values(:)      !< Values of a dataset.
   character(64)             :: to             !< A new path.

   what = random(100)
   if (what < 40 .or. n == 0) then ! a dataset added
      k = free_slot()
      if (k == 0) return
      g = random(GROUPS) + 1
      write(paths(k), '(A,I0,A,I0)') '/g', g, '/d', k
      lengths(k) = random(200) + 1
      seeds(k) = random(1000)
      values = values_of(k)
      call f%write(trim(paths(k)), values, error)
      call check(.not.error%failed(), 'added '//trim(paths(k))//' '//trim(error%message))
      groups_there(g) = .true.
      n = n + 1
      counts(1) = counts(1) + 1
   elseif (what < 60) then ! a dataset deleted
      k = some_dataset()
      call f%delete(trim(paths(k)), error)
      call check(.not.error%failed(), 'deleted '//trim(paths(k))//' '//trim(error%message))
      paths(k) = ''
      attributes(k) = ''
      n = n - 1
      counts(2) = counts(2) + 1
   elseif (what < 75) then ! a dataset moved, to another group, another name
      k = some_dataset()
      g = random(GROUPS) + 1
      write(to, '(A,I0,A,I0,A,I0)') '/g', g, '/m', k, '_', session * 100 + change
      call f%move(trim(paths(k)), trim(to), error)
      call check(.not.error%failed(), 'moved '//trim(paths(k))//' to '//trim(to)//' '//trim(error%message))
      paths(k) = to
      groups_there(g) = .true.
      counts(3) = counts(3) + 1
   elseif (what < 78) then ! a group deleted, with all it holds
      g = random(GROUPS) + 1
      if (.not.groups_there(g)) return
      call f%delete('/g'//text(g), error)
      call check(.not.error%failed(), 'deleted the group /g'//text(g)//' '//trim(error%message))
      groups_there(g) = .false.
      do k = 1, MOST
         if (len_trim(paths(k)) == 0) cycle
         if (index(paths(k), '/g'//text(g)//'/') == 1) then
            paths(k) = ''
            attributes(k) = ''
            n = n - 1
         endif
      enddo
      counts(4) = counts(4) + 1
   elseif (what < 92) then ! an attribute written, or written again
      k = some_dataset()
      if (len_trim(attributes(k)) > 0) then
         call f%delete(trim(paths(k)), error, attribute=trim(attributes(k)))
         call check(.not.error%failed(), 'an attribute deleted, to be written again '//trim(error%message))
      endif
      write(attributes(k), '(A,I0)') 'a', random(1000)
      attribute_values(k) = random(1000000)
      call f%write(trim(paths(k)), attribute_values(k), error, attribute=trim(attributes(k)))
      call check(.not.error%failed(), 'attribute of '//trim(paths(k))//' '//trim(error%message))
      counts(5) = counts(5) + 1
   else ! an attribute renamed
      k = some_dataset()
      if (len_trim(attributes(k)) == 0) return
      to = ''
      write(to, '(A,I0)') 'r', random(1000)
      if (trim(to) == trim(attributes(k))) return
      call f%move(trim(paths(k)), trim(to), error, attribute=trim(attributes(k)))
      call check(.not.error%failed(), 'attribute of '//trim(paths(k))//' renamed '//trim(error%message))
      attributes(k) = to(1:16)
      counts(6) = counts(6) + 1
   endif
   endsubroutine one_change

   subroutine verify(filename, what)
   !< Check that a file holds what the model holds, and no more.
   character(*), intent(in)  :: filename !< The file.
   character(*), intent(in)  :: what     !< Its name in the messages.
   type(hdf5_file)           :: r        !< It, read.
   integer(I4P), allocatable :: values(:) !< Values read.
   integer(I4P)              :: one      !< An attribute read.
   character(:), allocatable :: list(:)  !< The objects.
   integer(I4P)              :: k, g, objects, bad !< Counters.

   call r%open(filename, error)
   call check(.not.error%failed(), what//': opened '//trim(error%message))
   call r%visit('/', list, error)
   objects = count(groups_there) + n
   call check(.not.error%failed() .and. size(list) == objects, what//': '//text(size(list))//' objects, the model '// &
              text(objects))
   bad = 0
   do k = 1, MOST
      if (len_trim(paths(k)) == 0) cycle
      call r%read_allocatable(trim(paths(k)), values, error)
      if (error%failed() .or. .not.allocated(values)) then
         bad = bad + 1
         cycle
      endif
      if (size(values) /= lengths(k)) then
         bad = bad + 1
      elseif (any(values /= values_of(k))) then
         bad = bad + 1
      endif
      if (len_trim(attributes(k)) > 0) then
         call r%read(trim(paths(k)), one, error, attribute=trim(attributes(k)))
         if (error%failed() .or. one /= attribute_values(k)) bad = bad + 1
      endif
      call r%attribute_names(trim(paths(k)), list, error)
      if (size(list) /= merge(1, 0, len_trim(attributes(k)) > 0)) bad = bad + 1
   enddo
   do g = 1, GROUPS
      if (r%has('/g'//text(g)) .neqv. groups_there(g)) bad = bad + 1
   enddo
   call check(bad == 0, what//': every dataset, value and attribute as the model ('//text(bad)//' wrong)')
   call r%close
   endsubroutine verify

   subroutine test_errors(filename)
   !< What is refused: the root deleted or moved, nothing deleted or moved, a move onto an object or into itself, an attribute
   !< renamed onto another; and a group moved with all it holds.
   character(*), intent(in)  :: filename !< The file.
   type(hdf5_file)           :: w        !< It.
   integer(I4P), allocatable :: values(:) !< Values read.

   call w%create(filename, error)
   call w%write('/a/b/c', [1_I4P, 2_I4P, 3_I4P], error)
   call w%write('/a/b/c', 1_I4P, error, attribute='x')
   call w%write('/a/b/c', 2_I4P, error, attribute='y')
   call w%write('/d', [4_I4P], error)
   call w%delete('/', error)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'the root deleted: refused: '//trim(error%message))
   call w%move('/', '/z', error)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'the root moved: refused: '//trim(error%message))
   call w%delete('/nothing', error)
   call check(error%code == HDF5_ERROR_NOT_FOUND, 'nothing deleted: refused: '//trim(error%message))
   call w%move('/nothing', '/z', error)
   call check(error%code == HDF5_ERROR_NOT_FOUND, 'nothing moved: refused: '//trim(error%message))
   call w%move('/d', '/a/b/c', error)
   call check(error%code == HDF5_ERROR_EXISTS, 'a move onto an object: refused: '//trim(error%message))
   call w%move('/a', '/a/b/inside', error)
   call check(error%code == HDF5_ERROR_ARGUMENT, 'a group moved into itself: refused: '//trim(error%message))
   call w%move('/a/b/c', 'y', error, attribute='x')
   call check(error%code == HDF5_ERROR_EXISTS, 'an attribute renamed onto another: refused: '//trim(error%message))
   call w%move('/a/b', '/e/f', error) ! a group moved, with what it holds, into a group made for it
   call check(.not.error%failed(), 'a group moved into a new group '//trim(error%message))
   call w%close(error)
   call w%open(filename, error)
   call w%read_allocatable('/e/f/c', values, error)
   call check(.not.error%failed() .and. allocated(values), 'what the group held, at its new path '//trim(error%message))
   call check(.not.w%has('/a/b') .and. w%has('/a') .and. w%has('/e/f/c', attribute='y'), 'nothing left at the old path')
   call w%close
   if (argument == '') call delete_file(filename)
   endsubroutine test_errors

   subroutine write_once(filename)
   !< Write what the model holds in a file at once.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: w        !< It.
   integer(I4P)             :: k, g     !< Counters.

   call w%create(filename, error)
   do g = 1, GROUPS
      if (groups_there(g)) call w%create_group('/g'//text(g), error)
   enddo
   do k = 1, MOST
      if (len_trim(paths(k)) == 0) cycle
      call w%write(trim(paths(k)), values_of(k), error)
      if (len_trim(attributes(k)) > 0) call w%write(trim(paths(k)), attribute_values(k), error, attribute=trim(attributes(k)))
   enddo
   call w%close(error)
   call check(.not.error%failed(), 'the model written once '//trim(error%message))
   endsubroutine write_once

   function values_of(k) result(values)
   !< Return the values of a dataset of the model.
   integer(I4P), intent(in)  :: k         !< The dataset.
   integer(I4P), allocatable :: values(:) !< Its values.
   integer(I4P)              :: j         !< Counter.

   values = [(seeds(k) * 1000 + j, j=1, lengths(k))]
   endfunction values_of

   integer(I4P) function free_slot()
   !< Return a slot of the model with no dataset, 0 if none.
   do free_slot = 1, MOST
      if (len_trim(paths(free_slot)) == 0) return
   enddo
   free_slot = 0
   endfunction free_slot

   integer(I4P) function some_dataset()
   !< Return a dataset of the model, at random.
   integer(I4P) :: pick, k !< The one picked among them, counter.

   pick = random(n) + 1
   do k = 1, MOST
      if (len_trim(paths(k)) == 0) cycle
      pick = pick - 1
      if (pick == 0) exit
   enddo
   some_dataset = k
   endfunction some_dataset

   integer(I4P) function random(m)
   !< Return a number from 0 to m-1 (a linear congruential generator: the same every run).
   integer(I4P), intent(in) :: m !< How many.

   state = mod(state * 1103515245_I8P + 12345_I8P, 2147483648_I8P)
   random = int(mod(state / 65536_I8P, int(max(m, 1), I8P)), I4P)
   endfunction random

   function text(k) result(t)
   !< Return an integer as text.
   integer(I4P), intent(in)  :: k !< The integer.
   character(:), allocatable :: t !< Its text.
   character(16)             :: buffer !< Room.

   write(buffer, '(I0)') k
   t = trim(buffer)
   endfunction text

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

   subroutine delete_file(filename)
   !< Delete a file.
   character(*), intent(in) :: filename !< The file.
   integer                  :: unit, ios !< Unit, status.

   open(newunit=unit, file=filename, status='old', iostat=ios)
   if (ios == 0) close(unit, status='delete')
   endsubroutine delete_file
endprogram hdfor_test_changes_random

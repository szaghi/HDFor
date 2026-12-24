!< HDFor test: walking a file, and what is known of its objects (szaghi/HDFor#4 6.3).
program hdfor_test_walk
!< HDFor test: walking a file, and what is known of its objects (szaghi/HDFor#4 6.3).
!<
!< A file of HDFor (groups, a dataset in one piece, one compressed in chunks, attributes) is visited: every object once, depth
!< first, in the order of the names; `info` tells of each its kind, its hard links and attributes, its layout, the bytes of
!< its data and their offset, its filters; of the root, the size of the file and the version of its superblock; of an
!< attribute, its bytes. The same while the file is written. A reference file of the library: an object reached by two hard
!< links is visited once, and tells its links (1019). scripts/check_visit.py compares both with h5py on every reference file
!< and on the corpus. Errors: a visit of what is not a group, the info of nothing.
use hdfor
use penf, only : I4P, I8P, R8P
implicit none
character(*), parameter   :: FILENAME = 'hdfor_test_walk.h5' !< The file written.
type(hdf5_file)           :: f            !< The file.
type(hdf5_error)          :: error        !< The error.
type(hdf5_info)           :: about        !< What is known of an object.
character(:), allocatable :: list(:)      !< The objects visited.
real(R8P)                 :: x(10, 20)    !< A dataset.
integer(I4P)              :: checks = 0   !< Checks done.
integer(I4P)              :: failures = 0 !< Checks failed.
integer(I4P)              :: i, unit      !< Counter, logical unit.

x = reshape([(real(i, R8P), i=1, 200)], [10, 20])
call f%create(FILENAME, error)
call f%write('/b/plain', x, error)
call f%write('/b/plain', 'metres', error, attribute='units')
call f%write('/b/plain', 2_I4P, error, attribute='version')
call f%write('/a/packed', x, error, compression=6_I4P)
call f%create_group('/a/empty', error)
call f%write('/top', 7_I4P, error)
call f%visit('/', list, error) ! while it is written
call check(.not.error%failed() .and. size(list) == 6, 'visited while written: 6 objects '//trim(error%message))
call f%close(error)
call check(.not.error%failed(), 'written '//trim(error%message))

call f%open(FILENAME, error)
call f%visit('/', list, error)
call check(.not.error%failed() .and. size(list) == 6, 'visited: 6 objects '//trim(error%message))
if (size(list) == 6) call check(all(list == [character(9) :: '/a', '/a/empty', '/a/packed', '/b', '/b/plain', '/top']), &
                                'visited depth first, by name: '//join(list))
call f%visit('/b', list, error)
call check(.not.error%failed() .and. size(list) == 1, 'a group visited: 1 object')
if (size(list) == 1) call check(list(1) == '/b/plain', 'a group visited: its path from the root')
call f%info('/b/plain', about, error)
call check(.not.error%failed() .and. about%kind == 'R8P' .and. about%layout == 'contiguous', &
           'info of a dataset in one piece: '//trim(about%kind)//' '//trim(about%layout)//' '//trim(error%message))
call check(about%links == 1_I8P .and. about%attributes == 2_I8P .and. about%storage == 1600_I8P .and. about%offset > 0_I8P &
           .and. about%is_allocated .and. size(about%filters) == 0, 'its links, attributes, bytes, offset')
call f%info('/a/packed', about, error)
call check(.not.error%failed() .and. about%layout == 'chunked' .and. about%offset == -1_I8P, 'info of a dataset in chunks')
call check(size(about%filters) >= 1, 'its filters, listed')
if (size(about%filters) >= 1) call check(any(about%filters == 'deflate'), 'deflate among them: '//join(about%filters))
call check(about%storage > 0_I8P .and. about%storage < 1600_I8P, 'its bytes, compressed')
call f%info('/a', about, error)
call check(.not.error%failed() .and. about%kind == 'group' .and. len_trim(about%layout) == 0, 'info of a group')
call f%info('/', about, error)
inquire(file=FILENAME, size=i) ! no unit: the file is open in HDFor (nvfortran refuses a file on two units)
call check(.not.error%failed() .and. about%file_size == int(i, I8P) .and. about%superblock >= 2_I8P, &
           'info of the file: its size and superblock')
call f%info('/b/plain', about, error, attribute='units')
call check(.not.error%failed() .and. about%kind == 'text' .and. about%layout == 'compact' .and. about%storage > 0_I8P, &
           'info of an attribute '//trim(error%message))
call f%visit('/top', list, error)
call check(error%code == HDF5_ERROR_NOT_FOUND .and. size(list) == 0, 'a visit of a dataset: '//trim(error%message))
call f%info('/nothing', about, error)
call check(error%code == HDF5_ERROR_NOT_FOUND, 'the info of nothing: '//trim(error%message))
call f%close

call f%open('src/tests/files/superblock3.h5', error) ! hard links: groups/n1000 links again to objects visited before
call f%visit('/', list, error)
call check(.not.error%failed() .and. size(list) == 132, 'a file of the library: 132 objects, as h5py visits them')
call f%info('/groups/n1/l0000', about, error)
call check(.not.error%failed() .and. about%links == 1019_I8P, 'an object of 1019 hard links tells them (as h5py)')
call f%close

open(newunit=unit, file=FILENAME, status='old')
close(unit, status='delete')
if (failures > 0) error stop 'hdfor_test_walk: failed'
print '(A,I0,A)', 'hdfor_test_walk: ok (', checks, ' checks)'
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

   function join(names) result(text)
   !< Return names one after the other.
   character(*), intent(in)  :: names(:) !< The names.
   character(:), allocatable :: text     !< Them.
   integer                   :: k        !< Counter.

   text = ''
   do k = 1, size(names)
      text = text//trim(names(k))//' '
   enddo
   endfunction join
endprogram hdfor_test_walk

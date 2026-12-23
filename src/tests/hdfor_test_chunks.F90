!< HDFor test: datasets in chunks read, each index and filter, in each version of the format.
program hdfor_test_chunks
!< HDFor test: datasets in chunks read, each index and filter, in each version of the format.
!<
!< The files are those of scripts/make_files.py, read from the root of the repository; their values are computed here again.
use hdfor
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
character(*), parameter  :: FILES = 'src/tests/files/chunks_'     !< Where the files are.
character(*), parameter  :: SCRATCH = 'hdfor_test_chunks.tmp'     !< Scratch file.
character(11), parameter :: NAMES(4) = ['superblock0', 'superblock2', 'superblock3', 'layout5    '] !< The files: the last by
                                                                                             !< HDF5 2.0, layout version 5.
character(8), parameter  :: FILTERS(5) = ['plain   ', 'shuffle ', 'deflate ', 'fletcher', 'all     '] !< Groups of a file.
integer(I4P)             :: checks = 0   !< Checks done.
integer(I4P)             :: failures = 0 !< Checks failed.
integer(I4P)             :: i            !< Counter.

do i = 1, size(NAMES)
   call test_file(FILES//trim(NAMES(i))//'.h5', i >= 3)
enddo
do i = 1, size(NAMES)
   call test_damage(FILES//trim(NAMES(i))//'.h5')
enddo
call test_limits
if (failures > 0) error stop 'hdfor_test_chunks: failed'
print '(A,I0,A)', 'hdfor_test_chunks: ok (', checks, ' checks)'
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

   elemental function k_of(j) result(v)
   !< Return the value of an integer element.
   integer(I4P), intent(in) :: j !< Elements before it.
   integer(I4P)             :: v !< Its value.

   v = mod(7 * j + 3, 100) - 50
   endfunction k_of

   elemental function x_of(j) result(v)
   !< Return the value of a real element.
   integer(I4P), intent(in) :: j !< Elements before it.
   real(R8P)                :: v !< Its value.

   v = real(j, R8P) / 2._R8P - 3._R8P
   endfunction x_of

   subroutine test_file(filename, is_new)
   !< Read every dataset of a reference file.
   character(*), intent(in) :: filename !< Its name.
   logical,      intent(in) :: is_new   !< The indexes are those of the new format.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   integer(I4P)             :: k(7,10)  !< Integers.
   integer(I4P)             :: g        !< Counter.

   call f%open(filename, error)
   call check(.not.error%failed(), filename//' opened '//trim(error%message))
   do g = 1, size(FILTERS)
      call test_group(f, '/'//trim(FILTERS(g))//'/', filename)
   enddo
   call f%read('/plain/early', k, error)
   call check(.not.error%failed() .and. all(reshape(k, [70]) == k_of([(g, g=0, 69)])), &
              filename//' storage allocated at once '//trim(error%message))
   call f%read('/refused/lzf', k, error) ! read since szaghi/HDFor#4 4.3 (hdfor_test_filters has the rest)
   call check(.not.error%failed() .and. all(reshape(k, [70]) == k_of([(g, g=0, 69)])), &
              filename//' LZF '//trim(error%message))
   call f%read('/refused/scaleoffset', k, error)
   call check(.not.error%failed() .and. all(reshape(k, [70]) == k_of([(g, g=0, 69)])), &
              filename//' scale-offset '//trim(error%message))
   if (is_new) then
      call f%read('/refused/grows_one_way', k, error) ! read since szaghi/HDFor#4 2.3 (hdfor_test_grow has the rest)
      call check(.not.error%failed() .and. all(reshape(k, [70]) == k_of([(g, g=0, 69)])), &
                 filename//' an extensible array '//trim(error%message))
      call f%read('/refused/grows_both_ways', k, error)
      call check(.not.error%failed() .and. all(reshape(k, [70]) == k_of([(g, g=0, 69)])), &
                 filename//' a version 2 B-tree '//trim(error%message))
   else
      call f%read('/grows', k, error)
      call check(.not.error%failed() .and. all(reshape(k, [70]) == k_of([(g, g=0, 69)])), &
                 filename//' a dataset that can grow '//trim(error%message))
   endif
   call f%close
   endsubroutine test_file

   subroutine test_limits()
   !< Read datasets that can grow up to a limit, and one with its datatype told as HDF5 1.4 did.
   type(hdf5_file)         :: f       !< The file.
   type(hdf5_error)        :: error   !< The error.
   integer(I4P)            :: k(7,10) !< Integers.
   integer(I4P)            :: five(5) !< Integers.
   character(4)            :: t(15)   !< Texts.
   character(4)            :: name    !< A text expected.
   integer(I4P)            :: i, j    !< Counters.
   logical                 :: is_right !< Everything is right.
   character(8), parameter :: LIMITED(4) = ['array   ', 'filtered', 'pages   ', 'early   '] !< The datasets.

   call f%open(FILES//'limits.h5', error)
   call check(.not.error%failed(), 'limits opened '//trim(error%message))
   do i = 1, size(LIMITED)
      k = 0
      call f%read(trim(LIMITED(i)), k, error)
      call check(.not.error%failed() .and. all(reshape(k, [70]) == k_of([(j, j=0, 69)])), &
                 'a dataset that can grow to a limit: '//trim(LIMITED(i))//' '//trim(error%message))
   enddo
   call f%read('text', t, error)
   is_right = .not.error%failed()
   do j = 0, 14
      write(name, '(A,I1,I1)') 't', j / 3, mod(j, 3)
      is_right = is_right .and. t(j+1) == name
   enddo
   call check(is_right, 'texts that can grow to a limit '//trim(error%message))
   call f%close
   call f%open('src/tests/files/shared_version1.h5', error)
   call f%read('numbers', five, error)
   call check(.not.error%failed() .and. all(five == k_of([(j, j=0, 4)])), 'a datatype shared in version 1 '//trim(error%message))
   call f%close
   endsubroutine test_limits

   subroutine test_group(f, group, filename)
   !< Read the datasets with the same filters.
   type(hdf5_file), intent(inout) :: f        !< The file.
   character(*),    intent(in)    :: group    !< Their group.
   character(*),    intent(in)    :: filename !< Name of the file.
   type(hdf5_error)               :: error    !< The error.
   character(:), allocatable      :: what     !< What is checked.
   integer(I1P)                   :: i1(7,10) !< Integers.
   integer(I2P)                   :: i2(7,10) !< Integers.
   integer(I4P)                   :: i4(7,10) !< Integers.
   integer(I8P)                   :: i8(7,10) !< Integers.
   real(R4P)                      :: r4(7,10) !< Reals.
   real(R8P)                      :: r8(7,10) !< Reals.
   real(R8P)                      :: x1(11)   !< Reals.
   real(R8P)                      :: x3(6,4,5) !< Reals.
   real(R4P), allocatable         :: x7(:,:,:,:,:,:,:) !< Reals.
   integer(I4P)                   :: one(5,6) !< Integers.
   integer(I4P)                   :: right(7,10) !< The values expected.
   integer(I2P)                   :: many(3000) !< Integers.
   character(4)                   :: t(15)    !< Texts.
   character(4)                   :: name     !< A text expected.
   integer(I4P)                   :: j        !< Counter.
   logical                        :: is_right !< Everything is right.

   what = filename//' '//group
   call f%read(group//'I1P_2', i1, error)
   call check(.not.error%failed() .and. all(reshape(i1, [70]) == k_of([(j, j=0, 69)])), what//'I1P '//trim(error%message))
   call f%read(group//'I2P_2', i2, error)
   call check(.not.error%failed() .and. all(reshape(i2, [70]) == k_of([(j, j=0, 69)])), what//'I2P '//trim(error%message))
   call f%read(group//'I4P_2', i4, error)
   call check(.not.error%failed() .and. all(reshape(i4, [70]) == k_of([(j, j=0, 69)])), what//'I4P '//trim(error%message))
   call f%read(group//'I8P_2', i8, error)
   call check(.not.error%failed() .and. all(reshape(i8, [70]) == k_of([(j, j=0, 69)])), what//'I8P '//trim(error%message))
   call f%read(group//'R4P_2', r4, error)
   call check(.not.error%failed() .and. all(reshape(r4, [70]) == x_of([(j, j=0, 69)])), what//'R4P '//trim(error%message))
   call f%read(group//'R8P_2', r8, error)
   call check(.not.error%failed() .and. all(reshape(r8, [70]) == x_of([(j, j=0, 69)])), what//'R8P '//trim(error%message))
   call f%read(group//'R8P_1', x1, error)
   call check(.not.error%failed() .and. all(x1 == x_of([(j, j=0, 10)])), what//'rank 1 '//trim(error%message))
   call f%read(group//'R8P_3', x3, error)
   call check(.not.error%failed() .and. all(reshape(x3, [120]) == x_of([(j, j=0, 119)])), what//'rank 3 '//trim(error%message))
   call f%read_allocatable(group//'R4P_7', x7, error)
   call check(.not.error%failed(), what//'rank 7 '//trim(error%message))
   if (allocated(x7)) call check(all(reshape(x7, [288]) == x_of([(j, j=0, 287)])), what//'rank 7 values')
   call f%read(group//'one_chunk', one, error)
   call check(.not.error%failed() .and. all(reshape(one, [30]) == k_of([(j, j=0, 29)])), what//'one chunk '//trim(error%message))
   call f%read(group//'big_endian', i4, error)
   call check(.not.error%failed() .and. all(reshape(i4, [70]) == k_of([(j, j=0, 69)])), what//'big-endian '//trim(error%message))
   right = -7
   right(4:6,5:8) = reshape(k_of([(j, j=0, 11)]), [3, 4])
   call f%read(group//'holes', i4, error)
   call check(.not.error%failed() .and. all(i4 == right), what//'chunks never written '//trim(error%message))
   call f%read(group//'nothing', i4, error)
   call check(.not.error%failed() .and. all(i4 == -7), what//'no chunk written '//trim(error%message))
   if (f%has(group//'many')) then
      call f%read(group//'many', many, error)
      is_right = .not.error%failed() .and. all(many(1:1000) == k_of([(j, j=0, 999)])) .and. all(many(1001:2500) == 0_I2P)
      call check(is_right .and. all(many(2501:) == k_of([(j, j=0, 499)])), what//'many chunks '//trim(error%message))
   endif
   call f%read(group//'text', t, error)
   is_right = .not.error%failed()
   do j = 0, 14
      write(name, '(A,I1,I1)') 't', j / 3, mod(j, 3)
      is_right = is_right .and. t(j+1) == name
   enddo
   call check(is_right, what//'text '//trim(error%message))
   endsubroutine test_group

   subroutine test_damage(filename)
   !< One byte changed in each chunk with a checksum; then bytes changed anywhere.
   character(*), intent(in)  :: filename !< A reference file.
   type(hdf5_file)           :: f        !< The file.
   type(hdf5_error)          :: error    !< The error.
   integer(I1P), allocatable :: whole(:) !< Bytes of the file.
   integer(I1P), allocatable :: bytes(:) !< The same, some changed.
   integer(I8P)              :: n        !< Size of the file.
   integer(I8P)              :: seed     !< State of the sequence of bytes to change.
   integer(I8P)              :: at       !< Byte to change.
   integer(I4P)              :: unit     !< Logical unit.
   integer(I4P)              :: refused  !< Files with an error.
   integer(I4P)              :: wrong    !< Wrong values without an error, where there is a checksum.
   integer(I4P)              :: k(7,10)  !< Integers.
   integer(I4P)              :: j, g, l  !< Counters.
   integer(I4P), parameter   :: CASES = 300 !< Files tried.

   open(newunit=unit, file=filename, access='stream', form='unformatted', status='old', action='read')
   inquire(unit=unit, size=n)
   allocate(whole(n))
   read(unit) whole
   close(unit)
   seed = 20261216_I8P
   refused = 0
   wrong = 0
   do j = 1, CASES
      bytes = whole
      do l = 1, 40
         seed = mod(seed * 48271_I8P, 2147483647_I8P)
         at = mod(seed, n)
         seed = mod(seed * 48271_I8P, 2147483647_I8P)
         bytes(at+1) = int(mod(seed, 256_I8P) - 128_I8P, I1P)
      enddo
      open(newunit=unit, file=SCRATCH, access='stream', form='unformatted', status='replace', action='write')
      write(unit) bytes
      close(unit)
      call f%open(SCRATCH, error)
      if (.not.error%failed()) then
         do g = 1, size(FILTERS)
            call f%read('/'//trim(FILTERS(g))//'/I4P_2', k, error)
            if (error%failed()) then
               refused = refused + 1
            elseif (g >= 4) then ! Fletcher-32 is there
               if (any(reshape(k, [70]) /= k_of([(l, l=0, 69)]))) wrong = wrong + 1
            endif
            call f%read('/'//trim(FILTERS(g))//'/holes', k, error)
            if (error%failed()) refused = refused + 1
         enddo
      endif
      call f%close
   enddo
   call check(refused > 0, filename//' damaged at random')
   ! the B-tree of the chunks of the older formats has no checksum: there damage can go unseen, for every reader
   if (index(filename, '3.h5') > 0) call check(wrong == 0, filename//' no wrong value passes the checksums')
   open(newunit=unit, file=SCRATCH, status='old')
   close(unit, status='delete')
   endsubroutine test_damage
endprogram hdfor_test_chunks

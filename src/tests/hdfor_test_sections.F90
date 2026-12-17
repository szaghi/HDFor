!< HDFor test: sections of arrays, written and read through a procedure that takes any array.
program hdfor_test_sections
!< HDFor test: sections of arrays, written and read through a procedure that takes any array.
!<
!< nvfortran 26.9 does not pack a section that goes through an assumed-shape argument into a contiguous one: the values that
!< followed the first column of the section were those of its neighbours.
use hdfor, only : hdf5_file
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
character(*), parameter :: SCRATCH = 'hdfor_test_sections.tmp' !< Scratch file.
type(hdf5_file)         :: f            !< The file.
integer(I4P)            :: checks = 0   !< Checks done.
integer(I4P)            :: failures = 0 !< Checks failed.
integer(I4P)            :: unit         !< Unit of the scratch file.
integer(I4P)            :: ios          !< Status of its opening.

call f%create(SCRATCH)
call test_R8P(.true.)
call test_R4P(.true.)
call test_I8P(.true.)
call test_I4P(.true.)
call test_I2P(.true.)
call test_I1P(.true.)
call f%close
call f%open(SCRATCH)
call test_R8P(.false.)
call test_R4P(.false.)
call test_I8P(.false.)
call test_I4P(.false.)
call test_I2P(.false.)
call test_I1P(.false.)
call f%close
open(newunit=unit, file=SCRATCH, status='old', iostat=ios) ! the scratch file goes, so the tree stays clean
if (ios == 0_I4P) close(unit, status='delete')
if (failures > 0) error stop 'hdfor_test_sections: failed'
print '(A,I0,A)', 'hdfor_test_sections: ok (', checks, ' checks)'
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

   ! kind R8P
   subroutine test_R8P(is_writing)
   !< Write a section of an array of each rank, or read it into another: what is around it stays as it was.
   logical, intent(in) :: is_writing !< The file is being written.
   real(R8P)            :: x1(4), y1(4) !< Arrays.
   real(R8P)            :: x2(4,3), y2(4,3) !< Arrays.
   real(R8P)            :: x3(4,3,4), y3(4,3,4) !< Arrays.
   real(R8P)            :: x4(4,3,4,2), y4(4,3,4,2) !< Arrays.
   real(R8P)            :: x5(4,3,4,2,1), y5(4,3,4,2,1) !< Arrays.
   real(R8P)            :: x6(4,3,4,2,1,3), y6(4,3,4,2,1,3) !< Arrays.
   real(R8P)            :: x7(4,3,4,2,1,3,2), y7(4,3,4,2,1,3,2) !< Arrays.
   integer(I4P)        :: i !< Counter.

   x1 = reshape([(real(mod(7 * i, 100), R8P), i=1, 4)], shape(x1))
   if (is_writing) then
      call put_R8P_1('R8P_1', x1(1::3))
   else
      y1 = -1
      call get_R8P_1('R8P_1', y1(1::3))
      call check(all(y1(1::3) == x1(1::3)), 'R8P rank 1')
      y1(1::3) = -1
      call check(all(y1 == -1), 'R8P rank 1, around the section')
   endif
   x2 = reshape([(real(mod(7 * i, 100), R8P), i=1, 12)], shape(x2))
   if (is_writing) then
      call put_R8P_2('R8P_2', x2(3:,:))
   else
      y2 = -1
      call get_R8P_2('R8P_2', y2(3:,:))
      call check(all(y2(3:,:) == x2(3:,:)), 'R8P rank 2')
      y2(3:,:) = -1
      call check(all(y2 == -1), 'R8P rank 2, around the section')
   endif
   x3 = reshape([(real(mod(7 * i, 100), R8P), i=1, 48)], shape(x3))
   if (is_writing) then
      call put_R8P_3('R8P_3', x3(3:,:,:))
   else
      y3 = -1
      call get_R8P_3('R8P_3', y3(3:,:,:))
      call check(all(y3(3:,:,:) == x3(3:,:,:)), 'R8P rank 3')
      y3(3:,:,:) = -1
      call check(all(y3 == -1), 'R8P rank 3, around the section')
   endif
   x4 = reshape([(real(mod(7 * i, 100), R8P), i=1, 96)], shape(x4))
   if (is_writing) then
      call put_R8P_4('R8P_4', x4(3:,:,:,:))
   else
      y4 = -1
      call get_R8P_4('R8P_4', y4(3:,:,:,:))
      call check(all(y4(3:,:,:,:) == x4(3:,:,:,:)), 'R8P rank 4')
      y4(3:,:,:,:) = -1
      call check(all(y4 == -1), 'R8P rank 4, around the section')
   endif
   x5 = reshape([(real(mod(7 * i, 100), R8P), i=1, 96)], shape(x5))
   if (is_writing) then
      call put_R8P_5('R8P_5', x5(3:,:,:,:,:))
   else
      y5 = -1
      call get_R8P_5('R8P_5', y5(3:,:,:,:,:))
      call check(all(y5(3:,:,:,:,:) == x5(3:,:,:,:,:)), 'R8P rank 5')
      y5(3:,:,:,:,:) = -1
      call check(all(y5 == -1), 'R8P rank 5, around the section')
   endif
   x6 = reshape([(real(mod(7 * i, 100), R8P), i=1, 288)], shape(x6))
   if (is_writing) then
      call put_R8P_6('R8P_6', x6(3:,:,:,:,:,:))
   else
      y6 = -1
      call get_R8P_6('R8P_6', y6(3:,:,:,:,:,:))
      call check(all(y6(3:,:,:,:,:,:) == x6(3:,:,:,:,:,:)), 'R8P rank 6')
      y6(3:,:,:,:,:,:) = -1
      call check(all(y6 == -1), 'R8P rank 6, around the section')
   endif
   x7 = reshape([(real(mod(7 * i, 100), R8P), i=1, 576)], shape(x7))
   if (is_writing) then
      call put_R8P_7('R8P_7', x7(3:,:,:,:,:,:,:))
   else
      y7 = -1
      call get_R8P_7('R8P_7', y7(3:,:,:,:,:,:,:))
      call check(all(y7(3:,:,:,:,:,:,:) == x7(3:,:,:,:,:,:,:)), 'R8P rank 7')
      y7(3:,:,:,:,:,:,:) = -1
      call check(all(y7 == -1), 'R8P rank 7, around the section')
   endif
   endsubroutine test_R8P

   subroutine put_R8P_1(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R8P), intent(in) :: x(:) !< The array.

   call f%write(path, x)
   endsubroutine put_R8P_1

   subroutine get_R8P_1(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R8P), intent(inout) :: x(:) !< The array.

   call f%read(path, x)
   endsubroutine get_R8P_1

   subroutine put_R8P_2(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R8P), intent(in) :: x(:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_R8P_2

   subroutine get_R8P_2(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R8P), intent(inout) :: x(:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_R8P_2

   subroutine put_R8P_3(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R8P), intent(in) :: x(:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_R8P_3

   subroutine get_R8P_3(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R8P), intent(inout) :: x(:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_R8P_3

   subroutine put_R8P_4(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R8P), intent(in) :: x(:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_R8P_4

   subroutine get_R8P_4(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R8P), intent(inout) :: x(:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_R8P_4

   subroutine put_R8P_5(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R8P), intent(in) :: x(:,:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_R8P_5

   subroutine get_R8P_5(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R8P), intent(inout) :: x(:,:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_R8P_5

   subroutine put_R8P_6(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R8P), intent(in) :: x(:,:,:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_R8P_6

   subroutine get_R8P_6(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R8P), intent(inout) :: x(:,:,:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_R8P_6

   subroutine put_R8P_7(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R8P), intent(in) :: x(:,:,:,:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_R8P_7

   subroutine get_R8P_7(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R8P), intent(inout) :: x(:,:,:,:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_R8P_7

   ! kind R4P
   subroutine test_R4P(is_writing)
   !< Write a section of an array of each rank, or read it into another: what is around it stays as it was.
   logical, intent(in) :: is_writing !< The file is being written.
   real(R4P)            :: x1(4), y1(4) !< Arrays.
   real(R4P)            :: x2(4,3), y2(4,3) !< Arrays.
   real(R4P)            :: x3(4,3,4), y3(4,3,4) !< Arrays.
   real(R4P)            :: x4(4,3,4,2), y4(4,3,4,2) !< Arrays.
   real(R4P)            :: x5(4,3,4,2,1), y5(4,3,4,2,1) !< Arrays.
   real(R4P)            :: x6(4,3,4,2,1,3), y6(4,3,4,2,1,3) !< Arrays.
   real(R4P)            :: x7(4,3,4,2,1,3,2), y7(4,3,4,2,1,3,2) !< Arrays.
   integer(I4P)        :: i !< Counter.

   x1 = reshape([(real(mod(7 * i, 100), R4P), i=1, 4)], shape(x1))
   if (is_writing) then
      call put_R4P_1('R4P_1', x1(1::3))
   else
      y1 = -1
      call get_R4P_1('R4P_1', y1(1::3))
      call check(all(y1(1::3) == x1(1::3)), 'R4P rank 1')
      y1(1::3) = -1
      call check(all(y1 == -1), 'R4P rank 1, around the section')
   endif
   x2 = reshape([(real(mod(7 * i, 100), R4P), i=1, 12)], shape(x2))
   if (is_writing) then
      call put_R4P_2('R4P_2', x2(3:,:))
   else
      y2 = -1
      call get_R4P_2('R4P_2', y2(3:,:))
      call check(all(y2(3:,:) == x2(3:,:)), 'R4P rank 2')
      y2(3:,:) = -1
      call check(all(y2 == -1), 'R4P rank 2, around the section')
   endif
   x3 = reshape([(real(mod(7 * i, 100), R4P), i=1, 48)], shape(x3))
   if (is_writing) then
      call put_R4P_3('R4P_3', x3(3:,:,:))
   else
      y3 = -1
      call get_R4P_3('R4P_3', y3(3:,:,:))
      call check(all(y3(3:,:,:) == x3(3:,:,:)), 'R4P rank 3')
      y3(3:,:,:) = -1
      call check(all(y3 == -1), 'R4P rank 3, around the section')
   endif
   x4 = reshape([(real(mod(7 * i, 100), R4P), i=1, 96)], shape(x4))
   if (is_writing) then
      call put_R4P_4('R4P_4', x4(3:,:,:,:))
   else
      y4 = -1
      call get_R4P_4('R4P_4', y4(3:,:,:,:))
      call check(all(y4(3:,:,:,:) == x4(3:,:,:,:)), 'R4P rank 4')
      y4(3:,:,:,:) = -1
      call check(all(y4 == -1), 'R4P rank 4, around the section')
   endif
   x5 = reshape([(real(mod(7 * i, 100), R4P), i=1, 96)], shape(x5))
   if (is_writing) then
      call put_R4P_5('R4P_5', x5(3:,:,:,:,:))
   else
      y5 = -1
      call get_R4P_5('R4P_5', y5(3:,:,:,:,:))
      call check(all(y5(3:,:,:,:,:) == x5(3:,:,:,:,:)), 'R4P rank 5')
      y5(3:,:,:,:,:) = -1
      call check(all(y5 == -1), 'R4P rank 5, around the section')
   endif
   x6 = reshape([(real(mod(7 * i, 100), R4P), i=1, 288)], shape(x6))
   if (is_writing) then
      call put_R4P_6('R4P_6', x6(3:,:,:,:,:,:))
   else
      y6 = -1
      call get_R4P_6('R4P_6', y6(3:,:,:,:,:,:))
      call check(all(y6(3:,:,:,:,:,:) == x6(3:,:,:,:,:,:)), 'R4P rank 6')
      y6(3:,:,:,:,:,:) = -1
      call check(all(y6 == -1), 'R4P rank 6, around the section')
   endif
   x7 = reshape([(real(mod(7 * i, 100), R4P), i=1, 576)], shape(x7))
   if (is_writing) then
      call put_R4P_7('R4P_7', x7(3:,:,:,:,:,:,:))
   else
      y7 = -1
      call get_R4P_7('R4P_7', y7(3:,:,:,:,:,:,:))
      call check(all(y7(3:,:,:,:,:,:,:) == x7(3:,:,:,:,:,:,:)), 'R4P rank 7')
      y7(3:,:,:,:,:,:,:) = -1
      call check(all(y7 == -1), 'R4P rank 7, around the section')
   endif
   endsubroutine test_R4P

   subroutine put_R4P_1(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R4P), intent(in) :: x(:) !< The array.

   call f%write(path, x)
   endsubroutine put_R4P_1

   subroutine get_R4P_1(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R4P), intent(inout) :: x(:) !< The array.

   call f%read(path, x)
   endsubroutine get_R4P_1

   subroutine put_R4P_2(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R4P), intent(in) :: x(:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_R4P_2

   subroutine get_R4P_2(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R4P), intent(inout) :: x(:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_R4P_2

   subroutine put_R4P_3(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R4P), intent(in) :: x(:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_R4P_3

   subroutine get_R4P_3(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R4P), intent(inout) :: x(:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_R4P_3

   subroutine put_R4P_4(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R4P), intent(in) :: x(:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_R4P_4

   subroutine get_R4P_4(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R4P), intent(inout) :: x(:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_R4P_4

   subroutine put_R4P_5(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R4P), intent(in) :: x(:,:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_R4P_5

   subroutine get_R4P_5(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R4P), intent(inout) :: x(:,:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_R4P_5

   subroutine put_R4P_6(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R4P), intent(in) :: x(:,:,:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_R4P_6

   subroutine get_R4P_6(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R4P), intent(inout) :: x(:,:,:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_R4P_6

   subroutine put_R4P_7(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R4P), intent(in) :: x(:,:,:,:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_R4P_7

   subroutine get_R4P_7(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   real(R4P), intent(inout) :: x(:,:,:,:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_R4P_7

   ! kind I8P
   subroutine test_I8P(is_writing)
   !< Write a section of an array of each rank, or read it into another: what is around it stays as it was.
   logical, intent(in) :: is_writing !< The file is being written.
   integer(I8P)         :: x1(4), y1(4) !< Arrays.
   integer(I8P)         :: x2(4,3), y2(4,3) !< Arrays.
   integer(I8P)         :: x3(4,3,4), y3(4,3,4) !< Arrays.
   integer(I8P)         :: x4(4,3,4,2), y4(4,3,4,2) !< Arrays.
   integer(I8P)         :: x5(4,3,4,2,1), y5(4,3,4,2,1) !< Arrays.
   integer(I8P)         :: x6(4,3,4,2,1,3), y6(4,3,4,2,1,3) !< Arrays.
   integer(I8P)         :: x7(4,3,4,2,1,3,2), y7(4,3,4,2,1,3,2) !< Arrays.
   integer(I4P)        :: i !< Counter.

   x1 = reshape([(int(mod(7 * i, 100), I8P), i=1, 4)], shape(x1))
   if (is_writing) then
      call put_I8P_1('I8P_1', x1(1::3))
   else
      y1 = -1
      call get_I8P_1('I8P_1', y1(1::3))
      call check(all(y1(1::3) == x1(1::3)), 'I8P rank 1')
      y1(1::3) = -1
      call check(all(y1 == -1), 'I8P rank 1, around the section')
   endif
   x2 = reshape([(int(mod(7 * i, 100), I8P), i=1, 12)], shape(x2))
   if (is_writing) then
      call put_I8P_2('I8P_2', x2(3:,:))
   else
      y2 = -1
      call get_I8P_2('I8P_2', y2(3:,:))
      call check(all(y2(3:,:) == x2(3:,:)), 'I8P rank 2')
      y2(3:,:) = -1
      call check(all(y2 == -1), 'I8P rank 2, around the section')
   endif
   x3 = reshape([(int(mod(7 * i, 100), I8P), i=1, 48)], shape(x3))
   if (is_writing) then
      call put_I8P_3('I8P_3', x3(3:,:,:))
   else
      y3 = -1
      call get_I8P_3('I8P_3', y3(3:,:,:))
      call check(all(y3(3:,:,:) == x3(3:,:,:)), 'I8P rank 3')
      y3(3:,:,:) = -1
      call check(all(y3 == -1), 'I8P rank 3, around the section')
   endif
   x4 = reshape([(int(mod(7 * i, 100), I8P), i=1, 96)], shape(x4))
   if (is_writing) then
      call put_I8P_4('I8P_4', x4(3:,:,:,:))
   else
      y4 = -1
      call get_I8P_4('I8P_4', y4(3:,:,:,:))
      call check(all(y4(3:,:,:,:) == x4(3:,:,:,:)), 'I8P rank 4')
      y4(3:,:,:,:) = -1
      call check(all(y4 == -1), 'I8P rank 4, around the section')
   endif
   x5 = reshape([(int(mod(7 * i, 100), I8P), i=1, 96)], shape(x5))
   if (is_writing) then
      call put_I8P_5('I8P_5', x5(3:,:,:,:,:))
   else
      y5 = -1
      call get_I8P_5('I8P_5', y5(3:,:,:,:,:))
      call check(all(y5(3:,:,:,:,:) == x5(3:,:,:,:,:)), 'I8P rank 5')
      y5(3:,:,:,:,:) = -1
      call check(all(y5 == -1), 'I8P rank 5, around the section')
   endif
   x6 = reshape([(int(mod(7 * i, 100), I8P), i=1, 288)], shape(x6))
   if (is_writing) then
      call put_I8P_6('I8P_6', x6(3:,:,:,:,:,:))
   else
      y6 = -1
      call get_I8P_6('I8P_6', y6(3:,:,:,:,:,:))
      call check(all(y6(3:,:,:,:,:,:) == x6(3:,:,:,:,:,:)), 'I8P rank 6')
      y6(3:,:,:,:,:,:) = -1
      call check(all(y6 == -1), 'I8P rank 6, around the section')
   endif
   x7 = reshape([(int(mod(7 * i, 100), I8P), i=1, 576)], shape(x7))
   if (is_writing) then
      call put_I8P_7('I8P_7', x7(3:,:,:,:,:,:,:))
   else
      y7 = -1
      call get_I8P_7('I8P_7', y7(3:,:,:,:,:,:,:))
      call check(all(y7(3:,:,:,:,:,:,:) == x7(3:,:,:,:,:,:,:)), 'I8P rank 7')
      y7(3:,:,:,:,:,:,:) = -1
      call check(all(y7 == -1), 'I8P rank 7, around the section')
   endif
   endsubroutine test_I8P

   subroutine put_I8P_1(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I8P), intent(in) :: x(:) !< The array.

   call f%write(path, x)
   endsubroutine put_I8P_1

   subroutine get_I8P_1(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I8P), intent(inout) :: x(:) !< The array.

   call f%read(path, x)
   endsubroutine get_I8P_1

   subroutine put_I8P_2(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I8P), intent(in) :: x(:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I8P_2

   subroutine get_I8P_2(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I8P), intent(inout) :: x(:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I8P_2

   subroutine put_I8P_3(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I8P), intent(in) :: x(:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I8P_3

   subroutine get_I8P_3(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I8P), intent(inout) :: x(:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I8P_3

   subroutine put_I8P_4(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I8P), intent(in) :: x(:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I8P_4

   subroutine get_I8P_4(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I8P), intent(inout) :: x(:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I8P_4

   subroutine put_I8P_5(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I8P), intent(in) :: x(:,:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I8P_5

   subroutine get_I8P_5(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I8P), intent(inout) :: x(:,:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I8P_5

   subroutine put_I8P_6(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I8P), intent(in) :: x(:,:,:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I8P_6

   subroutine get_I8P_6(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I8P), intent(inout) :: x(:,:,:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I8P_6

   subroutine put_I8P_7(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I8P), intent(in) :: x(:,:,:,:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I8P_7

   subroutine get_I8P_7(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I8P), intent(inout) :: x(:,:,:,:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I8P_7

   ! kind I4P
   subroutine test_I4P(is_writing)
   !< Write a section of an array of each rank, or read it into another: what is around it stays as it was.
   logical, intent(in) :: is_writing !< The file is being written.
   integer(I4P)         :: x1(4), y1(4) !< Arrays.
   integer(I4P)         :: x2(4,3), y2(4,3) !< Arrays.
   integer(I4P)         :: x3(4,3,4), y3(4,3,4) !< Arrays.
   integer(I4P)         :: x4(4,3,4,2), y4(4,3,4,2) !< Arrays.
   integer(I4P)         :: x5(4,3,4,2,1), y5(4,3,4,2,1) !< Arrays.
   integer(I4P)         :: x6(4,3,4,2,1,3), y6(4,3,4,2,1,3) !< Arrays.
   integer(I4P)         :: x7(4,3,4,2,1,3,2), y7(4,3,4,2,1,3,2) !< Arrays.
   integer(I4P)        :: i !< Counter.

   x1 = reshape([(int(mod(7 * i, 100), I4P), i=1, 4)], shape(x1))
   if (is_writing) then
      call put_I4P_1('I4P_1', x1(1::3))
   else
      y1 = -1
      call get_I4P_1('I4P_1', y1(1::3))
      call check(all(y1(1::3) == x1(1::3)), 'I4P rank 1')
      y1(1::3) = -1
      call check(all(y1 == -1), 'I4P rank 1, around the section')
   endif
   x2 = reshape([(int(mod(7 * i, 100), I4P), i=1, 12)], shape(x2))
   if (is_writing) then
      call put_I4P_2('I4P_2', x2(3:,:))
   else
      y2 = -1
      call get_I4P_2('I4P_2', y2(3:,:))
      call check(all(y2(3:,:) == x2(3:,:)), 'I4P rank 2')
      y2(3:,:) = -1
      call check(all(y2 == -1), 'I4P rank 2, around the section')
   endif
   x3 = reshape([(int(mod(7 * i, 100), I4P), i=1, 48)], shape(x3))
   if (is_writing) then
      call put_I4P_3('I4P_3', x3(3:,:,:))
   else
      y3 = -1
      call get_I4P_3('I4P_3', y3(3:,:,:))
      call check(all(y3(3:,:,:) == x3(3:,:,:)), 'I4P rank 3')
      y3(3:,:,:) = -1
      call check(all(y3 == -1), 'I4P rank 3, around the section')
   endif
   x4 = reshape([(int(mod(7 * i, 100), I4P), i=1, 96)], shape(x4))
   if (is_writing) then
      call put_I4P_4('I4P_4', x4(3:,:,:,:))
   else
      y4 = -1
      call get_I4P_4('I4P_4', y4(3:,:,:,:))
      call check(all(y4(3:,:,:,:) == x4(3:,:,:,:)), 'I4P rank 4')
      y4(3:,:,:,:) = -1
      call check(all(y4 == -1), 'I4P rank 4, around the section')
   endif
   x5 = reshape([(int(mod(7 * i, 100), I4P), i=1, 96)], shape(x5))
   if (is_writing) then
      call put_I4P_5('I4P_5', x5(3:,:,:,:,:))
   else
      y5 = -1
      call get_I4P_5('I4P_5', y5(3:,:,:,:,:))
      call check(all(y5(3:,:,:,:,:) == x5(3:,:,:,:,:)), 'I4P rank 5')
      y5(3:,:,:,:,:) = -1
      call check(all(y5 == -1), 'I4P rank 5, around the section')
   endif
   x6 = reshape([(int(mod(7 * i, 100), I4P), i=1, 288)], shape(x6))
   if (is_writing) then
      call put_I4P_6('I4P_6', x6(3:,:,:,:,:,:))
   else
      y6 = -1
      call get_I4P_6('I4P_6', y6(3:,:,:,:,:,:))
      call check(all(y6(3:,:,:,:,:,:) == x6(3:,:,:,:,:,:)), 'I4P rank 6')
      y6(3:,:,:,:,:,:) = -1
      call check(all(y6 == -1), 'I4P rank 6, around the section')
   endif
   x7 = reshape([(int(mod(7 * i, 100), I4P), i=1, 576)], shape(x7))
   if (is_writing) then
      call put_I4P_7('I4P_7', x7(3:,:,:,:,:,:,:))
   else
      y7 = -1
      call get_I4P_7('I4P_7', y7(3:,:,:,:,:,:,:))
      call check(all(y7(3:,:,:,:,:,:,:) == x7(3:,:,:,:,:,:,:)), 'I4P rank 7')
      y7(3:,:,:,:,:,:,:) = -1
      call check(all(y7 == -1), 'I4P rank 7, around the section')
   endif
   endsubroutine test_I4P

   subroutine put_I4P_1(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I4P), intent(in) :: x(:) !< The array.

   call f%write(path, x)
   endsubroutine put_I4P_1

   subroutine get_I4P_1(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I4P), intent(inout) :: x(:) !< The array.

   call f%read(path, x)
   endsubroutine get_I4P_1

   subroutine put_I4P_2(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I4P), intent(in) :: x(:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I4P_2

   subroutine get_I4P_2(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I4P), intent(inout) :: x(:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I4P_2

   subroutine put_I4P_3(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I4P), intent(in) :: x(:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I4P_3

   subroutine get_I4P_3(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I4P), intent(inout) :: x(:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I4P_3

   subroutine put_I4P_4(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I4P), intent(in) :: x(:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I4P_4

   subroutine get_I4P_4(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I4P), intent(inout) :: x(:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I4P_4

   subroutine put_I4P_5(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I4P), intent(in) :: x(:,:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I4P_5

   subroutine get_I4P_5(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I4P), intent(inout) :: x(:,:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I4P_5

   subroutine put_I4P_6(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I4P), intent(in) :: x(:,:,:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I4P_6

   subroutine get_I4P_6(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I4P), intent(inout) :: x(:,:,:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I4P_6

   subroutine put_I4P_7(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I4P), intent(in) :: x(:,:,:,:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I4P_7

   subroutine get_I4P_7(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I4P), intent(inout) :: x(:,:,:,:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I4P_7

   ! kind I2P
   subroutine test_I2P(is_writing)
   !< Write a section of an array of each rank, or read it into another: what is around it stays as it was.
   logical, intent(in) :: is_writing !< The file is being written.
   integer(I2P)         :: x1(4), y1(4) !< Arrays.
   integer(I2P)         :: x2(4,3), y2(4,3) !< Arrays.
   integer(I2P)         :: x3(4,3,4), y3(4,3,4) !< Arrays.
   integer(I2P)         :: x4(4,3,4,2), y4(4,3,4,2) !< Arrays.
   integer(I2P)         :: x5(4,3,4,2,1), y5(4,3,4,2,1) !< Arrays.
   integer(I2P)         :: x6(4,3,4,2,1,3), y6(4,3,4,2,1,3) !< Arrays.
   integer(I2P)         :: x7(4,3,4,2,1,3,2), y7(4,3,4,2,1,3,2) !< Arrays.
   integer(I4P)        :: i !< Counter.

   x1 = reshape([(int(mod(7 * i, 100), I2P), i=1, 4)], shape(x1))
   if (is_writing) then
      call put_I2P_1('I2P_1', x1(1::3))
   else
      y1 = -1
      call get_I2P_1('I2P_1', y1(1::3))
      call check(all(y1(1::3) == x1(1::3)), 'I2P rank 1')
      y1(1::3) = -1
      call check(all(y1 == -1), 'I2P rank 1, around the section')
   endif
   x2 = reshape([(int(mod(7 * i, 100), I2P), i=1, 12)], shape(x2))
   if (is_writing) then
      call put_I2P_2('I2P_2', x2(3:,:))
   else
      y2 = -1
      call get_I2P_2('I2P_2', y2(3:,:))
      call check(all(y2(3:,:) == x2(3:,:)), 'I2P rank 2')
      y2(3:,:) = -1
      call check(all(y2 == -1), 'I2P rank 2, around the section')
   endif
   x3 = reshape([(int(mod(7 * i, 100), I2P), i=1, 48)], shape(x3))
   if (is_writing) then
      call put_I2P_3('I2P_3', x3(3:,:,:))
   else
      y3 = -1
      call get_I2P_3('I2P_3', y3(3:,:,:))
      call check(all(y3(3:,:,:) == x3(3:,:,:)), 'I2P rank 3')
      y3(3:,:,:) = -1
      call check(all(y3 == -1), 'I2P rank 3, around the section')
   endif
   x4 = reshape([(int(mod(7 * i, 100), I2P), i=1, 96)], shape(x4))
   if (is_writing) then
      call put_I2P_4('I2P_4', x4(3:,:,:,:))
   else
      y4 = -1
      call get_I2P_4('I2P_4', y4(3:,:,:,:))
      call check(all(y4(3:,:,:,:) == x4(3:,:,:,:)), 'I2P rank 4')
      y4(3:,:,:,:) = -1
      call check(all(y4 == -1), 'I2P rank 4, around the section')
   endif
   x5 = reshape([(int(mod(7 * i, 100), I2P), i=1, 96)], shape(x5))
   if (is_writing) then
      call put_I2P_5('I2P_5', x5(3:,:,:,:,:))
   else
      y5 = -1
      call get_I2P_5('I2P_5', y5(3:,:,:,:,:))
      call check(all(y5(3:,:,:,:,:) == x5(3:,:,:,:,:)), 'I2P rank 5')
      y5(3:,:,:,:,:) = -1
      call check(all(y5 == -1), 'I2P rank 5, around the section')
   endif
   x6 = reshape([(int(mod(7 * i, 100), I2P), i=1, 288)], shape(x6))
   if (is_writing) then
      call put_I2P_6('I2P_6', x6(3:,:,:,:,:,:))
   else
      y6 = -1
      call get_I2P_6('I2P_6', y6(3:,:,:,:,:,:))
      call check(all(y6(3:,:,:,:,:,:) == x6(3:,:,:,:,:,:)), 'I2P rank 6')
      y6(3:,:,:,:,:,:) = -1
      call check(all(y6 == -1), 'I2P rank 6, around the section')
   endif
   x7 = reshape([(int(mod(7 * i, 100), I2P), i=1, 576)], shape(x7))
   if (is_writing) then
      call put_I2P_7('I2P_7', x7(3:,:,:,:,:,:,:))
   else
      y7 = -1
      call get_I2P_7('I2P_7', y7(3:,:,:,:,:,:,:))
      call check(all(y7(3:,:,:,:,:,:,:) == x7(3:,:,:,:,:,:,:)), 'I2P rank 7')
      y7(3:,:,:,:,:,:,:) = -1
      call check(all(y7 == -1), 'I2P rank 7, around the section')
   endif
   endsubroutine test_I2P

   subroutine put_I2P_1(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I2P), intent(in) :: x(:) !< The array.

   call f%write(path, x)
   endsubroutine put_I2P_1

   subroutine get_I2P_1(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I2P), intent(inout) :: x(:) !< The array.

   call f%read(path, x)
   endsubroutine get_I2P_1

   subroutine put_I2P_2(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I2P), intent(in) :: x(:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I2P_2

   subroutine get_I2P_2(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I2P), intent(inout) :: x(:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I2P_2

   subroutine put_I2P_3(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I2P), intent(in) :: x(:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I2P_3

   subroutine get_I2P_3(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I2P), intent(inout) :: x(:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I2P_3

   subroutine put_I2P_4(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I2P), intent(in) :: x(:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I2P_4

   subroutine get_I2P_4(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I2P), intent(inout) :: x(:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I2P_4

   subroutine put_I2P_5(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I2P), intent(in) :: x(:,:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I2P_5

   subroutine get_I2P_5(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I2P), intent(inout) :: x(:,:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I2P_5

   subroutine put_I2P_6(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I2P), intent(in) :: x(:,:,:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I2P_6

   subroutine get_I2P_6(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I2P), intent(inout) :: x(:,:,:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I2P_6

   subroutine put_I2P_7(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I2P), intent(in) :: x(:,:,:,:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I2P_7

   subroutine get_I2P_7(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I2P), intent(inout) :: x(:,:,:,:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I2P_7

   ! kind I1P
   subroutine test_I1P(is_writing)
   !< Write a section of an array of each rank, or read it into another: what is around it stays as it was.
   logical, intent(in) :: is_writing !< The file is being written.
   integer(I1P)         :: x1(4), y1(4) !< Arrays.
   integer(I1P)         :: x2(4,3), y2(4,3) !< Arrays.
   integer(I1P)         :: x3(4,3,4), y3(4,3,4) !< Arrays.
   integer(I1P)         :: x4(4,3,4,2), y4(4,3,4,2) !< Arrays.
   integer(I1P)         :: x5(4,3,4,2,1), y5(4,3,4,2,1) !< Arrays.
   integer(I1P)         :: x6(4,3,4,2,1,3), y6(4,3,4,2,1,3) !< Arrays.
   integer(I1P)         :: x7(4,3,4,2,1,3,2), y7(4,3,4,2,1,3,2) !< Arrays.
   integer(I4P)        :: i !< Counter.

   x1 = reshape([(int(mod(7 * i, 100), I1P), i=1, 4)], shape(x1))
   if (is_writing) then
      call put_I1P_1('I1P_1', x1(1::3))
   else
      y1 = -1
      call get_I1P_1('I1P_1', y1(1::3))
      call check(all(y1(1::3) == x1(1::3)), 'I1P rank 1')
      y1(1::3) = -1
      call check(all(y1 == -1), 'I1P rank 1, around the section')
   endif
   x2 = reshape([(int(mod(7 * i, 100), I1P), i=1, 12)], shape(x2))
   if (is_writing) then
      call put_I1P_2('I1P_2', x2(3:,:))
   else
      y2 = -1
      call get_I1P_2('I1P_2', y2(3:,:))
      call check(all(y2(3:,:) == x2(3:,:)), 'I1P rank 2')
      y2(3:,:) = -1
      call check(all(y2 == -1), 'I1P rank 2, around the section')
   endif
   x3 = reshape([(int(mod(7 * i, 100), I1P), i=1, 48)], shape(x3))
   if (is_writing) then
      call put_I1P_3('I1P_3', x3(3:,:,:))
   else
      y3 = -1
      call get_I1P_3('I1P_3', y3(3:,:,:))
      call check(all(y3(3:,:,:) == x3(3:,:,:)), 'I1P rank 3')
      y3(3:,:,:) = -1
      call check(all(y3 == -1), 'I1P rank 3, around the section')
   endif
   x4 = reshape([(int(mod(7 * i, 100), I1P), i=1, 96)], shape(x4))
   if (is_writing) then
      call put_I1P_4('I1P_4', x4(3:,:,:,:))
   else
      y4 = -1
      call get_I1P_4('I1P_4', y4(3:,:,:,:))
      call check(all(y4(3:,:,:,:) == x4(3:,:,:,:)), 'I1P rank 4')
      y4(3:,:,:,:) = -1
      call check(all(y4 == -1), 'I1P rank 4, around the section')
   endif
   x5 = reshape([(int(mod(7 * i, 100), I1P), i=1, 96)], shape(x5))
   if (is_writing) then
      call put_I1P_5('I1P_5', x5(3:,:,:,:,:))
   else
      y5 = -1
      call get_I1P_5('I1P_5', y5(3:,:,:,:,:))
      call check(all(y5(3:,:,:,:,:) == x5(3:,:,:,:,:)), 'I1P rank 5')
      y5(3:,:,:,:,:) = -1
      call check(all(y5 == -1), 'I1P rank 5, around the section')
   endif
   x6 = reshape([(int(mod(7 * i, 100), I1P), i=1, 288)], shape(x6))
   if (is_writing) then
      call put_I1P_6('I1P_6', x6(3:,:,:,:,:,:))
   else
      y6 = -1
      call get_I1P_6('I1P_6', y6(3:,:,:,:,:,:))
      call check(all(y6(3:,:,:,:,:,:) == x6(3:,:,:,:,:,:)), 'I1P rank 6')
      y6(3:,:,:,:,:,:) = -1
      call check(all(y6 == -1), 'I1P rank 6, around the section')
   endif
   x7 = reshape([(int(mod(7 * i, 100), I1P), i=1, 576)], shape(x7))
   if (is_writing) then
      call put_I1P_7('I1P_7', x7(3:,:,:,:,:,:,:))
   else
      y7 = -1
      call get_I1P_7('I1P_7', y7(3:,:,:,:,:,:,:))
      call check(all(y7(3:,:,:,:,:,:,:) == x7(3:,:,:,:,:,:,:)), 'I1P rank 7')
      y7(3:,:,:,:,:,:,:) = -1
      call check(all(y7 == -1), 'I1P rank 7, around the section')
   endif
   endsubroutine test_I1P

   subroutine put_I1P_1(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I1P), intent(in) :: x(:) !< The array.

   call f%write(path, x)
   endsubroutine put_I1P_1

   subroutine get_I1P_1(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I1P), intent(inout) :: x(:) !< The array.

   call f%read(path, x)
   endsubroutine get_I1P_1

   subroutine put_I1P_2(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I1P), intent(in) :: x(:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I1P_2

   subroutine get_I1P_2(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I1P), intent(inout) :: x(:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I1P_2

   subroutine put_I1P_3(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I1P), intent(in) :: x(:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I1P_3

   subroutine get_I1P_3(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I1P), intent(inout) :: x(:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I1P_3

   subroutine put_I1P_4(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I1P), intent(in) :: x(:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I1P_4

   subroutine get_I1P_4(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I1P), intent(inout) :: x(:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I1P_4

   subroutine put_I1P_5(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I1P), intent(in) :: x(:,:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I1P_5

   subroutine get_I1P_5(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I1P), intent(inout) :: x(:,:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I1P_5

   subroutine put_I1P_6(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I1P), intent(in) :: x(:,:,:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I1P_6

   subroutine get_I1P_6(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I1P), intent(inout) :: x(:,:,:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I1P_6

   subroutine put_I1P_7(path, x)
   !< Write an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I1P), intent(in) :: x(:,:,:,:,:,:,:) !< The array.

   call f%write(path, x)
   endsubroutine put_I1P_7

   subroutine get_I1P_7(path, x)
   !< Read into an array of any layout.
   character(*), intent(in) :: path !< Path of the dataset.
   integer(I1P), intent(inout) :: x(:,:,:,:,:,:,:) !< The array.

   call f%read(path, x)
   endsubroutine get_I1P_7
endprogram hdfor_test_sections

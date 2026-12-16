!< HDFor tool: the time to find names in a large group, for scripts/bench_lookup.sh.
program hdfor_tool_lookup
!< HDFor tool: the time to find names in a large group, for scripts/bench_lookup.sh.
!<
!< Usage: hdfor_tool_lookup FILE LINKS LOOKUPS        (the links are /group/l0000000 and on)
use hdfor, only : hdf5_file
use penf, only : I4P, I8P, R8P
implicit none
type(hdf5_file) :: f               !< The file.
character(512)  :: argument        !< An argument.
character(15)   :: path            !< A path.
integer(I8P)    :: links           !< Links of the group.
integer(I8P)    :: lookups         !< Names to find.
integer(I8P)    :: found           !< Names found.
integer(I8P)    :: i               !< Counter.
integer(I8P)    :: start, end_, rate !< Clock.

call get_command_argument(2, argument)
read(argument, *) links
call get_command_argument(3, argument)
read(argument, *) lookups
call get_command_argument(1, argument)
call f%open(trim(argument))
call system_clock(start, rate)
found = 0_I8P
do i = 0_I8P, lookups - 1_I8P
   write(path, '(A,I7.7)') '/group/l', mod(i * 7919_I8P, links)
   if (f%has(path)) found = found + 1_I8P
enddo
call system_clock(end_)
call f%close
if (found /= lookups) error stop 'hdfor_tool_lookup: names not found'
print '(F10.4)', real(end_ - start, R8P) / real(rate, R8P)
endprogram hdfor_tool_lookup

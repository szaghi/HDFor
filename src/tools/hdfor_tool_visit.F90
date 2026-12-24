!< HDFor tool: walk a file and tell what is known of each object, for scripts/check_visit.py.
!<
!< Usage: hdfor_tool_visit FILE
!<
!< A line for the file (the root's `info`), then a line for each object `visit` lists, in its order: path, kind, address,
!< hard links, attributes, layout, bytes stored, offset of the data; tab-separated.
program hdfor_tool_visit
use hdfor
use penf, only : I8P
implicit none
type(hdf5_file)           :: f        !< The file.
type(hdf5_error)          :: error    !< The error.
type(hdf5_info)           :: about    !< What is known of an object.
character(:), allocatable :: list(:)  !< The objects.
character(4096)           :: filename !< The file.
integer                   :: k        !< Counter.

call get_command_argument(1, filename)
call f%open(trim(filename), error)
if (error%failed()) then
   print '(A)', 'refused'//achar(9)//trim(error%message)
   stop
endif
call f%info('/', about, error)
print '(A,I0,A,I0,A,I0)', 'file'//achar(9), about%file_size, achar(9), about%superblock, achar(9), about%address
call f%visit('/', list, error)
if (error%failed()) then
   print '(A)', 'refused'//achar(9)//trim(error%message)
   stop
endif
do k = 1, size(list)
   call f%info(trim(list(k)), about, error)
   if (error%failed()) then
      print '(A)', trim(list(k))//achar(9)//'refused'//achar(9)//trim(error%message)
      cycle
   endif
   print '(A,I0,A,I0,A,I0,A,I0,A,I0)', trim(list(k))//achar(9)//trim(about%kind)//achar(9), about%address, achar(9), &
         about%links, achar(9), about%attributes, achar(9)//trim(about%layout)//achar(9), about%storage, achar(9), about%offset
enddo
call f%close
endprogram hdfor_tool_visit

!< HDFor guide, Compression: deflate, and the filters that keep only the bits that matter (n-bit, scale-offset).
program g_compression
use hdfor, only : hdf5_file, hdf5_info
use penf, only : I4P, I8P, R8P
implicit none
type(hdf5_file)        :: file            !< The file.
type(hdf5_info)        :: about           !< What is known of a dataset.
real(R8P)              :: pressure(64,64) !< A field.
integer(I4P)           :: material(4096)  !< Integers of 12 bits.
real(R8P)              :: t(4096)         !< Temperatures.
integer(I4P)           :: ids(4096)       !< Integers close to one another.
integer(I8P)           :: dims(2) = [64_I8P, 64_I8P] !< Dimensions of a declared dataset.
character(12), parameter :: NAMES(4) = ['/pressure   ', '/material   ', '/temperature', '/ids        '] !< Datasets.
integer                :: i, k            !< Counters.

pressure = 101325._R8P
material = [(mod(i, 2048), i=1, 4096)]                 ! 0 to 2047: they fit in 12 bits, signed
t = [(300._R8P + i / 1000._R8P, i=1, 4096)]
ids = [(100000 + i, i=1, 4096)]
call file%create('compressed.h5')
!region deflate
call file%write('/pressure', pressure, compression=6)
!endregion deflate
!region bits
call file%write('/material', material, nbit=12)              ! integers of 12 bits (they must fit), in their 2 or 4 bytes
call file%write('/temperature', t, scale_offset=3)           ! reals rounded to 3 decimal digits, each less the least
call file%write('/ids', ids, scale_offset=0, compression=6)  ! integers in the bits their spread needs; then deflate
call file%declare('/field', 0._R8P, dims, scale_offset=4)    ! declared, written by boxes or whole
!endregion bits
call file%write('/field', pressure)
call file%close
call file%open('compressed.h5')
do i = 1, size(NAMES)
   call file%info(trim(NAMES(i)), about)
   print '(A,T14,I6,A,T30,*(A,1X))', trim(NAMES(i)), about%storage, ' bytes', (trim(about%filters(k)), k=1, size(about%filters))
enddo
call file%close
endprogram g_compression
!run g_compression g_compression

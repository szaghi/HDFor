!< HDFor cookbook: a field that ParaView opens, through an XDMF file.
program c_paraview
use hdfor, only : hdf5_file
use penf, only : I4P, R8P
implicit none
!region write
integer(I4P), parameter :: NI = 32, NJ = 24, NK = 16 !< Points along each direction.
type(hdf5_file)         :: file                      !< The file.
real(R8P)               :: pressure(NI,NJ,NK)        !< A field on the points.
integer(I4P)            :: i, j, k                   !< Counters.
integer(I4P)            :: unit                      !< Logical unit.

do k = 1, NK
   do j = 1, NJ
      do i = 1, NI
         pressure(i,j,k) = sin(0.2_R8P * i) * cos(0.2_R8P * j) + 0.1_R8P * k
      enddo
   enddo
enddo
call file%create('field.h5')
call file%write('/pressure', pressure)
call file%close

open(newunit=unit, file='field.xmf', action='write')
write(unit, '(A)') '<?xml version="1.0"?>'
write(unit, '(A)') '<Xdmf Version="3.0"><Domain><Grid GridType="Uniform">'
write(unit, '(A,2(I0,1X),I0,A)') '<Topology TopologyType="3DCoRectMesh" Dimensions="', NK, NJ, NI, '"/>' ! slowest first
write(unit, '(A)') '<Geometry GeometryType="ORIGIN_DXDYDZ">'
write(unit, '(A)') '<DataItem Format="XML" Dimensions="3">0 0 0</DataItem>'
write(unit, '(A)') '<DataItem Format="XML" Dimensions="3">0.1 0.1 0.1</DataItem></Geometry>'
write(unit, '(A)') '<Attribute Name="pressure" AttributeType="Scalar" Center="Node">'
write(unit, '(A,2(I0,1X),I0,A)') '<DataItem Format="HDF" NumberType="Float" Precision="8" Dimensions="', NK, NJ, NI, '">'
write(unit, '(A)') 'field.h5:/pressure</DataItem></Attribute></Grid></Domain></Xdmf>'
close(unit)
!endregion write
print '(A,2F9.5)', 'pressure from, to:', minval(pressure), maxval(pressure)
endprogram c_paraview
!run c_paraview c_paraview

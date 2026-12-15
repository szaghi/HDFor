!< HDFor, Hierarchical Data Format in Fortran: the library's entry point.
module hdfor
!< HDFor, Hierarchical Data Format in Fortran: the library's entry point.
!<
!< A client needs `use hdfor` only. The kinds of PENF are not re-exported, on purpose: a client that uses PENF too
!< takes them from there.
use hdfor_signature, only : is_hdf5
implicit none
private
public :: is_hdf5
endmodule hdfor

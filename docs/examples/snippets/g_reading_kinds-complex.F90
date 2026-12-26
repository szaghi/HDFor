complex(R8P) :: modes(64)
call f%read('/spectrum/modes', modes, error)                ! NumPy's complex128, or complex64 widened

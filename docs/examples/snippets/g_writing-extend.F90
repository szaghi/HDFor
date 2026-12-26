call f%extend(d, [NX, NY, STEPS_KEPT], error)          ! the steps after STEPS_KEPT dropped
call f%append(d, t, error)                             ! the next one written in their place

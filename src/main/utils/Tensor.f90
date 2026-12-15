module mod_tensor
    implicit none

    type, public :: Tensor
        real(kind=8), allocatable :: values(:)
        integer, allocatable :: extents(:)
    end type Tensor
end module mod_tensor
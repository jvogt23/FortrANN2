module cls_Conv2d
    use cls_Layer, only: Layer
    implicit none

    type, public, extends(Layer) :: DenseLayer

    contains
        procedure, public :: init => cv2_init
        procedure, public :: forward => cv2_forward
        procedure, public :: backward => cv2_backward
    
    end type DenseLayer

contains
    subroutine cv2_init(self)
end module cls_Conv2d
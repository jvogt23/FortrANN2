! --- Layer class --- !
! @author jvogt23
! @date 2024-12-31
! Super-class for any type of ANN layer. Bound to interface containing
! a forward and backward method for passing data through the layer.

module cls_Layer
    use mod_tensor, only: Tensor
    implicit none

    type, abstract, public :: Layer

    contains

        procedure(forward), public, deferred :: forward
        procedure(backward), public, deferred :: backward

    end type Layer

    abstract interface

        subroutine forward(self, input)
            import :: Layer, Tensor
            class(Layer), intent(inout) :: self
            type(Tensor), target, intent(in) :: input
        end subroutine forward

        subroutine backward(self, dActivator)
            import :: Layer, Tensor
            class(Layer), intent(inout) :: self
            type(Tensor), target, intent(in) :: dActivator
        end subroutine backward
    end interface

contains


end module cls_Layer

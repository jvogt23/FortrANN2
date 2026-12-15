! --- Activator --- !
! @author jvogt23
! @date 2025-1-1
! Interface for an Activator.
! Contains template for any class that represents a type of activation
! function.

module cls_Activator
    use mod_tensor, only: Tensor
    use cls_DenseLayer, only: DenseLayer
    implicit none

    type, abstract, public :: Activator
        real(kind=8), dimension(:,:), allocatable, private :: inputs
        real(kind=8), dimension(:,:), allocatable, private :: outputs
        ! DInputs produced by a backward pass
        real(kind=8), dimension(:,:), allocatable, private :: dInputs
    contains
        procedure(forward), public, deferred :: forward
        procedure(backward), public, deferred :: backward
        procedure, public :: getInputs
        procedure, public :: getOutputs
        procedure, public :: getDInputs
        procedure, public :: setInputs
        procedure, public :: setOutputs
        procedure, public :: setDInputs
    end type Activator

    abstract interface
        subroutine forward(self, layer)
            import :: Activator
            import :: DenseLayer
            class(Activator), intent(inout) :: self
            class(DenseLayer), intent(in) :: layer
        end subroutine forward

        subroutine backward(self, dvalues)
            import :: Activator, Tensor
            class(Activator), intent(inout) :: self
            type(Tensor), intent(in) :: dvalues
        end subroutine backward
    end interface

contains
    
    function getInputs(self) result (inputs)
        class(Activator), intent(in) :: self
        real(kind=8), dimension(:,:), allocatable :: inputs

        if(.not.allocated(self%inputs)) then
            allocate(inputs(0,0))
        else
            inputs = self%inputs
        end if
    end function getInputs

    subroutine setInputs(self, inputs)
        class(Activator), intent(inout) :: self
        real(kind=8), dimension(:,:), intent(in) :: inputs

        self%inputs = inputs
    end subroutine setInputs

    function getOutputs(self) result (outputs)
        class(Activator), intent(in) :: self
        type(Tensor) :: outputs

        if(.not.allocated(self%outputs)) then
            outputs%extents = [0, 0]
            allocate(outputs%values(0))
        else
            outputs%extents = shape(self%outputs)
            outputs%values = pack(self%outputs, .true.)
        end if
    end function getOutputs

    subroutine setOutputs(self, outputs)
        class(Activator), intent(inout) :: self
        real(kind=8), dimension(:,:), intent(in) :: outputs

        self%outputs = outputs
    end subroutine setOutputs

    function getDInputs(self) result (dInputs)
        class(Activator), intent(in) :: self
        type(Tensor) :: dInputs

        if(.not.allocated(self%dInputs)) then
            dInputs%extents = [0, 0]
            allocate(dInputs%values(0))
        else
            dInputs%extents = shape(self%dInputs)
            dInputs%values = pack(self%dInputs, .true.)
        end if
    end function getDInputs

    subroutine setDInputs(self, dInputs)
        class(Activator), intent(inout) :: self
        real(kind=8), dimension(:,:), intent(in) :: dInputs

        self%dInputs = dInputs
    end subroutine setDInputs

end module cls_Activator

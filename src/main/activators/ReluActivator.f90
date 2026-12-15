module cls_ReluActivator
    use mod_tensor, only: Tensor
    use cls_Activator, only: Activator
    use cls_DenseLayer, only: DenseLayer
    implicit none

    type, public, extends(Activator) :: ReluActivator
        logical, private :: completed_forward = .false.
    contains
        procedure, public :: forward => relu_forward
        procedure, public :: backward => relu_backward
    end type ReluActivator

contains

    subroutine relu_forward(self, layer)
        class(ReluActivator), intent(inout) :: self
        class(DenseLayer), intent(in) :: layer
        type(Tensor) :: t
        real(kind=8), dimension(:,:), allocatable :: layerOutputs

        t = layer%getOutputs()
        layerOutputs = reshape(t%values, [t%extents(1), t%extents(2)])
        call self%setInputs(layerOutputs)
        layerOutputs = max(layerOutputs, 0.0d0)
        call self%setOutputs(layerOutputs)
        self%completed_forward = .true.
    end subroutine relu_forward

    subroutine relu_backward(self, dvalues)
        class(ReluActivator), intent(inout) :: self
        type(Tensor), intent(in) :: dvalues
        real(kind=8), dimension(:,:), allocatable :: tempDInputs, tempInputs
        integer :: i, j

        if (.not.self%completed_forward) then
            print *, "Cannot perform backward pass before forward pass."
            stop
        end if

        tempDInputs = reshape(dvalues%values, &
            [dvalues%extents(1), dvalues%extents(2)])
        tempInputs = self%getInputs()
        
        do i = 1, size(tempInputs, 1)
            do j = 1, size(tempInputs, 2)
                if (tempInputs(i, j).lt.0.0) then
                    tempDInputs(i, j) = 0.0
                end if
            end do
        end do
        call self%setDInputs(tempDInputs)
    end subroutine relu_backward
end module cls_ReluActivator

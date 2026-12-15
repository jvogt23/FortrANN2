module cls_SoftmaxActivator
    use mod_tensor, only: Tensor
    use cls_DenseLayer, only: DenseLayer
    use cls_Activator, only: Activator
    use mod_math_utils, only: e_raise
    implicit none

    type, public, extends(Activator) :: SoftmaxActivator
        logical, private :: completed_forward = .false.
    contains
        procedure, public :: forward => softmax_forward
        procedure, public :: backward => softmax_backward
    end type SoftmaxActivator

contains

    subroutine softmax_forward(self, layer)
        class(SoftmaxActivator), intent(inout) :: self
        class(DenseLayer), intent(in) :: layer
        type(Tensor) :: t
        real(kind=8), dimension(:,:), allocatable :: maxes, ret, layerOutputs

        t = layer%getOutputs()
        layerOutputs = reshape(t%values, [t%extents(1), t%extents(2)])
        allocate(maxes(size(layerOutputs, 1), size(layerOutputs, 2)))
        allocate(ret(size(layerOutputs, 1), size(layerOutputs, 2)))

        maxes = spread(maxval(layerOutputs, 2), 2, size(maxes, 2))
        layerOutputs = layerOutputs - maxes
        ret = e_raise(layerOutputs)
        ret = ret / spread(sum(ret, 2), 2, size(maxes, 2))
        call self%setOutputs(ret)
        self%completed_forward = .true.
    end subroutine softmax_forward

    ! Performs a backward pass on a softmax function.
    ! WARNING: Possibly bugged. It has caused frequent NaNs in calculations.
    ! Strongly suggest using combined Softmax/Loss backward pass found in 
    ! Loss.f90.
    subroutine softmax_backward(self, dvalues)
        class(SoftmaxActivator), intent(inout) :: self
        type(Tensor), intent(in) :: dvalues
        type(Tensor) :: t
        real(kind=8), dimension(:,:), allocatable :: tempDInputs, grads
        real(kind=8), dimension(:,:), allocatable :: diagflat, jacobian
        real(kind=8), dimension(:,:), allocatable :: activator_outputs
        integer :: i, j

        if (.not.self%completed_forward) then
            print *, "Cannot perform a backward pass before a forward pass."
            stop
        end if

        grads = reshape(dvalues%values, &
            [dvalues%extents(1), dvalues%extents(2)])
        allocate(tempDInputs(size(grads, 1), size(grads, 2)))
        t = self%getOutputs()
        activator_outputs = reshape(t%values, [t%extents(1), t%extents(2)])
        do i = 1, size(activator_outputs, 1)
            if (.not.allocated(diagflat)) then
                allocate(diagflat(size(activator_outputs, 2), &
                    size(activator_outputs, 2)))
                allocate(jacobian(size(activator_outputs, 2), &
                    size(activator_outputs, 2)))
            end if
            diagflat = 0
            do j = 1, size(activator_outputs, 2)
                diagflat(j,j) = activator_outputs(i,j)
            end do
            jacobian = diagflat - spread(activator_outputs(i,:), 2, &
                size(activator_outputs, 2)) * &
                spread(activator_outputs(i,:), 1, size(activator_outputs, 2))
            tempDInputs(i, :) = matmul(jacobian, grads(i, :))
        end do
        call self%setDInputs(tempDInputs)
    end subroutine softmax_backward
end module cls_SoftmaxActivator

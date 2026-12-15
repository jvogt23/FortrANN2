module cls_Loss
    use mod_tensor, only: Tensor
    implicit none

    type, public :: Loss
        real(kind=8), private :: loss
        real(kind=8), dimension(:,:), allocatable, private :: dInputs
    contains
        procedure, public :: calculateLoss
        procedure, public :: calcDLossDSoftmaxCombined
        procedure, public :: getLoss
        procedure, public :: getDLoss
    end type Loss
    
contains

    subroutine calculateLoss(self, predicted, actual)
        class(Loss), intent(inout) :: self
        type(Tensor), intent(in) :: predicted
        integer, dimension(:), intent(in) :: actual
        real(kind=8), dimension(:), allocatable :: sample_losses
        real(kind=8), dimension(:,:), allocatable :: outputs, clipped_predictions
        integer :: i, j

        outputs = reshape(predicted%values, &
            [predicted%extents(1), predicted%extents(2)])

        if (size(outputs, 1).ne.size(actual)) then
            print *, "Arguments 'outputs' and 'actual' must have an equal"
            print *, "number of elements."
            stop
        end if

        allocate(sample_losses(size(actual)))
        allocate(clipped_predictions(size(outputs, 1), size(outputs, 2)))

        do i = 1, size(outputs, 1)
            do j = 1, size(outputs, 2)
                if (outputs(i, j).gt.(1.0 - 1.0E-7)) then
                    clipped_predictions(i, j) = (1.0 - 1.0E-7)
                else if (outputs(i, j).lt.1.0E-7) then
                    clipped_predictions(i, j) = 1.0E-7
                else
                    clipped_predictions(i, j) = outputs(i, j)
                end if
            end do
        end do

        do i = 1, size(actual)
            sample_losses(i) = -1.0 * dlog(clipped_predictions(i, actual(i)))
        end do

        self%loss = sum(sample_losses) / size(sample_losses)
    end subroutine calculateLoss

    subroutine calcDLossDSoftmaxCombined(self, dvalues, y_true)
        class(Loss), intent(inout) :: self
        type(Tensor), intent(in) :: dvalues
        integer, dimension(:), intent(in) :: y_true
        integer :: samples, i

        samples = dvalues%extents(1)
        self%dInputs = reshape(dvalues%values, &
            [dvalues%extents(1), dvalues%extents(2)])

        do i = 1, samples
            self%dInputs(i, y_true(i)) = self%dInputs(i, y_true(i)) - 1
        end do
        self%dInputs = self%dInputs / samples
    end subroutine calcDLossDSoftmaxCombined


    function getLoss(self) result(lossv)
        real(kind=8) :: lossv
        class(Loss) :: self
        lossv = self%loss
    end function getLoss

    function getDLoss(self) result(dlossv)
        class(Loss), intent(in) :: self
        type(Tensor) :: dlossv
        dlossv%extents = shape(self%dInputs)
        dlossv%values = pack(self%dInputs, .true.)
    end function getDLoss

end module cls_Loss

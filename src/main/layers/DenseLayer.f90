module cls_DenseLayer
    use mod_math_utils
    use mod_tensor, only: Tensor
    use cls_Layer, only: Layer
    implicit none

    type, public, extends(Layer) :: DenseLayer
        real(kind=8), dimension(:,:), private, allocatable :: weights
        real(kind=8), dimension(:), private, allocatable :: biases
        real(kind=8), dimension(:,:), private, allocatable :: inputs
        real(kind=8), dimension(:,:), private, allocatable :: outputs
        real(kind=8), dimension(:,:), private, allocatable :: dweights
        real(kind=8), dimension(:,:), private, allocatable :: dinputs
        real(kind=8), dimension(:), private, allocatable :: dbiases
        integer, private :: nInputs, nNeurons
    contains
        procedure, public :: init => dl_init
        procedure, public :: forward => dl_forward
        procedure, public :: backward => dl_backward
        procedure, public :: getOutputs
        procedure, public :: getWeights
        procedure, public :: getBiases
        procedure, public :: getDWeights
        procedure, public :: getDBiases
        procedure, public :: getDInputs
        procedure, public :: setWeights
        procedure, public :: setBiases
    end type DenseLayer

contains
! TODO: Give all of the subroutines that may fail optional "success" parameter
    subroutine dl_init(self, nInputs, nNeurons)
        class(DenseLayer), intent(inout) :: self
        integer, intent(in) :: nInputs, nNeurons
        real(kind=8), dimension(nInputs, nNeurons) :: tempWeights
        real(kind=8), dimension(nNeurons) :: tempBiases

        tempBiases = 0.0
        tempWeights = rand_normal_mat(nInputs, nNeurons)

        self%weights = tempWeights
        self%biases = tempBiases
        self%nInputs = nInputs
        self%nNeurons = nNeurons
    end subroutine dl_init

    subroutine dl_forward(self, input)
        class(DenseLayer), intent(inout) :: self
        type(Tensor), target, intent(in) :: input
        real(kind=8), dimension(:,:), pointer :: p_input

        if (.not.allocated(self%weights)) then
            print *, "No weights on this layer. May not have been initialized."
            error stop 1
        end if

        if (.not.allocated(input%values) .or. .not.allocated(input%extents)) then
            print *, "Input tensor is empty."
            error stop 1
        end if

        if (size(input%extents) /= 2) then
            print *, "Input must have extents (batch, nInputs)."
            error stop 1
        end if

        if (input%extents(2) /= self%nInputs .or. &
            size(input%values) /= product(input%extents)) then
            print *, "Input shape does not match this layer."
            error stop 1
        end if

        p_input(1:input%extents(1), 1:self%nInputs) => input%values

        self%inputs = p_input

        self%outputs = matmul(p_input, self%weights) + spread(self%biases, 1, size(p_input, 1))
    end subroutine dl_forward

    subroutine dl_backward(self, dActivator)
        class(DenseLayer), intent(inout) :: self
        type(Tensor), target, intent(in) :: dActivator
        real(kind=8), dimension(:,:), pointer :: p_dActivator

        if (.not.allocated(self%weights)) then
            print *, "No weights on this layer. May not have been initialized."
            error stop 1
        end if

        if (.not.allocated(self%biases)) then
            print *, "No biases on this layer. May not have been initialized."
            error stop 1
        end if

        if (.not.allocated(self%inputs)) then
            print *, "Cannot run a backward pass without a saved set of inputs"
            print *, "from a previous forward pass."
            error stop 1
        end if

        if (.not.allocated(dActivator%values) .or. .not.allocated(dActivator%extents)) then
            print *, "Gradient tensor is empty."
            error stop 1
        end if

        if (size(dActivator%extents) /= 2) then
            print *, "Gradients must have extents (batch, nNeurons)."
            error stop 1
        end if

        if (any(dActivator%extents /= [size(self%inputs, 1), self%nNeurons]) .or. &
            size(dActivator%values) /= product(dActivator%extents)) then
            print *, "Gradients from next layer are not the correct shape."
            error stop 1
        end if

        p_dActivator(1:size(self%inputs, 1), 1:self%nNeurons) => dActivator%values

        self%dbiases = sum(p_dActivator, 1)
        self%dweights = matmul(transpose(self%inputs), p_dActivator)
        self%dinputs = matmul(p_dActivator, transpose(self%weights))
    end subroutine dl_backward

    function getOutputs(self) result(outputs)
        class(DenseLayer), intent(in) :: self
        type(Tensor) :: outputs

        if (.not.allocated(self%outputs)) then
            outputs%extents = [0, 0]
            allocate(outputs%values(0))
        else
            outputs%extents = shape(self%outputs)
            outputs%values = pack(self%outputs, .true.)
        end if
    end function getOutputs

    function getWeights(self) result(weights)
        real(kind=8), dimension(:,:), allocatable :: weights
        class(DenseLayer), intent(in) :: self

        if (.not.allocated(self%weights)) then
            allocate(weights(0,0))
        else
            weights = self%weights
        end if
    end function getWeights

    function getBiases(self) result(biases)
        real(kind=8), dimension(:), allocatable :: biases
        class(DenseLayer), intent(in) :: self

        if (.not.allocated(self%biases)) then
            allocate(biases(0))
        else
            biases = self%biases
        end if
    end function getBiases

    function getDWeights(self) result(dweights)
        class(DenseLayer), intent(in) :: self
        real(kind=8), dimension(:,:), allocatable :: dweights
        
        if (.not.allocated(self%dweights)) then
            allocate(dweights(0,0))
        else
            dweights = self%dweights
        end if
    end function getDWeights

    function getDBiases(self) result(dbiases)
        class(DenseLayer), intent(in) :: self
        real(kind=8), dimension(:), allocatable :: dbiases

        if (.not.allocated(self%dbiases)) then
            allocate(dbiases(0))
        else
            dbiases = self%dbiases
        end if
    end function getDBiases

    function getDInputs(self) result(dinputs)
        class(DenseLayer), intent(in) :: self
        type(Tensor) :: dinputs

        if (.not.allocated(self%dinputs)) then
            dinputs%extents = [0, 0]
            allocate(dinputs%values(0))
        else
            dinputs%extents = shape(self%dinputs)
            dinputs%values = pack(self%dinputs, .true.)
        end if
    end function getDInputs

    subroutine setWeights(self, weights)
        class(DenseLayer), intent(inout) :: self
        real(kind=8), dimension(:,:), intent(in) :: weights
        if (size(weights, 1) /= self%nInputs .or. size(weights, 2) /= self%nNeurons) then
            print *, "Weights must be of shape (nInputs, nNeurons)"
            error stop 1
        end if
        self%weights = weights
    end subroutine setWeights

    subroutine setBiases(self, biases)
        class(DenseLayer), intent(inout) :: self
        real(kind=8), dimension(:), intent(in) :: biases
        self%biases = biases
    end subroutine setBiases

end module cls_DenseLayer
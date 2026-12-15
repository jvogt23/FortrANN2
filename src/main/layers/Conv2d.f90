module cls_Conv2d
    use cls_Layer, only: Layer
    use mod_math_utils, only: rand_normal_arr
    use mod_tensor, only: Tensor
    implicit none

    type, public, extends(Layer) :: Conv2d
        ! Kernel dimensions are m, n, in_channels, out_channels
        real(kind=8), dimension(:,:,:,:), private, allocatable :: kernel
        ! Input dimensions our in_width, in_height, in_channels, num_batches
        real(kind=8), dimension(:,:,:,:), private, allocatable :: input
        ! Output dimensions are out_width, out_height, out_channels, num_batches
        real(kind=8), dimension(:,:,:,:), private, allocatable :: output
        real(kind=8), dimension(:), private, allocatable :: biases
        integer, private :: in_channels, out_channels, kernel_width, kernel_height

        integer, private :: stride

        integer, dimension(2), private :: padding
    contains
        procedure, public :: init => cv2_init
        procedure, public :: forward => cv2_forward
        procedure, public :: backward => cv2_backward
    
    end type Conv2d

contains
    subroutine cv2_init(self, in_channels, out_channels, kernel_height, kernel_width, stride, padding)
        class(Conv2d), intent(inout) :: self
        integer, intent(in) :: in_channels, out_channels, kernel_height, kernel_width 
        integer, optional, intent(in) :: stride
        integer, dimension(2), optional, intent(in) :: padding
        real(kind=8), target, dimension(kernel_width * kernel_height * in_channels * out_channels) :: tempWeights
        real(kind=8), dimension(:,:,:,:), pointer :: p_weights

        if (in_channels <= 0 .or. out_channels <= 0 .or. kernel_height <= 0 .or. kernel_width <= 0) then
            print *, "in_channels, out_channels, kernel_height, kernel_width must be positive."
            error stop 1
        end if

        allocate(self%biases(out_channels))
        self%biases = 0.0

        if (present(stride)) then
            self%stride = stride
        else
            self%stride = 1
        end if

        if (present(padding)) then
            self%padding = padding
        else
            self%padding = [0, 0]
        end if

        self%in_channels = in_channels
        self%out_channels = out_channels
        self%kernel_width = kernel_width
        self%kernel_height = kernel_height

        tempWeights = rand_normal_arr(kernel_width * kernel_height * in_channels * out_channels)
        p_weights(1:kernel_width, 1:kernel_height, 1:in_channels, 1:out_channels) => tempWeights
        self%kernel = p_weights
    end subroutine cv2_init

    ! TODO: Write some tests for this. Good start is:
    ! - Does not allow invalid input shape. This has not been implemented yet.
    !   If in_channels does not match the kernel, invalid. If input is smaller than kernel, invalid.
    ! - Does not allow a run if kernel is not initialized.
    ! - Given some known kernel and a known input, does expected operations on output. Does this with batches too.
    ! - Output shape is expected. Test with padding=0, padding=1, stride=1, stride=2
    ! - Values are expected. Include multiple input channels and multiple output channels, and stride=1 vs stride=2
    ! - Test if biases work
    ! - Test if a batch of two is correctly outputting (maybe make one batch all zeros)
    subroutine cv2_forward(self, input)
        class(Conv2d), intent(inout) :: self
        type(Tensor), target, intent(in) :: input

        real(kind=8), dimension(:,:,:,:), pointer :: p_input
        real(kind=8), allocatable, target :: padded_input(:,:,:,:)

        integer :: out_height, out_width
        integer :: pad_height, pad_width
        integer :: i, j, k, l, m

        ! Calculate output dimensions
        out_height = (input%extents(2) + 2 * self%padding(1) - self%kernel_height) / self%stride + 1
        out_width  = (input%extents(1) + 2 * self%padding(2) - self%kernel_width) / self%stride + 1

        ! Associate input tensor with a four-dimensional pointer
        p_input(1:input%extents(1), &
                1:input%extents(2), &
                1:input%extents(3), &
                1:input%extents(4)) => input%values

        ! Determine padding dimensions
        pad_height = self%padding(1)
        pad_width  = self%padding(2)

        ! Allocate and initialize padded input
        allocate(padded_input( &
            input%extents(1) + 2 * pad_width, &
            input%extents(2) + 2 * pad_height, &
            input%extents(3), &
            input%extents(4)))

        padded_input = 0.0_8

        ! Copy original input into center of padded input
        padded_input( &
            pad_width+1:pad_width+input%extents(1), &
            pad_height+1:pad_height+input%extents(2), :, :) = p_input

        ! Reassociate pointer with padded input
        p_input => padded_input
        self%input = p_input

        ! Perform convolution. i is batch, j is out channel, l is position along width, m is position along height
        ! k is input channel. We sum multiplications across input channels.
        do concurrent (i = 1:input%extents(4), j = 1:self%out_channels, &
                    l = 1:out_width, m = 1:out_height)

            self%output(l,m,j,i) = self%biases(j)

            do k = 1, input%extents(3)
                self%output(l,m,j,i) = self%output(l,m,j,i) + &
                    sum(self%kernel(:,:,k,j) * &
                        p_input( &
                            (l-1)*self%stride+1:(l-1)*self%stride+self%kernel_width, &
                            (m-1)*self%stride+1:(m-1)*self%stride+self%kernel_height, &
                            k, i))
            end do

        end do

    end subroutine cv2_forward

    subroutine cv2_backward(self, dActivator)
        class(Conv2d), intent(inout) :: self
        type(Tensor), target, intent(in) :: dActivator

    end subroutine cv2_backward
    
end module cls_Conv2d
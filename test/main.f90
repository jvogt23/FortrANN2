program test_suite
  use mod_tensor, only: Tensor
  use cls_DenseLayer, only: DenseLayer
  use cls_ReluActivator, only: ReluActivator
  use cls_SoftmaxActivator, only: SoftmaxActivator
  use cls_Loss, only: Loss
  use cls_Accuracy, only: Accuracy
  use cls_SgdOptimizer, only: SgdOptimizer
  use cls_AdaptiveGradientOptimizer, only: AdaptiveGradientOptimizer
  implicit none

  integer :: failures = 0

  call test_dense_layer()
  call test_relu()
  call test_softmax()
  call test_loss_and_accuracy()
  call test_sgd()
  call test_adagrad()
  call test_full_network()

  if (failures /= 0) then
    print *, "TEST SUITE FAILED:", failures
    error stop 1
  end if
  print *, "TEST SUITE PASSED"

contains

  function to_tensor(matrix) result(t)
    real(kind=8), intent(in) :: matrix(:,:)
    type(Tensor) :: t

    t%extents = shape(matrix)
    t%values = pack(matrix, .true.)
  end function to_tensor

  function to_matrix(t) result(matrix)
    type(Tensor), intent(in) :: t
    real(kind=8), allocatable :: matrix(:,:)

    matrix = reshape(t%values, [t%extents(1), t%extents(2)])
  end function to_matrix

  subroutine assert_close(actual, expected, label)
    real(kind=8), intent(in) :: actual, expected
    character(*), intent(in) :: label
    real(kind=8), parameter :: tolerance = 1.0d-7

    ! Written this way so that a NaN fails
    if (.not. (abs(actual - expected) <= tolerance)) then
      print *, "FAIL:", label, "actual=", actual, "expected=", expected
      failures = failures + 1
    end if
  end subroutine assert_close

  subroutine assert_vector_close(actual, expected, label)
    real(kind=8), intent(in) :: actual(:), expected(:)
    character(*), intent(in) :: label
    integer :: i

    if (size(actual) /= size(expected)) then
      print *, "FAIL:", label, "vector sizes differ"
      failures = failures + 1
      return
    end if
    do i = 1, size(actual)
      call assert_close(actual(i), expected(i), label)
    end do
  end subroutine assert_vector_close

  subroutine assert_matrix_close(actual, expected, label)
    real(kind=8), intent(in) :: actual(:,:), expected(:,:)
    character(*), intent(in) :: label
    integer :: i, j

    if (size(actual, 1) /= size(expected, 1) .or. &
        size(actual, 2) /= size(expected, 2)) then
      print *, "FAIL:", label, "matrix sizes differ"
      failures = failures + 1
      return
    end if
    do i = 1, size(actual, 1)
      do j = 1, size(actual, 2)
        call assert_close(actual(i,j), expected(i,j), label)
      end do
    end do
  end subroutine assert_matrix_close

  subroutine test_dense_layer()
    ! Checks dense forward/backward values and numerical gradients.
    type(DenseLayer) :: layer
    real(kind=8) :: inputs(2,2), weights(2,2), biases(2)
    real(kind=8) :: dvalues(2,2)
    real(kind=8) :: expected_outputs(2,2), expected_dweights(2,2)
    real(kind=8) :: expected_dbiases(2), expected_dinputs(2,2)
    real(kind=8) :: eps, plus_value, minus_value
    real(kind=8), allocatable :: numerical_dweights(:,:)
    integer :: i, j

    inputs = reshape([1.0d0, 3.0d0, 2.0d0, 4.0d0], [2,2])
    weights = reshape([1.0d0, 2.0d0, -1.0d0, 3.0d0], [2,2])
    biases = [0.5d0, -0.25d0]
    dvalues = reshape([1.0d0, 3.0d0, 2.0d0, 4.0d0], [2,2])

    call layer%init(2,2)
    call layer%setWeights(weights)
    call layer%setBiases(biases)
    call layer%forward(to_tensor(inputs))

    expected_outputs = reshape([5.5d0, 11.5d0, 4.75d0, 8.75d0], [2,2])
    call assert_matrix_close(to_matrix(layer%getOutputs()), &
        expected_outputs, "Dense forward")

    call layer%backward(to_tensor(dvalues))
    expected_dweights = reshape([10.0d0, 14.0d0, 14.0d0, 20.0d0], [2,2])
    expected_dbiases = [4.0d0, 6.0d0]
    expected_dinputs = reshape([-1.0d0, -1.0d0, 8.0d0, 18.0d0], [2,2])
    call assert_matrix_close(layer%getDWeights(), expected_dweights, &
        "Dense dweights")
    call assert_vector_close(layer%getDBiases(), expected_dbiases, &
        "Dense dbiases")
    call assert_matrix_close(to_matrix(layer%getDInputs()), expected_dinputs, &
        "Dense dinputs")

    eps = 1.0d-5
    do i = 1, 2
      do j = 1, 2
        weights(i,j) = weights(i,j) + eps
        call layer%setWeights(weights)
        call layer%forward(to_tensor(inputs))
        plus_value = sum(dvalues * to_matrix(layer%getOutputs()))

        weights(i,j) = weights(i,j) - 2.0d0 * eps
        call layer%setWeights(weights)
        call layer%forward(to_tensor(inputs))
        minus_value = sum(dvalues * to_matrix(layer%getOutputs()))

        weights(i,j) = weights(i,j) + eps
        numerical_dweights = layer%getDWeights()
        call assert_close((plus_value-minus_value)/(2.0d0*eps), &
            numerical_dweights(i,j), "Dense numerical dweights")
      end do
    end do
  end subroutine test_dense_layer

  subroutine test_relu()
    ! Checks ReLU output and gradient masking.
    type(DenseLayer) :: layer
    type(ReluActivator) :: activator
    real(kind=8) :: inputs(2,2), weights(2,2), biases(2)
    real(kind=8) :: dvalues(2,2)
    real(kind=8) :: expected_outputs(2,2), expected_dinputs(2,2)

    inputs = reshape([-1.0d0, 3.0d0, 2.0d0, -4.0d0], [2,2])
    weights = reshape([1.0d0, 0.0d0, 0.0d0, 1.0d0], [2,2])
    biases = [0.0d0, 0.0d0]
    dvalues = reshape([1.0d0, 3.0d0, -2.0d0, 4.0d0], [2,2])

    call layer%init(2,2)
    call layer%setWeights(weights)
    call layer%setBiases(biases)
    call layer%forward(to_tensor(inputs))
    call activator%forward(layer)

    expected_outputs = reshape([0.0d0, 3.0d0, 2.0d0, 0.0d0], [2,2])
    call assert_matrix_close(to_matrix(activator%getOutputs()), &
        expected_outputs, "ReLU forward")

    call activator%backward(to_tensor(dvalues))
    expected_dinputs = reshape([0.0d0, 3.0d0, -2.0d0, 0.0d0], [2,2])
    call assert_matrix_close(to_matrix(activator%getDInputs()), &
        expected_dinputs, "ReLU backward")
  end subroutine test_relu

  subroutine test_softmax()
    ! Checks Softmax probabilities, row sums, and the Jacobian.
    type(DenseLayer) :: layer
    type(SoftmaxActivator) :: activator
    real(kind=8) :: inputs(1,3), weights(3,3), biases(3)
    real(kind=8) :: dvalues(1,3)
    real(kind=8) :: probabilities(1,3)
    real(kind=8) :: expected(1,3), expected_dinputs(1,3)
    real(kind=8) :: eps, plus_value, minus_value, denominator
    real(kind=8), allocatable :: numerical_dinputs(:,:)
    integer :: i

    inputs = reshape([1.0d0, 1.0d0, 1.0d0], [1,3])
    weights = reshape([1.0d0, 0.0d0, 0.0d0, &
                       0.0d0, 1.0d0, 0.0d0, &
                       0.0d0, 0.0d0, 1.0d0], [3,3])
    biases = [0.0d0, 0.0d0, 0.0d0]
    dvalues = reshape([1.0d0, 2.0d0, 3.0d0], [1,3])

    call layer%init(3,3)
    call layer%setWeights(weights)
    call layer%setBiases(biases)
    call layer%forward(to_tensor(inputs))
    call activator%forward(layer)

    probabilities = to_matrix(activator%getOutputs())
    denominator = exp(1.0d0) + exp(1.0d0) + exp(1.0d0)
    expected = reshape([exp(1.0d0)/denominator, &
                        exp(1.0d0)/denominator, &
                        exp(1.0d0)/denominator], [1,3])
    call assert_matrix_close(probabilities, expected, "Softmax probabilities")
    call assert_close(sum(probabilities(1,:)), 1.0d0, "Softmax row sum")

    biases = [log(0.2d0)-1.0d0, log(0.3d0)-1.0d0, &
              log(0.5d0)-1.0d0]
    call layer%setBiases(biases)
    call layer%forward(to_tensor(inputs))
    call activator%forward(layer)
    call activator%backward(to_tensor(dvalues))

    expected_dinputs = reshape([-0.26d0, -0.09d0, 0.35d0], [1,3])
    call assert_matrix_close(to_matrix(activator%getDInputs()), &
        expected_dinputs, "Softmax backward analytic")

    eps = 1.0d-6
    do i = 1, 3
      biases(i) = biases(i) + eps
      call layer%setBiases(biases)
      call layer%forward(to_tensor(inputs))
      call activator%forward(layer)
      plus_value = sum(dvalues * to_matrix(activator%getOutputs()))

      biases(i) = biases(i) - 2.0d0 * eps
      call layer%setBiases(biases)
      call layer%forward(to_tensor(inputs))
      call activator%forward(layer)
      minus_value = sum(dvalues * to_matrix(activator%getOutputs()))

      biases(i) = biases(i) + eps
      call layer%setBiases(biases)
      numerical_dinputs = to_matrix(activator%getDInputs())
      call assert_close((plus_value-minus_value)/(2.0d0*eps), &
          numerical_dinputs(1,i), "Softmax numerical backward")
    end do
  end subroutine test_softmax

  subroutine test_loss_and_accuracy()
    ! Checks cross-entropy, its combined gradient, and accuracy.
    type(Loss) :: loss_calculator
    type(Accuracy) :: accuracy_calculator
    real(kind=8) :: probabilities(2,3)
    real(kind=8) :: expected_loss, expected_gradient(2,3)
    integer :: actual(2)

    probabilities = reshape([0.7d0, 0.2d0, &
                             0.2d0, 0.5d0, &
                             0.1d0, 0.3d0], [2,3])
    actual = [1, 2]

    call loss_calculator%calculateLoss(to_tensor(probabilities), actual)
    expected_loss = (-log(0.7d0) - log(0.5d0)) / 2.0d0
    call assert_close(loss_calculator%getLoss(), expected_loss, &
        "Cross entropy loss")

    call loss_calculator%calcDLossDSoftmaxCombined( &
        to_tensor(probabilities), actual)
    expected_gradient = probabilities
    expected_gradient(1,1) = expected_gradient(1,1) - 1.0d0
    expected_gradient(2,2) = expected_gradient(2,2) - 1.0d0
    expected_gradient = expected_gradient / 2.0d0
    call assert_matrix_close(to_matrix(loss_calculator%getDLoss()), &
        expected_gradient, "Combined softmax-loss gradient")

    call accuracy_calculator%calculate(to_tensor(probabilities), actual)
    call assert_close(accuracy_calculator%getAccuracy(), 1.0d0, "Accuracy")
  end subroutine test_loss_and_accuracy

  subroutine test_sgd()
    ! Checks SGD weight and bias updates.
    type(SgdOptimizer) :: optimizer
    type(DenseLayer) :: layer
    real(kind=8) :: weights(2,2), biases(2), dweights(2,2), dbiases(2)
    real(kind=8) :: inputs(1,2), dvalues(1,2)

    weights = reshape([1.0d0, 2.0d0, 3.0d0, 4.0d0], [2,2])
    biases = [1.0d0, 2.0d0]
    inputs = reshape([1.0d0, 2.0d0], [1,2])
    dvalues = reshape([0.5d0, -0.25d0], [1,2])

    call layer%init(2,2)
    call layer%setWeights(weights)
    call layer%setBiases(biases)
    call layer%forward(to_tensor(inputs))
    call layer%backward(to_tensor(dvalues))
    dweights = layer%getDWeights()
    dbiases = layer%getDBiases()

    call optimizer%init(0.1d0, 0.0d0, 0.0d0, 2, 2)
    call optimizer%update_parameters(layer)
    call assert_matrix_close(layer%getWeights(), weights - 0.1d0*dweights, &
        "SGD weight update")
    call assert_vector_close(layer%getBiases(), biases - 0.1d0*dbiases, &
        "SGD bias update")
  end subroutine test_sgd

  subroutine test_adagrad()
    ! Checks AdaGrad weight and bias updates.
    type(AdaptiveGradientOptimizer) :: optimizer
    type(DenseLayer) :: layer
    real(kind=8) :: weights(2,2), biases(2)
    real(kind=8) :: dweights(2,2), dbiases(2)
    real(kind=8) :: inputs(1,2), dvalues(1,2)
    real(kind=8) :: expected_weights(2,2), expected_biases(2)

    weights = reshape([1.0d0, 2.0d0, 3.0d0, 4.0d0], [2,2])
    biases = [1.0d0, 2.0d0]
    inputs = reshape([1.0d0, 2.0d0], [1,2])
    dvalues = reshape([0.5d0, -0.25d0], [1,2])

    call layer%init(2,2)
    call layer%setWeights(weights)
    call layer%setBiases(biases)
    call layer%forward(to_tensor(inputs))
    call layer%backward(to_tensor(dvalues))
    dweights = layer%getDWeights()
    dbiases = layer%getDBiases()

    call optimizer%init(0.1d0, 1.0d-7)
    call optimizer%update_params(layer)
    expected_weights = weights - &
        0.1d0/sqrt(dweights*dweights+1.0d-7)*dweights
    expected_biases = biases - &
        0.1d0/sqrt(dbiases*dbiases+1.0d-7)*dbiases
    call assert_matrix_close(layer%getWeights(), expected_weights, &
        "AdaGrad weight update")
    call assert_vector_close(layer%getBiases(), expected_biases, &
        "AdaGrad bias update")
  end subroutine test_adagrad

  subroutine network_loss(layer1, activator1, layer2, activator2, &
                          loss_calculator, inputs, actual, result)
    type(DenseLayer), intent(inout) :: layer1
    type(ReluActivator), intent(inout) :: activator1
    type(DenseLayer), intent(inout) :: layer2
    type(SoftmaxActivator), intent(inout) :: activator2
    type(Loss), intent(inout) :: loss_calculator
    real(kind=8), intent(in) :: inputs(:,:)
    integer, intent(in) :: actual(:)
    real(kind=8), intent(out) :: result

    call layer1%forward(to_tensor(inputs))
    call activator1%forward(layer1)
    call layer2%forward(activator1%getOutputs())
    call activator2%forward(layer2)
    call loss_calculator%calculateLoss(activator2%getOutputs(), actual)
    result = loss_calculator%getLoss()
  end subroutine network_loss

  subroutine test_full_network()
    type(DenseLayer) :: layer1, layer2
    type(ReluActivator) :: activator1
    type(SoftmaxActivator) :: activator2
    type(Loss) :: loss_calculator
    real(kind=8) :: inputs(2,2)
    real(kind=8) :: weights1(2,2), biases1(2)
    real(kind=8) :: weights2(2,2), biases2(2)
    integer :: actual(2)
    real(kind=8) :: eps, plus_loss, minus_loss
    real(kind=8) :: original
    real(kind=8), allocatable :: numerical_dweights(:,:)
    real(kind=8), allocatable :: numerical_dbiases(:)
    integer :: i, j

    inputs = reshape([1.0d0, -1.0d0, 2.0d0, 0.5d0], [2,2])
    actual = [1, 2]
    weights1 = reshape([0.2d0, -0.3d0, 0.4d0, 0.1d0], [2,2])
    biases1 = [0.1d0, -0.2d0]
    weights2 = reshape([0.3d0, -0.2d0, 0.5d0, 0.4d0], [2,2])
    biases2 = [0.05d0, -0.1d0]

    call layer1%init(2,2)
    call layer1%setWeights(weights1)
    call layer1%setBiases(biases1)
    call layer2%init(2,2)
    call layer2%setWeights(weights2)
    call layer2%setBiases(biases2)

    call network_loss(layer1, activator1, layer2, activator2, &
                      loss_calculator, inputs, actual, plus_loss)
    call loss_calculator%calcDLossDSoftmaxCombined( &
        activator2%getOutputs(), actual)
    call layer2%backward(loss_calculator%getDLoss())
    call activator1%backward(layer2%getDInputs())
    call layer1%backward(activator1%getDInputs())

    eps = 1.0d-6
    weights1 = layer1%getWeights()
    do i = 1, 2
      do j = 1, 2
        original = weights1(i,j)
        weights1(i,j) = original + eps
        call layer1%setWeights(weights1)
        call network_loss(layer1, activator1, layer2, activator2, &
                          loss_calculator, inputs, actual, plus_loss)

        weights1(i,j) = original - eps
        call layer1%setWeights(weights1)
        call network_loss(layer1, activator1, layer2, activator2, &
                          loss_calculator, inputs, actual, minus_loss)

        weights1(i,j) = original
        numerical_dweights = layer1%getDWeights()
        call assert_close((plus_loss-minus_loss)/(2.0d0*eps), &
            numerical_dweights(i,j), "Network numerical dW1")
      end do
    end do
    call layer1%setWeights(weights1)

    biases1 = layer1%getBiases()
    do i = 1, 2
      original = biases1(i)
      biases1(i) = original + eps
      call layer1%setBiases(biases1)
      call network_loss(layer1, activator1, layer2, activator2, &
                        loss_calculator, inputs, actual, plus_loss)
      biases1(i) = original - eps
      call layer1%setBiases(biases1)
      call network_loss(layer1, activator1, layer2, activator2, &
                        loss_calculator, inputs, actual, minus_loss)
      biases1(i) = original
      numerical_dbiases = layer1%getDBiases()
      call assert_close((plus_loss-minus_loss)/(2.0d0*eps), &
          numerical_dbiases(i), "Network numerical db1")
    end do
    call layer1%setBiases(biases1)

    weights2 = layer2%getWeights()
    do i = 1, 2
      do j = 1, 2
        original = weights2(i,j)
        weights2(i,j) = original + eps
        call layer2%setWeights(weights2)
        call network_loss(layer1, activator1, layer2, activator2, &
                          loss_calculator, inputs, actual, plus_loss)
        weights2(i,j) = original - eps
        call layer2%setWeights(weights2)
        call network_loss(layer1, activator1, layer2, activator2, &
                          loss_calculator, inputs, actual, minus_loss)
        weights2(i,j) = original
        numerical_dweights = layer2%getDWeights()
        call assert_close((plus_loss-minus_loss)/(2.0d0*eps), &
            numerical_dweights(i,j), "Network numerical dW2")
      end do
    end do
    call layer2%setWeights(weights2)

    biases2 = layer2%getBiases()
    do i = 1, 2
      original = biases2(i)
      biases2(i) = original + eps
      call layer2%setBiases(biases2)
      call network_loss(layer1, activator1, layer2, activator2, &
                        loss_calculator, inputs, actual, plus_loss)
      biases2(i) = original - eps
      call layer2%setBiases(biases2)
      call network_loss(layer1, activator1, layer2, activator2, &
                        loss_calculator, inputs, actual, minus_loss)
      biases2(i) = original
      numerical_dbiases = layer2%getDBiases()
      call assert_close((plus_loss-minus_loss)/(2.0d0*eps), &
          numerical_dbiases(i), "Network numerical db2")
    end do
    call layer2%setBiases(biases2)
  end subroutine test_full_network

end program test_suite


test_that("row weights stay paired with predictions", {
  prediction <- torch::torch_tensor(matrix(c(1, 3), ncol = 1), requires_grad = TRUE)
  weights <- torch::torch_tensor(c(1, 3))
  loss <- .riesz_loss(prediction * 0, prediction, weights)
  expect_equal(as.numeric(loss), -10)
  loss$backward()
  expect_equal(as.numeric(prediction$grad), c(-1, -3))
})

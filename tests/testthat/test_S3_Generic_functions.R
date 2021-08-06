library(dr4pl)
obj <- dr4pl(Response ~ Dose, sample_data_4)
theta <- coef(obj)
theta_log <- ParmToLog(theta)

test_that("S3 Generic augment works", {
  .data <- augment(obj, sample_data_3)
  
  expect_identical(colnames(.data), c("Dose","Response",".fitted",".resid"))
  expect_identical(.data$.fitted, MeanResponse(theta, x = .data$Dose))
  expect_identical(.data$.resid, resid(theta, x = .data$Dose, y = .data$Response))
})

test_that("S3 Generic resid/residual works", {
  
  expect_error(resid(obj), NA)
  expect_error(resid(obj, theta), NA)
  expect_error(resid(obj, theta_log), NA)
  expect_equal(resid(obj), resid(obj, theta_log))

})

test_that("MeanResponse Identical Regardless of S3 class", {
  mr <- MeanResponse(obj)
  expect_equal(MeanResponse(theta, obj$data$Dose), mr)
  expect_equal(MeanResponse(theta_log, obj$data$Dose), mr)
  expect_equal(MeanResponse(as.numeric(theta), obj$data$Dose), mr)
})


# test_that("DerivativeF() returns expected values", {
#   deriv <- dr4pl:::DerivativeF
#   DerivativeF.dr4pl_log10 <- dr4pl:::DerivativeF.dr4pl_log10
#   DerivativeF.dr4pl_theta <- dr4pl:::DerivativeF.dr4pl_theta
#   d <- deriv(theta, obj$data$Dose)
#   d_log10 <- deriv(theta_log, obj$data$Dose)
#   
#   expect_equal(d$deriv.f.theta.1, d_log10$deriv.f.theta.1)
#   
# })

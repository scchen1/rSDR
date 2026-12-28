test_that("output dimensions are correct", {

  utils::data("ionosphere", package = "fdm2id")
  X<-as.matrix(ionosphere[,c(1:33)])
  Y<-ifelse(ionosphere[,34]=='b',0,1)
  Y<-matrix(Y,length(Y),1)
  set.seed(135)
  sdr_result<-rSDR(X=X, Y=Y, d=2, alpha=0.3,maxiter=1000,tol=1e-7)
  expect_equal(
    dim(sdr_result$projected_data),
    c(nrow(ionosphere),2)
  )
})

test_that("C is orthonormal", {

  utils::data("ionosphere", package = "fdm2id")
  X<-as.matrix(ionosphere[,c(1:33)])
  Y<-ifelse(ionosphere[,34]=='b',0,1)
  Y<-matrix(Y,length(Y),1)
  set.seed(135)
  sdr_result<-rSDR(X=X, Y=Y, d=2, alpha=0.3,maxiter=1000,tol=1e-7)

  CtC <- t(sdr_result$C_value) %*% sdr_result$C_value

  expect_equal(
    CtC,
    diag(2),
    tolerance = 1e-6
  )
})

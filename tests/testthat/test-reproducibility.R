test_that("results reproducible under seed", {

  utils::data("ionosphere", package = "fdm2id")
  X<-as.matrix(ionosphere[,c(1:33)])
  Y<-ifelse(ionosphere[,34]=='b',0,1)
  Y<-matrix(Y,length(Y),1)
  set.seed(135)
  sdr_result1<-rSDR(X=X, Y=Y, d=2, alpha=0.3,maxiter=1000,tol=1e-7)

  set.seed(135)
  sdr_result2<-rSDR(X=X, Y=Y, d=2, alpha=0.3,maxiter=1000,tol=1e-7)


  expect_equal(
    sdr_result1$beta,
    sdr_result2$beta,
    tolerance=1e-8
  )
})

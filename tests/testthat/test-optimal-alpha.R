test_that("optimal alpha runs from boot", {

  library(ManifoldOptim)
  library(rSDR)
  library(future)
  library(future.apply)
  utils::data("ionosphere", package = "fdm2id")
  X<-as.matrix(ionosphere[,c(1:33)])
  Y<-ifelse(ionosphere[,34]=='b',0,1)
  Y<-matrix(Y,length(Y),1)
  set.seed(135)
  future::plan("multisession", workers = 2)
  opt_results<-optimal_alpha_boot(alpha.v=c(0.3,0.7),X=X,Y=Y,d=3,R=5)

  expect_true(is.numeric(opt_results$opt.alpha))

  expect_length(opt_results$opt.alpha,1)

})

test_that("optimal alpha runs from boot", {

  library(ManifoldOptim)
  library(rSDR)
  library(future)
  library(future.apply)
  utils::data("ionosphere", package = "fdm2id")
  X<-as.matrix(ionosphere[,c(1:33)])
  Y<-ifelse(ionosphere[,34]=='b',0,1)
  Y<-matrix(Y,length(Y),1)
  set.seed(135)
  future::plan("multisession", workers = 2)
  opt_results<-optimal_alpha_cv(alpha.v=c(0.3, 0.7),X=X,Y=Y,d=2,kfolds=3)

  expect_true(is.numeric(opt_results$opt.alpha))

  expect_length(opt_results$opt.alpha,1)

})


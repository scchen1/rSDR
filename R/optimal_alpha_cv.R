#' The optimal alpha for rSDR via cross-validation
#' @description
#' Performs k-folds cross-validation for rSDR method and returns the corresponding optimal alpha.
#' @usage optimal_alpha_cv(alpha.v,X,Y,d,kfolds=10,maxiter=1000,tol=1e-7)
#' @param alpha.v user-supplied alpha sequence, for example, alpha.v=seq(0.3, 0.7, by=0.2).
#' @param X an \eqn{n \times p} numeric matrix, where \eqn{n} is the number of observations and \eqn{p} is the number of variable.
#' @param Y an \eqn{n \times k} numeric response matrix, where \eqn{k (\geq 1)} is the number of response variables.
#' @param d the number of reduced dimension.
#' @param kfolds the number of folds - default is 10.
#' @param maxiter maxiter is the maximum number of iterations allowed for the solver (a non-negative integer). See the Max_Iteration parameter in \code{\link[ManifoldOptim]{get.solver.params}} for details.
#' @param tol tol is used to assess convergence, see the Tolerance parameter in \code{\link[ManifoldOptim]{get.solver.params}} for details.
#'
#' @return
#' An object of class "optimal_alpha_cv" is returned. The returned value contains the following components:
#'  \describe{
#'   \item{opt.alpha}{value of alpha that gives minimum f_test.meam.}
#'   \item{f_test.mean}{The mean of cost function by the alpha sequence - a vector of length length(alpha.v).}
#'   \item{f_test.sd}{The standard deviation of cost function by the alpha sequence - a vector of length length(alpha.v).}
#'   \item{f_test}{A kfolds \eqn{\times} length(alpha.v) matrix.}
#'   \item{d}{The value of d as passed to optimal_alpha_cv.}
#'   \item{kfolds}{The value of kfolds as passed to optimal_alpha_cv.}
#' }
#'
#' @export
#'
#' @examples
#' library(fdm2id) #ionosphere data
#' data(ionosphere)
#' X<-as.matrix(ionosphere[,c(1:33)])
#' Y<-ifelse(ionosphere[,34]=='b',0,1)
#' Y<-matrix(Y,length(Y),1)
#' set.seed(2435)
#' opt_results<-optimal_alpha_cv(alpha.v=seq(0.2,0.7,by=0.1),X=X,Y=Y,d=3,kfolds=10)
#' opt_results
optimal_alpha_cv<-function(alpha.v,X,Y,d,kfolds=10,maxiter=1000,tol=1e-7){
  n<-nrow(X)
  alpha.l<-length(alpha.v)
  # Number of folds
  # Shuffle data randomly
  #set.seed(234)
  shuffle.sample.id<-sample(n,replace=FALSE)
  X<- X[shuffle.sample.id, ]
  Y<- matrix(Y[shuffle.sample.id,1 ],n,1)
  # Create folds
  folds <- cut(seq(1, n), breaks =kfolds, labels = FALSE)

  f_test.matrix<-matrix(rep(NA,kfolds*alpha.l),kfolds,alpha.l)
  # Perform k-fold Cross-Validation
  for(i in 1:kfolds) {
    # Segment data into training and test sets
    testIndexes <- which(folds == i, arr.ind = TRUE)
    X_test<- X[testIndexes, ]
    X_train <- X[-testIndexes, ]
    Y_test <- Y[testIndexes,1 ]
    Y_train <-Y[-testIndexes,1 ]
    Y_test <- matrix(Y_test,length(Y_test),1)
    Y_train <- matrix(Y_train,length(Y_train),1)

    f_test.output<-sapply(alpha.v,f_opt_testing,d=d,X_train=X_train,Y_train=Y_train,X_test=X_test,Y_test=Y_test,maxiter=maxiter,tol=tol)
    f_test.matrix[i,]<-f_test.output
  }
  colnames(f_test.matrix)<-alpha.v
  #average of f_test by alpha
  f_test.mean<-colMeans(f_test.matrix)
  f_test.sd<-apply(f_test.matrix,2,sd)
  #optimal alpha: minimum (average of f_test)_alpha
  opt.alpha<-alpha.v[which.min(f_test.mean)]
  list(opt.alpha=opt.alpha,f_test.mean=f_test.mean,f_test.sd=f_test.sd,f_test=f_test.matrix,d=d,kfolds=kfolds)
}

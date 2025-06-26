#' The optimal alpha for rSDR via bootstrap resampling
#' @description
#' Perform R bootstrap replications of the cost function in rSDR method and return the corresponding optimal alpha.
#' @usage optimal_alpha_boot(alpha.v,X,Y,d,R,maxiter=1000,tol=1e-7)
#' @param alpha.v user-supplied alpha sequence, for example, alpha.v=seq(0.3, 0.7, by=0.2)
#' @param X an \eqn{n \times p} numeric matrix, where \eqn{n} is the number of observations and \eqn{p} is the number of variable.
#' @param Y an \eqn{n \times k} numeric response matrix, where \eqn{k (\geq 1)} is the number of response variables.
#' @param d the number of reduced dimension.
#' @param R the number of bootstrap replicates.
#' @param maxiter maxiter is the maximum number of iterations allowed for the solver (a non-negative integer). See the Max_Iteration parameter in \code{\link[ManifoldOptim]{get.solver.params}} for details.
#' @param tol tol is used to assess convergence, see the Tolerance parameter in \code{\link[ManifoldOptim]{get.solver.params}} for details.
#'
#' @return
#' An object of class "optimal_alpha_boot" is returned. The returned value contains the following components:
#'  \describe{
#'   \item{opt.alpha}{value of alpha that gives minimum f_test.meam.}
#'   \item{f_test.mean}{The mean of cost function by the alpha sequence - a vector of length length(alpha.v).}
#'   \item{f_test.sd}{The standard deviation of cost function by the alpha sequence.}
#'   \item{f_test}{An \eqn{R \times} length(alpha.v) matrix.}
#'   \item{d}{The value of d as passed to optimal_alpha_boot.}
#'   \item{R}{The value of R as passed to optimal_alpha_boot.}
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
#' opt_results<-optimal_alpha_boot(alpha.v=seq(0.2,0.7,by=0.1),X=X,Y=Y,d=30,R=10)
#' opt_results
optimal_alpha_boot<-function(alpha.v,X,Y,d,R,maxiter=1000,tol=1e-7){
  n<-nrow(X)
  alpha.l<-length(alpha.v)

  #For each bootstrap, we will have C_value for each alpha.i
  f_test.matrix<-matrix(rep(NA,R*alpha.l),R,alpha.l)
  for(i in 1:R) {
    #set.seed(853)
    j <- sample(1:n, n, TRUE)
    X_train<-X[j,]
    Y_train<-as.matrix(Y[j,],n,1)
    X_test<-X[-j,]
    Y_test<-as.matrix(Y[-j,],n,1)

    #set.seed(356) #for testing
    #C_value.a<-rSDR(X=X_train, Y=Y_train, d, alpha=alpha,maxiter=1000,tol=1e-7)$C_value
    #f_opt<-cost_fun_esting(C_value=C_value.a,X=X_train, X_test=X_test,Y_test=Y_test,alpha=0.5)
    #-0.06240565 #alpha=0.1, d=3
    # Run all alpha for each bootstrap.
    f_test.output<-sapply(alpha.v,f_opt_testing,d=d,X_train=X_train,Y_train=Y_train,X_test=X_test,Y_test=Y_test,maxiter=maxiter,tol=tol)
    # [1] -0.06240565 -0.05717314 -0.05509199 -0.05508208 -0.05377025
    # [6] -0.05856166 -0.04498861 -0.03032827 -0.05901191 -0.05190632
    f_test.matrix[i,]<-f_test.output
  }
  colnames(f_test.matrix)<-alpha.v

  #average of f_test by alpha
  f_test.mean<-colMeans(f_test.matrix)
  f_test.sd<-apply(f_test.matrix,2,sd)

  #optimal alpha: minimum (average of f_test)_alpha
  opt.alpha<-alpha.v[which.min(f_test.mean)]
  list(opt.alpha=opt.alpha,f_test.mean=f_test.mean,f_test.sd=f_test.sd,f_test=f_test.matrix,d=d,R=R)

}

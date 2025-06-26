#' Plot for the optimal alpha
#' @description
#' Plot for the mean with the standard deviation of cost function and alpha
#' @usage plot_alpha(opt_results)
#' @param opt_results opt_results is from either \code{\link[rSDR]{optimal_alpha_boot}} or \code{\link[rSDR]{optimal_alpha_cv}}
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
#' plot_alpha(opt_results=opt_results)
plot_alpha<-function(opt_results){
  datin<-data.frame(alpha=as.numeric(colnames(opt_results$f_test)),mean=opt_results$f_test.mean,
                    sd=opt_results$f_test.sd)

  min.no<-which.min(opt_results$opt.alpha)
  alpha_opt<-opt_results$opt.alpha[min.no]
  f_opt<-as.numeric(round(opt_results$f_test.mean[min.no],4))

  # cost function with 5 fold cross-validation
  ggplot(
    datin,
    aes(x = alpha, y = mean, ymin = mean-sd, ymax = mean+sd)
  ) + geom_pointrange()+
    labs(y='cost function',title=bquote(bold('Optimal '~alpha~'='~.(alpha_opt)~'with f='~.(f_opt))))+
    theme_classic()+
    theme(plot.title = element_text(size = rel(0.8)))
}

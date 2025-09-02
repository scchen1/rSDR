## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup, include=FALSE, echo=FALSE-----------------------------------------
#Load packages inside the vignette
#In the first chunk (often named “setup”)
library(ManifoldOptim)
library(Matrix)
library(rstiefel)
library(RcppNumerical)
library(expm)
library(ggplot2)
library(future) #parallel
library(future.apply) #parallel
library(fdm2id) #ionosphere dataset

## ----echo=TRUE----------------------------------------------------------------
if (!requireNamespace("devtools", quietly = TRUE)){   install.packages("devtools")
}

# Load rSDR package
if (!requireNamespace("rSDR", quietly = TRUE)) {
  devtools::install_github("scchen1/rSDR")
  # or
  
  #a local zip file (`rSDR-main.zip`) downloaded from GitHub
  #devtools::install_local(path='yourpath/rSDR-main.zip')
}


library(rSDR)

## ----eval=FALSE---------------------------------------------------------------
# #Import fdm2id package: Data Mining and R Programming for Beginners.
# library(fdm2id)

## ----ionosphere, echo=TRUE----------------------------------------------------
#Load ionosphere data in fdm2id package
data(ionosphere)

X<-as.matrix(ionosphere[,c(1:33)])
Y<-ifelse(ionosphere[,34]=='b',0,1)
Y<-matrix(Y,length(Y),1)

ionosphere$V35<-factor(ionosphere$V35,levels=c('b','g'),labels=c('Bad','Good'))

## ----echo=TRUE----------------------------------------------------------------
set.seed(2435)
sdr_result<-rSDR(X=X, Y=Y, d=3, alpha=0.3,maxiter=1000,tol=1e-7)
sdr_result

## ----echo=TRUE----------------------------------------------------------------
# plan(multisession) will launch parallel workers running in the background to save running time. To shut down background workers launched this way, call plan(sequential)
plan("multisession")
set.seed(2435)
opt_results<-optimal_alpha_cv(alpha.v=c(0.3, 0.4, 0.5, 0.6, 0.7),X=X,Y=Y,d=3,kfolds=10)

opt_results

## ----fig.height=3,fig.width=3,echo=TRUE,fig.cap='Mean and standard deviation of cost function (k-fold cross-validation method)'----
plot_alpha(opt_results=opt_results)

## ----echo=TRUE,fig.height=3,fig.width=4, fig.cap='Plot for 3-dimensional reduction using rSDR'----
#Plot for 3-dimensional reduction using rSDR
plot_rSDR(projected_data=sdr_result$projected_data,Y=ionosphere$V35,Y.name='group',colors=c("#374E55FF", "#DF8F44FF"))


## ----echo=TRUE----------------------------------------------------------------
# plan(multisession) will launch parallel workers running in the background. To shut down background workers launched this way, call plan(sequential)
plan("multisession")

set.seed(2435)
opt_results<-optimal_alpha_boot(alpha.v=c(0.3,0.4,0.5,0.6, 0.7),X=X,Y=Y,d=3,R=50)
opt_results


## ----fig.height=3,fig.width=3,fig.cap='Mean and standard deviation of cost function (bootstrap method)'----
plot_alpha(opt_results=opt_results)


## ----echo=TRUE,fig.height=3,fig.width=4, fig.cap='Plot for 3-dimensional reduction using rSDR'----
#Plot for 3-dimensional reduction using rSDR
plot_rSDR(projected_data=sdr_result$projected_data,Y=ionosphere$V35,Y.name='group',colors=c("#374E55FF", "#DF8F44FF"))


## -----------------------------------------------------------------------------
set.seed(2435)
sdr_result<-rSDR(X=X, Y=Y, d=2, alpha=0.3,maxiter=1000,tol=1e-7)
sdr_result

## -----------------------------------------------------------------------------
#Plot for 2-dimensional reduction using rSDR
plot_rSDR(projected_data=sdr_result$projected_data,Y=ionosphere$V35,Y.name='group',colors=c("#374E55FF", "#DF8F44FF"))


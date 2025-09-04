Option 1. In R, directly install the rSDR package from GitHub

  if (!requireNamespace("devtools", quietly = TRUE)) {
    install.packages("devtools")
    }
  
  library(devtools)
  
  devtools::install_github("scchen1/rSDR") 

Option 2. Download the zip file and install the rSDR package

 (1) Click Code (green button) to download a zip file (rSDR-main.zip)
 
 (2) Install the rSDR package in R with the following command.
 
   if (!requireNamespace("devtools", quietly = TRUE)) {
    install.packages("devtools")
  }
  
   devtools::install_local(path='yourpath/rSDR-main.zip')
   
   library(rSDR)

rSDR vignette can be viewed at https://htmlpreview.github.io/?https://github.com/scchen1/rSDR/blob/main/doc/rSDR_vignette.html

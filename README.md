if (!requireNamespace("devtools", quietly = TRUE)) {
  install.packages("devtools")
}
library(devtools)

Option 1. Directly install the rSDR package from github
devtools::install_github("scchen1/rSDR") 

Option 2. Downloading the zip file and install the rSDR package
 1. Click Code (green button) to download a zip file (rSDR-main.zip)
 2. Install the rSDR package in R with the following commend.

   devtools::install_local(path='yourpath/rSDR-main.zip')
   library(rSDR)

rSDR vignette can be viewed in inst/doc/rSDR_vignette.html

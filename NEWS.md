# rSDR 1.0.4.0

* Added unit tests for `rSDR`, optimal alpha selection, and prediction.
* Updated package authorship information.
* Added legends to one-dimensional and three-dimensional plots.

# rSDR 1.0.3.0

* Corrected the double-centering step by updating the computation
  of `B` in both `rSDR.R` and `cost_fun_testing.R` as follows:

  ```r
  H <- diag(n) - matrix(1, n, n) / n
  B <- H %*% KY %*% H
  ```

# rSDR 1.0.2.0

* Initial CRAN submission.
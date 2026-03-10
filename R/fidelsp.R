#' Species-to-species fidelity indices
#'
#' Computation of species-to-species fidelity indices
#' After Bruelheide 2000 JVS 11: 167-178
#' and Chytry et al. 2002 JVS 13: 79-90
#' 
#' @author François Gillet, 2018-12-27
#' @param X a n x p species data frame
#' @param method 0: All fidelity indices (default); 
#' 1: ub - Asymmetric binomial fidelity without continuity correction; 
#' 2: ub2 - Asymmetric binomial fidelity with continuity correction (Bruelheide u); 
#' 3: ua - Asymmetric alternative binomial fidelity without continuity correction; 
#' 4: ua2 - Asymmetric alternative binomial fidelity with continuity correction; 
#' 5: uh - Symmetric hypergeometric fidelity without continuity correction; 
#' 6: cof - Symmetric co-fidelity based on binomial (Gillet, Phytobase 7); 
#' 7: phi - Coefficient of association Phi (Pearson)
#' @return A list of p x p matrices with all fidelity indices for each pair of species
#' or a single matrix specified by option method.
#' @export
#' @examples
#' data("Doubs")
#' # Bruelheide's U in a matrix
#' u <- fidelsp(spe, method = 2)
#' u
#' 
#' # All fidelity indices in a list
#' f.list <- fidelsp(spe)
#' range(f.list$ub)
#' range(f.list$uh)
#' range(f.list$cof)
#' range(f.list$phi)

"fidelsp" <- function(X, method = 0) {
  # Number of releves in the dataset
  N <- nrow(X)
  # Convert species data frame to a transposed 0-1 matrix
  df <- as.matrix(1 * (t(X) > 0))
  # Contingency tables
  a <- df %*% t(df)
  b <- df %*% (1 - t(df))
  c <- (1 - df) %*% t(df)
  d <- N - a - b - c
  # Pearson Coefficient of association Phi
  phi <- (a * d - b * c) / sqrt((a + b) * (a + c) * (b + d) * (d + c))
  # Symmetric hypergeometric fidelity without continuity correction
  uh <- phi * sqrt(N - 1)
  # Bruelheide binomial asymmetric fidelity without continuity correction
  ub <- uh * sqrt((c + d) / (N - 1))
  # Alternative binomial asymmetric fidelity without continuity correction
  ua <- uh * sqrt((b + d) / (N - 1))
  # Bruelheide binomial asymmetric fidelity with continuity correction
  ub2 <- ub * 0
  dif <- a - (a + b) * (a + c) / N
  sigma <- sqrt((a + b) * (a + c) * (1 - (a + c) / N) / N)
  ub2[abs(dif) <= 0.5] <- 0
  ub2[dif > 0.5] <- ub[dif > 0.5] - 0.5 / sigma[dif > 0.5]
  ub2[dif < (-0.5)] <- ub[dif < (-0.5)] + 0.5 / sigma[dif < (-0.5)]
  # Alternative binomial asymmetric fidelity with continuity correction
  ua2 <- ua * 0
  sigma <- sqrt((a + b) * (a + c) * (1 - (a + b) / N) / N)
  ua2[abs(dif) <= 0.5] <- 0
  ua2[dif > 0.5] <- ua[dif > 0.5] - 0.5 / sigma[dif > 0.5]
  ua2[dif < (-0.5)] <- ua[dif < (-0.5)] + 0.5 / sigma[dif < (-0.5)]
  # Gillet co-fidelity (Phytobase)
  cof <- (ub2 + ua2) / (diag(ub2) + diag(ua2))
  # Output
  if (method == 0) {
    list(
      ub = ub,
      ub2 = ub2,
      ua = ua,
      ua2 = ua2,
      uh = uh,
      cof = cof,
      phi = phi)
  }
  else if (method == 1) {
    ub
  }
  else if (method == 2) {
    ub2
  }
  else if (method == 3) {
    ua
  }
  else if (method == 4) {
    ua2
  }
  else if (method == 5) {
    uh
  }
  else if (method == 6) {
    cof
  }
  else if (method == 7) {
    phi
  }
  else {
    list(
      ub = ub,
      ub2 = ub2,
      ua = ua,
      ua2 = ua2,
      uh = uh,
      cof = cof,
      phi = phi)
  }
}

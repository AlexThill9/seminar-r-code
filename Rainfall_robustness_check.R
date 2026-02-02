#	Rainfall example (robustness check)

x <- c(0.77, 1.74, 0.81, 1.20, 1.95, 1.20, 0.47, 1.43, 3.37, 2.20, 3.00, 3.09, 1.51, 2.10, 0.52,1.62, 1.31, 0.32, 0.59, 0.81, 2.81, 1.87, 1.18, 1.35, 4.75, 2.48, 0.96, 1.89, 0.90, 2.05)

lambda <- c(0.00, 0.33, 0.43, 0.50, 0.55, 0.70, 1.00)
n   <- length(x)

m_values   <- numeric(length(lambda))
psi_values <- numeric(length(lambda))

for (i in seq_along(lambda)) {

  #	generalized mean m(X,lambda)
  if (lambda[i] == 0) {
    m <- exp(mean(log(x)))
  } else {
    m <- (mean(x^lambda[i]))^(1/lambda[i])
  }
  m_values[i] <- m

  # relative dispersion psi(X,lambda)
  if (lambda[i] == 0) {
    psi <- 0.5 * mean( (log(x) - log(m))^2 )
  } else {
    psi <- (1/(lambda[i]*n)) * sum( (x/m)^lambda[i] * log(x/m) )
  }
  psi_values[i] <- psi
}

abs_values <- m_values * psi_values

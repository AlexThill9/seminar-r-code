#	Plot generalized mean against lambda

n <- 1000
mu <- 100

x1 <- rnorm(n, mu, 10)   
x2 <- rnorm(n, mu, 20)   

lambda <- seq(-100, 100, by = 0.5)

gm <- function(x, l) {
  if (l == 0) return(exp(mean(log(x))))
  t  <- l * log(x)
  exp((max(t) + log(mean(exp(t - max(t))))) / l)
}

m1 <- sapply(lambda, function(l) gm(x1, l))
m2 <- sapply(lambda, function(l) gm(x2, l))

plot(lambda, m1, type="l", lwd=2, xlim=c(-100,100), ylim=c(40,160),
     xlab=expression(lambda), ylab=expression(m(X,lambda)))
lines(lambda, m2, lwd=2, lty=2)

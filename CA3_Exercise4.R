library(IMIFA)

# Exercise 3


# 1
df <- with(mtcars, data.frame(y=mpg, x1=disp, x2=hp, x3=wt))

# 2
# ei = yi - xi^T*beta 
nll_lm <- function(data, par) {
  beta <- par[1:4]
  sigma <- par[5]
  
  X <- cbind(1, data$x1, data$x2, data$x3) # matrix
  
  err <- data$y - X %*% beta # residulas
  
  temp <- dnorm(err, mean = 0, sd = sigma, log = TRUE)
  return(sum(temp) * (-1))
  
}

# 3

optRes <- optim(par = c(mean(df$y), 0, 0, 0, 1), fn = nll_lm, data = df,
                method = "L-BFGS-B",  lower = c(-Inf, -Inf, -Inf, -Inf, 0.0001),
                upper = c(Inf, Inf, Inf, Inf, Inf))


# 4
#

# 5
# ols x^T *X)^-1 * X^T * y

X <- cbind(1, df$x1, df$x2, df$x3)
y <- df$y
bHatMat <- solve(t(X) %*% X) %*% t(X) %*% y

bHat <- optRes$par[1:4]
bHat - bHatMat # difference

# 6

sHat <- optRes$par[5]
err <- y - X %*% bHatMat


sHatMat <- sqrt(crossprod(err) / (nrow(X) - ncol(X)))

sHat - sHatMat

# 7 
# both have some differences so i presume th code is wrong somewhere 


fit <- lm(y ~ x1 + x2 + x3, data = df)

coef(fit)
sigma(fit)
# Vivek Kumar 
# IED/10008/22
# ED 420 Resampling Techniques and Statistical Computation
# Lab Quiz- 16th Mar 2026

set.seed(123)

library(MASS)
library(boot)

n <- 10

# mean vector
mu <- c(0,0)

# covariance matrix (true correlation = 0.7)
Sigma <- matrix(c(1,0.7,
                  0.7,1),2,2)

# generate sample
data <- mvrnorm(n, mu, Sigma)

X <- data[,1]
Y <- data[,2]

data

# 1. Estimate Correlation r
r_hat <- cor(X,Y)
r_hat

# 2. jacknife
jack_vals <- numeric(n)

for(i in 1:n){
  
  X_jack <- X[-i]
  Y_jack <- Y[-i]
  
  jack_vals[i] <- cor(X_jack, Y_jack)
}

jack_vals

# Jackknife estimate
jack_est <- mean(jack_vals)

jack_est
d <- 2

comb <- combn(n, d)

jack_d <- numeric(ncol(comb))

for(i in 1:ncol(comb)){
  
  idx <- comb[,i]
  
  X_d <- X[-idx]
  Y_d <- Y[-idx]
  
  jack_d[i] <- cor(X_d, Y_d)
}

jack_d_est <- mean(jack_d)

jack_d_est


# bootstrap
cor_fun <- function(data, index){
  
  X <- data[index,1]
  Y <- data[index,2]
  
  return(cor(X,Y))
}
boot_data <- cbind(X,Y)

boot_res <- boot(boot_data,
                 statistic = cor_fun,
                 R = 1000)

boot_res

boot_est <- mean(boot_res$t)

boot_est

# 3.
boot.ci(boot_res, type="perc")
boot.ci(boot_res, type="bca")


results <- data.frame(
  Method = c("Sample r","Jackknife","Jackknife d-deleted","Bootstrap"),
  Estimate = c(r_hat, jack_est, jack_d_est, boot_est)
)

results


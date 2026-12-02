library(tidyverse)
library(tweedie)

# Milagro Chen
# 21066922

my_rcpg <- function(n,mu,phi,xi){
  theta_1 = (2 - xi)/(xi - 1)
  theta_2 = phi * (xi - 1) * (mu ** (xi - 1))
  theta_3 = (mu ** (2 - xi)) / (phi * (2 - xi))
  N = rpois(n,theta_3)
  
  Y = function(count){
    x = rgamma(count, theta_1,scale = theta_2)
    return(sum(x))
  }
    
  y = sapply(N, Y)
  return(y)
}



coverage = function(seed){
  set.seed(seed)
  sim_data = my_rcpg(100,2,1,1.5)
  output = tweedie_profile(sim_data ~ 1, 
                           link.power = 0,
                           xi.vec = seq (1.05 , 1.95 , by = 0.05),
                           do.plot = FALSE,
                           do.ci = TRUE,
                           conf.level = 0.90)
  xi_MLE = output$xi.max
  xi_covered = (output$ci[1] <= 1.5) && (1.5 <= output$ci[2])
  fam = statmod::tweedie(var.power = xi_MLE, link.power = 0)
  fit = glm(sim_data ~ 1, family = fam)
  beta_hat = summary(fit)$coefficients[1]
  SE_beta =  summary(fit)$coefficients[2]
  lower_bound = exp(beta_hat - qnorm(0.95) * SE_beta)
  upper_bound = exp(beta_hat + qnorm(0.95) * SE_beta)
  mu_covered = (lower_bound <= 2) && (2 <= upper_bound)
return(c(xi_covered, mu_covered))
}

covered = sapply(1:200, coverage)
coverage_xi = mean(covered[1, ])
coverage_mu = mean(covered[2, ])

cat(paste0("Empirical coverage for xi: ", coverage_xi, "\n"))
cat(paste0("Empirical coverage for mu: ", coverage_mu, "\n"))


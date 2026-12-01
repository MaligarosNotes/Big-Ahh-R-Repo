library(tidyverse)
library(tweedie)

# Milagro Chen# 
# 21066922

my_rcpg <- function(n,mu,phi,xi){
  theta_1 = (2 - xi)/(xi - 1)
  theta_2 = phi * (xi - 1) * (mu ** (xi - 1))
  theta_3 = (mu ** (2 - xi)) / (phi * (2 - xi))
  N = rpois(n,theta_3)
  
  Y <- function(count){
    x = rgamma(count, theta_1,scale = theta_2)
    return(sum(x))
  }
    
  y <- sapply(N, Y)
  return(y)
}

for (b in 1:200) {
  set.seed(b)

}

set.seed(21066922)
sim_data = my_rcpg(100,2,1,1.5)
output = tweedie_profile(sim_data ~ 1, 
                         link.power = 0,
                         xi.vec = seq (1.1 , 1.9 , by = 0.1),
                         do.plot = FALSE,
                         do.ci = TRUE,
                         conf.level = 0.90)
xi_MLE = output$xi.max
covered = (output$ci[1] <= 1.5) && (1.5 <= output$ci[2])
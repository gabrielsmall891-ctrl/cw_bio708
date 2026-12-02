rm(list = ls())
pacman::p_load(tidyverse)

##poisson example for likelyhood

#probability of observing 3 given lambda is 3.5
(pr3 <- dpois(3, lambda = 3.5))

lambda <- seq(0.1, 10, by = 0.1)

df_pois <- tibble(lambda = lambda,
                  pr = dpois(x = 3, lambda = lambda)) %>% 
  arrange(desc(pr))

#vector case y = 3, 2, 5
#probability of observing 3 data points together
#use lambda = 3.5
y <- c(3, 2, 5)
pr <- dpois(x = y, lambda = 3.5)
like <- pr[1] * pr[2] * pr[3]

# product
like <- prod(pr)

lik_i <- sapply(lambda, function(x) {prod(dpois(y, lambda = x))})

dpois3 <- tibble(lambda = lambda,
       like = lik_i) %>% 
  arrange(desc(like))

mean(y)


dpois(3, lambda = 3.5)
(3.5^3 * exp(-3.5)) / factorial(3)

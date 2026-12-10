library(ggplot2)
library(patchwork)



pp <-  0.5
pf <- 0.75

g1 <- ggplot(data.frame(Num = 0:20, Probability = dbinom(0:20, 20, 0.5))) + aes(x = Num, y = Probability) + geom_point()
g2 <- ggplot(data.frame(Num = 0:20, Probability = dbinom(0:20, 20, 0.75))) + aes(x = Num, y = Probability) + geom_point()

g1+g2
 names(data.frame(Num = 0:20, Probability = dbinom(0:20, 20, 0.5)) )

P <- 0
  binom.test(14, 20, pp)
choose(5, 2)

plot(dbinom(0:20, 20, 0.5))

alpha <- sum(dbinom(14:20, 20, 0.5))
beta <- sum(dbinom(0:13, 20, 0.75))


n <-  20
k <-  14
 
for (p in c(0.7, 0.75, 0.8)) {
  print("-----------------------------")
  print(paste("False coin prob = ", p))
  n <- 2
  k <- 1
  alpha <- sum(dbinom(14:20, 20, 0.5))
  beta <- sum(dbinom(0:13, 20, 0.75))
  while (alpha >0.05 || beta > 0.1) {
    if(n == k) {
      n <- n+1
      k <- 0  
    }
    else{
      k <- k + 1 
    }
    alpha <- sum(dbinom(k:n, n, pp))
    beta <- sum(dbinom(0:k-1, n, p))
  }
  
  print(paste("N:", n))
  print(paste("K: ", k))
  print(paste("Alpha:", alpha))
  print(paste("Beta: ", beta))
}


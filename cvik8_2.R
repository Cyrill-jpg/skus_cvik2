library(distributions3)
sigma <- 0.8
alpha <- 0.05
mu0 <- 50
fill <- c(50.7, 50.4, 50.9, 50.1, 50.6, 50.8, 50.3, 50.5, 50.9, 50.2, 50.6, 50.4)
n <- length(fill)

mu <- (mean(fill) - mu0)/sigma*sqrt(n)
mu
quantile(Normal(), alpha/2)

mu
mu < quantile(Normal(), alpha/2)
#preto zametame


sugar <- c(14.8, 15.5, 15.2, 16.0, 15.7,
           15.3, 15.6, 15.9, 16.2, 15.4)
alpha <- 0.01
m0 <- 15
n <- lenght(sugar)
summarise()
sugar - m0
(sugar-m0)^2
sqrt(sum((sugar-m0)^2)/(n-1))
tn <-  (mean(sugar)- m0)/sqrt(sum((sugar-m0)^2)/(n-1))*sqrt(n)
q <-quantile(StudentsT(n-1), 1-alpha)
tn >= q

#zamietame, a je priemerny obsah cukru vyssi ako 15


sugar <- c(14.8, 15.5, 15.2, 16.0, 15.7,
           15.3, 15.6, 15.9, 16.2, 15.4)
alpha <- 0.05
sigma20 <- 0.16
n <- lenght(sugar)
(sugar-mean(sugar))^2

sum((sugar-mean(sugar))^2)

tn <- sum((sugar-mean(sugar))^2)/sigma20

q1 <- quantile(ChiSquare(n-1), alpha/2)
q2 <- quantile(ChiSquare(n-1), 1- alpha/2)

q1 < tn && tn < q2
#nezamietame

pre_test <- c(65, 70, 78, 74, 68, 72, 77, 80, 71, 75)
post_test <- c(70, 75, 82, 78, 73, 76, 80, 85, 75, 78)
difference <- post_test - pre_test
sd <- 2
alpha <- 0.01
n <- length(difference)

tn <- mean(difference)/sd*sqrt(n)
q <- quantile(Normal(), 1 - alpha/2)
tn < q
#zamietame nase mz = 0
sqrt(sum(difference^2))/(n-1)
tn <- mean(difference)/sqrt(sum(difference^2))/(n-1)*sqrt(n)
q <-quantile(StudentsT(n-1), 1-alpha/2)
tn > q                            
#zamietame nase h0

group_A <- c(75, 80, 78, 90, 85, 88, 76, 92, 82, 87)
group_B <- c(82, 79, 91, 88, 95, 84, 89, 90, 86, 81)
n <- length(group_A)
m <- length(group_B)
alpha <- 0.1
sig <- 6
t <- (mean(group_A) - mean(group_B))/(sig*sqrt(1/n + 1/m))
q <-quantile(Normal(), 1-alpha/2)
abs(t) > q
#nezamietame
sqrt(((n-1)*sd(group_A)^2 + (m-1)sd(group_B)^2)/(n+m-2))
t <- (mean(group_A) - mean(group_B)) / (sqrt(((n-1)*sd(group_A)^2 + (m-1)*sd(group_B)^2)/(n+m-2))*sqrt(1/n + 1/m))
q <-quantile(StudentsT(n+m-2), 1-alpha/2)
abs(t) > q
#nezamietame

s <- sqrt(sd(group_A)^2/n + sd(group_B)^2/m)
FisherF(n-1, m-1)

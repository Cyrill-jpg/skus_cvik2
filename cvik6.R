library(ggplot2)
library(psych)
library(dplyr)
iris
summary(iris$Petal.Width)



describe(iris[, c('Sepal.Length', 'Petal.Length')], fast = TRUE, skew = FALSE) |>
  select(mean, sd, median, min, max) |>
  rename(StandartDeviation = sd) 

Bin

n <- count(iris) 
iris |>
  select(Species) |>
  group_by(Species) |>
  summarize(Absolute = n(), Relative = n()/n) |>
  ggplot() + aes(y = Absolute, x = Species) + 
  geom_col() + labs(y = "Pocet")

ggplot(iris) + aes(x = Sepal.Length) + geom_histogram()
                     
ggplot(iris) + aes(y = Sepal.Length, x = Species) + geom_boxplot()

ggplot(iris) + aes(x = Petal.Length, y = Petal.Width, colour = Species) + 
  geom_point()
                                 

ggplot(iris) + aes(y = Sepal.Length, x = Species, fill = Species) + geom_violin(draw_quantiles =  c(0.25, 0.5, 0.75)) + 
  theme_bw()

celecars
head(iris)
summary(iris$Sepal.Length)
summary(iris$Petal.Length)
var(iris$Petal.Length)
 
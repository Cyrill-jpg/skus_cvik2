#Priklad 1
n <- 3
#Alpha je nasa chyba prvoho druhu
alpha <- 0.05

#Nasa nulova hypoteza je to, ci je vsetky guly cierny
#Ak aspon jedna nie je, tedy hypotezu zamietnume
#Alternativna hypoteza - nie vsetky guly cierny









#Priklad 2

paint_a <- c(28, 31, 34, 32, 30, 29)
paint_b <- c(31, 34, 35, 33, 37, 32)
paint_c <- c(36, 34, 38, 35, 39, 37)
alpha <- 0.05

#Nulova hypoteza - ci maju vsetky tri druhy farby rovnaky stredny cas schnutia
#Merania nezavisle, normalne rozdelenie a rovnaky rozptyl
#Z temto podmienkamy mozem pouzit jednofaktorovu ANOVA aby zistit, 
#ci stredna hodnota zmeni ak menim druh farby
#Mame nulovu hypotezu, ze vsetky stredny hodnoty rovna sa
#Alternativna hypoteza je, ze aspon jedna nie rovna sa
#Budem mat jeden faktor, a je to druh farby

data <- data.frame(paint_a, paint_b, paint_c)
anova <- aov(values ~ ind, data = stack(data))
summary(anova)
#Mame ze p-test = 0.000792 je mensia ako nasa hladina vyznamosti 0.05, a preto zamietame nulovu hypotezu
#Preto vieme, ze vsetky stredne hodnoty nie rovna sa

#Priklad 3

library(ggplot2)
head(faithful)
summary(faithful)
#Mame subor z casami a preto je najlepsie pouzit harmonicky priemer 
harmonic.mean(faithful$waiting)
ggplot(faithful) + aes(x = waiting) + geom_histogram()



#Priklad 4

route_a <- c(17, 21, 24, 16, 36, 22, 18, 31, 19, 26, 38, 20)
route_b <- c(29, 31, 30, 32, 28, 30, 31, 29, 30, 32, 29, 31)
#Predpokladajme ze nezavisle a normalne rozdelene


#Priklad 5

library(BSDA)
waiting <- c(6.2, 4.8, 8.1, 5.6, 6.7, 9.3, 5.2, 7.4)
median0 <- 5
alpha <- 0.05
#Overujem ci cakanie presahuje 5 minut
#Je vyber nahodny, pozorovania nezavisle a rozdelenie spojite
#Rozdelenie je spojite a preto mozem pouzit neparametricky test, lebo nevieme rozdelenie
#Uz vieme ze nas vyber je nahodny a pozorovanie nezavisle, a preto mozem pouzit znamienkovy test
#Znamienkovy test je alternativou parametrickomu testu na strednu hodnotu, a preto je dobry pre nasu ulohu
#Mame nulovu hypotezu - median casu cakanie rovna sa 5 minut
#Alternativna hypoteza ze median je vacsi 5 minut

#Pouzivame nas Sign test, robime jeho jednostranym, lebo alternativna hypoteza je vacsie ako median0
SIGN.test(waiting, md = median0, alternative = "greater")
#A mame ze p-value je 0.03516 co je mensie ako nasa hladina vyznamnosti 0.05, a preto nasu nulovu hypotezu zamietame
#Tedy splna nasa alternativna hypoteza, a zistili, ze cas cakania je vacsi 5 minut.


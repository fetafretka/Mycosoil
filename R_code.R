getwd()
setwd("C:/Users/brunon.malicki/OneDrive - NINA/Desktop/mycoisl_main")
biodev <- read.csv2("all_data_ZS.csv")


instal.packages("lme4")
install.packages("performance")
library(lme4)
library(performance)

biodev$Forest_type <- as.factor(biodev$Forest_type)
biodev$Plot <- as.factor(biodev$Plot)
biodev$sampling_year <- as.factor(biodev$sampling_year)

euk <- glmer(Eukaryote ~ sampling_year + reads  + age + water_cont + pH + P + C.N + altitude + an_temp + an_perc + Forest_type + (1|Plot), family=poisson(link = log),data=biodev)
summary(euk)
check_collinearity(euk)
r2_nakagawa(euk)

mes <- glmer(Mesomycetozoa ~ sampling_year + reads + age + water_cont + pH + P + C.N + altitude + an_temp + an_perc + Forest_type + (1|Plot), family=poisson(link = log),data=biodev)
summary(mes)
check_collinearity(mes)
r2_nakagawa(mes, tolerance = 0)

stra <- glmer(Stramenopiles  ~ sampling_year + reads + age + water_cont + pH + P + C.N + altitude + an_temp + an_perc + Forest_type + (1|Plot), family=poisson(link = log),data=biodev)
summary(stra)
check_collinearity(stra)
r2_nakagawa(stra)

meta <- glmer(Metazoa  ~ sampling_year + reads + age + water_cont + pH + P + C.N + altitude + an_temp + an_perc + Forest_type + (1|Plot), family=poisson(link = log),data=biodev)
summary(meta)
check_collinearity(meta)
r2_nakagawa(meta)

fung <- glmer(Fungi ~ sampling_year + reads + age + water_cont + pH + P + C.N + altitude + an_temp + an_perc + Forest_type + (1|Plot), family=poisson(link = log),data=biodev)
summary(fung)
check_collinearity(fung)
r2_nakagawa(fung)

Arch <- glmer(Archaeplastida ~ sampling_year + reads + age + water_cont + pH + P + C.N + altitude + an_temp + an_perc + Forest_type + (1|Plot), family=poisson(link = log),data=biodev)
summary(Arch)
check_collinearity(Arch)
r2_nakagawa(Arch)

Rhiz <- glmer(Rhizaria ~ sampling_year + reads + age + water_cont + pH + P + C.N + altitude + an_temp + an_perc + Forest_type + (1|Plot), family=poisson(link = log),data=biodev)
summary(Rhiz)
check_collinearity(Rhiz)
r2_nakagawa(Rhiz)

ameb <- glmer(Amoebozoa ~ sampling_year + reads + age + water_cont + pH + P + C.N + altitude + an_temp + an_perc + Forest_type + (1|Plot), family=poisson(link = log),data=biodev)
summary(ameb)
check_collinearity(ameb)
r2_nakagawa(ameb)

cho <- glmer(Choanoflagellida ~ sampling_year + reads + age + water_cont + pH + P + C.N + altitude + an_temp + an_perc + Forest_type + (1|Plot), family=poisson(link = log),data=biodev)
summary(cho)
check_collinearity(cho)
r2_nakagawa(cho)

apus <- glmer(Apusozoa ~ sampling_year + reads + age + water_cont + pH + P + C.N + altitude + an_temp + an_perc + Forest_type + (1|Plot), family=poisson(link = log),data=biodev)
summary(apus)
check_collinearity(apus)
r2_nakagawa(apus, tolerance = 0)

alve <- glmer(Alveolata ~ sampling_year + reads + age + water_cont + pH + P + C.N + altitude + an_temp + an_perc + Forest_type +  (1|Plot), family=poisson(link = log),data=biodev)
summary(alve)
check_collinearity(alve)
r2_nakagawa(alve)

disc <- glmer(Discoba ~ sampling_year + reads + age  + pH + P + C.N + altitude + an_temp + an_perc + Forest_type + (1|Plot), family=poisson(link = log),data=biodev)
summary(disc)
check_collinearity(disc)
r2_nakagawa(disc,  tolerance = 0)


hapt <- glmer(Haptista ~ sampling_year + reads + age + water_cont + pH + P + C.N + altitude + an_temp + an_perc + Forest_type + (1|Plot), family=poisson(link = log),data=biodev)
summary(hapt)
check_collinearity(hapt)
r2_nakagawa(hapt)

cry <- glmer(Cryptista ~ sampling_year + age + reads + water_cont + pH + P + C.N + altitude + an_temp + an_perc + Forest_type + (1|Plot), family=poisson(link = log),data=biodev)
summary(cry)
check_collinearity(cry)
r2_nakagawa(cry)

mal <- glmer(Malawimonadida ~ sampling_year + reads + age +  pH + P + C.N + altitude  + Forest_type + (1|Plot), family=poisson(link = log),data=biodev)
summary(mal)
check_collinearity(mal)
r2_nakagawa(mal,  tolerance = 0)

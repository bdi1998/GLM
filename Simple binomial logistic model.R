rm(list=ls())
packages <- c("stargazer", "pscl")
library(pscl)
library(stargazer)
library(aod)
library(mfx)
library(effects)
#################Importation
#install.packages("xlsReadWrite")
library(readxl)
setwd("C:/Users/HP/Desktop/MBIOST_Benin/M1/Cours/Master_2/GLM/exercises+data")
data<-read_excel("agridat.xlsx")
View(data)
model <- glm(blight~rain.am,data=data,family=binomial(logit))
summary(model)

type(data$blight)
install.packages('glmtoolbox')
library(glmtoolbox)

#####Hosmer  test
#Ho: the model fits well the data 
hltest(model)


###########coefficient significant
library(aod)
wald.test(b = coef(model), Sigma = vcov(model),Terms=2)###terms=1 for the intercept
wald.test(b = coef(model), Sigma = vcov(model),Terms=1)

wald.test(Sigma = vcov(model), b = coef(model), Terms = 1:2)
wald.test(b = coef(model), Sigma= coef(model), Terms = 1:2)


###########"odd ratio manually
cbind(Estimate=round(coef(model),4),Or=round(exp(coef(model)),4))

#########"or with package
library(mfx)
Modelor <- logitor(blight~rain.am,data=data)
Modelor
summary(Modelor)

library(effects)
plot(allEffects(model))

#Setting working directory
setwd("C:/Users/User/Documents/R_datasets")

# Checking working directory
getwd()

#Installing packages
library("ggplot2")
install.packages("ggcorrplot")
library("ggcorrplot")
install.packages("cowplot")
library(cowplot)
install.packages("DescTools")
library(DescTools)
install.packages("olsrr")
library(olsrr)

houses = read.csv("SaratogaHouses.csv", header = TRUE)
attach(houses)
summary(houses)
#Missing values check
colSums(is.na(houses))

#Overview
summary(houses)
tapply(price,centralAir,mean)
tapply(price,waterfront,mean)
tapply(price,heating,mean)
tapply(price,fuel,mean)
tapply(price,newConstruction,mean)
tapply(price,sewer,mean)

table(centralAir)
table(waterfront)
table(heating)
table(fuel)
table(newConstruction)
table(sewer)

#Dropping unnecessary column
houses$X = NULL

#Scaling values
options(scipen=999)

#Plots for 1st subteam
p0 = ggplot(houses, aes(price)) + geom_histogram(bins=30,fill="skyblue", color="black")
p1 = ggplot(houses, aes(x=lotSize, y=price)) + geom_point(alpha=0.6) + geom_smooth(se = FALSE)
p2 = ggplot(houses, aes(x=age, y=price)) + geom_point(alpha=0.6) + geom_smooth(se = FALSE)
p3 = ggplot(houses, aes(x=livingArea, y=price)) + geom_point(alpha=0.6) + geom_smooth(se = FALSE)
p4 = ggplot(houses, aes(x=factor(bedrooms), y=price)) + geom_violin(color="lightblue")
p6 = ggplot(houses, aes(x=factor(rooms), y=price, fill=factor(bathrooms)))+geom_boxplot(position = position_dodge())
plot_grid(p0,p1,p2,p3,p4,nrow=2,ncol=3)

#Plots for 2st subteam
p8 = ggplot(houses,aes(x=landValue, y=price, colour=pctCollege)) +
  geom_point(alpha = 0.6) +
  geom_smooth(aes(x=landValue, y=price), method = "lm", se=FALSE, colour="black")+
  scale_colour_gradient(low="green", high="red")


#Plots for 3st subteam
p9 = ggplot(houses, aes(x=factor(fireplaces), y=price, fill=centralAir)) + geom_boxplot()
p10 = ggplot(houses, aes(x=factor(fireplaces), y=price, fill=waterfront)) + geom_boxplot()
plot_grid(p9,p10,nrow=1,ncol=2)


#Plots for 4st subteam
p11 =ggplot(houses, aes(x=sewer, y=price)) +
  geom_jitter(width = 0.4, size = 1.5, alpha = 0.6, color = "green") 
p12 = ggplot(houses, aes(x=fuel, y=price)) +
  geom_jitter(width = 0.4, size = 1.5, alpha = 0.6, color = "red")
p13 = ggplot(houses, aes(x=heating, y=price)) +
  geom_jitter(width = 0.4, size = 1.5, alpha = 0.6, color = "brown")
plot_grid(p11,p12,p13,nrow=1,ncol=3)

#Mean values of categorical variables.
no = mean(houses$price[houses$sewer=="none"])
public = mean(houses$price[houses$sewer=="public/commercial"])
septic = mean(houses$price[houses$sewer=="septic"])
avg_sewer = c(septic,public,no)
barplot(avg_sewer,
        main = "Average house price per sewer category",
        ylab = "Price",
        xlab = "Septic   Public  None")

electric = mean(houses$price[houses$fuel=="electric"])
oil = mean(houses$price[houses$fuel=="oil"])
gas = mean(houses$price[houses$fuel=="gas"])
avg_fuel = c(electric, oil, gas)
barplot(avg_fuel,
        main = "Average house price per fuel category",
        ylab = "Price",
        xlab = "Electric   Oil  Gas")

electricHeat = mean(houses$price[houses$heating=="electric"])
hotWater = mean(houses$price[houses$heating=="hot water/steam"])
hotAir = mean(houses$price[houses$heating=="hot air"])
avg_heat = c(electricHeat, hotWater, hotAir)
barplot(avg_heating,
        main = "Average house price per heating type",
        ylab = "Price",
        xlab = "Electric   Hot Water/Steam  Hot Air")

#Label encoding categorical variables.
home = houses
home$heating = factor(home$heating)
home$heating = as.numeric(home$heating)

home$fuel = factor(home$fuel)
home$fuel = as.numeric(home$fuel)

home$sewer = factor(home$sewer)
home$sewer = as.numeric(home$sewer)

home$waterfront = factor(home$waterfront, levels = c("No", "Yes"))
home$newConstruction = factor(home$newConstruction, levels = c("No", "Yes"))
home$centralAir = factor(home$centralAir, levels = c("No", "Yes"))

#Final view.
str(home)
summary(home)


#-------------------Correlations & Tests----------------------

#Numeric variable correlation
numerics = home[,sapply(home,is.numeric)]
matrix = cor(numerics, method = "spearman")
matrix

p14 = ggcorrplot(cor(numerics),hc.order=TRUE,type="lower", lab=TRUE,lab_size=3,method="circle",
           colors=c("tomato2","white","springgreen3"),
           title="Correlogram of Houses numeric variables")
p14

#Normality test for Spearman correlation. livingA, bathrooms,landValue, rooms.
shapiro.test(livingArea) 
shapiro.test(bathrooms)  
shapiro.test(landValue)
shapiro.test(rooms)



#Spearman test
test_area = cor.test(price,livingArea, method = "spearman")
test_baths = cor.test(price,bathrooms, method = "spearman")
test_rooms = cor.test(price,rooms, method = "spearman")
test_land = cor.test(price,landValue, method = "spearman")
test_baths$p.value
test_area$p.value
test_land$p.value
test_rooms$p.value

#Correlation of factorial variables on price

#Factorial ANOVA
corr = aov(home$price~home$sewer+home$fuel+home$heating+waterfront+newConstruction+centralAir)
summary(corr)
PostHocTest(aov(price~sewer+fuel+heating+waterfront+newConstruction+centralAir),method="duncan")



#Construction~waterfront & Construction~central Air
table1 = table(CentralAir = home$centralAir, NewConstruction = home$newConstruction)
fisher.test(table1)

#Construction~waterfront & Construction~central Air
table2 = table(WaterFront = home$waterfront, NewConstruction = home$newConstruction)
fisher.test(table2)

#-------------------------------Modeling----------------------------------

#Creating a baseline model as reference point.

baseline_model = lm(price ~ lotSize+age+landValue+livingArea+pctCollege+bedrooms+
                      fireplaces+bathrooms+rooms+heating+fuel+sewer+
                      waterfront+newConstruction+centralAir)
summary(baseline_model)

par(mfrow=c(2,2))
plot(baseline_model)


#Creating a model with forward selection method.
All_predictors = lm(price ~ (lotSize+age+landValue+livingArea+pctCollege+bedrooms+
                           fireplaces+bathrooms+rooms+heating+fuel+sewer+
                           waterfront+newConstruction+centralAir)^2)

Intercept_only = lm(price~1)

forward_model = step(Intercept_only, direction="forward",
                  scope =formula(All_predictors), trace=0 )

forward_model$anova
summary(forward_model)

par(mfrow=c(2,2))
plot(forward_model)

#Creating a model with backward selection method.

backward_model = step(All_predictors, direction="backward", trace=0)
summary(backward_model)


#Upgrading baseline model.

baseline_model2 = update(baseline_model,~.-sewer)
summary(baseline_model2)

baseline_model3 = update(baseline_model2,~.-heating)
summary(baseline_model3)


baseline_model4 = update(baseline_model3,~.-fireplaces)
summary(baseline_model4)

baseline_model5 = update(baseline_model4,~.-pctCollege)
summary(baseline_model5)

baseline_model6 = update(baseline_model5,~.-fuel)
summary(baseline_model6)
summary(baseline_model)

par(mfrow=c(2,2))
plot(baseline_model6)

#Models comparison
anova(baseline_model6, forward_model)

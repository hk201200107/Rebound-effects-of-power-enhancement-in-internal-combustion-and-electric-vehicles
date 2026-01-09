

library(tidyverse)
library(GGally)
library(ggpubr)
library(patchwork)
library(dplyr)
library(readxl)
Newlogdata <- read_excel("Newlogdata.xlsx")#
#View(Newlogdata)

#cardata <- pub_1DataThesisTest
cardata <- Newlogdata

# Data formatting for fuel
fueldata <- cardata %>% filter(type == "Diesel" | type == "Petrol") %>% select("type":"price","logl100kmtest":"logYear")

dieseldata <- cardata %>% filter(type == "Diesel") %>% select("price","logl100kmtest":"logYear")

petroldata <- cardata %>% filter(type == "Petrol") %>% select("price","logl100kmtest":"logYear")

electricdata <- cardata %>% filter(type == "Electric") %>% select("price","electric_test_right":"electric_manufacturer_right","logl100kmtest":"logYear")

##
#汽油车
# Data formatting for weight
petrol_lightdata <- cardata %>% filter(weight < 1500 & type == "Petrol") %>% select("price","logl100kmtest":"logYear")

petrol_mediumdata <- cardata %>% filter(weight %in% (1500:2000) & type == "Petrol") %>% select("price","logl100kmtest":"logYear")

petrol_heavydata <- cardata %>% filter(weight > 2000 & type == "Petrol") %>% select("price","logl100kmtest":"logYear")

# Multiple linear regression for coefficients-log-log
mlr_petrol <- lm(formula = logl100kmtest ~ logYear + logpower_hp + logweight + logcx + logNVRatio, 
                       data = petroldata)
summary(mlr_petrol)



library(car)
vif(mlr_petrol)




# Multiple linear regression for coefficients
mlr_petrol_light <- lm(formula = logl100kmtest ~ logYear + logpower_hp + logweight + logcx + logNVRatio, 
                       data = petrol_lightdata)
summary(mlr_petrol_light)


# Plot for trend value
petrollight1 <- ggplot(petrol_lightdata, aes(logYear, logpower_hp)) +
  geom_point() +
  #ylim(0, 400) +
  geom_smooth(method="lm", se=FALSE, formula=y~x) +
  stat_regline_equation(label.y = 0, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0, label.x = 2018, aes(label = ..rr.label..)) +
  labs(title="Year vs. power", x="Year", y="Power [HP]") +
  theme_bw()

petrollight2 <- ggplot(petrol_lightdata, aes(logYear, logweight)) +
  geom_point() +
  #ylim(0, 1600) +
  geom_smooth(method="lm", se=FALSE, formula=y~x) +
  stat_regline_equation(label.y = 0, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0, label.x = 2018, aes(label = ..rr.label..)) +
  labs(title="Year vs. weight", x="Year", y="Weight [kg]") +
  theme_bw()

petrollight3 <- ggplot(petrol_lightdata, aes(logYear, logcx)) +
  geom_point() +
 # ylim(0, 0.6) +
  geom_smooth(method="lm", se=FALSE, formula=y~x) +
  stat_regline_equation(label.y = 0, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0, label.x = 2018, aes(label = ..rr.label..)) +
  labs(title="Year vs. aerodynamic constant", x="Year", y="Cx [-]") +
  theme_bw()

petrollight4 <- ggplot(petrol_lightdata, aes(logYear, logNVRatio)) +
  geom_point() +
 # ylim(0, 35) +
  geom_smooth(method="lm", se=FALSE, formula=y~x) +
  stat_regline_equation(label.y = 0, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0, label.x = 2018, aes(label = ..rr.label..)) +
  labs(title="Year vs. N/V ratio", x="Year", y="N/V ratio [-]") +
  theme_bw()

plotpetrollight <- petrollight1 + petrollight2 + petrollight3 + petrollight4
plotpetrollight

# Multiple linear regression for coefficients
mlr_petrol_medium <- lm(formula = logl100kmtest ~ logYear + logpower_hp + logweight + logcx + logNVRatio, 
                        data = petrol_mediumdata)
summary(mlr_petrol_medium)

# Plot for trend value
petrolmedium1 <- ggplot(petrol_mediumdata, aes(year, power_hp)) +
  geom_point() +
  ylim(0, 1000) +
  geom_smooth(method="lm", se=FALSE, formula=y~x) +
  stat_regline_equation(label.y = 0, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0, label.x = 2018, aes(label = ..rr.label..)) +
  labs(title="Year vs. power", x="Year", y="Power [HP]") +
  theme_bw()

petrolmedium2 <- ggplot(petrol_mediumdata, aes(year, weight)) +
  geom_point() +
  ylim(0, 2000) +
  geom_smooth(method="lm", se=FALSE, formula=y~x) +
  stat_regline_equation(label.y = 0, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0, label.x = 2018, aes(label = ..rr.label..)) +
  labs(title="Year vs. weight", x="Year", y="Weight [kg]") +
  theme_bw()

petrolmedium3 <- ggplot(petrol_mediumdata, aes(year, cx)) +
  geom_point() +
  ylim(0, 0.6) +
  geom_smooth(method="lm", se=FALSE, formula=y~x) +
  stat_regline_equation(label.y = 0, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0, label.x = 2018, aes(label = ..rr.label..)) +
  labs(title="Year vs. aerodynamic constant", x="Year", y="Cx [-]") +
  theme_bw()

plotpetrolmedium <- petrolmedium1 + petrolmedium2 + petrolmedium3
plotpetrolmedium

# Multiple linear regression for coefficients
mlr_petrol_heavy <- lm(formula = logl100kmtest ~ logYear + logpower_hp + logweight + logcx + logNVRatio,  
                       data = petrol_heavydata)
summary(mlr_petrol_heavy)

###

##柴油车
# Data formatting for weight
diesel_lightdata <- cardata %>% filter(weight < 1500 & type == "Diesel") %>% select("price","logl100kmtest":"logYear")

diesel_mediumdata <- cardata %>% filter(weight %in% (1500:2000) & type == "Diesel") %>% select("price","logl100kmtest":"logYear")

diesel_heavydata <- cardata %>% filter(weight > 2000 & type == "Diesel") %>% select("price","logl100kmtest":"logYear")

# Bi-variate regressions
# ggpairs(diesel_lightdata, columns = 2:10, 
#         aes(alpha=0.25), lower = list(continuous = "smooth"))
# 
# ggpairs(diesel_mediumdata, columns = 2:10, 
#         aes(alpha=0.25), lower = list(continuous = "smooth"))
# 
# ggpairs(diesel_heavydata, columns = 2:10, 
#         aes(alpha=0.25), lower = list(continuous = "smooth"))


# Multiple linear regression for coefficients
mlr_diesel <- lm(formula = logl100kmtest ~ logYear + logpower_hp + logweight + logcx + logNVRatio, 
                 data = dieseldata)
summary(mlr_diesel)



library(car)
vif(mlr_diesel)

# Multiple linear regression for coefficients
mlr_diesel_light <- lm(formula = logl100kmtest ~ logYear + logpower_hp + logweight + logcx + logNVRatio, 
                       data = diesel_lightdata)
summary(mlr_diesel_light)

# Multiple linear regression for coefficients
mlr_diesel_medium <- lm(formula = logl100kmtest ~ logYear + logpower_hp + logweight + logcx + logNVRatio, 
                        data = diesel_mediumdata)
summary(mlr_diesel_medium)

# Plot for trend value
dieselmedium2 <- ggplot(diesel_mediumdata, aes(year, weight)) +
  geom_point() +
  ylim(0, 2000) +
  geom_smooth(method="lm", se=FALSE, formula=y~x) +
  stat_regline_equation(label.y = 0, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0, label.x = 2018, aes(label = ..rr.label..)) +
  labs(title="Year vs. weight", x="Year", y="Weight [kg]") +
  theme_bw()

dieselmedium3 <- ggplot(diesel_mediumdata, aes(year, cx)) +
  geom_point() +
  ylim(0, 0.6) +
  geom_smooth(method="lm", se=FALSE, formula=y~x) +
  stat_regline_equation(label.y = 0, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0, label.x = 2018, aes(label = ..rr.label..)) +
  labs(title="Year vs. aerodynamic constant", x="Year", y="Cx [-]") +
  theme_bw()

dieselmedium4 <- ggplot(diesel_mediumdata, aes(year, nv_ratio)) +
  geom_point() +
  ylim(0, 35) +
  geom_smooth(method="lm", se=FALSE, formula=y~x) +
  stat_regline_equation(label.y = 0, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0, label.x = 2018, aes(label = ..rr.label..)) +
  labs(title="Year vs. N/V ratio", x="Year", y="N/V ratio [-]") +
  theme_bw()

plotdieselmedium <- dieselmedium2 + dieselmedium3 + dieselmedium4
plotdieselmedium

# Multiple linear regression for coefficients
mlr_diesel_heavy <- lm(formula = logl100kmtest ~ logYear + logpower_hp + logweight + logcx + logNVRatio, 
                       data = diesel_heavydata)
summary(mlr_diesel_heavy)

# Plot for trend value
dieselheavy1 <- ggplot(diesel_heavydata, aes(year, power_hp)) +
  geom_point() +
  ylim(0, 400) +
  geom_smooth(method="lm", se=FALSE, formula=y~x) +
  stat_regline_equation(label.y = 0, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0, label.x = 2018, aes(label = ..rr.label..)) +
  labs(title="Year vs. power", x="Year", y="Power [HP]") +
  theme_bw()

dieselheavy2 <- ggplot(diesel_heavydata, aes(year, weight)) +
  geom_point() +
  ylim(0, 3000) +
  geom_smooth(method="lm", se=FALSE, formula=y~x) +
  stat_regline_equation(label.y = 0, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0, label.x = 2018, aes(label = ..rr.label..)) +
  labs(title="Year vs. weight", x="Year", y="Weight [kg]") +
  theme_bw()

dieselheavy3 <- ggplot(diesel_heavydata, aes(year, cx)) +
  geom_point() +
  ylim(0, 0.6) +
  geom_smooth(method="lm", se=FALSE, formula=y~x) +
  stat_regline_equation(label.y = 0, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0, label.x = 2018, aes(label = ..rr.label..)) +
  labs(title="Year vs. aerodynamic constant", x="Year", y="Cx [-]") +
  theme_bw()

plotdieselheavy <- dieselheavy1 + dieselheavy2 + dieselheavy3
plotdieselheavy

##
#电动车
# Multiple linear regression for coefficients
#mlr_electric <- lm(formula = electric_test_right ~ year + power_hp + weight + cx + journey_length + speed_average_calc + temperature, 
#                   data = electricdata)

mlr_electric <- lm(formula = log(electric_test_right) ~ logYear + logpower_hp + logweight + logcx, 
                   data = electricdata)
summary(mlr_electric)

library(car)
vif(mlr_electric)


#Plot for trend value
electric1 <- ggplot(electricdata, aes(year, weight)) +
  geom_point() +
  ylim(0, 3000) +
  geom_smooth(method="lm", se=FALSE, formula=y~x) +
  stat_regline_equation(label.y = 0, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0, label.x = 2018, aes(label = ..rr.label..)) +
  labs(title="Year vs. weight", x="Year", y="Weight [kg]") +
  theme_bw()

electric2 <- ggplot(electricdata, aes(year, power_hp)) +
  geom_point() +
  ylim(0, 400) +
  geom_smooth(method="lm", se=FALSE, formula=y~x) +
  stat_regline_equation(label.y = 0, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0, label.x = 2018, aes(label = ..rr.label..)) +
  labs(title="Year vs. power", x="Year", y="Power [HP]") +
  theme_bw()

electric3 <- ggplot(electricdata, aes(year, temperature)) +
  geom_point() +
  ylim(0, 40) +
  geom_smooth(method="lm", se=FALSE, formula=y~x) +
  stat_regline_equation(label.y = 0, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0, label.x = 2018, aes(label = ..rr.label..)) +
  labs(title="Year vs. temperature", x="Year", y="Temperature [˚C]") +
  theme_bw()

plotelectricgeneral <- electric1 + electric2 + electric3
plotelectricgeneral






cor(petroldata$logpower_hp, petroldata$logweight)
cor(dieseldata$logpower_hp, dieseldata$logweight)



vif(mlr_petrol)
vif(mlr_diesel)
vif(mlr_electric)



summary(mlr_petrol)
summary(mlr_diesel)




mlr_petrol_interaction <- lm(
  logl100kmtest ~ logYear + logpower_hp + logweight + 
    logcx + logNVRatio + logpower_hp:logweight,
  data = petroldata
)

summary(mlr_petrol_interaction)








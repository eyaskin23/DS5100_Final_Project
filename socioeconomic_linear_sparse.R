# William Wallace
library(tidyverse)
library(ggplot2)
library(RSQLite)
library(DBI)
library(modelr)

socio <- read_csv("/Users/will/Downloads/socioeconomic_county.csv")
death <- read_csv("/Users/will/Downloads/deathrates_county.csv")

# Making county_code not drop preceding 0's so I can join tables
death <- death %>%
  mutate(county_code = str_pad(county_code, width = 5, pad = "0"))

# joining tables to make prediction models
new_data <- death %>%
  inner_join(socio, by = c("county_code" = "GEOID", "Year" = "year"))

# Filtering to only unintentional overdoses
new_data_un <- new_data %>% 
  filter(ucd_code == "D1")

# Making new "rate" variables
new_data_un <- new_data_un %>% 
  mutate(poverty_rate = pov_belowE / pov_univE,
         unemployment_rate = unemployedE / labor_forceE,
         snap_rate = snap_householdsE / total_householdsE,
         renter_rate = renter_occE / occupied_housingE)

# making percentage points that range 0-100
new_data2 <- new_data_un %>% 
  mutate(across(c(poverty_rate, unemployment_rate, snap_rate, renter_rate), ~ .x * 100))

# PARTITIONING DATA
set.seed(1)
counties <- unique(new_data2$county_code)
county_test <- sample(counties, size = round(0.2 * length(counties)))

train <- new_data2 %>%
  filter(!county_code %in% county_test)
test  <- new_data2 %>%
  filter(county_code %in% county_test)

# all variables linear model
all_variables <- lm(rate ~ med_hh_incE + poverty_rate + 
                      median_ageE + unemployment_rate + snap_rate + 
                      renter_rate, data = train)


# all variables glm model
all_variables_glm <- glm(deaths ~ med_hh_incE + poverty_rate + 
                      median_ageE + unemployment_rate + snap_rate + 
                      renter_rate + offset(log(population)), data = new_data2, family="poisson")

# new models using step
new_model <- step(all_variables, direction = "both")

# checking rmse
rmse(new_model, test)

new_glm_model <- step(all_variables_glm, direction = "both")

# step() keeps all 6 predictors, removing any variable raises AIC:
# median_ageE        +178
# snap_rate          +155
# renter_rate        +51
# poverty_rate       +41
# unemployment_rate  +15
# med_hh_incE        +4

summary(new_model)
summary(new_glm_model)


# new_model interpretation:
# $1,000 increase in median household income =
#   0.05186 fewer overdose deaths per 100K
# 1 percentage point increase in poverty_rate =
#   0.7042 more overdose deaths per 100K
# 1 year increase in median age =
#   0.8733 more overdose deaths per 100K
# 1 percentage point increase in unemployment_rate =
#   0.8034 more overdose deaths per 100K
# 1 percentage point increase in snap_rate =
#   1.059 more overdose deaths per 100K
# 1 percentage point increase in renter_rate =
#   0.2606 fewer overdose deaths per 100K

# Attempting L1, L2 sparse regression models
library(glmnet)

train_spar <- train %>% 
  select(deaths, population, county_code, Year, med_hh_incE, poverty_rate,
         median_ageE, unemployment_rate, snap_rate, renter_rate) %>% 
          drop_na()

test_spar <- test %>% 
  select(deaths, population, rate, county_code, Year, med_hh_incE, poverty_rate,
         median_ageE, unemployment_rate, snap_rate, renter_rate) %>% 
          drop_na()

train_x <- as.matrix(train_spar[, c("med_hh_incE", "poverty_rate", "median_ageE",
                            "unemployment_rate", "snap_rate", "renter_rate")])

test_x <- as.matrix(test_spar[, c("med_hh_incE", "poverty_rate", "median_ageE",
                                    "unemployment_rate", "snap_rate", "renter_rate")])

# 2-column matrix: didn't die, died
train_y <- cbind(train_spar$population - train_spar$deaths, train_spar$deaths)

test_y <- cbind(test_spar$population - test_spar$deaths, test_spar$deaths)


fit1 <- glmnet(train_x, train_y, family="binomial")

plot(fit1, xvar="lambda", label=TRUE)

# L1
cvfit <- cv.glmnet(train_x, train_y, family="binomial")

plot(cvfit)
# right line and left line in plot both choosing 5 variables

c1 <- coef(cvfit, s="lambda.min")
c1

c2 <- coef(cvfit, s="lambda.1se")
c2

# The L1 sparse regression model drops renter rate as a predictor

# L1 sparse regression model interpretation
# coefficients converted with exp() to % change in death rate
exp(c1) # lambda.min
# med_hh_incE       9.999943e-01
#   $1000 increase in median household income = 0.57% lower death rate
(9.999943e-01^1000)-1
# poverty_rate      1.003274e+00
#   1 percentage point increase in poverty rate = 0.33% higher death rate
1.003274e+00-1
# median_ageE       1.029551e+00
#   1 year increase in median age = 2.96% higher death rate
1.029551e+00-1
# unemployment_rate 1.037690e+00
#   1 percentage point increase in unemployment rate = 3.77% higher death rate
1.037690e+00-1
# snap_rate         1.012777e+00
#   1 percentage point increase in snap rate = 1.28% higher death rate
1.012777e+00-1


exp(c2) #lambda.1se
# med_hh_incE       0.9999952527
#   $1000 increase in median household income = 0.47% lower death rate
(9.999952527e-01^1000)-1
# poverty_rate      1.0000000000
#   dropped by L1 (coefficient = 0, no effect)
# median_ageE       1.0190615592
#   1 year increase in median age = 1.91% higher death rate
1.0190615592-1
# unemployment_rate 1.0202313609
#   1 percentage point increase in unemployment rate = 2.02% higher death rate
1.0202313609-1
# snap_rate         1.0122865847
#   1 percentage point increase in snap rate = 1.23% higher death rate
1.0122865847-1

#lambda.min keeps 5 variables, lambda.1se keeps 4



# L2
cvfit2 <- cv.glmnet(train_x, train_y, family="binomial", alpha = 0)
plot(cvfit2)

l2_c1 <- coef(cvfit2, s="lambda.min")
l2_c1

l2_c2 <- coef(cvfit2, s="lambda.1se")
l2_c2

exp(l2_c1) # lambda.min
# med_hh_incE       9.999953e-01
#   $1000 increase in median household income = 0.47% lower death rate
(9.999953e-01^1000)-1
# poverty_rate      1.009172e+00
#   1 percentage point increase in poverty rate = 0.92% higher death rate
1.009172e+00-1
# median_ageE       1.028327e+00
#   1 year increase in median age = 2.83% higher death rate
1.028327e+00-1
# unemployment_rate 1.037980e+00
#   1 percentage point increase in unemployment rate = 3.80% higher death rate
1.037980e+00-1
# snap_rate         1.012152e+00
#   1 percentage point increase in snap rate = 1.22% higher death rate
1.012152e+00-1
# renter_rate       9.986121e-01
#   1 percentage point increase in renter rate = 0.14% lower death rate
9.986121e-01-1

exp(l2_c2)
# med_hh_incE       0.9999974067
# poverty_rate      1.0113188169
# median_ageE       1.0148058094
# unemployment_rate 1.0252603572
# snap_rate         1.0102501054
# renter_rate       0.9996492417

# predict
pred_l1 <- predict(cvfit,  test_x, s = "lambda.min", type = "response") * 100000
pred_l2 <- predict(cvfit2, test_x, s = "lambda.min", type = "response") * 100000

spar %>%
  select(deaths, population) %>%
  summarize(deathrate = (sum(deaths) / sum(population)) * 100000)

# testing RMSE
# L1
sqrt(mean((test$rate - pred_l1)^2))
# 19.497

# L2
sqrt(mean((test$rate - pred_l2)^2))
# 19.320


# Both models seem to predict similarly. L1 could be considered more accurate,
# as it has similar results while dropping a predictor and even drops 2 predictors.
# after checking RMSE, the L2 lambda.min model gives the lowest possible RMSE.
# This will be the model I move forward with
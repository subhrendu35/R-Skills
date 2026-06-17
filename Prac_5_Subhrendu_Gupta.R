
#Practical 5 completed by Subhrendu Gupta
#Generalised linear models and Random Forests


#Loading and visualising the data
# The packages we will use today
packages <- c("MASS", "GGally", "DHARMa", "mlbench", "sjPlot", "randomForest")

# This loops through the packages and installs them if not already installed
for(p in packages) {
  if(!require(p, character.only = TRUE)){
    install.packages(p)
  }
}

# Useful for reproducibility by others. See also package managers e.g. pacman

# Load the packages:
# **NB: Must load MASS before `tidyverse` because both have a `select()` function.**
# **The function that gets loaded 2nd is the one that R uses.**
library(MASS) # Functions and datasets for modern applied statistics
library(tidyverse)
library(GGally) # ggplot2 multivariate plots and matrix visualisations
library(DHARMa) # Diagnostic package for (G)LMMs
library(mlbench) # Provides benchmark datasets for machine learning and statistics
library(sjPlot) # Tools for visualising statistical models, especially regression results
library(randomForest) # Implementation of random forest algorithm


#Taking a look at the data
birthwt |> 
  as_tibble()


# Taking a look at the help file to see what the columns each mean
?birthwt


#Take a first look at visualising the data
ggpairs(birthwt)


#This isn’t a great visualisation, but it gives us an overview of the columns
#We’re going to focus initially on low birth-weight (column low) 
# and we will see how well can we  predict it from the other variables.

birthwt <- birthwt

# Better visualization of low birth-weight vs maternal age
# Simple plot of low birth-weight (low) as a function of maternal age
ggplot(birthwt, aes(x = age, y = low)) +
  geom_jitter(height = 0.05, width = 0.3, alpha = 0.5, color = "blue") +
  geom_smooth(method = "glm", method.args = list(family = "binomial"), color = "red") +
  labs(
    title = "Low Birth Weight vs Maternal Age",
    x = "Maternal Age",
    y = "Low Birth Weight (0 = No, 1 = Yes)"
  ) +
  theme_minimal()


#Part 2: Basic fits for the data
#Fitting the  binomial model of low birth-weight as a function of maternal age
m1 <- glm(low ~ age, family = binomial, data = birthwt)
plot(m1)
#These plots have the same axes as a normal lm() (Gaussian) model, but they look bad


# Now plotting the data with the model
birthwt |> 
  mutate(pred = predict(m1, type = "response")) |> 
  ggplot(aes(x = age, y = low)) +
  geom_point(alpha = 0.2) + 
  geom_line(aes(y = pred)) +
  scale_x_continuous("maternal age") +
  theme_classic()

#Looking at the PimaIndiansDiabetes2 dataset
data("PimaIndiansDiabetes2")

# Rename the dataset
OthamaDiabetes2 <- PimaIndiansDiabetes2

OthamaDiabetes2 |> 
  filter(!is.na(glucose)) |> # Remove missing values
  mutate(diabetes_bin = ifelse(diabetes == "pos", 1, 0)) |>  # Convert the column of 'neg' and 'pos' into 1s and 0s
  ggplot(aes(x = glucose, y = diabetes_bin )) +
  geom_point(alpha = 0.2) +
  geom_smooth(method = "glm", 
              method.args = list(family = "binomial")) + # Can get a glm binomial fit direct with geom_smooth
  labs(
    x = "Plasma Glucose Concentration",
    y = "Probability of being diabetic"
  ) +
  theme_classic()



#The S-shaped logistic curve estimates the probability of “success” (e.g., low birth weight = 1) between 0 and 1
# DHARMa uses simulation-based residuals to make diagnostic plots easier to interpret for GLMs and mixed models
m1_dh <- simulateResiduals(m1)

plot(m1_dh)



#Unlike linear models, logistic regression doesn’t provide an R² value because the fit never passes directly through the data.
# Instead we can estimate the proportion of variance explained using the null and residual deviance values

1-deviance(m1)/m1$null.deviance


#Looking back at the the Diabetes plot and guesstimating the proportion of variation of that model
diabetes <- PimaIndiansDiabetes2 |>
  filter(!is.na(glucose)) |> # This is removing the missing values
  mutate(diabetes_bin = ifelse(diabetes == "pos", 1,0)) #Converting the columns 'neg' and 'pos'
md <- glm(diabetes_bin ~ glucose, family = binomial, data = diabetes) #Fitting the model

1-deviance(md)/md$null.deviance # Calculating the R Squared



#finding a p value associated with a hypothesis test for a simple effect of age on the probability of low birth-weight
summary(m1)

anova(m1)

m0 <- glm(low ~ 1, family = binomial, data = birthwt)

anova(m1,m0)



#Fitting more of the data
mfull <- glm(low ~ age*lwt*race*smoke*ptl*ht*ui*ftv, family = binomial, data = birthwt)

#The number of parameters the models is trying to fit in
coef(mfull) |> length()


#mred <- step(mfull)
mfull2 <- glm(low ~ (age + lwt + race + smoke + ptl + ht + ui + ftv)^2,
              family = binomial,
              data = birthwt)

# Seeing only the model co-efficients
coef(mfull2)

#Looking at the summary of the model
summary(mfull2)


#Data points we have per parameter in this model
n_coef <-coef(mfull2)  |> length()

189/n_coef

# fitting reduced models
mred1 <- step(mfull2)

mred1 |> 
  drop1(test = "LRT") |> 
  as_tibble( rownames = "effect") |> 
  arrange(AIC)

# Updating a model
mred2 <- update(mred1, ~.-lwt:smoke)

mred2 |> 
  drop1(test = "LRT") |> 
  as_tibble( rownames = "effect") |> 
  arrange(AIC)


#Calculating values for both the first reduced model (mred1) and the further reduced model I have created 
1-deviance(mred1)/mred1$null.deviance

mr1_r <- simulateResiduals(mred1)

plot(mr1_r )


#for mred5

mred5 <- glm(low ~ age + lwt + smoke + ht, 
             family = binomial, 
             data = birthwt)

# Displaying the summary of reduced model
summary(mred5)


1 - deviance(mred5) / mred5$null.deviance

#Comparing different sorts of regression
# fitting a random fores
set.seed(87)
mRF1 <- randomForest(low ~ age + lwt + race + smoke + ptl + ht + ui + ftv, 
                     data = birthwt |> mutate(low = factor(low)), 
                     ntree = 5000)
mRF1

# Plot of the mRF1 model
plot(mRF1)



#splitting up and use training and test data set
set.seed(23)
train <- birthwt |>
  slice_sample(prop = 0.8) # Randomly sample 80% of rows

test <- birthwt  |> 
  anti_join(train) # Use the remaining 20% of rows for a test set

mGLM_tt <- glm(low ~ (age+lwt+race+smoke+ptl+ht+ui+ftv)^2, 
               family = binomial, 
               data = train) |> 
  step(trace = 0)


train <- train |> 
  mutate(pred = predict(mGLM_tt, type = "response"),
         lowPred = ifelse(pred > 0.5, 1, 0))

conf_glm_trn <- table(actual = train$low, predicted = train$lowPred)
conf_glm_trn

(conf_glm_trn[2] + conf_glm_trn[3])/sum(conf_glm_trn)



test <- test |> 
  mutate(pred = predict(mGLM_tt, newdata = test, type = "response"),
         lowPred = ifelse(pred > 0.5, 1, 0))

conf_glm_tt <- table(actual = test$low, predicted = test$lowPred)
conf_glm_tt


(conf_glm_tt[2] + conf_glm_tt[3])/sum(conf_glm_tt)


set.seed(95)
mRF_tt <- randomForest(low ~ age+lwt+race+smoke+ptl+ht+ui+ftv,
                       data = train |> mutate(low = factor(low)), 
                       ntree = 5000, 
                       xtest = test |> select(c(age, lwt, race, smoke, ptl, ht, ui, ftv)), 
                       ytest = test |> mutate(low = factor(low)) |> pull(low))
mRF_tt




#Interpreting the random forest
set.seed(87)
mRF2 <- randomForest(low ~ age+lwt+race+smoke+ptl+ht+ui+ftv, data = birthwt |> mutate(low = factor(low)), ntree = 5000, importance =TRUE)
varImpPlot(mRF2)


#Reflections on the modelling
birthwt |> 
  ggplot(aes(x = bwt, fill = factor(low))) + 
  geom_histogram(bins = 20) +
  geom_vline(xintercept = 2500, colour = "red", linetype = 2) +
  theme_classic()




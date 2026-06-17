# Practical_3 completed by Subhrendu Gupta
# Load the packages we're going to use today
# Use install.packages("...") if not already installed

#Loading up the data 
library(tidyverse)
library(nlme)
library(GGally)

# Taking a look at the data
trees |> 
  as_tibble()

# Taking a look at the help file to see what the columns each mean
?trees

# correlation between the variables
cor(trees)

#Pearson's product-moment correlation
cor.test(trees$Girth, trees$Height)

# fitting a linear model
#fitting a linear model of volume as a function of girth
model_vg <- lm(Volume ~ Girth, data = trees)
plot(model_vg)

#looking at the summary of the model
summary(model_vg)

#Figuring out the best estimate, error and units for how much volume increases with girth
#Visualising the fit
trees |> 
  mutate(pred = predict(model_vg)) |> 
  ggplot(aes(x = Girth, y = Volume)) +
  geom_point() +
  geom_line(aes(y = pred))+
  theme_classic()

# re-plotting the data and fit with two logarithmic axes
trees |> 
  mutate(pred = predict(model_vg)) |> 
  ggplot(aes(x = Girth, y = Volume)) +
  geom_point() +
  geom_line(aes(y = pred)) +
  scale_x_log10() +  # Log scale for x-axis
  scale_y_log10() +  # Log scale for y-axis
  theme_classic()

# Comparing models
#Adding another main effect and an interaction effect
model_vghi <- lm(Volume ~ Girth * Height, data = trees)

#Decide if we need that interaction effect – can check using anova:
anova(model_vghi)

#testing in another way
model_vh <- lm(Volume ~ Girth + Height, data = trees)
model_vghi <- lm(Volume ~ Girth * Height, data = trees)  # your full model

anova(model_vh, model_vghi)


#proportion of the variance in volume explained by this model
summary(model_vghi)$r.squared

#Checking the diagnostic plots for the model and plot the predicted values with the data
plot(model_vghi)


#Using the step function for model simplification
step(model_vghi)

#Linear modelling with a categorical explanatory variable
ggpairs(iris)

?iris

#all the measurement columns have a dot in the middle - using this to identify them and stack them up:
iris_stacked <- iris |> 
  pivot_longer(contains("."), 
               names_to = "structure_measured", 
               values_to = "measurement")
iris_stacked


#Plotting out the full dataset using facet wrap()
iris_stacked |>
  ggplot(aes(x = structure_measured, y= measurement, fill = structure_measured )) + 
  geom_jitter(alpha = 0.1)+
  geom_boxplot(outliers = FALSE)+
  facet_wrap(~Species)+
  theme_classic()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  guides(fill = "none")

#fit a linear model with both explanatory effects and their interaction
model_ssi <- lm(measurement ~ Species * structure_measured, data = iris_stacked)

plot(model_ssi) 


#Fitting a revised linear model that doesn’t assume homoscedasticity
model_ssi_g <- gls(measurement ~ Species * structure_measured, 
                   data = iris_stacked)

model_ssi_g

#Comparing the models fitted by lm and gls
anova(model_ssi_g, model_ssi)

#Fitting a model where the variance can change with the fitted value
model_ssi_gv <- gls(measurement ~ Species * structure_measured, 
                    weights = varPower(), 
                    data = iris_stacked)
model_ssi_gv

#Comparing the two gls models using anova() – the one with the changing variance and the one without
anova(model_ssi_g, model_ssi_gv)

# Looking at the summaries of the models with and without the variance effect 
summary(model_ssi_g)
summary(model_ssi_gv)

#Looking at the residuals plots for this heteroscedastic model
library(nlme)  # for GLS models

# Extract residuals and fitted values
resid_gv <- residuals(model_ssi_gv, type = "normalized")  # normalized residuals
fitted_gv <- fitted(model_ssi_gv)

# Base R plot: Residuals vs Fitted
plot(fitted_gv, resid_gv,
     xlab = "Fitted values",
     ylab = "Normalized residuals",
     main = "Residuals vs Fitted for GLS model with varPower")
abline(h = 0, col = "red", lty = 2)

# You can also plot residuals by Species or structure_measured to check patterns:
plot(model_ssi_gv, resid(., type = "normalized") ~ Species)
plot(model_ssi_gv, resid(., type = "normalized") ~ structure_measured)


#Redoing my plot of the data from Q4.1.2, but this time adding on blobs for the predicted values 
iris_stacked |> 
  mutate(pred = predict(model_ssi_gv)) |> 
  ggplot(aes(x = structure_measured, y = measurement, fill = structure_measured)) + 
  geom_jitter(alpha = 0.1) +
  geom_boxplot(outliers = FALSE) +
  geom_point(aes(y = pred), color = "blue", alpha = 0.6, size = 3, shape = 21) +  # predicted values as blobs
  facet_wrap(~Species) +
  scale_y_sqrt() +  # square root transformation on y-axis
  theme_classic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  guides(fill = "none")



#

#Practical 4 completed by Subhrendu Gupta
#loading up the data
library(tidyverse)
library(nlme)
library(lme4)
library(GGally)
library(broom.mixed)
BodyWeight |> 
  as_tibble()


#increasing the threshold
#Since there are 16 rats and by default ggpairs doesn’t deal with any more than 15 factor level
ggpairs(BodyWeight, cardinality_threshold = 16, bins = 50)


#Visualising the data
#Making a plot showing all four variables in a suitable way
ggplot(BodyWeight, aes(x = Time,y = weight, colour = Rat))+
geom_point() +
geom_line()+
facet_wrap(~Diet)+
theme_classic() +
guides(colour = "none")

#Fitting a linear mixed effects model
#fitting a reasonably complete model in one go
model1 <- lmer(weight ~ Time * Diet + (1|Rat), data = BodyWeight)
plot(model1)


#Visualising a normal Q-Q Plot
qqnorm(resid(model1))



#Fitting a model with a transformed response variable
model2 <- lmer(log(weight) ~ Time * Diet + (1|Rat), data = BodyWeight)

plot(model1)
summary(model2)


#Plotting out model predictions
BodyWeight |> 
  mutate(pred = predict(model2) |> exp()) |> 
  ggplot(aes(x = Time, y = weight, colour = Rat))+
  geom_point() +
  geom_line()+
  geom_line(aes(y = pred, group = Rat), colour = "black",linetype = 2)+
  scale_y_log10("weight (g)")+  
  facet_wrap(~Diet)+
  theme_classic() +
  guides(colour = "none")


#Refining the model
model3 <- lmer(log(weight) ~ Time * Diet + (Time|Rat), data = BodyWeight)


# Warning indicates random effects may be too complex for the data; failure to converge should be addressed.
# We’ll refit using an alternative optimizer and increase the iteration limit for better convergence.
model3a <- lmer(log(weight) ~ Time * Diet + (Time|Rat), data = BodyWeight, control = lmerControl(optimizer = "Nelder_Mead", optCtrl = list(maxfun = 1e7)))

#Comparing the random slope model with the random intercept model by likelihood ratio test 
anova(model2, model3a)

# Plotting the random slope model with the data
summary(model3a)

plot(model3a)

qqnorm(resid(model3a))

#Refining the model further
model4 <- lmer(log(weight) ~ Time * Diet + (Time|Rat) + (1|Time), data = BodyWeight)


#Testing the significance of random effect addition of time point
anova(model3a, model4)

#Looking at the finalised model
summary(model4)

#Fitting a reduced model without a different growth rate
model5 <- lmer(log(weight) ~ Time + Diet + (Time|Rat) + (1|Time), data = BodyWeight, control = lmerControl(optimizer = "Nelder_Mead", optCtrl = list(maxfun = 1e7)))


#Active reflection
slope_effect <- tidy(model5, effects = "ran_vals") |> 
  filter(group == "Rat", term == "Time")

#plotting out the distribution
slope_effect |> 
  ggplot(aes(x = estimate, after_stat(density)))+
  geom_histogram(bins = 8, fill = "grey80")+
  geom_density(colour = "blue")+
  geom_vline(xintercept = 0, colour = "red", linetype = 2)+
  theme_classic()


#using a quantile-quantile plot to get a clearer view of the normality
slope_effect |> 
  ggplot(aes(sample = estimate))+
  geom_qq() +
  geom_qq_line()+
  geom_hline(yintercept = 0, colour = "red", linetype = 2)+
  theme_classic()



#all rats have a first time point, so quick to just filter down to one time point and join to the random effects 

Diets_And_slopes <- BodyWeight |> 
  as_tibble() |> 
  filter(Time == 1) |>
  left_join(slope_effect, by = c("Rat" = "level"))

Diets_And_slopes |> 
  ggplot(aes(x = estimate, y = Rat |> as.numeric() |> factor(), colour = Diet))+
  geom_point()+
  geom_linerange(aes(xmin = estimate - std.error, xmax = estimate + std.error))+
  geom_vline(xintercept = 0,  linetype = 2)+
  scale_y_discrete("Rat number") +
  scale_x_continuous("estimate of individual slope") +
  theme_classic()


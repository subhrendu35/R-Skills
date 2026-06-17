# Practical 2 : Classical statistics in R , completed by Subhrendu Gupta
library(tidyverse) 

# Simulate bacterial growth under control vs antibiotic
set.seed(42)
growth <- tibble(
  treatment = rep(c("Control", "Antibiotic"), each = 15),
  OD600 = c(rnorm(15, mean = 0.8, sd = 0.05),
            rnorm(15, mean = 0.7, sd = 0.05))
)

growth |> head()

# Boxplot showing mean growth (OD600) by treatment group.
ggplot(growth, aes(x = treatment, y = OD600, fill = treatment)) +
  geom_boxplot() +
  labs(
    x = "Treatment",
    y = "OD600",
    fill = "Treatment"
  ) +
  theme_minimal()


#Using a t-test to test whether the mean growth differs between treatments.
t.test(OD600 ~ treatment, data = growth)
#Running a one-tailed t-test
t.test(OD600 ~ treatment, data = growth, alternative = "less")

#Working with categorical data
microbiology <- tibble(
  Species = c(rep("E. coli", 100), rep("P. aeruginosa", 100)),
  Resistance = c(rep(c("Resistant", "Sensitive"), times = c(45, 55)),
                 rep(c("Resistant", "Sensitive"), times = c(70, 30)))
)

table(microbiology)

#Creating a contingency table
contingency_table <- table(microbiology)

#Perform a chi-squared test
chisq.test(contingency_table)


#Fisher’s exact test
fisher.test(contingency_table)

#Part 4
library(palmerpenguins)

penguins |> glimpse()

#Visualising a relationship
ggplot(penguins, aes(x = bill_length_mm, y = flipper_length_mm, colour = species)) +
  geom_point() +
  labs(
    x = "Bill Length (mm)",
    y = "Flipper Length (mm)",
    colour = "Species"
  ) +
  theme_minimal()

#Calculating the correlation coefficient
Adelie<-penguins |>
 filter( species == "Adelie")

#Calculating the correlation coefficient
cor(x= Adelie$bill_length_mm,
    y=Adelie$flipper_length_mm,
    use = "complete.obs")

#Testing the correlation significance
cor.test(
  x= Adelie$bill_length_mm,
  y= Adelie$flipper_length_mm,
  use = "complete.obs"
)

 
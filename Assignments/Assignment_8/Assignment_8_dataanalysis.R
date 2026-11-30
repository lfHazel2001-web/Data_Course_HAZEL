#        Assignment 8         #
#     Statistical Modeling    #


library(tidyverse)
library(ggplot2)
library(easystats)

# Import and examine data ####

mushroom = read.csv("Data/mushroom_growth.csv")

View(mushroom)
str(mushroom)
names(mushroom)
dim(mushroom)

unique(mushroom$Species)
unique(mushroom$Humidity)
unique(mushroom$Temperature)

range(mushroom$Light)
range(mushroom$Nitrogen)
range(mushroom$GrowthRate)


# Explore the data ####

# Growth rate by species

mushroom %>%
  ggplot(aes(x = Species,
             y = GrowthRate,
             fill = Species)) +
  geom_boxplot() +
  theme_bw() +
  labs(title = "Mushroom Growth by Species",
       x = "Species",
       y = "Growth Rate")


# Relationship between light and growth rate

mushroom %>%
  ggplot(aes(x = Light,
             y = GrowthRate,
             color = Species)) +
  geom_point() +
  geom_smooth(method = "glm") +
  theme_bw() +
  labs(title = "Effect of Light on Mushroom Growth",
       x = "Light",
       y = "Growth Rate")


# Relationship between nitrogen and growth rate

mushroom %>%
  ggplot(aes(x = Nitrogen,
             y = GrowthRate,
             color = Species)) +
  geom_point() +
  geom_smooth() +
  theme_bw() +
  labs(title = "Effect of Nitrogen on Mushroom Growth",
       x = "Nitrogen",
       y = "Growth Rate")


# Growth rate by humidity

mushroom %>%
  ggplot(aes(x = Humidity,
             y = GrowthRate,
             fill = Humidity)) +
  geom_boxplot() +
  theme_bw() +
  labs(title = "Effect of Humidity on Mushroom Growth",
       x = "Humidity",
       y = "Growth Rate")


# Growth rate by temperature

mushroom %>%
  ggplot(aes(x = factor(Temperature),
             y = GrowthRate,
             fill = Species)) +
  geom_boxplot() +
  theme_bw() +
  labs(title = "Effect of Temperature on Mushroom Growth",
       x = "Temperature",
       y = "Growth Rate")


# Calculate average growth rate by nitrogen ####

mushroom %>%
  group_by(Nitrogen) %>%
  summarise(avg_growth = mean(GrowthRate)) %>%
  ggplot(aes(x = Nitrogen,
             y = avg_growth)) +
  geom_point() +
  geom_line() +
  theme_bw() +
  labs(title = "Average Growth Rate by Nitrogen",
       x = "Nitrogen",
       y = "Average Growth Rate")


# Statistical models ####

# Model 1: Simple model

mod1 = glm(data = mushroom,
           formula = GrowthRate ~ Light)

summary(mod1)


# Model 2: Additive model

mod2 = glm(data = mushroom,
           formula = GrowthRate ~ Light + Nitrogen)

summary(mod2)


# Model 3: All predictor variables

mod3 = glm(data = mushroom,
           formula = GrowthRate ~ Light + Nitrogen +
             Humidity + Temperature + Species)

summary(mod3)


# Model 4: Interaction model

mod4 = glm(data = mushroom,
           formula = GrowthRate ~ Light * Nitrogen +
             Humidity * Temperature + Species)

summary(mod4)


# Model 5: Nonlinear nitrogen relationship

mushroom = mushroom %>%
  mutate(Nitrogen2 = Nitrogen^2)

mod5 = glm(data = mushroom,
           formula = GrowthRate ~ Light * Nitrogen +
             Humidity * Temperature + Species +
             Nitrogen2)

summary(mod5)


mushroom2 = mushroom

mushroom2$pred1 = predict(mod1, mushroom2)
mushroom2$pred2 = predict(mod2, mushroom2)
mushroom2$pred3 = predict(mod3, mushroom2)
mushroom2$pred4 = predict(mod4, mushroom2)
mushroom2$pred5 = predict(mod5, mushroom2)

View(mushroom2)


# Calculate mean squared error ####


mse1 = mean((mushroom2$GrowthRate -
               mushroom2$pred1)^2)

mse2 = mean((mushroom2$GrowthRate -
               mushroom2$pred2)^2)

mse3 = mean((mushroom2$GrowthRate -
               mushroom2$pred3)^2)

mse4 = mean((mushroom2$GrowthRate -
               mushroom2$pred4)^2)

mse5 = mean((mushroom2$GrowthRate -
               mushroom2$pred5)^2)


# Compare mean squared errors

mse = data.frame(
  Model = c("Model 1", "Model 2", "Model 3",
            "Model 4", "Model 5"),
  MSE = c(mse1, mse2, mse3, mse4, mse5)
)

View(mse)

mse %>%
  arrange(MSE)


# Plot mean squared error

mse %>%
  ggplot(aes(x = Model,
             y = MSE,
             fill = Model)) +
  geom_col() +
  theme_bw() +
  labs(title = "Comparison of Model Error",
       x = "Statistical Model",
       y = "Mean Squared Error")


# Compare model performance ####

performance(mod1)
performance(mod2)
performance(mod3)
performance(mod4)
performance(mod5)

compare_performance(mod1, mod2, mod3, mod4, mod5)

compare_performance(mod1, mod2, mod3, mod4, mod5) %>%
  plot()


# Plot all model predictions together ####
# Based on the pivot_longer example from class.

mushroom2 %>%
  pivot_longer(starts_with("pred")) %>%
  ggplot(aes(x = Nitrogen,
             y = GrowthRate,
             color = Species)) +
  geom_point() +
  geom_point(aes(y = value), color = "black") +
  facet_wrap(~ name) +
  theme_bw() +
  labs(title = "Observed and Predicted Growth Rates",
       x = "Nitrogen",
       y = "Growth Rate")


# Select the best model ####
# Model 5 is expected to have the lowest training MSE.


mod_best = mod5

summary(mod_best)
report(mod_best)
performance(mod_best)
check_model(mod_best)


# Hypothetical predictions ####

newdf = data.frame(
  Light = 20,
  Nitrogen = c(0, 25, 45, 60, 80, 100),
  Humidity = "High",
  Temperature = 25,
  Species = "P.ostreotus"
)

newdf = newdf %>%
  mutate(Nitrogen2 = Nitrogen^2)

newdf$pred = predict(mod_best, newdf)

View(newdf)


# Plot hypothetical predictions ####

newdf %>%
  ggplot(aes(x = Nitrogen,
             y = pred)) +
  geom_point(color = "red", size = 3) +
  geom_line() +
  theme_bw() +
  labs(title = "Hypothetical Mushroom Growth",
       x = "Nitrogen",
       y = "Predicted Growth Rate")


# Compare observed and hypothetical values ####

mushroom %>%
  filter(Species == "P.ostreotus",
         Light == 20,
         Humidity == "High",
         Temperature == 25) %>%
  ggplot(aes(x = Nitrogen,
             y = GrowthRate)) +
  geom_point(color = "black", size = 3) +
  geom_point(data = newdf,
             aes(x = Nitrogen, y = pred),
             color = "red", size = 3) +
  geom_line(data = newdf,
            aes(x = Nitrogen, y = pred),
            color = "red") +
  theme_bw() +
  labs(title = "Observed vs. Predicted Mushroom Growth",
       subtitle = "Black = Observed, Red = Predicted",
       x = "Nitrogen",
       y = "Growth Rate")


# Nonlinear relationship ####

nonlinear = read.csv("Data/non_linear_relationship.csv")

View(nonlinear)
str(nonlinear)

nonlinear %>%
  ggplot(aes(x = predictor,
             y = response)) +
  geom_point() +
  geom_smooth() +
  theme_bw() +
  labs(title = "Original Nonlinear Relationship")




if (all(nonlinear$response > 0)) {
  
  nonlinear = nonlinear %>%
    mutate(log_response = log(response))
  
  mod_non = glm(data = nonlinear,
                formula = log_response ~ predictor)
  
  summary(mod_non)
  performance(mod_non)
  
  nonlinear %>%
    ggplot(aes(x = predictor,
               y = log_response)) +
    geom_point() +
    geom_smooth(method = "glm") +
    theme_bw() +
    labs(title = "Log-Transformed Relationship",
         x = "Predictor",
         y = "Log of Response")
  
}

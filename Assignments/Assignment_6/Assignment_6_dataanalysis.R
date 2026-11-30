#Assignment 6      

library(tidyverse)
library(gganimate)
library(gifski)


# Import the data ####

dat = read_csv("Data/BioLog_Plate_Data.csv")

View(dat)
names(dat)
str(dat)
dim(dat)


# 1. Clean the data into tidy (long) form ####

dat2 = dat %>%
  pivot_longer(cols = c(Hr_24, Hr_48, Hr_144),
               names_to = "Time",
               values_to = "Absorbance") %>%
  mutate(Time = case_when(
    Time == "Hr_24" ~ 24,
    Time == "Hr_48" ~ 48,
    Time == "Hr_144" ~ 144
  ))

View(dat2)
str(dat2)
unique(dat2$Time)


# 2. Create a new column specifying whether
# a sample is from soil or water ####

unique(dat2$`Sample ID`)

dat2 = dat2 %>%
  mutate(Source = case_when(
    `Sample ID` == "Soil_1" ~ "Soil",
    `Sample ID` == "Soil_2" ~ "Soil",
    `Sample ID` == "Clear_Creek" ~ "Water",
    `Sample ID` == "Waste_Water" ~ "Water"
  ))

View(dat2)
unique(dat2$Source)


# 3. Generate a plot that matches the first image
# Only use dilution == 0.1 ####

unique(dat2$Dilution)
unique(dat2$Substrate)

plot1 = dat2 %>%
  filter(Dilution == 0.1) %>%
  ggplot(aes(x = Time,
             y = Absorbance,
             color = Source)) +
  geom_smooth(method = "loess", se = F) +
  facet_wrap(~ Substrate, ncol = 6) +
  labs(x = "Time",
       y = "Absorbance",
       color = "Source") +
  theme_minimal() +
  theme(
    panel.background = element_rect(fill = "white",
                                    colour = "black"),
    plot.background = element_rect(fill = "white",
                                   colour = NA),
    legend.background = element_rect(fill = "white",
                                     colour = NA),
    legend.key = element_rect(fill = "white",
                              colour = NA)
  )

plot1

#Save the first plot

ggsave("Assignment_6_plot.png",
       plot = plot1,
       width = 16,
       height = 8,
       dpi = 300)


# 4. Generate an animated plot ####

# Filter for Itaconic Acid and calculate
# the mean absorbance of the three replicates

dat3 = dat2 %>%
  filter(Substrate == "Itaconic Acid") %>%
  group_by(`Sample ID`, Dilution, Time) %>%
  summarise(Mean_absorbance = mean(Absorbance,
                                   na.rm = T)) %>%
  ungroup()

View(dat3)


# Create the animated plot

plot2 = dat3 %>%
  ggplot(aes(x = Time,
             y = Mean_absorbance,
             color = `Sample ID`,
             group = `Sample ID`)) +
  geom_line() +
  facet_wrap(~ Dilution, nrow = 1) +
  labs(x = "Time",
       y = "Mean_absorbance",
       color = "Sample ID") +
  scale_x_continuous(limits = c(24, 150)) +
  scale_y_continuous(limits = c(0, 2.5)) +
  theme_minimal() +
  transition_reveal(Time)

plot2


# Save the animated plot as a GIF

anim_save("Assignment_6_animation.gif",
          animation = plot2)
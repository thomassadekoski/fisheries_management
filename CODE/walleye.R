library(tidyverse)
library(ggplot2)
library(dplyr)
library(car)
library(FSA)
library(FSAdata)
library(gridExtra)
library(plotly)
library(tidyr)
library(ggthemes)
library(stringr)  
library(ggsci)  
library(magrittr)
library(nnet)
library(gganimate)





##############

#### load in ###

wae <- FSAdata::WalleyeErie2

length(wae)

m <- max(wae$tl)

######### add cats

wae %<>% mutate(lcat10=lencat(tl,w = 10))

alk.freq <- xtabs(~lcat10 + age, data = wae)

alk <- prop.table(alk.freq, margin = 1)

round(alk, 3)

wae.mlr <- multinom(age ~ lcat10, data = wae, maxit = 500)

lens <- seq(40, 800, 10)

alk.sm <- predict(wae.mlr, data.frame(lcat10 = lens), type = "probs")

alkPlot(alk, type = "area", pal = "gray", showLegend = TRUE, leg.cex = 0.7, xlab = "Length (mm)")







########## ggplot conversion ###########


# Convert prediction matrix to long format for ggplot
alk_pred <- as.data.frame(alk.sm)
alk_pred$Length <- lens
alk_long_pred <- tidyr::pivot_longer(alk_pred, cols = -Length, names_to = "Age", values_to = "Proportion")

# Plot ALK using ggplot
ggplot(alk_long_pred, aes(x = Length, y = Proportion, fill = Age)) +
  geom_area(alpha = 0.9, color = "black") +  # Stacked area plot
  scale_fill_viridis_d(option = "viridis") +  # Different gradient (Options: "viridis", "magma", "plasma", "cividis")
  labs(x = "Length (mm)", y = "Proportion", fill = "Age") +
  theme_minimal() +
  theme(
    text = element_text(family = "serif"),
    legend.position = "right",
    legend.title = element_text(face = "bold"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )


wae <- FSAdata::WalleyeErie2

# Add length categories (10mm bins)
wae <- wae %>% mutate(lcat10 = lencat(tl, w = 10))

# Create an age-length frequency table
alk.freq <- xtabs(~lcat10 + age, data = wae)

# Convert frequency table to proportions (ALK)
alk <- prop.table(alk.freq, margin = 1)

# Convert ALK to long format for ggplot
alk_long <- as.data.frame(alk) %>%
  rename(Length = lcat10, Age = age, Proportion = Freq)

# Convert Length to numeric for correct ordering
alk_long$Length <- as.numeric(as.character(alk_long$Length))

# **Fix Age Ordering (Ensure Legend Displays 0-20 in Order)**
alk_long$Age <- factor(alk_long$Age, levels = as.character(0:20))

# Plot ALK using ggplot with corrected legend order
ggplot(alk_long, aes(x = Length, y = Proportion, fill = Age)) +
  geom_area(alpha = 0.9, color = "black") +  # Stacked area plot
  scale_fill_viridis_d(option = "plasma", direction = 1, guide = guide_legend(reverse = FALSE)) +  # Ensure correct order
  labs(x = "Length (mm)", y = "Proportion", fill = "Age") +
  theme_minimal() +
  theme(
    text = element_text(family = "serif"),
    legend.position = "right",
    legend.title = element_text(face = "bold"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )



#### animate

alk_long$location <- factor(
  alk_long$location,
  levels = c("NYS Average", "Canadarago", "Summit", "Otsego")  # order as desired
)

library(ggplot2)
library(gganimate)
library(scales)


p <- ggplot(alk_long, aes(x = Length, y = Proportion, fill = Age)) +
  geom_area(color = "black", alpha = 0.9) +
  scale_fill_viridis_d(option = "viridis") +
  scale_x_continuous(breaks = seq(0, 350, 100)) +
  scale_y_continuous(
    breaks = seq(0, 100, 20),
    labels = label_percent(scale = 1)
  ) +
  labs(
    x = "Length (mm)",
    y = "Proportion",
    fill = "Age",
    title = "Age–Length Key: {closest_state}"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text = element_text(size = 12, color = "black"),
    axis.ticks = element_line(color = "black", size = 0.5),
    axis.ticks.length = unit(5, "pt"),
    legend.position = "right"
  ) +
  transition_states(location, transition_length = 2, state_length = 1) +
  ease_aes("cubic-in-out")

animate(p, width = 800, height = 600, fps = 10, duration = 10, renderer = gifski_renderer("alk_lake_transition.gif"))



table(otsego$location) 

unique(alk_long$location)
summary(alk_long$location)

otsego <- otsego %>%
  mutate(location = case_when(
    tolower(location) == "canadarago" ~ "Canadarago",
    tolower(location) == "ny"         ~ "NYS Average",
    tolower(location) == "otsego"     ~ "Otsego",
    tolower(location) == "summit"     ~ "Summit",
    TRUE                              ~ location  # fallback
  ))

otsego$location <- factor(otsego$location,
                          levels = c("NYS Average", "Canadarago", "Summit", "Otsego"))


newdat$location <- factor(
  newdat$location,
  levels = c("NYS Average", "Canadarago", "Summit", "Otsego")
)

alk_df$location <- newdat$location  # safely reattach correct location info

alk_long <- pivot_longer(
  alk_df,
  cols = grep("^[0-9]+$", names(alk_df), value = TRUE),
  names_to = "Age",
  values_to = "Proportion"
)

alk_long$location <- factor(
  alk_long$location,
  levels = c("NYS Average", "Canadarago", "Summit", "Otsego")
)












wae <- FSAdata::WalleyeErie2

# Add length categories (10mm bins)
wae <- wae %>% mutate(lcat10 = lencat(tl, w = 10))

# Create an age-length frequency table
alk.freq <- xtabs(~lcat10 + age + year, data = wae)  # Ensure year is included

# Convert frequency table to proportions (ALK)
alk <- prop.table(alk.freq, margin = c(1,3))  # Normalize within each length & year

# Convert ALK to long format for ggplot
alk_long <- as.data.frame(alk) %>%
  rename(Length = lcat10, Age = age, Year = year, Proportion = Freq)

# Convert Length to numeric for correct ordering
alk_long$Length <- as.numeric(as.character(alk_long$Length))
alk_long$Year <- as.numeric(as.character(alk_long$Year))  # Ensure Year is numeric

# Fit multinomial regression model including year
wae.mlr <- multinom(age ~ lcat10 + factor(year), data = wae, maxit = 500)

# Predict probabilities for a sequence of lengths across years
lens <- seq(40, 800, 10)
years <- unique(wae$year)
alk_pred <- expand.grid(Length = lens, Year = years)
alk_probs <- predict(wae.mlr, newdata = data.frame(lcat10 = alk_pred$Length, year = alk_pred$Year), type = "probs")

# Convert prediction matrix to long format for ggplot
alk_pred_df <- as.data.frame(alk_probs)
alk_pred_df$Length <- alk_pred$Length
alk_pred_df$Year <- alk_pred$Year
alk_long_pred <- tidyr::pivot_longer(alk_pred_df, cols = -c(Length, Year), names_to = "Age", values_to = "Proportion")

# Create animated ALK plot
p4 <- ggplot(alk_long, aes(x = Length, y = Proportion, fill = Age)) +
  geom_area(alpha = 0.9, color = "black") +  # Stacked area plot
  scale_fill_viridis_d(option = "plasma", direction = 1, guide = guide_legend(reverse = FALSE)) +  # Ensure correct order
  labs(x = "Length (mm)", y = "Proportion", fill = "Age") +
  theme_minimal() +
  theme(
    text = element_text(family = "serif"),
    legend.position = "right",
    legend.title = element_text(face = "bold"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )+
  transition_states(Year, transition_length = 2, state_length = 1) +  # Animate over years
  shadow_mark()  # Keep previous years visible for smoother transition

# Save the animation
anim_save("ALK_animation.gif", animation = animate(p4, width = 800, height = 600, fps = 10))








wae <- FSAdata::WalleyeErie2

# Add length categories (10mm bins)
wae <- wae %>% mutate(lcat10 = lencat(tl, w = 10))

# Create an age-length frequency table
alk.freq <- xtabs(~lcat10 + age, data = wae)

# Convert frequency table to proportions (ALK)
alk <- prop.table(alk.freq, margin = 1)

# Convert ALK to long format for ggplot
alk_long <- as.data.frame(alk) %>%
  rename(Length = lcat10, Age = age, Proportion = Freq)

# Convert Length to numeric for correct ordering
alk_long$Length <- as.numeric(as.character(alk_long$Length))

# **Ensure Age is an ordered factor (0 to 20)**
alk_long$Age <- factor(alk_long$Age, levels = sort(unique(as.numeric(as.character(alk_long$Age)))))

# Plot ALK using ggplot with corrected legend order
p2 <- ggplot(alk_long, aes(x = Length, y = Proportion, fill = Age)) +
  geom_area(alpha = 0.9, color = "black") +  # Stacked area plot
  scale_fill_viridis_d(option = "plasma", direction = 1) +  # Keep ordered colors
  labs(x = "Length (mm)", y = "Proportion", fill = "Age") +
  theme_minimal() +
  theme(
    text = element_text(family = "serif"),
    legend.position = "right",
    legend.title = element_text(face = "bold"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )








######## age length key #########
##########################


anim_save("ALK_animation7.gif", animation1)
















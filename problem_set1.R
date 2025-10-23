---
  title: "Problem Set 1"
author: "Katelyn Sammon"
date: "10-22-2025"
output: pdf_document
---


#Simulation
library(tidyverse)
set.seed(1000)
fav_pet <- c("Dog", "Cat", "Fish", "Other")
prob_pop <- c(0.4, 0.4, 0.05, 0.1)

res <- data.frame(n = integer(), group = character(), cat = character(),
                  prop = numeric())
for (n in n_vals) {
  # drawing samples from population
  trait <- sample(fav_pet, size = n, replace = TRUE, prob = prob_pop)
  # 1 = treatment, 0 = control 
  Z     <- rbinom(n, 1, 0.6)  
  
  # proportions for all/treat/control 
  prop_all <- as.numeric(table(trait)) / n
  # The total number of 1 -- assigned to the treatment
  n_treat  <- sum(Z == 1)
  # Otherwise, control group
  n_ctrl   <- n - n_treat
  prop_t   <- as.numeric(table(factor(trait[Z==1], levels = fav_pet))) / n_treat
  prop_c   <- as.numeric(table(factor(trait[Z==0], levels = fav_pet))) / n_ctrl
  
  res <- bind_rows(
    res,
    data.frame(n = n, group = "All",     cat = fav_pet, prop = prop_all),
    data.frame(n = n, group = "Treat",   cat = fav_pet, prop = prop_t),
    data.frame(n = n, group = "Control", cat = fav_pet, prop = prop_c)
  )
}

res_full <- res %>% left_join(data.frame(cat = fav_pet, pop_prop = prob_pop),
                              by = "cat") %>% mutate(imbalance = pop_prop-prop)
res_wide <- res_full %>%
  select(-imbalance) %>% 
  pivot_wider(names_from = group, values_from = prop) %>%
  rename(population = pop_prop) %>%
  arrange(n, cat)

pop_tbl <- tibble(cat = fav_pet, pop_prop = prob_pop)

ggplot(res, aes(x = n, y = prop, fav_pet = group)) +
  geom_point() + geom_line() +
  geom_hline(data = pop_tbl, aes(yintercept = pop_prop), linetype = 2) +
  facet_wrap(~ cat, nrow = 2) +
  labs(x = "Sample size (n)", y = "Proportion",
       title = "Treatment & Control proportions approach population as n increases",
       subtitle = "Dashed line = population proportion per category") +
  theme_minimal()

#data analysis

votingdata <- read.csv("C:/Users/katel/OneDrive/Documents/GitHub/pols_602/data/voting.csv")
#1. The treatment variable is whether or not the voter received the message. 
  #it is discrete, and it is a character data type
#2 
#turning the character data type into binary data type
votingdata$message_binary <- ifelse(votingdata$message == "yes", 1, 0) 
#3
#creating control and treatment groups
control_group <- filter(votingdata, message_binary == 0)
treat_group <- filter(votingdata, message_binary == 1)
#computing the mean
mean(control_group$voted) # ~0.297
mean(treat_group$voted) # ~0.378
#the mean for the treatment group is higher than the mean for the control group.
#On average, more people who received the message voted than those who did not
#receive the message.

#4
treatment <- votingdata[votingdata$message_binary==1, ]
control <- votingdata[votingdata$message_binary==0, ]
#5
c("avg birth year for treated" = mean(treatment$birth),
  "avg birth year for control" = mean(control$birth))
#the average birth year for both the treatment group and the control group is 
# ~1956

#6

mean(treatment$voted) - mean(control$voted)
# an 8.1 percent point increase in turnout. 

#7
# we would need to assume that voters in Michigan have the same responses as
# voters in any other state. Additionally, we have to assume that their 
# selection of households is an accurate representation of the average american
#voter.
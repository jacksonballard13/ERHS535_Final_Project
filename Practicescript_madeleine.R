library(readr)
library(readxl)
library(dplyr)
library(stringr)
library(tidyr)



#source("Setup.R")
library(tidyverse)
ai_salary_majors <- read_csv("data/ai_salary_majors.csv")
major_occupations <- read_csv("data/ai_salary_majors.csv")

# START HERE TO USE THESE ----------------------------------------------
ai_salary_majors_clean <- ai_salary_majors %>%
  mutate(broad_major_category = case_when(broad_field_short %in% 
                                            c("Computer Science", "Engineering", "Engineering Tech", "Mathematics & Statistics", "Physical Sciences", "Science Tech", "Architecture") ~ "STEM",
                                          broad_field_short %in% c("Transportation","Construction Trades", "Mechanic & Repair Tech", "Precision Production")~ "Trades",
                                          broad_field_short %in% c("Biological Sciences", "Health Professions", "Family & Consumer Sci", "Psychology", "Social Sciences") ~ "Health and Life Sciences",
                                          broad_field_short %in% c("Business", "Communication", "Communications Tech", "Public Administration") ~ "Business and Policy",
                                          broad_field_short %in% c("Natural Resources", "Parks & Recreation", "Natural Resources", "Agriculture") ~ "Nature",
                                          broad_field_short %in% c("English", "Theology & Religion", "Area & Ethnic Studies", "Philosophy & Religion", "Education", "Visual & Performing Arts", "History", "Culinary & Personal Svc", "Library Science") ~ "Arts and Humanities",
                                          broad_field_short %in% c("Interdisciplinary") ~ "Interdisciplinary",
                                          broad_field_short %in% c("Homeland Security", "Foreign Languages", "Military Tech", "Legal") ~"Government and Legal")) 

# Cleaner graph -------------------------------------------
install.packages(pkg = "RColorBrewer")
library(RColorBrewer)
ggplot(ai_salary_majors_clean, aes(x = median_starting_salary, y = ai_exposure))+
  geom_point(aes(color = broad_major_category), alpha = 0.6, size = 2)+
  geom_smooth(method = "lm", color = "black", se = TRUE, linewidth = 0.8)+
  scale_x_continuous(labels = scales::dollar)+
  ggtitle("AI exposure felt by major categories versus starting salary")+
  labs(x = "Median Starting Salary", y = "AI exposure (standardized)", color = "Major Category")+
  scale_color_brewer(palette = "Dark2")+
  theme_bw()

# this plot is a broad overview, and shows that salary does not predict ai exposure 
# to break it down further, it may be interesting to look at each category ai exposure without salary

ggplot(ai_salary_majors_clean, aes(x = reorder(broad_major_category, ai_exposure, median), 
                                   y = ai_exposure, fill = broad_major_category))+
  geom_boxplot(alpha = 0.7, show.legend = FALSE)+
  coord_flip()+
  scale_fill_brewer(palette = "Dark2")+
  labs(x = NULL, y = "AI Exposure (standardized)")+
  ggtitle("Which Majors experience the most AI exposure?")+
  theme_bw()
# this plot shows which categories have the most ai exposure 

#ai exposure and salary: facet wrap of each category (internal distribution)
# reorder by something meaningful- done, organized by exposure level 
# interactice component here? 
# size of people in each each major? - added to faceted plot 

#GOOD FACET PLOT START CODE HERE------------------------------------------------

library(dplyr)
#make totals for plot 
total_grad <- ai_salary_majors_clean %>%
  group_by(broad_major_category) %>%
  summarize(total = sum(n_graduates, na.rm = TRUE))
library(purrr)
#make labels for plot 
plot_total <- setNames(
  paste0(stringr::str_wrap(total_grad$broad_major_category, 15), "\n(",
         scales::comma(total_grad$total), " grads)"),
  total_grad$broad_major_category)

#reordering before adding to ggplot (too many things in ggplot code lol)
facet_plot <- ai_salary_majors_clean %>%
  mutate(broad_major_category = fct_reorder(broad_major_category, ai_exposure))

#plotting all this:
library(ggthemes)
library(RColorBrewer)

ggplot(facet_plot, aes(median_starting_salary, ai_exposure)) +
  geom_point(aes(color = broad_major_category), alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE, color = "slategray") +
  facet_wrap(~ broad_major_category, nrow = 2, 
             labeller = labeller(broad_major_category = plot_total)) +
  scale_x_continuous(labels = scales::label_dollar(scale = 1e-3, suffix = "K"), 
                     breaks = c(25000, 50000, 75000, 100000)) +
  scale_y_continuous(breaks = c(-1, 0,1))+
  labs(x = "Median Starting Salary", y = "AI exposure (standardized)", 
       color = "Major Category")+
  theme_bw()+
  theme(legend.position = "none", panel.spacing = unit(1, "lines"))+
  ggtitle("Differences in AI Exposure and Starting Salaries in Major Groups")

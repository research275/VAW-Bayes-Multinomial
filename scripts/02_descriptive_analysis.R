# ==============================================================================
# FINAL DATA CLEANING AND DESCRIPTIVE ANALYSIS: NON-FATAL RECORDS
# ==============================================================================
#
# Purpose:
#   Perform descriptive statistical analysis and generate visualizations for
#   Gender-Based Violence (GBV) research publication.
#
# Data Source:
#   non_fatal_data_model.csv (cleaned dataset from 01_data_processing.R)
#
# Output:
#   Visualization plots.
#
# ==============================================================================

## # Load libraries required 
library(dplyr)
library(forcats)
library(stringr)
library(ggplot2)
library(patchwork)

# Suppress scientific notation for better readability
options(scipen = 999)

## Load cleaned data

non_fatal_data <- read.csv("data/processed/non_fatal_data_model.csv", stringsAsFactors = TRUE)

dir.create("results/figures", showWarnings = FALSE, recursive = TRUE)

perpetrator_plot <- non_fatal_data %>%
  count(type_of_perpetrator) %>%
  mutate(proporcion = n / sum(n) * 100) %>%
  ggplot(aes(x = type_of_perpetrator, y = n)) +
  geom_col(fill = "#AE86D3", alpha = 0.8) +  
  geom_text(aes(label = paste0(round(proporcion, 1), "%")), 
            vjust = -0.2, 
            color = "#4B0082",  
            fontface = "bold",
            size = 3.4) + 
  labs(title = "Violence cases by alleged perpetrator",
       x = "Alleged perpetrator",
       y = "Number of cases") +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.08))) +
  theme_minimal() +
  scale_x_discrete(labels = c("Actor in\nconflict",
                              "Known\nindividual",
                              "Ex-partner",
                              "Family\nmember",
                              "Partner"))
perpetrator_plot

ggsave("results/figures/perpt_2.pdf", perpetrator_plot, width = 5, height = 3.75)

type_plot <- non_fatal_data %>%
  count(type_of_violence) %>%   
  mutate(proporcion = n / sum(n) * 100) %>%   
  ggplot(aes(x = type_of_violence, y = n)) +   
  geom_col(fill = "#AE86D3", alpha = 0.8) +  # Color de las barras   
  geom_text(aes(label = paste0(round(proporcion, 1), "%")),              
            vjust = -0.2,              
            color = "#4B0082",  # Morado oscuro             
            fontface = "bold",             
            size = 3.4) +  # Texto en negrita   
  labs(title = "Cases of Violence by Type", x = "Type of violence", y = "Number of cases") +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.08))) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_x_discrete(labels = c("Interpersonal violence",
                              "Domestic violence",
                              "Sexual violence",
                              "Sociopolitical violence"))
type_plot

ggsave("results/figures/type_violence.pdf", type_plot, width = 5, height = 3.75)

orden <- c("Niñas y adolescentes", "Jovenes", "Adultez")
a <- non_fatal_data %>%
  count(life_cycle_stage, type_of_violence) %>%
  group_by(type_of_violence) %>%
  mutate(proporcion = round(n / sum(n) * 100, 1)) %>%
  ungroup() %>%
  mutate(
    life_cycle_stage = factor(life_cycle_stage, levels = orden)
  ) %>%
  ggplot(aes(x = proporcion, y = life_cycle_stage, fill = type_of_violence)) +
  geom_col(position = "dodge") +
  geom_text(
    aes(label = proporcion),
    position = position_dodge(width = 0.9),
    vjust = -0.5, 
    hjust = 0.5,        
    fontface = "bold",
    size = 2.5
  ) +
  scale_fill_manual(
    values = c(
      "Violencia interpersonal" = "#fc9272",
      "Violencia intrafamiliar" = "#78c679",
      "Violencia sexual"       = "#1f9bcf",
      "Violencia sociopolítica"= "#c994c7"
    ),
    labels = c(
      "Violencia interpersonal" = "Interpersonal violence",
      "Violencia intrafamiliar" = "Domestic violence",
      "Violencia sexual"        = "Sexual violence",
      "Violencia sociopolítica" = "Sociopolitical violence"
    )
  ) +
  scale_y_discrete(labels = c(
    "Niñas y adolescentes" = "Girls and adolescents",
    "Jovenes"              = "Youth",
    "Adultez"              = "Adulthood"
  )) +
  labs(x = "% of cases of each type of violence", y = "Life cycle stage",
       fill = "Type of violence", title = "Life cycle") +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(hjust = 0.5)
  ) +
  guides(fill = guide_legend(nrow = 2)) +
  coord_flip(clip = "off") +                               
  scale_x_continuous(expand = expansion(mult = c(0.02, 0.15))) 

life_cycle_plot <- a + theme(
  plot.title = element_text(hjust = 0)
)
life_cycle_plot

ggsave("results/figures/life_cycle.pdf", life_cycle_plot, width = 5, height = 4.2)

## Records by year (from 01_data_procesing.R)

records_by_year <- read.csv("results/records_by_year.csv", stringsAsFactors = FALSE)

year_plot <- records_by_year %>%
  mutate(type_of_violence = factor(
    type_of_violence,
    levels = c("Violencia intrafamiliar", "Violencia sexual",
               "Violencia interpersonal", "Violencia sociopolítica"),
    labels = c("Domestic violence", "Sexual violence",
               "Interpersonal violence", "Sociopolitical violence")
  )) %>%
  ggplot(aes(x = year_of_event, y = n)) +
  geom_line(color = "#7B4FA0", linewidth = 0.8) +
  geom_point(color = "#4B0082", size = 1.6) +
  facet_wrap(~ type_of_violence, scales = "free_y", nrow = 2) +
  scale_x_continuous(breaks = 2015:2024) +
  scale_y_continuous(labels = function(x) format(x, big.mark = ",")) +
  labs(title = "Records by year and type of violence",
       x = "Year of the event", y = "Number of cases") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid.minor = element_blank())
year_plot

ggsave("results/figures/records_by_year.pdf", year_plot, width = 7, height = 4.5)


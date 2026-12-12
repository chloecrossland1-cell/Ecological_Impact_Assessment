#Birds R Code
rm(list=ls())


library(tidyverse)
library(permute)
library(vegan)


############### 

library(readr)
Bird_Bat_data <- read_csv("~/Desktop/Professional Skills for Ecologists/ECIA Files/Data/Bird and Bat Group/Bird_Bat_data.csv")
View(Bird_Bat_data)

bird_data <- Bird_Bat_data %>%   # Change Bird_Bat_data to your loaded dataset's name if different
  filter(str_trim(class) == "Aves",
         occurrenceStatus == 1,
         !is.na(eventID),
         !eventID %in% c("", "NA", "N/A"),
         !is.na(scientificName),
         !str_trim(scientificName) %in% c("", "NA", "N/A")) %>%
  mutate(
    Slope = case_when(
      str_starts(eventID, "NS-") ~ "North slope",
      str_starts(eventID, "SS-") ~ "South slope",
      TRUE ~ NA_character_
    ),
    scientificName = str_trim(scientificName),
    scientificName = case_when(
      scientificName %in% c("Fringillia coelebs", "Fingillia coelebs", "Fingilla coelebs") ~ "Fringilla coelebs",
      scientificName == "Certhia familaris" ~ "Certhia familiaris",
      scientificName == "Tachybatus ruficollis" ~ "Tachybaptus ruficollis",
      scientificName == "Turdus illiacus" ~ "Turdus iliacus",
      scientificName == "Phyloscopus inornatus" ~ "Phylloscopus inornatus",
      scientificName %in% c("Corvus modedula", "Corvus monedula") ~ "Coloeus monedula",
      scientificName %in% c("Corvus corone/corvus cornix", "Corvus corone", "Corvus cornix") ~ "Corvus corone/cornix",
      TRUE ~ scientificName
    )
  ) %>%
  filter(!is.na(Slope))

# North slope presence/absence matrix
north_pa <- bird_data %>%
  filter(Slope == "North slope") %>%
  select(Slope, eventID, scientificName) %>%
  distinct() %>%                            # Removes duplicates
  mutate(Presence = 1) %>%
  pivot_wider(names_from = scientificName,
              values_from = Presence, 
              values_fill = 0) %>% 
  select(-Slope, -eventID)

head(north_pa)
accum_north <- specaccum(north_pa, method = "random")
accum_north

# South slope presence/absence matrix
south_pa <- bird_data %>%
  filter(Slope == "South slope") %>%
  select(Slope, eventID, scientificName) %>%
  distinct() %>%                            # Removes duplicates
  mutate(Presence = 1) %>%
  pivot_wider(names_from = scientificName,
              values_from = Presence, 
              values_fill = 0) %>% 
  select(-Slope, -eventID)

head(south_pa)
accum_south <- specaccum(south_pa, method = "random")
accum_south

# Plot South slope first (14 events, so x-axis fits both), then overlay North slope
plot(accum_south, 
     ci.type = "polygon", 
     ci.col = adjustcolor("lightpink", alpha.f = 0.5), # Semi-transparent lightpink
     col = "red",
     lwd = 2,
     ylim = c(0, 40),                                  # Fits all bird species + CI polygon
     main = "Bird Species Accumulation Curve",
     xlab = "Sampling Events", 
     ylab = "Species Richness")

plot(accum_north, 
     add = TRUE,                                       # Adds North slope to the same plot
     ci.type = "polygon", 
     ci.col = adjustcolor("lightblue", alpha.f = 0.5), # Semi-transparent lightblue
     col = "blue",
     lwd = 2)

# Add a legend to distinguish the two slopes (identical to mammal plot)
legend("bottomright", 
       legend = c("North slope", "South slope"),
       col = c("blue", "red"), 
       lwd = 2, 
       bty = "n")
#############

# Clean the family column and count unique species (Richness) per family on each slope
family_richness <- bird_data %>%
  mutate(
    family = str_trim(family),
    # Fix the one row where Jackdaw was mislabelled as Paridae instead of Corvidae
    family = if_else(scientificName == "Coloeus monedula", "Corvidae", family)
  ) %>%
  distinct(Slope, family, scientificName) %>%        # Unique species per slope & family
  count(family, Slope, name = "Species_Richness") %>%
  complete(family, Slope, fill = list(Species_Richness = 0)) # Fill 0s where absent

# Plot Species Richness by Family (ordered from richest family to smallest)
ggplot(family_richness, 
       aes(x = reorder(family, -Species_Richness, sum), 
           y = Species_Richness, 
           fill = Slope, 
           color = Slope)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7, linewidth = 0.5) +
  scale_fill_manual(values = c("North slope" = "lightblue", "South slope" = "lightpink")) +
  scale_color_manual(values = c("North slope" = "blue", "South slope" = "red")) +
  scale_y_continuous(
    breaks = 0:6, 
    expand = expansion(mult = c(0, 0.08))
  ) +
  labs(
    title = "Bird Species Richness",
    x = "Bird Family",
    y = "Species Richness",
    fill = "Slope",
    color = "Slope"
  ) +
  theme_classic() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "top"
  )



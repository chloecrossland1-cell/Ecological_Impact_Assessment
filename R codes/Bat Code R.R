#Bat R code

rm(list=ls())

library(readr)
Bird_Bat_data <- read_csv("~/Desktop/Professional Skills for Ecologists/ECIA Files/Data/Bird and Bat Group/Bird_Bat_data.csv")
View(Bird_Bat_data)

########### species accumulation graph
bat_data <- Bird_Bat_data %>%   # Change Bird_Bat_data to your loaded dataset's name if different
  filter(str_trim(class) == "Mammalia",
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
      scientificName == "Pipistellus pipistrellus" ~ "Pipistrellus pipistrellus",
      scientificName == "Myotis natterei" ~ "Myotis nattereri",
      scientificName %in% c("Plectous auritus", "Plectos auritus") ~ "Plecotus auritus",
      scientificName %in% c("Plectous austriacus", "Pleoctus austriacus") ~ "Plecotus austriacus",
      TRUE ~ scientificName
    )
  ) %>%
  filter(!is.na(Slope))

# North slope presence/absence matrix
bat_north_pa <- bat_data %>%
  filter(Slope == "North slope") %>%
  select(Slope, eventID, scientificName) %>%
  distinct() %>%                            # Removes duplicates
  mutate(Presence = 1) %>%
  pivot_wider(names_from = scientificName,
              values_from = Presence, 
              values_fill = 0) %>% 
  select(-Slope, -eventID)

head(bat_north_pa)
accum_bat_north <- specaccum(bat_north_pa, method = "random")
accum_bat_north

# South slope presence/absence matrix
bat_south_pa <- bat_data %>%
  filter(Slope == "South slope") %>%
  select(Slope, eventID, scientificName) %>%
  distinct() %>%                            # Removes duplicates
  mutate(Presence = 1) %>%
  pivot_wider(names_from = scientificName,
              values_from = Presence, 
              values_fill = 0) %>% 
  select(-Slope, -eventID)

head(bat_south_pa)
accum_bat_south <- specaccum(bat_south_pa, method = "random")
accum_bat_south

# Plot North and South slopes (both have 11 events)
plot(accum_bat_north, 
     ci.type = "polygon", 
     ci.col = adjustcolor("lightblue", alpha.f = 0.5), # Semi-transparent lightblue
     col = "blue",
     lwd = 2,
     ylim = c(0, 20),                                  # Fits all 15 bat species + CI polygon
     main = "Bat Species Accumulation Curve",
     xlab = "Sampling Events", 
     ylab = "Species Richness")

plot(accum_bat_south, 
     add = TRUE,                                       # Adds South slope to the same plot
     ci.type = "polygon", 
     ci.col = adjustcolor("lightpink", alpha.f = 0.5), # Semi-transparent lightpink
     col = "red",
     lwd = 2)

# Add a legend to distinguish the two slopes
legend("bottomright", 
       legend = c("North slope", "South slope"),
       col = c("blue", "red"), 
       lwd = 2, 
       bty = "n")

#############Species richness and detections

# Extract Bat Genus and count unique species (Richness) per genus on each slope
bat_genus_richness <- bat_data %>%
  mutate(genus = word(scientificName, 1)) %>%          # Extracts first word (Genus)
  distinct(Slope, genus, scientificName) %>%           # Unique species per slope & genus
  count(genus, Slope, name = "Species_Richness") %>%
  complete(genus, Slope, fill = list(Species_Richness = 0)) # Fill 0s where absent

# Plot Bat Species Richness by Genus (ordered from richest genus to smallest)
ggplot(bat_genus_richness, 
       aes(x = reorder(genus, -Species_Richness, sum), 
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
    title = "Bat Species Richness",
    x = "Bat Genus",
    y = "Species Richness",
    fill = "Slope",
    color = "Slope"
  ) +
  theme_classic() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, face = "italic", size = 10),
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "top"
  )

#Inverts Terrestrial R Code

rm(list=ls())

library(readr)
Insect_data <- read_csv("~/Desktop/Professional Skills for Ecologists/ECIA Files/Data/Insect (Non-Aquatic Invertebrate Group)/Insect_data.csv")
View(Insect_data)

library(tidyverse)
library(vegan)

#######Accumulation codes

# Clean insect data (assuming you loaded Insect_data.csv as Insect_data)
insect_data <- Insect_data %>%   # Change Insect_data to your loaded dataset's name if different
  mutate(eventID = na_if(str_squish(eventID), "")) %>%
  fill(eventID, .direction = "down") %>%               # Fills blank eventID rows downwards
  filter(str_to_lower(str_squish(occurrenceStatus)) == "present",
         !is.na(eventID),
         !is.na(scientificName),
         !str_squish(scientificName) %in% c("", "NA", "N/A")) %>%
  
  mutate(
    Slope = case_when(
      str_starts(eventID, "NS-") ~ "North slope",
      str_starts(eventID, "SS-") ~ "South slope",
      TRUE ~ NA_character_
    ),
    scientificName = str_squish(scientificName),       # Removes trailing & non-breaking spaces
    scientificName = case_when(
      scientificName == "Aranae"    ~ "Araneae",
      scientificName == "Luctridae" ~ "Leuctridae",
      TRUE ~ scientificName
    )
  ) %>%
  filter(!is.na(Slope))

# North slope presence/absence matrix (37 events)
insect_north_pa <- insect_data %>%
  filter(Slope == "North slope") %>%
  select(Slope, eventID, scientificName) %>%
  distinct() %>%                                       # Removes duplicates
  mutate(Presence = 1) %>%
  pivot_wider(names_from = scientificName,
              values_from = Presence, 
              values_fill = 0) %>% 
  select(-Slope, -eventID)

head(insect_north_pa)
accum_insect_north <- specaccum(insect_north_pa, method = "random")
accum_insect_north

# South slope presence/absence matrix (39 events)
insect_south_pa <- insect_data %>%
  filter(Slope == "South slope") %>%
  select(Slope, eventID, scientificName) %>%
  distinct() %>%                                       # Removes duplicates
  mutate(Presence = 1) %>%
  pivot_wider(names_from = scientificName,
              values_from = Presence, 
              values_fill = 0) %>% 
  select(-Slope, -eventID)

head(insect_south_pa)
accum_insect_south <- specaccum(insect_south_pa, method = "random")
accum_insect_south

# Plot South slope first (39 events, so x-axis fits both), then overlay North slope (37 events)
plot(accum_insect_south, 
     ci.type = "polygon", 
     ci.col = adjustcolor("lightpink", alpha.f = 0.5), # Semi-transparent lightpink
     col = "red",
     lwd = 2,
     ylim = c(0, 70),                                  # Fits all 56 North taxa + CI polygon
     main = "Invertebrate Species Accumulation Curve",
     xlab = "Sampling Events", 
     ylab = "Taxonomic Richness")

plot(accum_insect_north, 
     add = TRUE,                                       # Adds North slope to the same plot
     ci.type = "polygon", 
     ci.col = adjustcolor("lightblue", alpha.f = 0.5), # Semi-transparent lightblue
     col = "blue",
     lwd = 2)

# Add a legend to distinguish the two slopes
legend(x = 20, y = 15, 
       legend = c("North slope", "South slope"),
       col = c("blue", "red"), 
       lwd = 2, 
       bty = "n")

#################
#clean up data and typos
order_data <- Insect_data %>%
  # Clean any hidden spaces in occurrenceID and scientificName
  mutate(
    occurrenceID = str_squish(occurrenceID),
    scientificName = str_squish(scientificName),
    
    # Identify North (NS) vs South (SS) and Moth Trap (MT) vs Sweep Net (SN) from occurrenceID
    Slope = case_when(
      str_starts(occurrenceID, "NS") ~ "North Slope (NS)",
      str_starts(occurrenceID, "SS") ~ "South Slope (SS)"
    ),
    Method = case_when(
      str_detect(occurrenceID, "MT") ~ "Moth Trap (MT)",
      str_detect(occurrenceID, "SN") ~ "Sweep Net (SN)"
    ),
    
    # Assign every species, genus, family, and order in the dataset to its Order
    Order = case_when(
      scientificName == "Ixodida" ~ "Ixodida (Ticks)",
      scientificName %in% c("Araneae", "Aranae") ~ "Araneae (Spiders)",
      scientificName %in% c("Opiliones", "Odiellus spinosus", "Paroligolophus agrestis") ~ "Opiliones (Harvestmen)",
      scientificName == "Tetranychidae" ~ "Trombidiformes (Mites)",
      scientificName == "Arachnida" ~ "Arachnida (Unidentified)",
      scientificName == "Collembola" ~ "Collembola (Springtails)",
      scientificName %in% c(
        "Diptera", "Tipulidae", "Limoniidae", "Pedicia rivosa", "Scatopse notata",
        "Psychodidae", "Culicidae", "Mesembrina meridiana", "Sepsis", "Sepsidae",
        "Syrphidae", "Chironomidae"
      ) ~ "Diptera (Flies)",
      scientificName %in% c(
        "Hemiptera", "Cicadellidae", "Miridae", "Delphacidae", "Aphididae",
        "Stygnocoris sabulosus", "Nabis ericetorum", "Orthotylus ericetorum",
        "Neophilaenus", "Acanthosoma haemorrhoidale", "Euceraphis betulae", "Aphrophora alni"
      ) ~ "Hemiptera (True Bugs)",
      scientificName %in% c(
        "Lepidoptera", "Athetis hospes", "Celypha lacunana", "Phiaris palustrana",
        "Anchoscelis lunosa", "Phlogophora meticulosa", "Noctua pronuba",
        "Eugnorisma glareosa", "Aporophyla nigra", "Gortyna flavago",
        "Xestia xanthographa", "Colostygia pectinataria", "Rivula sericealis",
        "Chloroclysta siterata", "Xestia c-nigrum", "Denticucullus pygmina",
        "Ennomos alniaria", "Photedes minima", "Noctua comes",
        "Dysstroma truncata truncata", "Agonopterix yeatiana", "Acleris aspersana",
        "Gymnoscelis rufifasciata", "Xestia agathina", "Eupithecia centaureata",
        "Macrothylacia rubi"
      ) ~ "Lepidoptera (Moths)",
      scientificName %in% c(
        "Coleoptera", "Halyzia sedecimguttata", "Nicrophorus investigator",
        "Lochmaea suturalis", "Chrysomelidae alticini", "Staphylinidae"
      ) ~ "Coleoptera (Beetles)",
      scientificName %in% c(
        "Hymenoptera", "Athalia rosae", "Netelia", "Formicidae", "Gelis", "Braconidae"
      ) ~ "Hymenoptera (Wasps/Ants/Sawflies)",
      scientificName %in% c("Psocodea", "Valenzuela burmeisteri") ~ "Psocodea (Barklice)",
      scientificName == "Forficula auricularia" ~ "Dermaptera (Earwigs)",
      scientificName == "Trichoptera" ~ "Trichoptera (Caddisflies)",
      scientificName == "Luctridae" ~ "Plecoptera (Stoneflies)",
      scientificName == "Neuroptera" ~ "Neuroptera (Lacewings)",
      TRUE ~ NA_character_
    )
  ) %>%
  # Keep all present organisms (excludes only the 0-count "absent" row SS-INS-SN-159-W6-1)
  filter(organismQuantity > 0, !is.na(Order))

###########total order richness
order_richness <- order_data %>%
  group_by(Slope, Method) %>%
  summarise(Total_Orders = n_distinct(Order), .groups = "drop")

ggplot(order_richness, aes(x = Method, y = Total_Orders, fill = Slope)) +
  geom_col(position = position_dodge(width = 0.6), width = 0.6, colour = "black") +
  geom_text(
    aes(label = Total_Orders),
    position = position_dodge(width = 0.6),
    vjust = -0.5,
    fontface = "bold"
  ) +
  scale_fill_manual(values = c("North Slope (NS)" = "blue", "South Slope (SS)" = "red")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15)), breaks = seq(0, 16, by = 2)) +
  labs(
    title = "Total Order Richness by Slope and Sampling Method",
    x = "Sampling Method",
    y = "Number of Distinct Orders",
    fill = "Site"
  ) +
  theme_minimal(base_size = 12)

############################total order abundance
# Summarise abundance per Order for each Slope and Method
order_abundance <- order_data %>%
  group_by(Slope, Method, Order) %>%
  summarise(Abundance = sum(organismQuantity, na.rm = TRUE), .groups = "drop")

# Calculate overall totals to print at the top of each stacked bar
bar_totals <- order_abundance %>%
  group_by(Slope, Method) %>%
  summarise(Total_Individuals = sum(Abundance), .groups = "drop")

ggplot(order_abundance, aes(x = Slope, y = Abundance, fill = Order)) +
  geom_col(width = 0.6, colour = "black", linewidth = 0.2) +
  geom_text(
    data = bar_totals,
    aes(x = Slope, y = Total_Individuals, label = Total_Individuals, fill = NULL),
    vjust = -0.5,
    fontface = "bold"
  ) +
  facet_wrap(~Method, scales = "free_y") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Total Invertebrate Abundance by Order",
    subtitle = "Comparing North Slope (NS) and South Slope (SS) across Moth Traps and Sweep Nets",
    x = NULL,
    y = "Total Number of Individuals",
    fill = "Taxonomic Order"
  ) +
  theme_bw(base_size = 12) +
  theme(
    strip.background = element_rect(fill = "grey92"),
    strip.text = element_text(face = "bold")
  )

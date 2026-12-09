
library(tidytuesdayR)
library(devtools)
library(tidyverse)
library(stringr)
library(NPSpecies)
library(RColorBrewer)
library(plotly)
library(tibble)
#read in data
nps_species_data <- NPSpecies::species

##cleaning species lists. Filtering to just national parks, removing just Genus,
#removing subspecies, removing not in park, removing old taxa

park_species_clean <- nps_species_data %>% 
  filter(str_detect(ParkName, "National Park"),
         !str_detect(ParkName, "Parkway"),
         !str_detect(ParkName, "Performing"),
         str_count(SciName, boundary("word")) == 2,
  ) %>% 
  mutate(occurence = as.factor(Occurrence),
         category = as.factor(CategoryName),
         TaxonRecordStatus = as.factor(TaxonRecordStatus)) %>% 
  filter(occurence == "Present",
         TaxonRecordStatus == "Active") %>% 
  select(ParkCode, ParkName, category, SciName) %>%
  distinct()

#making the numeric matrix I pass to the heatmap
heatmap_input <- park_species_clean %>% 
  count(ParkName, category) %>% 
  pivot_wider(names_from = category,
              values_from = n,
              values_fill = 0) %>% 
  column_to_rownames(var = "ParkName")

heatmap_input <- as.matrix(heatmap_input)

#cleaning up names for the axis
rownames(heatmap_input) <- str_remove(rownames(heatmap_input), 
                                      "National Park")
rownames(heatmap_input) <- str_remove(rownames(heatmap_input),
                                      "and Preserve")
rownames(heatmap_input) <- str_remove(rownames(heatmap_input),
                                      " s$")
rownames(heatmap_input) <- str_remove(rownames(heatmap_input),
                                      " of (?=American Samoa)")

#reordering the axes
species_totals <- colSums(heatmap_input)
heatmap_input <- heatmap_input[, order(species_totals, decreasing = TRUE)]
park_total <- rowSums(heatmap_input)
heatmap_input <- heatmap_input[order(park_total, decreasing = TRUE), ]

#plot
plot_ly(x = colnames(heatmap_input),
        y = rownames(heatmap_input), 
        z = log1p(heatmap_input),
        type = "heatmap",
        colors = "Greens") %>% 
  layout(margin = list(l=120),
         yaxis = list(autorange = "reversed"),
         title = "Log Species Counts in National Parks",
         xaxis = list(title = "NPS Species List Categories)"),
         yaxis = list(title = "National Parks (2024)"))


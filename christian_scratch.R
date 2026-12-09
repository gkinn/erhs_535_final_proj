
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
rownames(heatmap_input) <- str_remove(rownames(heatmap_input), "National Park")
rownames(heatmap_input) <- str_remove(rownames(heatmap_input), "and Preserve")
rownames(heatmap_input) <- str_remove(rownames(heatmap_input), " s$")
rownames(heatmap_input) <- str_remove(rownames(heatmap_input), " of (?=American Samoa)")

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
         title = "Heatmap of log species counts in national parks",
         xaxis = list(title = "Official National Parks (2024)"),
         yaxis = list(title = "NPS Species Categories"))



#shorten the data frame to just what I'm using here
short_species_data <- nps_species_data %>% 
  select(-Synonyms) %>% 
  filter(str_detect(ParkName, "National Park$"))
 
short_species_data %>% 
  group_by(ParkCode) %>% 
  n_groups()
#
missing_insect_inventories <- nps_species_data %>% 
  mutate(category = as.factor(CategoryName)) %>% 
  group_by(ParkCode) %>% 
  summarise(InsectSpecies = sum(category == "Insect"))

#how many parks don't have any insect data, and which
missing_insect_inventories %>% 
  count(InsectSpecies > 0)
print(missing_inventories, n = 65)

#how many insect species are claimed by NPS 
insect_species <- nps_species_data %>% 
  filter(CategoryName == "Insect")





#popup shows species by type as a simple barchart

nps_species_data %>% 
  select(ParkCode, ParkName, CategoryName, SciName) %>% 
  group_by(ParkCode, CategoryName) %>% 
  summarise(total_species)


#heatmap data
heat_data <- 
  
  short_1 <- short_species_data %>% 
  select(ParkName, CategoryName, SciName)

short_distinct <- short_species %>% 
  select(ParkName, CategoryName, SciName) %>% 
  distinct()
  distinct()
  short_distinct <- mutate(CategoryName = as.factor(CategoryName)) %>% 
  count(ParkName, CategoryName) %>% 
  pivot_wider(names_from = CategoryName,
              values_from = n,
              values_fill = 0)

  
  short_doubles <- short_distinct %>% 
    group_by(ParkName, CategoryName, SciName) %>% 
    count()
  short_doubles %>% 
    filter(is.na(ParkName))
summary(short_doubles$n)


#filter so it's only genus species
short_species <- short_species_data %>% 
  filter(str_count(SciName, boundary("word")) == 2)
library(tibble)
heat_data <- column_to_rownames(short_distinct, var = "ParkName")
heat_data <- as.matrix(heat_data)  
heatmap(heat_data, Colv = NA, Rowv = NA)  


##cleaning species lists, clean, processed. Filtering to just national parks, 
#removing duplicates, removing just Genus, removing subspecies, removing not in park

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


heatmap_input <- park_species_clean %>% 
  count(ParkName, category) %>% 
  pivot_wider(names_from = category,
              values_from = n,
              values_fill = 0) %>% 
  column_to_rownames(var = "ParkName")



library(RColorBrewer)
library(plotly)
pal <- brewer.pal(9, "BuGn")

heatmap_input <- as.matrix(heatmap_input)
heat_log <- log1p(heatmap_input)
rownames(heatmap_input) <- str_remove(rownames(heat_log), "National Park")
rownames(heatmap_input) <- str_remove(rownames(heat_log), "and Preserve")
rownames(heatmap_input) <- str_remove(rownames(heat_log), " s$")
rownames(heatmap_input) <- str_remove(rownames(heat_log), " of (?=American Samoa)")

species_totals <- colSums(heatmap_input)
heatmap_input <- heatmap_input[, order(species_totals, decreasing = TRUE)]
park_total <- rowSums(heatmap_input)
heatmap_input <- heatmap_input[order(park_total, decreasing = TRUE), ]

plot_ly(x = colnames(heatmap_input),
        y = rownames(heatmap_input), 
        z = log1p(heatmap_input),
        type = "heatmap",
        colors = "Greens") %>% 
  layout(margin = list(l=120),
         yaxis = list(autorange = "reversed"),
         title = "Heatmap of log species counts in national parks",
         xaxis = list(title = "Official National Parks (2024)"),
         yaxis = list(title = "NPS Species Categories"))



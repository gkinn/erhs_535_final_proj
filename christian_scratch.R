
library(tidytuesdayR)

library(devtools)
devtools::install_github("frankiethull/NPSpecies")
library(tidyverse)
library(stringr)
nps_species_data <- NPSpecies::species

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

library(datasets)
as.matrix(mtcars)
head(mtcars)
cars <- mtcars

##cleaning species lists, clean, processed. Filtering to just national parks, 
#removing duplicates, removing just Genus, removing subspecie, removing not in park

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

#need to exclude parkway and wolf trap

heatmap_input <- park_species_clean %>% 
  count(ParkName, category) %>% 
  pivot_wider(names_from = category,
              values_from = n,
              values_fill = 0) %>% 
  column_to_rownames(var = "ParkName")



library(RColorBrewer)
library(plotly)
pal <- brewer.pal(9, "BuGn")
heatmap_input %>% 
  as.matrix() %>% 
  heatmap(col = pal)

plot_ly(x = colnames(heatmap_input), y = rownames(heatmap_input), z = heatmap_input, type = "heatmap") %>% 
  layout(margin = list(l=120))

library(ggplot2)
ggheat_data <- park_species_clean %>% 
  count(ParkName, category)
library(viridis)

ggplot(ggheat_data, aes(ParkName, category, fill = n)) +
  geom_tile() +
  scale_fill_viridis()

install.packages("tidytuesdayR")
library(tidytuesdayR)
install.packages("devtools")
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
library(DT)


nps_species_data

install.packages("rinat")
library(rinat)


park_obs <- get_inat_obs(
  place_id = 49676,         
  quality = "research",     
  geo = TRUE,
  maxresults = 10000
)



#popup shows species by type as a simple barchart

nps_species_data %>% 
  select(ParkCode, ParkName, CategoryName, SciName) %>% 
  group_by(ParkCode, CategoryName) %>% 
  summarise(total_species)

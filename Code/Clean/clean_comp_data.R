#### Clean data for mip comparrison model analysis ###########################


# import libraries --------------------------------------------------------
library(tidyverse)
library(readxl)


# Import data -------------------------------------------------------------
raw_data_dams <- readxl::read_xlsx("Data/Raw_data/comp_data_dams.xlsx")
raw_comp_parasitemia <- readxl::read_xlsx("Data/Raw_data/comp_parasitemia.xlsx")
raw_data_fetus <- readxl::read_xlsx("Data/Raw_data/comp_data_fetus.xlsx")

# Data related to inf and non-inf dams ------------------------------------

dplyr::glimpse(raw_data_dams)

# control group doesn't have parasitemia
# padronize variables to lowercase
# b6 ntac should be the reference level for analysis
# the term "genotype" is the substrain


# comp dams
comp_dams <- raw_data_dams %>% 
  dplyr::mutate(dplyr::across(c(genotype, mice_id), tolower)) %>%
  dplyr::rename(substrain = genotype) %>% 
  dplyr::mutate(substrain = factor(substrain, levels = c("bntac", "bj"))) %>% 
  dplyr::mutate(dplyr::across(c(infection, ptd), as.factor))
  

dplyr::glimpse(comp_dams)

#saveRDS(comp_dams, "Data/Clean_data/comp_dams.rds")


# Parasitemia data for preg and non-preg infected dams --------------------

dplyr::glimpse(raw_comp_parasitemia)

# padronize variables to lowercase
# b6 ntac should be the reference level for analysis
# the term "genotype" is the substrain

comp_parasitemia <- raw_comp_parasitemia %>% 
  dplyr::rename(substrain = genotype) %>% 
  dplyr::mutate(dplyr::across(c(substrain, mice_id), tolower)) %>% 
  dplyr::mutate(
    substrain = dplyr::recode(substrain, "bnt" = "bntac"), 
    substrain = factor(substrain, levels = c("bntac", "bj")),
    preg = as.factor(preg)
    )


dplyr::glimpse(comp_parasitemia)

#saveRDS(comp_parasitemia, "Data/Clean_data/comp_parasitemia.rds")

# data related to fetus and placentas -------------------------------------

# padronize variables to lowercase
# b6 ntac should be the reference level for analysis
# variable fetal_viability should have "yes" as the reference level
# the term "genotype" is the substrain

glimpse(raw_data_fetus)


comp_weights <- raw_data_fetus %>%
  dplyr::rename(substrain = genotype) %>% 
  dplyr::mutate(dplyr::across(c(substrain, mice_id, fetus_id), tolower)) %>% 
  dplyr::mutate(substrain = factor(substrain,levels = c("bntac", "bj"))) %>% 
  dplyr::mutate(fetal_viability = factor(
    fetal_viability, levels = c("yes", "no"))) %>% 
  dplyr::mutate(dplyr::across(c(infection, ptd), as.factor)) 
  

dplyr::glimpse(comp_weights)  

#saveRDS(comp_weights, "Data/Clean_data/comp_weights.rds")

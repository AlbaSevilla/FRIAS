shah_and_reshi_2014_Download_and_Depurate <- function(){
  #Depurate
  dataset <- read_excel("InputFiles/originaldatabase_shah_and_reshi_2014.xlsx")
  species_names <- dataset$Especies
  accepted_names <- name_backbone_checklist(species_names)$canonicalName
  dataset <- check_habitat(accepted_names, dataset)
  dataset <- dataset %>% filter(grepl("FRESHWATER", Habitat))
  dataset$Invaded_Country <- "India"

  #Save
  write.xlsx(dataset, "InputFiles/freshwatersubset_shah_and_reshi_2014.xlsx")
}

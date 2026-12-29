cabi_Download_and_Depurate <- function() {
  #Depurate
  data <- read.csv("InputFiles/originaldatabase_cabi.csv",sep=",")
  selected_columns <- c("Preferred.scientific.name","Kingdom", "Order", "Family","Phylum","Class","Habitat","Pathways", "Datasheet.URL....")
  data_subset_cabi <- data[, selected_columns]
  names(data_subset_cabi)[names(data_subset_cabi) == "Preferred.scientific.name"] <- "PreferredScientificName"
  data_subset_cabi$column1 <- gsub(";", "", data_subset_cabi$Datasheet.URL....)
  cabi_noduplicates <- data_subset_cabi %>%
    dplyr::group_by(PreferredScientificName) %>%
    dplyr::summarise(across(everything(), ~ {
      text <- as.character(.)
      vals <- unlist(str_split(text, "[,;|]+|\\s{2,}"))
      vals <- str_trim(vals)
      vals <- vals[vals != ""]
      vals <- unique(vals)
      paste(vals, collapse = ", ")
    }), .groups = "drop")
  cabi_noduplicates$Habitat <- "Freshwater"
  cabi_noduplicates <- cabi_noduplicates %>%
    select(-column1)
  names(cabi_noduplicates)[names(cabi_noduplicates) == "Datasheet.URL...."] <- "Url_Specie"
  cabi_noduplicates$Url_Specie <- gsub("^https://doi\\.org/", "https://www.cabidigitallibrary.org/doi/", cabi_noduplicates$Url_Specie)
  names <- cabi_noduplicates$PreferredScientificName
  cabi_noduplicates$AcceptedNameGBIF <- name_backbone_checklist(names)$canonicalName

  #Save
  write.xlsx(cabi_noduplicates, "./InputFiles/freshwatersubset_cabi.xlsx")
}

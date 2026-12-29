MergeDatasets <- function(FileInfo, OutputFiles = TRUE) {
  # Prepare Files
  intermediate_path <- "OutputFiles/Intermediate"
  data_Files <- list.files(path = intermediate_path, pattern = "^step1_prepared.*\\.csv$", full.names = TRUE)
  db_names <- sub("^.*step1_prepared_(.*)\\.csv$", "\\1", data_Files)


  # Merging Files (Unprocessed)
  cat("Merging databases - Unprocessed version\n")
  alldat <- NULL
  for (i in seq_along(db_names)) {
    cat("Loading: ", db_names[i], "\n")
    dat <- suppressMessages(
      read_csv2(
        data_Files[i],
        show_col_types = FALSE,
        col_types = cols(.default = col_character())
      )
    )
    issues <- problems(dat)
    if (nrow(issues) > 0) {
      cat("\nProblems detected in ", db_names[i], ":\n")
      print(issues %>% select(row, col, actual, expected))
    }
    if (is.null(alldat)) {
      alldat <- dat
    } else {
      alldat <- bind_rows(alldat, dat)
    }
  }
  write_xlsx(alldat, "OutputFiles/Intermediate/step2_Unprocessed_masterlist.xlsx")
  write_csv(alldat, "OutputFiles/Intermediate/step2_Unprocessed_masterlist.csv")


  # Merging  Files
  cat("Merging databases \n")
  alldat <- NULL
  for (i in seq_along(db_names)) {
    cat("Processing database: ", db_names[i], "\n")
    dat <- suppressMessages(read_csv2(data_Files[i], show_col_types = FALSE))
    issues <- problems(dat)
    if (nrow(issues) > 0) {
      cat("\nProblems detected in ", db_names[i], ":\n")
      print(issues %>% select(row, col, actual, expected))
    }
    dat <- dat %>%
      mutate(
        Impact = tolower(str_trim(Impact)),
        Impact = gsub("[-_/]", "", Impact)
      )
    dat$OriginalNameDB[dat$OriginalNameDB == "" | is.na(dat$OriginalNameDB)] <-
      dat$AcceptedNameGBIF[dat$OriginalNameDB == "" | is.na(dat$OriginalNameDB)]
    if (is.null(alldat)) {
      alldat <- dat
    } else {
      alldat <- merge(alldat, dat, by = "OriginalNameDB", all = TRUE)
      while (any(grepl("\\.y$", names(alldat)))) {
        dupl_base <- sub("\\.y$", "", grep("\\.y$", names(alldat), value = TRUE))
        for (col in dupl_base) {
          col_x <- paste0(col, ".x")
          col_y <- paste0(col, ".y")
          if (col == "eventDate") {
            alldat[[col]] <- apply(alldat[, c(col_x, col_y)], 1, function(x) {
              x <- as.numeric(x)
              if (all(is.na(x))) NA else min(x, na.rm = TRUE)
            })
          } else {
            alldat[[col]] <- paste(alldat[[col_x]], alldat[[col_y]], sep = "; ")
            if (!col %in% c("Source_Data")) {
              alldat[[col]] <- gsub("NA; ", "", alldat[[col]])
              alldat[[col]] <- gsub("; NA", "", alldat[[col]])
            }
          }
          alldat[[col]] <- gsub(",", ";", alldat[[col]])
          alldat[[col]] <- trimws(alldat[[col]])
        }
        alldat <- alldat[, !grepl("\\.x$|\\.y$", names(alldat))]
      }
    }
  }

  #Remove duplicates.
  alldat <- alldat %>%
    mutate(
      AcceptedNameGBIF = sapply(strsplit(as.character(AcceptedNameGBIF), ";"), `[`, 1),
      ID_GBIF = sapply(strsplit(as.character(ID_GBIF), ";"), `[`, 1)
    )

  #Replaced ‘NA’ or ‘’ with NA in all columns except Source_Data
  cols <- setdiff(names(alldat), "Source_Data")
  alldat[cols] <- lapply(alldat[cols], function(x) {
    x[x == "" | x == "NA"] <- NA
    x
  })
  #Replace , to ;
  alldat[] <- lapply(alldat, function(x) gsub(",", ";", x))


  cat("Processing oldest dates \n")
  alldat$EarliestReport <- sapply(alldat$ReportYear, function(x) {
    if (is.na(x) || x == "") return(NA)
    parts <- unlist(strsplit(x, "[,;]"))
    parts <- trimws(parts)
    years <- suppressWarnings(as.numeric(parts))
    years <- years[!is.na(years)]
    if (length(years) == 0) return(NA)
    min(years)
  })


  cat("Cleaning duplicate values within cells \n")
  alldat <- alldat %>%
    mutate(
      across(where(is.character), ~ {
        x <- na_if(.x, "")
        x <- na_if(x, "NA")
        sapply(x, function(cell) {
          if (is.na(cell)) return(NA)
          block <- unlist(strsplit(cell, "\\s*[,;]\\s*"))
          paste(unique(block), collapse = "; ")
        })
      })
    )

  cat("Grouping by AcceptedNameGBIF and collapsing columns \n")
  collapse_by_AcceptedNameGBIF <- function(dataset, key_col = "AcceptedNameGBIF", sep = ";") {
    if (!(key_col %in% names(dataset))) {
      stop(paste("The column", key_col, "does not exist in the dataset"))
    }
    dataset_with_value <- dataset[!is.na(dataset[[key_col]]) & trimws(dataset[[key_col]]) != "", ]
    dataset_without_value <- dataset[is.na(dataset[[key_col]]) | trimws(dataset[[key_col]]) == "", ]
    groups <- split(dataset_with_value, dataset_with_value[[key_col]])
    collapsed_result <- lapply(groups, function(group) {
      lapply(group, function(col) {
        elements <- unlist(strsplit(as.character(col), paste0("\\s*", sep, "\\s*")))
        elements <- unique(trimws(elements[elements != "" & elements != "NA"]))
        paste(elements, collapse = sep)
      })
    })
    dataset_collapsed <- as.data.frame(do.call(rbind, collapsed_result), stringsAsFactors = FALSE)
    final_result <- rbind(dataset_collapsed, dataset_without_value)
    rownames(final_result) <- NULL
    return(final_result)
  }

  alldat_withoutNA <- alldat[!(is.na(alldat$AcceptedNameGBIF) | alldat$AcceptedNameGBIF == "" |
                                 is.na(alldat$ID_GBIF) | alldat$ID_GBIF == ""), ]
  alldat_withNA <- alldat[(is.na(alldat$AcceptedNameGBIF) | alldat$AcceptedNameGBIF == "" |
                             is.na(alldat$ID_GBIF) | alldat$ID_GBIF == ""), ]
  alldat_final <- collapse_by_AcceptedNameGBIF(alldat)

  # Replace "" and "NA" with actual NA in all columns except "Source_Data"
  cols <- setdiff(names(alldat_final), "Source_Data")
  alldat_final[cols] <- lapply(alldat_final[cols], function(x) {
    x[x == "" | x == "NA"] <- NA
    x
  })
  convert_character <- function(alldat_final) {
    for (i in seq_along(alldat_final)) {
      if (is.list(alldat_final[[i]])) {
        alldat_final[[i]] <- sapply(alldat_final[[i]], function(x) paste(unlist(x), collapse = ", "))
      } else if (is.factor(alldat_final[[i]])) {
        alldat_final[[i]] <- as.character(alldat_final[[i]])
      }
    }
    return(alldat_final)
  }
  alldat_final <- convert_character(alldat_final)
  alldat_final <- rbind(alldat_final, alldat_withNA)


  #Cleaned dataset
  masterlist <- alldat_final
  cols_to_clean <- setdiff(names(masterlist), "Source_Data")
  masterlist[] <- lapply(masterlist, function(col) {
    if (is.character(col)) {
      sapply(col, function(cell) {
        if (is.na(cell)) return(NA)  # Keep NAs
        cell <- gsub("([;,])\\s+", "\\1", cell) #remove spaces between , or ;
        cell[cell == ","] <- ";" #replace , to ;
        elements <- unlist(strsplit(cell, "\\s*[,;]\\s*")) #separate elements by , or ;
        elements <- unique(elements[elements != "" & elements != "NA"]) #remove duplicates or missing information
        elements <- sort(elements) #alphabetical order
        cell <- paste(elements, collapse = "; ") #merge elements with ;
        cell <- gsub("\\s*\\([^\\)]*\\)", "", cell) #remove text into ()
        if (cell == "") return(NA) else return(cell) #convert empty line to 'NA'
      })
    } else {
      col
    }
  })
  Step2_masterlist <- rbind(masterlist, alldat_withNA) #Combine with the other dataset

  order_columns <- c("OriginalNameDB","AcceptedNameGBIF","ID_GBIF",
                     "Kingdom","Order","Family","Phylum","Class","FunctionalGroup","Group",
                     "pathway",
                     "NativeRange","RecipientRange","RecipientRangeISO3",
                     "AffectedTaxa","Impact","Mechanisms","Impact_by_Mechanism",
                     "ReportYear","EarliestReport",
                     "Habitat","Source_Data")
  Step2_masterlist <- Step2_masterlist[,order_columns]
  Step2_masterlist <- Step2_masterlist %>%
    filter(!is.na(Source_Data) & Source_Data != "")
  #Remove species with no Recipient Range Information
  Step2_masterlist <- Step2_masterlist %>%
    filter(
      !(
        (is.na(RecipientRange) | RecipientRange == "" | RecipientRange == "NA") &
          (is.na(RecipientRangeISO3) | RecipientRangeISO3 == "" | RecipientRangeISO3 == "NA")
      )
    )
  ###################################### NAS ####################################################
  #We observe that records do not have accepted names and save them in the check file.

  Step2_masterlist_withoutNA <- Step2_masterlist[!(is.na(Step2_masterlist$AcceptedNameGBIF) | Step2_masterlist$AcceptedNameGBIF == "" |
                                                     is.na(Step2_masterlist$ID_GBIF) | Step2_masterlist$ID_GBIF == ""), ]
  Step2_masterlist_withoutNA_OriginalNameDB <- Step2_masterlist[!(is.na(Step2_masterlist$OriginalNameDB) | Step2_masterlist$OriginalNameDB == "" ), ]

  dim(Step2_masterlist_withoutNA_OriginalNameDB)

  Step2_masterlist_withNA <- Step2_masterlist[(is.na(Step2_masterlist$AcceptedNameGBIF) | Step2_masterlist$AcceptedNameGBIF == "" |
                                                 is.na(Step2_masterlist$ID_GBIF) | Step2_masterlist$ID_GBIF == ""), ]

  #################### SAVE RESULTS ###############################
  write.csv(Step2_masterlist, file.path("OutputFiles", "Intermediate", "step2_masterlist.csv"), row.names = FALSE)
  write_xlsx(Step2_masterlist, file.path("OutputFiles", "Intermediate", "step2_masterlist.xlsx"))

  if (nrow(Step2_masterlist_withNA) > 0) {
    write.xlsx(Step2_masterlist_withNA, file.path("OutputFiles", "Check", "NA_AcceptedNameGBIF_ID_GBIF_masterlist.xlsx"))
    write.csv(Step2_masterlist_withNA, file.path("OutputFiles", "Check", "NA_AcceptedNameGBIF_ID_GBIF_masterlist.csv"), row.names = FALSE)
  }
}

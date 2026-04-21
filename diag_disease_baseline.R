
source("merge_and_extract/data_files/function/diag_icd.R")
source("merge_and_extract/data_files/function/diag_20002.R")
source("merge_and_extract/data_files/function/diag_FC.R")

diag_disease_baseline<-function(merged_data = merged_data,
                             trait_final = NULL,
                             icd10_codes1 = NULL,
                             icd9_codes1 = NULL,
                             code_20002s1 = NULL,
                             field_FCs1 = NULL
                             ){
  
  
  print(paste0("Now diagnose for baseline ",trait_final))

  
  icd_trait <- NULL
  
  code_20002s_trait <- NULL
  
  field_FC_trait <- NULL

  if (!is.null(icd10_codes1) | !is.null(icd9_codes1)) {
  
    icd_trait<-paste0("ICD_",trait_final)
    
    
    if (!is.null(icd10_codes1)) {
    
      icd10_codes <-c(strsplit(icd10_codes1, "\n")[[1]])
    
    } else {
      icd10_codes <- NULL
    }
    
    if (!is.null(icd9_codes1)) {
    
      icd9_codes <- c(strsplit(icd9_codes1, "\n")[[1]])
    
    } else {
      icd9_codes <- NULL
    }
    
    merged_data<-diag_icd (merged_data = merged_data,
                           icd_trait = icd_trait,
                           icd10_codes = icd10_codes,
                           icd9_codes = icd9_codes)
  
  }
  

  if (!is.null(code_20002s1)) {
    
    
    code_20002s <- c(strsplit(code_20002s1, "\n")[[1]])
    
    code_20002s_trait <- paste0("Field_20002_",trait_final)
    
    merged_data<-diag_20002_multi(merged_data = merged_data,
                                    code_20002s =code_20002s,
                                    code_20002s_trait = code_20002s_trait)
  
  
  }


  if (!is.null(field_FCs1)) {
    
    
    field_FCs <- c(strsplit(field_FCs1, "\n")[[1]])
    
    field_FC_trait <- paste0("field_FC_",trait_final)
    
    merged_data <- diag_FC_multi (merged_data = merged_data,
                                  field_FCs =field_FCs,
                                  field_FC_trait = field_FC_trait)

    
  }
  
  
  
  if (!is.null(icd_trait) | !is.null(code_20002s_trait) | !is.null(field_FC_trait)) {
    
    trait_to_check <- c()
    
    if (!is.null(icd_trait)) {
      trait_to_check <- c(trait_to_check, icd_trait) 
      print("ICD diag")
      print(table(merged_data[[icd_trait]], useNA = "ifany"))
    }
    if (!is.null(code_20002s_trait)) {
      print("20002 diag")
      print(table(merged_data[[code_20002s_trait]], useNA = "ifany"))
      trait_to_check <- c(trait_to_check, code_20002s_trait)
    }
    
    if (!is.null(field_FC_trait)) {
      print("Field_FC diag")
      print(table(merged_data[[field_FC_trait]], useNA = "ifany"))
      trait_to_check <- c(trait_to_check, field_FC_trait)
    }
    
    
    
    
    merged_data <- merged_data %>%
      mutate(!!trait_final := ifelse(rowSums(select(., all_of(trait_to_check))) > 0, 1, 0))
    
    print(head(merged_data %>% select(eid, all_of(c(trait_final,trait_to_check))), n = 10))
    
    
    print(paste0( "unique value:"))
    print(table(merged_data[[trait_final]], useNA = "ifany"))
    
    data_filter <- subset(merged_data, get(trait_final) > 0)
    
    
    print(paste0( "All diagnosis(TRUE) for ",trait_final,", row = ",nrow(data_filter)))
    
    print(head(data_filter %>% select(eid, all_of(c(trait_final,trait_to_check))), n = 6))
    
    
  }
  
  
  return(merged_data)
  
}
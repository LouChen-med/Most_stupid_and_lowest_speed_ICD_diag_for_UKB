library(parallel)
library(data.table)
library(dplyr)




diag_icd10<-function(ICD10_code111,merged_data = merged_data){
  
  
  
  
  

  merged_data <- merged_data %>%
    mutate(ICD10_position = sapply(strsplit(as.character(p41270), "\\|"), function(x) {
      which(x == ICD10_code111)[1] 
    }))%>%
    mutate(ICD10_position = ifelse(is.na(ICD10_position), 0, ICD10_position))
  

  
 
  
  merged_data <- merged_data %>%
    mutate(ICD10_date = sapply(1:nrow(merged_data), function(i) {
      if (merged_data$ICD10_position[i] > 0) {
        col_name <- paste0("p41280_a", merged_data$ICD10_position[i] - 1)
        merged_data[[col_name]][i]
      } else {
        NA
      }
    })) %>%  
    mutate(ICD10_date = as.IDate(ICD10_date)) 
  
 
  merged_data <- merged_data %>%
    mutate(
      !!paste0("ICD10_",ICD10_code111) := ifelse(
        is.na(ICD10_date), 0,  
        ifelse(ICD10_date <= p53_i0, 1, 0)  
      )
    )
  
  


  merged_data <- merged_data %>%
  
    select(-matches(paste0("ICD10_position_",ICD10_code111)), 
           -matches(paste0("ICD10_date_",ICD10_code111))) %>%
    rename(
      !!paste0("ICD10_position_",ICD10_code111) := ICD10_position,
      !!paste0("ICD10_date_",ICD10_code111) := ICD10_date
    )

  merged_data <- as.data.table(merged_data)
  new_cols <- merged_data[, .(eid, 
                            get(paste0("ICD10_", ICD10_code111)),
                            get(paste0("ICD10_position_", ICD10_code111)),
                            get(paste0("ICD10_date_", ICD10_code111)))]
  
  setnames(new_cols, 
           c("eid", 
             paste0("ICD10_", ICD10_code111),
             paste0("ICD10_position_", ICD10_code111),
             paste0("ICD10_date_", ICD10_code111)))
  return(new_cols)
  
  


  
}



diag_icd9<-function(ICD9_code111,merged_data = merged_data){
  
  

  
 
  merged_data <- merged_data %>%
    mutate(icd9_position = sapply(strsplit(as.character(p41271), "\\|"), function(x) {
      # 查找icd9的位置
      which(x == ICD9_code111)[1] 
    }))%>%
    mutate(icd9_position = ifelse(is.na(icd9_position), 0, icd9_position))
 
  
  merged_data <- merged_data %>%
    mutate(icd9_date = sapply(1:nrow(merged_data), function(i) {
      if (merged_data$icd9_position[i] > 0) {
        col_name <- paste0("p41281_a", merged_data$icd9_position[i] - 1)
        merged_data[[col_name]][i]
      } else {
        NA
      }
    })) %>% 
    mutate(icd9_date = as.IDate(icd9_date)) 
  
  
  merged_data <- merged_data %>%
    mutate(

      !!paste0("ICD9_",ICD9_code111 ) := ifelse(
        is.na(icd9_date), 0, 
        ifelse(icd9_date <= p53_i0, 1, 0)  
      )
    )
  
  
  

  merged_data <- merged_data %>%
 
    select(-matches(paste0("ICD9_position_",ICD9_code111 )), 
           -matches(paste0("ICD9_date_",ICD9_code111 ))) %>%
    rename(
      !!paste0("ICD9_position_",ICD9_code111) := icd9_position,
      !!paste0("ICD9_date_",ICD9_code111) := icd9_date
    )

  
  merged_data <- as.data.table(merged_data)
  
  new_cols <- merged_data[, .(eid, 
                              get(paste0("ICD9_", ICD9_code111)),
                              get(paste0("ICD9_position_", ICD9_code111)),
                              get(paste0("ICD9_date_", ICD9_code111)))]
  
  setnames(new_cols, 
           c("eid", 
             paste0("ICD9_", ICD9_code111),
             paste0("ICD9_position_", ICD9_code111),
             paste0("ICD9_date_", ICD9_code111)))
  return(new_cols)
  
  
  
}



diag_icd<-function(merged_data = merged_data,
                   icd_trait = icd_trait,
                   icd10_codes = NULL,
                   icd9_codes = NULL){
  
  if (!is.null(icd10_codes)) {

    
    total_codes <- length(icd10_codes)
    progress_points <- ceiling(quantile(1:total_codes, seq(0.05, 1, 0.05)))

    
    results_icd10 <- mclapply(seq_along(icd10_codes), function(i) {
      icd10_code <- icd10_codes[i]
      
    
      if (i %in% progress_points) {
        perc <- ifelse(i == total_codes, 100, which(progress_points == i) * 5)
        message(sprintf("[Progress %d%%] Processing ICD10 code: %s", perc, icd10_code))
      }

      
      diag_icd10(ICD10_code111 = icd10_code, merged_data = merged_data)
    }, mc.cores = 20)
    
    
    results_icd10 <- lapply(results_icd10, as.data.table)
    
    
    merged_all_res <- Reduce(function(x, y) {
      merge(x, y, by = "eid", all = TRUE)
    }, results_icd10)
    
    
    non_duplicated_cols <- setdiff(names(merged_all_res), names(merged_data))
    non_duplicated_cols <- c("eid", non_duplicated_cols)
    merged_all_res <- merged_all_res %>%
      select(eid, all_of(non_duplicated_cols))
    
    merged_data <- merge(merged_data,merged_all_res, by = "eid", all.x = TRUE)
    
    

    
    icd10_columns <- paste0("ICD10_",icd10_codes )
    print(paste0( "ICD10 diagnosis for ",icd_trait))
    
    print(head(merged_data %>% select(eid, all_of(icd10_columns)), n = 6))
  }
  
  
  
  
  if (!is.null(icd9_codes)) {
   
    
    
   
    total_codes <- length(icd9_codes)
    progress_points <- ceiling(quantile(1:total_codes, seq(0.05, 1, 0.05)))
    
   
    results_icd9 <- mclapply(seq_along(icd9_codes), function(i) {
      icd9_code <- icd9_codes[i]
      
     
      if (i %in% progress_points) {
        perc <- ifelse(i == total_codes, 100, which(progress_points == i) * 5)
        message(sprintf("[Progress %d%%] Processing ICD9 code: %s", perc, icd9_code))
      }
      
     
      diag_icd9(ICD9_code111 = icd9_code, merged_data = merged_data)
    }, mc.cores = 20)
    
    
    results_icd9 <- lapply(results_icd9, as.data.table)
    
   
    merged_all_res <- Reduce(function(x, y) {
      merge(x, y, by = "eid", all = TRUE)
    }, results_icd9)
    
    
    non_duplicated_cols <- setdiff(names(merged_all_res), names(merged_data))
    non_duplicated_cols <- c("eid", non_duplicated_cols)
    merged_all_res <- merged_all_res %>%
      select(eid, all_of(non_duplicated_cols))
    
    merged_data <- merge(merged_data,merged_all_res, by = "eid", all.x = TRUE)
    
    icd9_columns <- paste0("ICD9_",icd9_codes )
    print(paste0( "ICD9 diagnosis for ",icd_trait))
    
    print(head(merged_data %>% select(eid, all_of(icd9_columns)), n = 6))
  }
  
  
  if (!is.null(icd10_codes) | !is.null(icd9_codes)) {
    columns_to_check <- c()
    if (!is.null(icd10_codes)) {
      columns_to_check <- c(columns_to_check, icd10_columns)
    }
    if (!is.null(icd9_codes)) {
      columns_to_check <- c(columns_to_check, icd9_columns)
    }
    
    merged_data <- merged_data %>%
      mutate(!!icd_trait := ifelse(rowSums(select(., all_of(columns_to_check))) > 0, 1, 0))
    
    print(paste0( "All ICD combined diagnosis for ",icd_trait))
    
    
    print(head(merged_data %>% select(eid, all_of(c(columns_to_check,icd_trait))), n = 6))
    aaa <- subset(merged_data, get(icd_trait) > 0)
    print(paste0( "All ICD combined diagnosis(TRUE) for ",icd_trait,", row = ",nrow(aaa)))
    print(head(aaa %>% select(eid, all_of(c(columns_to_check,icd_trait))), n = 6))
  }
  

  return(merged_data)
}



library(dplyr)


diag_FC<-function(merged_data = merged_data,
                  field_FC = field_FC       ) {


  
  Baseline_field_FC <- paste0("field_FC_", field_FC)

  tail(select(merged_data, eid, p53_i0, all_of(field_FC)), n = 80)
  
  
  merged_data <- merged_data %>%
    mutate(
      !!Baseline_field_FC := case_when(
        get(field_FC) %in% as.Date(c("1900-01-01", "1901-01-01", "1902-02-02", 
                                     "1903-03-03", "1909-09-09", "2037-07-07", NA)) | is.na(get(field_FC)) 
           ~ 0, 
        get(field_FC) <= p53_i0 ~ 1,  
        get(field_FC) > p53_i0 ~ 0,  
        TRUE ~ NA_real_
      )
    )
  tail(select(merged_data, eid, p53_i0, all_of(c(field_FC,Baseline_field_FC))), n = 10)

  print(table(dplyr::select(merged_data,all_of(Baseline_field_FC)), useNA = "ifany"))
  
  
  merged_data <- as.data.table(merged_data)
  new_cols <- merged_data[, .(eid, 
                              get(Baseline_field_FC))]
  
  setnames(new_cols, 
           c("eid", 
             Baseline_field_FC))
  return(new_cols)
  
  

}
  
diag_FC_multi<-function (merged_data = merged_data,
                            field_FCs =NULL,
                            field_FC_trait = field_FC_trait){
  
  
  if (!is.null(field_FCs)) {
    

    total_codes <- length(field_FCs)
    progress_points <- ceiling(quantile(1:total_codes, seq(0.05, 1, 0.05)))
    

    results_FC <- mclapply(seq_along(field_FCs), function(i) {
      
      
      field_FC <- field_FCs[i]
      

      if (i %in% progress_points) {
        perc <- ifelse(i == total_codes, 100, which(progress_points == i) * 5)
        message(sprintf("[Progress %d%%] Processing First occurrences field: %s", perc, field_FC))
      }

      diag_FC(field_FC = field_FC, merged_data = merged_data)
      
    }, mc.cores = 20)
    
    
    results_FC <- lapply(results_FC, as.data.table)
    

    merged_all_res <- Reduce(function(x, y) {
      merge(x, y, by = "eid", all = TRUE)
    }, results_FC)
    
    non_duplicated_cols <- setdiff(names(merged_all_res), names(merged_data))
    non_duplicated_cols <- c("eid", non_duplicated_cols)
    merged_all_res <- merged_all_res %>%
      select(eid, all_of(non_duplicated_cols))
    merged_data <- merge(merged_data,merged_all_res, by = "eid", all.x = TRUE)
    
    
    field_FCs_columns <- paste0("field_FC_",field_FCs )
    print(paste0( "field_FC diagnosis for ",field_FC_trait))

    print(head(merged_data %>% select(eid, all_of(field_FCs_columns)), n = 6))
  }
  
  
  
  if (!is.null(field_FCs)) {
    columns_to_check <- c()
    
    columns_to_check <- c(columns_to_check, field_FCs_columns)
    
    
    merged_data <- merged_data %>%
      mutate(!!field_FC_trait := ifelse(rowSums(select(., all_of(columns_to_check))) > 0, 1, 0))
    
    print(paste0( "All field_FC diagnosis for ",field_FC_trait))
    
    
    print(head(merged_data %>% select(eid, all_of(c(columns_to_check,field_FC_trait))), n = 6))
    aaa <- subset(merged_data, get(field_FC_trait) > 0)
    
    
    print(paste0( "All field_FC diagnosis(TRUE) for ",field_FC_trait,", row = ",nrow(aaa)))
    print(head(aaa %>% select(eid, all_of(c(columns_to_check,field_FC_trait))), n = 6))
    
  }
  return(merged_data)
}


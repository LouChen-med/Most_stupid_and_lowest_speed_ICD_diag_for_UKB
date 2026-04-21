

#use instance 0 20002 data (non-cancer data) field to determine baseline disease



diag_20002<-function(merged_data = merged_data,
                     code_20002 = code_20002
                     ){
  
  
  
  col20002<-
    "p20002_i0_a0
p20002_i0_a1
p20002_i0_a2
p20002_i0_a3
p20002_i0_a4
p20002_i0_a5
p20002_i0_a6
p20002_i0_a7
p20002_i0_a8
p20002_i0_a9
p20002_i0_a10
p20002_i0_a11
p20002_i0_a12
p20002_i0_a13
p20002_i0_a14
p20002_i0_a15
p20002_i0_a16
p20002_i0_a17
p20002_i0_a18
p20002_i0_a19
p20002_i0_a20
p20002_i0_a21
p20002_i0_a22
p20002_i0_a23
p20002_i0_a24
p20002_i0_a25
p20002_i0_a26
p20002_i0_a27
p20002_i0_a28
p20002_i0_a29
p20002_i0_a30
p20002_i0_a31
p20002_i0_a32
p20002_i0_a33
"
  
  col20002_sep <-c(strsplit(col20002, "\n")[[1]])
 
  
  merged_data <- merged_data %>%
    mutate(across(all_of(col20002_sep), as.character)) 
  
  
  
  new_col_name <- paste0("code_20002_", code_20002)
  
  
  merged_data <- merged_data %>%
    mutate(!!new_col_name := as.integer(
      if_any(all_of(col20002_sep), ~ .x == code_20002)
    ))%>%
    mutate(!!new_col_name := ifelse(is.na(!!sym(new_col_name)), 0, !!sym(new_col_name)))
  
  merged_data <- as.data.table(merged_data)
  new_cols <- merged_data[, .(eid, 
                              get(new_col_name))]
  
  setnames(new_cols, 
           c("eid", 
             new_col_name))
  return(new_cols)
  
  

  
}


diag_20002_multi<-function (merged_data = merged_data,
                            code_20002s =NULL,
                            code_20002s_trait = code_20002s_trait){
  col20002<-"p20002_i0_a0
p20002_i0_a1
p20002_i0_a2
p20002_i0_a3
p20002_i0_a4
p20002_i0_a5
p20002_i0_a6
p20002_i0_a7
p20002_i0_a8
p20002_i0_a9
p20002_i0_a10
p20002_i0_a11
p20002_i0_a12
p20002_i0_a13
p20002_i0_a14
p20002_i0_a15
p20002_i0_a16
p20002_i0_a17
p20002_i0_a18
p20002_i0_a19
p20002_i0_a20
p20002_i0_a21
p20002_i0_a22
p20002_i0_a23
p20002_i0_a24
p20002_i0_a25
p20002_i0_a26
p20002_i0_a27
p20002_i0_a28
p20002_i0_a29
p20002_i0_a30
p20002_i0_a31
p20002_i0_a32
p20002_i0_a33
"
  
  col20002_sep <-c(strsplit(col20002, "\n")[[1]])
  
  if (!is.null(code_20002s)) {
    
    

    total_codes <- length(code_20002s)
    progress_points <- ceiling(quantile(1:total_codes, seq(0.05, 1, 0.05)))
    

    results_20002 <- mclapply(seq_along(code_20002s), function(i) {
      
      
      code_20002 <- code_20002s[i]
      

      if (i %in% progress_points) {
        perc <- ifelse(i == total_codes, 100, which(progress_points == i) * 5)
        message(sprintf("[Progress %d%%] Processing 20002 field: %s", perc, code_20002))
      }
      

      diag_20002(code_20002 = code_20002, merged_data = merged_data)
      
    }, mc.cores = 20)
    
    
    results_20002 <- lapply(results_20002, as.data.table)
    

    merged_all_res <- Reduce(function(x, y) {
      merge(x, y, by = "eid", all = TRUE)
    }, results_20002)
    
    non_duplicated_cols <- setdiff(names(merged_all_res), names(merged_data))
    non_duplicated_cols <- c("eid", non_duplicated_cols)
    merged_all_res <- merged_all_res %>%
      select(eid, all_of(non_duplicated_cols))
    merged_data <- merge(merged_data,merged_all_res, by = "eid", all.x = TRUE)
    
    
    
    
    code_20002s_columns <- paste0("code_20002_",code_20002s )
    print(paste0( "code_20002 diagnosis for ",code_20002s_trait))

    print(head(merged_data %>% select(eid, all_of(code_20002s_columns)), n = 6))
  }
  
  
  
  if (!is.null(code_20002s)) {
    columns_to_check <- c()

    columns_to_check <- c(columns_to_check, code_20002s_columns)

    
    merged_data <- merged_data %>%
      mutate(!!code_20002s_trait := ifelse(rowSums(select(., all_of(columns_to_check))) > 0, 1, 0))
    
    print(paste0( "All code_20002 diagnosis for ",code_20002s_trait))
    
    
    print(head(merged_data %>% select(eid, all_of(c(columns_to_check,code_20002s_trait))), n = 6))
    aaa <- subset(merged_data, get(code_20002s_trait) > 0)
    

    
    print(paste0( "All code_20002 diagnosis(TRUE) for ",code_20002s_trait,", row = ",nrow(aaa)))
    print(head(aaa %>% select(eid, all_of(c(col20002_sep,columns_to_check,code_20002s_trait))), n = 6))
  
  }
  return(merged_data)
}

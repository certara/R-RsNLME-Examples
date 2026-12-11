# ******************************************************************************
# Function:       Convert a long-format NONMEM dataset to a wide-format NLME dataset
# Authors:        Alice R. Toms and Stephen Duffull
# Program Output: <dataFileName>_wide.csv
#
# DISCLAIMER:
# This script is provided as-is as an illustrative example for educational and
# reference purposes only. It is NOT a validated or supported Certara software
# product and was NOT developed under the Software Development Life Cycle (SDLC)
# and SOPs used for the Certara.RsNLME R package.
#
# The pivot_nonmem_wide() function has been checked on tested sample datasets,
# but no warranty or guarantee of fitness for any particular purpose is implied.
# Users and organizations should review, test, and govern this script in
# accordance with their own policies for example or third-party code.
# ******************************************************************************

###### Mapping of dataset based on CMT or DVID or related major pivot variable

############################## Create wide datasets for the DV & LNDV variables using a function #########################################################

# Dataset must be in .csv format and the name of the dataset is used as the input for DataFileName (DataFileName is input manually and separately from DataFileIn).
# Must have the following variables: "ID","CMT","AMT","DV".
  # Essentially need variables that represent unique subject identification, identify doses and analytes, share the drug amount, and share the measured concentrations.
  # If the names of the variables in the imported dataset do not match the default names given in the function input (i.e. "ID","CMT","AMT","DV"), 
      # then the user can use alternative name(s) so long as they represent the same information because this information must be present in order to perform the analysis.
# May have the following variables: "RECN", "LNDV".
# Additional variables will be included automatically.

pivot_nonmem_wide <- function(dataFileIn,
                              dataFileName,
                              id_var   = "ID",
                              cmt_var  = "CMT",
                              amt_var  = "AMT",
                              dv_var   = "DV",
                              lndv_var = NULL   # optional
) {
  
  #----------------------------------------------------------
  # 0. Set up dataset
  #----------------------------------------------------------
  
  library(magrittr)
  library(dplyr)
  library(tidyr)
  
  # Import dataset
  data  <- read.csv(file=dataFileIn, header = TRUE)
  
  # Uppercase incoming column names
  names(data) <- toupper(names(data))
  

  # If ID already exists and the user chose something else then we need to rename ID
  if (id_var != "ID" &&
      "ID" %in% names(data)) {
    
    names(data)[names(data) == "ID"] <- "IDx"
  }
    
  # If CMT already exists and the user chose something else then we need to rename CMT
  if (cmt_var != "CMT" &&
      "CMT" %in% names(data)) {
    
    names(data)[names(data) == "CMT"] <- "CMTx"
  }
  
  # If AMT already exists and the user chose something else then we need to rename AMT
  if (amt_var != "AMT" &&
      "AMT" %in% names(data)) {
    
    names(data)[names(data) == "AMT"] <- "AMTx"
  }
  
  # If DV already exists and the user chose something else then we need to rename DV
  if (dv_var != "DV" &&
      "DV" %in% names(data)) {
    
    names(data)[names(data) == "DV"] <- "DVx"
  }
  
  
  # Uppercase user inputs
  id_var   <- toupper(id_var)
  cmt_var  <- toupper(cmt_var)
  amt_var  <- toupper(amt_var)
  dv_var   <- toupper(dv_var)
  lndv_var <- if (!is.null(lndv_var)) toupper(lndv_var) else NULL
  
  # Required variables
  required_vars <- c(id_var, cmt_var, amt_var, dv_var)
  missing_vars  <- setdiff(required_vars, names(data))
  
  if (length(missing_vars) > 0) {
    stop(
      "ERROR: The following required variable(s) are missing: ",
      paste(missing_vars, collapse = ", ")
    )
  }
  
  # Optional LNDV
  has_lndv <- !is.null(lndv_var) && lndv_var %in% names(data)
  
  # ---- Standardize internal names ----
  rename_map <- c(
    ID  = id_var,
    CMT = cmt_var,
    AMT = amt_var,
    DV  = dv_var
  )
  
  if (has_lndv) {
    rename_map <- c(rename_map, LNDV = lndv_var)
  }
  
  data <- data %>% rename(any_of(rename_map))
  
  # Create RECN if missing
  if (!("RECN" %in% names(data))) {
    data <- data %>% mutate(RECN = row_number())
    
    first_col  <- names(data)[1]
    other_cols <- setdiff(names(data), c(first_col, "RECN"))
    data <- data[, c(first_col, "RECN", other_cols)]
  }
  
  data[data == "."] <- NA
  
  # Numeric coercion
  for (col in c("RECN","ID","CMT","AMT","DV","LNDV")) {
    if (col %in% names(data)) {
      data[[col]] <- as.numeric(data[[col]])
    }
  }
  


  #----------------------------------------------------------
  # 1. DV pivot
  #----------------------------------------------------------
  dv_df <- data %>%
    filter(!is.na(DV) & (is.na(AMT))|AMT == 0) %>% 
    group_by(RECN) %>%
    pivot_wider(
      id_cols = RECN,
      names_from = CMT,
      values_from = DV,
      names_prefix = "DV"
    )
  
  
  #----------------------------------------------------------
  # 2. LNDV pivot (if exists)
  #----------------------------------------------------------
  if ("LNDV" %in% names(data)) {
    lndv_df <- data %>%
      filter(!is.na(LNDV) & (is.na(AMT))|AMT == 0) %>%
      group_by(RECN) %>%
      pivot_wider(
        id_cols = RECN,
        names_from = CMT,
        values_from = LNDV,
        names_prefix = "LNDV"
      )
  }
  
  
  #----------------------------------------------------------
  # 3. AMT pivot (ANY CMT may be dosed — not just CMT=1) 
  #----------------------------------------------------------
  amt_df <- data %>%
    filter(!is.na(AMT) & AMT > 0) %>%
    group_by(RECN) %>%
    pivot_wider(
      id_cols = RECN,
      names_from = CMT,
      values_from = AMT,
      names_prefix = "AMT"
    )
  
  #----------------------------------------------------------
  # 4. Base dataset (one row per unique ID/time)
  #----------------------------------------------------------
  base_df <- data %>%
    select(-any_of(c("AMT","DV","LNDV","CMT")))
  
  
  #----------------------------------------------------------
  # 5. Merge all pivot-wide tables
  #----------------------------------------------------------
  wide_df <- base_df %>%
    left_join(amt_df,  by = "RECN") %>%
    left_join(dv_df,   by = "RECN")
  
  if (exists("lndv_df")) {
    wide_df <- wide_df %>%
      left_join(lndv_df, by = "RECN")
  }
  
  
  #----------------------------------------------------------
  # 6. Drop pivot columns that contain only NA
  #----------------------------------------------------------
  pivot_patterns <- c("^AMT[0-9]+$", "^DV[0-9]+$", "^LNDV[0-9]+$")
  
  for (pattern in pivot_patterns) {
    cols <- grep(pattern, names(wide_df), value = TRUE)
    if (length(cols) > 0) {
      keep <- cols[colSums(!is.na(wide_df[, cols, drop = FALSE])) > 0]
      drop <- setdiff(cols, keep)
      wide_df <- wide_df[, setdiff(names(wide_df), drop)]
    }
  }
  
  #----------------------------------------------------------
  # 7. Column reordering for readability
  #----------------------------------------------------------
  
  amt_pos <- which(names(data) == "AMT")
  
  amt_cols   <- grep("^AMT[0-9]+$",  names(wide_df), value = TRUE)
  dv_cols    <- grep("^DV[0-9]+$",   names(wide_df), value = TRUE)
  lndv_cols  <- grep("^LNDV[0-9]+$", names(wide_df), value = TRUE)
  
  # Helper to sort numerically
  sort_numeric_cols <- function(cols, prefix) {
    nums <- as.numeric(sub(prefix, "", cols))
    cols[order(nums)]
  }
  
  amt_cols  <- sort_numeric_cols(amt_cols,  "AMT")
  dv_cols   <- sort_numeric_cols(dv_cols,   "DV")
  lndv_cols <- sort_numeric_cols(lndv_cols, "LNDV")
  
  # ---- Interleave DV and LNDV ----
  dv_nums   <- as.numeric(sub("DV", "", dv_cols))
  lndv_nums <- as.numeric(sub("LNDV", "", lndv_cols))
  
  all_nums <- sort(unique(c(dv_nums, lndv_nums)))
  
  dv_lndv_cols <- unlist(lapply(all_nums, function(i) {
    c(
      dv_cols[dv_nums == i],
      lndv_cols[lndv_nums == i]
    )
  }), use.names = FALSE)
  
  # Final pivot column order
  pivot_cols <- c(amt_cols, dv_lndv_cols)
  
  # Split columns
  before_amt <- names(wide_df)[1:(amt_pos - 1)]
  other_cols <- setdiff(names(wide_df), c(before_amt, pivot_cols))
  
  # Reorder
  wide_df <- wide_df[, c(before_amt, pivot_cols, other_cols)]
  
  # Restore renamed variables back to original names
  rename_back <- c(
    "CMTx" = "CMT",
    "AMTx" = "AMT",
    "IDx"  = "ID",
    "DVx"  = "DV"
  )
  
  for (old_name in names(rename_back)) {
    if (old_name %in% names(wide_df)) {
      names(wide_df)[names(wide_df) == old_name] <- rename_back[[old_name]]
    }
  }
  
  
  # Output final dataset
  write.csv(wide_df,paste0(getwd(),"/",dataFileName,"_wide.csv"),row.names = FALSE)
}

library(stringi)


# Regex crash-proof functions --------------------------------------------

safe_opts <- stringi::stri_opts_regex(time_limit = 10)
# Safe Detect
safe_detect <- function(str, pat) {
  stringi::stri_detect_regex(str, pat, opts_regex = safe_opts)
}
# Safe Extract
safe_ext <- function(str, pat) {
  stringi::stri_extract_first_regex(str, pat, opts_regex = safe_opts)
}
# 3. Safe Replace (Returns the text with the match removed/changed)
safe_rep <- function(str, pat, rep) {
  stringi::stri_replace_first_regex(str, pat, rep, opts_regex = safe_opts)
}


# Interpret property_number with regex -----------------------------------

unit_terms <- c("FLAT", "APARTMENT", "APT", "UNIT", "MAISONETTE", 
                "STUDIO", "PENTHOUSE", "SUITE", "ROOM")

unit_pattern <- paste0("(", paste(unit_terms, collapse = "|"), ")")


# Split Building_ID and Unit_ID ------------------------------------------

bld_num_pat <- "(\\b\\d+[0-9A-Z-]*|\\b[A-Z]\\b)(?=\\s*$)"
unit_num_pat <- "(\\b\\d+[0-9A-Z-]*|\\b[A-Z]\\b)"

split_text_num <- function(df) {
  df |>
    mutate(
      # 1. Extract Building Number (Only if it's a number/suffix or single letter at the end)
      building_num  = stringi::stri_extract_last_regex(building_id, bld_num_pat),
      
      # 2. Remove ONLY that specific extracted building_num from the text
      building_text = ifelse(!is.na(building_num), 
                             stringi::stri_replace_last_fixed(building_id, building_num, ""), 
                             building_id),
      
      # 3. Extract Unit Number (First occurrence of a number/suffix or single letter)
      unit_num  = stringi::stri_extract_first_regex(unit_id, unit_num_pat),
      
      # 4. Remove ONLY that specific unit_num from the text
      unit_text = ifelse(!is.na(unit_num), 
                         stringi::stri_replace_first_fixed(unit_id, unit_num, ""), 
                         unit_id)
    ) |>

    # Removes any OTHER numbers left in the text fields 
    mutate(
      building_text = stringi::stri_replace_all_regex(building_text, "\\d+", ""),
      unit_text     = stringi::stri_replace_all_regex(unit_text, "\\d+", "")
    ) |>
    mutate(across(c(building_text, unit_text, building_num, unit_num), 
                  ~na_if(stringi::stri_trim_both(.x), "")))
}


# Remove problematic attributes from data frames -------------------------

launder_data <- function(df) {
  message("Laundering data: Stripping attributes and history...")
  
  # 1. Strip all attributes by rebuilding the object from its raw list form
  # This kills 'call', 'dots', and any huge regex strings in the metadata
  clean_df <- data.frame(as.list(df)) |> 
    tibble::as_tibble()
  
  # 2. Trigger garbage collection to clear the 'old' version from RAM
  gc()
  
  return(clean_df)
}


# Create Unique Transaction ID from variables ----------------------------

create_transaction_id <- function(datetime, postcode, paon, saon) {
  # 1. Create the unique string fingerprint
  # Using | as a separator prevents different values from 'bleeding' into each other
  input_strings <- paste(datetime, postcode, paon, saon, sep = "|")
  
  # 2. Use digest to create a hash and convert it to a number
  # We use 'lapply' to handle the list of strings
  # digest::digest is the most stable way to do this in R
  sapply(input_strings, function(x) {
    # Create hash -> Take first 7 characters -> Convert from Hexadecimal to Decimal
    # This gives you a consistent 8-9 digit number
    hex_hash <- substr(digest::digest(x, algo = "md5"), 1, 7)
    strtoi(hex_hash, base = 16)
  }, USE.NAMES = FALSE)
}
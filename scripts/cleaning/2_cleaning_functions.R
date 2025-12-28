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

# OLD version of function
# split_text_num <- function(df) {
#   df_split <- df |>
#     mutate(
#       # --- BUILDING SPLIT ---
#       # 1. building_num: Find the LAST number (+ optional suffix) in the string
#       building_num  = safe_ext(building_id, "[0-9]+[A-Z]*(?=\\s*$)"),
      
#       # 2. building_text: Remove only that specific last number
#       # We use the same 'last number' logic to strip it out
#       building_text = safe_rep(building_id, "[0-9]+[A-Z]*(?=\\s*$)", "") |> 
#                       stringi::stri_replace_all_regex("\\s+", " ") |> 
#                       stringi::stri_trim_both(),

#       # --- UNIT SPLIT ---
#       # Matches 1, 1A, or a single letter C at the end of the string
#       unit_num  = safe_ext(unit_id, "([0-9]+[A-Z]*|\\b[A-Z]\\b)$"),
      
#       unit_text = safe_rep(unit_id, "([0-9]+[A-Z]*|\\b[A-Z]\\b)$", "") |> 
#                   stringi::stri_trim_both()
#     ) |>
#     # Convert empty strings to NA for cleaner joining
#     mutate(across(c(building_text, unit_text, building_num, unit_num), 
#                   ~na_if(.x, "")))
  
#   return(df_split)
# }
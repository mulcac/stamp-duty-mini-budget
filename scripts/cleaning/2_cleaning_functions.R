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


split_text_num <- function(df) {
  df_split <- df |>
    mutate(
      # --- BUILDING SPLIT ---
      # 1. building_num: Find the LAST number (+ optional suffix) in the string
      building_num  = safe_ext(building_id, "[0-9]+[A-Z]*(?=\\s*$)"),
      
      # 2. building_text: Remove only that specific last number
      # We use the same 'last number' logic to strip it out
      building_text = safe_rep(building_id, "[0-9]+[A-Z]*(?=\\s*$)", "") |> 
                      stringi::stri_replace_all_regex("\\s+", " ") |> 
                      stringi::stri_trim_both(),

      # --- UNIT SPLIT ---
      # Matches 1, 1A, or a single letter C at the end of the string
      unit_num  = safe_ext(unit_id, "([0-9]+[A-Z]*|\\b[A-Z]\\b)$"),
      
      unit_text = safe_rep(unit_id, "([0-9]+[A-Z]*|\\b[A-Z]\\b)$", "") |> 
                  stringi::stri_trim_both()
    ) |>
    # Convert empty strings to NA for cleaner joining
    mutate(across(c(building_text, unit_text, building_num, unit_num), 
                  ~na_if(.x, "")))
  
  return(df_split)
}



# split_text_num <- function(df) {
#   df_split <- mutate(
#     df,
#         # --- BUILDING SPLIT ---
#     # First group of digits + any suffix is the number
#     building_num  = safe_ext(building_id, "[0-9]+[A-Z]*"),
#     # Everything else is the text/name
#     building_text = safe_rep(building_id, "[0-9]+[A-Z]*", "") |> 
#                     stringi::stri_replace_all_regex("\\s+", " ") |> 
#                     stringi::stri_trim_both(),

#     # --- UNIT SPLIT ---
#     # More flexible: digits OR single letters (Unit C) at the end
#     unit_num  = safe_ext(unit_id, "([0-9]+[A-Z]*|\\b[A-Z]\\b)$"),
#     # Labels like 'Flat' or 'Apartment'
#     unit_text = safe_rep(unit_id, "([0-9]+[A-Z]*|\\b[A-Z]\\b)$", "") |> 
#                 stringi::stri_trim_both()
  
#   ) |> 
#     # Safety: Convert any empty strings "" resulting from safe_rep into true NAs
#     mutate(across(c(building_text, unit_text, building_num, unit_num), 
#                   ~na_if(.x, "")))
  
#   return(df_split)

# }
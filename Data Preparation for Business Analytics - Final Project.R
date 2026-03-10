#### Final Project
Name : Emmanuel Lawrance ANTHONY
Name : Aryan Sunil REDDY
Name : Raja Vinay Kumar KOPPULA

library(tidyverse)
library(lubridate)

##### Read data


df_raw <- readr::read_csv("group020.csv", show_col_types = FALSE,
                         na = c("", " ", "NA", "N/A", "NULL"))

##### Clean column names + remove fully-empty columns

clean_names_base <- function(nm) {
  nm <- tolower(nm)
  nm <- gsub("[^a-z0-9]+", "_", nm)
  nm <- gsub("^_|_$", "", nm)
  nm
}

names(df_raw) <- clean_names_base(names(df_raw))

df <- df_raw %>%
  dplyr::select(where(~ !all(is.na(.x))))

##### Basic text cleaning (spelling/spacing consistency)

df <- df %>%
  mutate(across(where(is.character), stringr::str_squish)) %>%
  mutate(across(where(is.character), ~ na_if(.x, "")))

###### HOUSE_NUMBER: keep ONLY pure numbers

if ("house_number" %in% names(df)) {
  df <- df %>%
    mutate(
      # keep only if the entire value is digits
      house_number = if_else(
        !is.na(house_number) & stringr::str_detect(house_number, "^\\d+$"),
        house_number,
        NA_character_
      ),
      house_number = as.integer(house_number)
    )
}

df <- df %>% filter(!is.na(house_number))

##### ZIP_CODE: clean and set invalid/missing to 0

if ("zip_code" %in% names(df)) {
  df <- df %>%
    mutate(
      zip_code = as.character(zip_code),
      zip_code = stringr::str_replace(zip_code, "\\.0$", ""),
      zip_code = stringr::str_replace_all(zip_code, "\\s+", ""),
      
      # If ZIP has >5 digits (like 100030000), keep first 5
      zip_code = if_else(!is.na(zip_code) & nchar(zip_code) > 5,
                         substr(zip_code, 1, 5), zip_code),
      
      # If not 5 digits, set to NA
      zip_code = if_else(!is.na(zip_code) & stringr::str_detect(zip_code, "^[0-9]{5}$"),
                         zip_code, NA_character_),
      
      # Convert to integer; NA -> 0 (your requirement)
      zip_code = as.integer(zip_code),
      zip_code = replace_na(zip_code, 0L)
    )
}

##### Dates: convert YYYYMMDD columns safely

fix_yyyymmdd <- function(x) {
  x <- as.character(x)
  x <- gsub("\\.0$", "", x)
  x <- gsub("\\s+", "", x)
  idx7 <- !is.na(x) & nchar(x) == 7
  x[idx7] <- paste0(substr(x[idx7], 1, 4), "0", substr(x[idx7], 5, 7))
  suppressWarnings(lubridate::ymd(x))
}

date_cols <- c("dv_lastper_insp_date", "dv_status_date", "dv_approval_date")
for (col in date_cols) {
  if (col %in% names(df)) df[[col]] <- fix_yyyymmdd(df[[col]])
}

##### DV_TRAVEL_DISTANCE / DV_SPEED_FPM / DV_CAPACITY_LBS:
##### Convert to numbers, set non-numeric + NA to 0

if ("dv_speed_fpm" %in% names(df)) {
  df <- df %>%
    mutate(
      dv_speed_fpm_num = suppressWarnings(readr::parse_number(as.character(dv_speed_fpm))),
      dv_speed_fpm_num = replace_na(dv_speed_fpm_num, 0)
    )
}

if ("dv_capacity_lbs" %in% names(df)) {
  df <- df %>%
    mutate(
      dv_capacity_lbs_num = suppressWarnings(readr::parse_number(as.character(dv_capacity_lbs))),
      dv_capacity_lbs_num = replace_na(dv_capacity_lbs_num, 0)
    )
}

if ("dv_travel_distance" %in% names(df)) {
  df <- df %>%
    mutate(
      dv_travel_distance_num = suppressWarnings(readr::parse_number(as.character(dv_travel_distance))),
      dv_travel_distance_num = replace_na(dv_travel_distance_num, 0)
    )
}

##### Outliers / wrong numbers -> set to 0 (simple rules)

if ("dv_speed_fpm_num" %in% names(df)) {
  df <- df %>%
    mutate(dv_speed_fpm_num = if_else(dv_speed_fpm_num < 0 | dv_speed_fpm_num > 20000, 0, dv_speed_fpm_num))
}

if ("dv_capacity_lbs_num" %in% names(df)) {
  df <- df %>%
    mutate(dv_capacity_lbs_num = if_else(dv_capacity_lbs_num < 0 | dv_capacity_lbs_num > 100000, 0, dv_capacity_lbs_num))
}

if ("dv_travel_distance_num" %in% names(df)) {
  df <- df %>%
    mutate(dv_travel_distance_num = if_else(dv_travel_distance_num < 0 | dv_travel_distance_num > 100000, 0, dv_travel_distance_num))
}

##### Remove duplicates (prefer DV_DEVICE_NUMBER if present)


if ("dv_device_number" %in% names(df)) {
  df_clean <- df %>% distinct(dv_device_number, .keep_all = TRUE)
} else {
  df_clean <- df %>% distinct()
}

##### Missingness summary (for professor report)

missing_summary <- df_clean %>%
  summarise(across(everything(), ~ mean(is.na(.x)) * 100)) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "missing_percent") %>%
  arrange(desc(missing_percent))

print(head(missing_summary, 20))

###### Save cleaned data

readr::write_csv(df_clean, "group020_clean.csv")
saveRDS(df_clean, "group020_clean.rds")

glimpse(df_clean)
### Optimized Denominator Function ###

fxn_denos_sarah <- function(lact_data, animal_data) {
  
  max_date <- max(animal_data$data_pull_date_max, na.rm = TRUE)
  min_date <- min(animal_data$data_pull_date_min, na.rm = TRUE)
  
  years_to_process <- seq(year(min_date), year(max_date))
  
  process_single_year <- function(target_year) {
    
    yr_start <- as.Date(paste0(target_year, "-01-01"))
    yr_end   <- as.Date(paste0(target_year, "-12-31"))
    
    # If the year is the current year, don't look past the data pull date
    if(target_year == year(max_date)) yr_end <- max_date
    
    deno_temp <- lact_data |>
      left_join(animal_data |> select(id_animal, date_left), by = "id_animal") |>
      filter(lact_number > 0) |>
      filter(
        date_fresh <= yr_end & (is.na(date_archive) | date_archive >= yr_start)
      ) |>
      mutate(time_period = as.character(target_year))
    
    # Calculate counts for all grouping levels
    # Level 1: Basic (Lact 1, Lact 2, Lact 3+)
    counts_basic <- deno_temp |>
      group_by(location_lact_list, time_period, lact_group_basic) |>
      summarize(count_animals = n_distinct(id_animal), .groups = "drop") |>
      rename(`Lactation Group` = lact_group_basic)
    
    # Level 2: Expanded (Lact 1, 2, 3, 4, 5+)
    counts_five <- deno_temp |>
      group_by(location_lact_list, time_period, lact_group_5) |>
      summarize(count_animals = n_distinct(id_animal), .groups = "drop") |>
      rename(`Lactation Group` = lact_group_5)
    
    return(bind_rows(counts_basic, counts_five) |> distinct())
  }
  
  # 3. Map the function over all years and bind results
  final_denos <- purrr::map_dfr(years_to_process, process_single_year)
  
  return(final_denos)
}

# # --- Execution ---
# # Simply call it like this:
# herd_deno_full <- fxn_get_yearly_denominators(animal_lactations, animals)
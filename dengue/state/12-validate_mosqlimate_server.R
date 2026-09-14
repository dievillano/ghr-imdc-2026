library(httr)
library(jsonlite)
library(dplyr)
library(purrr)
library(readr)
library(tidyr)
library(lubridate)
library(dotenv)

dotenv::load_dot_env(".env")

api_key <- Sys.getenv("API_KEY")

stopifnot(nzchar(api_key))

repository <- "dievillano/3rd_imdc_bsc_ghr"

corrected_commit <- "b3af423fbf2f714612e6b8d4061daafa5bfda83c"

expected_states <- c(
  11L, 12L, 13L, 14L, 15L, 16L, 17L,
  21L, 22L, 23L, 24L, 25L, 26L, 27L, 28L, 29L,
  31L, 33L, 35L,
  41L, 42L, 43L,
  50L, 51L, 52L, 53L
)

prediction_cols <- c(
  "pred",
  "lower_50", "upper_50",
  "lower_80", "upper_80",
  "lower_90", "upper_90",
  "lower_95", "upper_95"
)

expected_windows <- tibble::tribble(
  ~window_key, ~kind,         ~split_id, ~start,                ~end,                  ~weeks,
  "val1",      "validation",  1L,        as.Date("2022-10-09"), as.Date("2023-10-01"), 52L,
  "val2",      "validation",  2L,        as.Date("2023-10-08"), as.Date("2024-09-29"), 52L,
  "val3",      "validation",  3L,        as.Date("2024-10-06"), as.Date("2025-09-28"), 52L,
  "val4",      "validation",  4L,        as.Date("2025-10-05"), as.Date("2026-10-04"), 53L,
  "target",    "target",      NA_integer_,as.Date("2026-10-11"), as.Date("2027-10-03"), 52L
)


# =============================================================================
# 1. Load local submissions
# =============================================================================

validation_local <- readr::read_csv(
  "dengue/state/outputs/val_submission/state_validation_submission.csv",
  show_col_types = FALSE
) |>
  dplyr::mutate(
    .split_id = as.integer(.split_id),
    adm_1 = as.integer(uf_code),
    date = as.Date(date),
    window_key = paste0("val", .split_id)
  ) |>
  dplyr::select(
    window_key,
    adm_1,
    date,
    dplyr::all_of(prediction_cols)
  )

target_local <- readr::read_csv(
  "dengue/state/outputs/production/state_forecast_submission.csv",
  show_col_types = FALSE
) |>
  dplyr::mutate(
    adm_1 = as.integer(uf_code),
    date = as.Date(date),
    window_key = "target"
  ) |>
  dplyr::select(
    window_key,
    adm_1,
    date,
    dplyr::all_of(prediction_cols)
  )

local_expected <- dplyr::bind_rows(
  validation_local,
  target_local
) |>
  dplyr::arrange(
    window_key,
    adm_1,
    date
  )

stopifnot(
  nrow(validation_local) == 5434L,
  nrow(target_local) == 1352L,
  nrow(local_expected) == 6786L
)

cat("Local files: PASS\n")


# =============================================================================
# 2. Retrieve live Mosqlimate registry
# =============================================================================

registry_url <- "https://api.mosqlimate.org/api/registry/predictions/"

response <- httr::GET(
  registry_url,
  query = list(
    page = 1,
    per_page = 300,
    model_owner = "dievillano",
    adm_level = 1,
    disease = "A90",
    imdc_year = 2026
  ),
  httr::add_headers(
    `X-UID-Key` = api_key
  )
)

httr::stop_for_status(response)

registry_raw <- jsonlite::fromJSON(
  httr::content(
    response,
    as = "text",
    encoding = "UTF-8"
  ),
  flatten = TRUE
)

registry <- registry_raw$items |>
  dplyr::filter(
    model.repository == repository
  ) |>
  dplyr::mutate(
    id = as.integer(id),
    adm_1 = as.integer(adm_1),
    start = as.Date(start),
    end = as.Date(end)
  ) |>
  dplyr::inner_join(
    expected_windows,
    by = c("start", "end")
  ) |>
  dplyr::arrange(
    start,
    adm_1
  )


# =============================================================================
# 3. Registry-level QA
# =============================================================================

registry_summary <- registry |>
  dplyr::group_by(
    window_key,
    kind,
    split_id,
    start,
    end,
    weeks
  ) |>
  dplyr::summarise(
    records = dplyr::n(),
    states = dplyr::n_distinct(adm_1),
    state_set_ok = setequal(adm_1, expected_states),
    commit_ok = all(commit == corrected_commit),
    published_ok = all(published),
    min_id = min(id),
    max_id = max(id),
    .groups = "drop"
  )

print(registry_summary)

stopifnot(
  nrow(registry) == 130L,
  all(registry_summary$records == 26L),
  all(registry_summary$states == 26L),
  all(registry_summary$state_set_ok),
  all(registry_summary$commit_ok),
  all(registry_summary$published_ok)
)

cat("\nRegistry QA: PASS\n")


# =============================================================================
# 4. Retrieve actual stored prediction data
# =============================================================================

fetch_prediction_data <- function(id) {
  
  url <- sprintf(
    "https://api.mosqlimate.org/api/registry/predictions/%d/data/",
    id
  )
  
  response <- httr::GET(
    url,
    httr::add_headers(
      `X-UID-Key` = api_key
    )
  )
  
  httr::stop_for_status(response)
  
  dat <- jsonlite::fromJSON(
    httr::content(
      response,
      as = "text",
      encoding = "UTF-8"
    ),
    flatten = TRUE
  )
  
  tibble::as_tibble(dat)
}


# =============================================================================
# 5. Validate every server payload against local CSV
# =============================================================================

payload_results <- vector(
  "list",
  nrow(registry)
)

for (i in seq_len(nrow(registry))) {
  
  rec <- registry[i, ]
  
  cat(
    sprintf(
      "\rChecking %3d/%3d: %-6s UF %02d, prediction %d",
      i,
      nrow(registry),
      rec$window_key,
      rec$adm_1,
      rec$id
    )
  )
  
  server <- fetch_prediction_data(
    rec$id
  )
  
  required_server_cols <- c(
    "date",
    prediction_cols
  )
  
  missing_cols <- setdiff(
    required_server_cols,
    names(server)
  )
  
  if (length(missing_cols) > 0L) {
    stop(
      "Prediction ",
      rec$id,
      " is missing server columns: ",
      paste(missing_cols, collapse = ", ")
    )
  }
  
  server <- server |>
    dplyr::mutate(
      date = as.Date(date),
      dplyr::across(
        dplyr::all_of(prediction_cols),
        as.numeric
      )
    ) |>
    dplyr::select(
      date,
      dplyr::all_of(prediction_cols)
    ) |>
    dplyr::arrange(date)
  
  local <- local_expected |>
    dplyr::filter(
      window_key == rec$window_key,
      adm_1 == rec$adm_1
    ) |>
    dplyr::select(
      date,
      dplyr::all_of(prediction_cols)
    ) |>
    dplyr::arrange(date)
  
  no_duplicates <- !anyDuplicated(server$date)
  
  weekly_dates <- (
    nrow(server) == 1L ||
      all(diff(server$date) == 7)
  )
  
  sunday_dates <- all(
    lubridate::wday(
      server$date,
      week_start = 7
    ) == 1L
  )
  
  finite_values <- all(
    vapply(
      server[prediction_cols],
      \(x) all(is.finite(x)),
      logical(1)
    )
  )
  
  nonnegative_values <- all(
    vapply(
      server[prediction_cols],
      \(x) all(x >= 0),
      logical(1)
    )
  )
  
  intervals_ok <- all(
    server$lower_95 <= server$lower_90,
    server$lower_90 <= server$lower_80,
    server$lower_80 <= server$lower_50,
    server$lower_50 <= server$pred,
    server$pred <= server$upper_50,
    server$upper_50 <= server$upper_80,
    server$upper_80 <= server$upper_90,
    server$upper_90 <= server$upper_95
  )
  
  expected_dates <- (
    nrow(server) == rec$weeks &&
      min(server$date) == rec$start &&
      max(server$date) == rec$end
  )
  
  dates_match_local <- identical(
    server$date,
    local$date
  )
  
  if (
    nrow(server) == nrow(local) &&
    dates_match_local
  ) {
    
    max_abs_difference <- max(
      abs(
        as.matrix(
          server[prediction_cols]
        ) -
          as.matrix(
            local[prediction_cols]
          )
      )
    )
    
  } else {
    
    max_abs_difference <- Inf
  }
  
  payload_results[[i]] <- tibble::tibble(
    prediction_id = rec$id,
    window_key = rec$window_key,
    adm_1 = rec$adm_1,
    expected_weeks = rec$weeks,
    server_weeks = nrow(server),
    start = min(server$date),
    end = max(server$date),
    no_duplicates = no_duplicates,
    weekly_dates = weekly_dates,
    sunday_dates = sunday_dates,
    finite_values = finite_values,
    nonnegative_values = nonnegative_values,
    intervals_ok = intervals_ok,
    expected_dates = expected_dates,
    dates_match_local = dates_match_local,
    max_abs_difference = max_abs_difference
  )
  
  # Be slightly polite to the API.
  Sys.sleep(0.05)
}

cat("\n")

payload_qa <- dplyr::bind_rows(
  payload_results
)


# =============================================================================
# 6. Final summary
# =============================================================================

payload_summary <- payload_qa |>
  dplyr::group_by(window_key) |>
  dplyr::summarise(
    records = dplyr::n(),
    server_rows = sum(server_weeks),
    all_week_counts_ok = all(
      server_weeks == expected_weeks
    ),
    all_dates_ok = all(
      no_duplicates &
        weekly_dates &
        sunday_dates &
        expected_dates &
        dates_match_local
    ),
    all_values_ok = all(
      finite_values &
        nonnegative_values &
        intervals_ok
    ),
    max_abs_difference = max(
      max_abs_difference
    ),
    .groups = "drop"
  )

print(payload_summary)

cat(
  "\nTotal server forecast rows:",
  sum(payload_qa$server_weeks),
  "\n"
)

stopifnot(
  nrow(payload_qa) == 130L,
  sum(payload_qa$server_weeks) == 6786L,
  
  all(
    payload_qa$server_weeks ==
      payload_qa$expected_weeks
  ),
  
  all(payload_qa$no_duplicates),
  all(payload_qa$weekly_dates),
  all(payload_qa$sunday_dates),
  all(payload_qa$finite_values),
  all(payload_qa$nonnegative_values),
  all(payload_qa$intervals_ok),
  all(payload_qa$expected_dates),
  all(payload_qa$dates_match_local),
  
  max(
    payload_qa$max_abs_difference
  ) < 1e-6
)

readr::write_csv(
  payload_qa,
  "dengue/state/outputs/val_submission/mosqlimate_server_payload_qa.csv"
)

cat(
  "\n============================================================\n",
  "MOSQLIMATE SERVER VALIDATION: PASS\n",
  "============================================================\n",
  sep = ""
)

# 10-submit_validation_forecasts.R
#
# Safe replacement of the four IMDC validation submissions in Mosqlimate.
#
# Default behaviour is READ-ONLY preflight:
#   Rscript dengue/state/10-submit_validation_forecasts.R
#
# To execute deletion + corrected upload after reviewing the preflight:
#   Rscript dengue/state/10-submit_validation_forecasts.R --execute
#
# The script is restart-safe:
# - remaining old validation records are deleted if a previous run stopped;
# - corrected validation records already uploaded are skipped;
# - deletion/upload logs are written incrementally;
# - production predictions are snapshotted before and verified unchanged after.

library(httr)
library(jsonlite)
library(dplyr)
library(readr)
library(tidyr)
library(dotenv)

# =============================================================================
# 1. Configuration
# =============================================================================

dotenv::load_dot_env(".env")

api_key <- Sys.getenv("API_KEY")

if (!nzchar(api_key)) {
  stop("API_KEY was not found in the environment.")
}

execute_changes <- "--execute" %in% commandArgs(trailingOnly = TRUE)

repository <- "dievillano/3rd_imdc_bsc_ghr"
model_id <- 65L

old_validation_commit <- "b9e77e94ce25f578474809883ed4d622dacf1bd2"
corrected_commit <- "b3af423fbf2f714612e6b8d4061daafa5bfda83c"

api_base <- "https://api.mosqlimate.org/api/registry/predictions/"

submission_path <-
  "dengue/state/outputs/val_submission/state_validation_submission.csv"

output_path <- "dengue/state/outputs/val_submission"

dir.create(output_path, recursive = TRUE, showWarnings = FALSE)

before_registry_path <- file.path(
  output_path,
  "mosqlimate_registry_before_validation_resubmission.csv"
)

after_registry_path <- file.path(
  output_path,
  "mosqlimate_registry_after_validation_resubmission.csv"
)

deletion_manifest_path <- file.path(
  output_path,
  "mosqlimate_validation_deletion_manifest.csv"
)

deletion_log_path <- file.path(
  output_path,
  "mosqlimate_validation_deletion_log.csv"
)

upload_log_path <- file.path(
  output_path,
  "mosqlimate_validation_upload_log.csv"
)

expected_states <- c(
  11L, 12L, 13L, 14L, 15L, 16L, 17L,
  21L, 22L, 23L, 24L, 25L, 26L, 27L, 28L, 29L,
  31L, 33L, 35L,
  41L, 42L, 43L,
  50L, 51L, 52L, 53L
)

validation_windows <- tibble::tribble(
  ~split_id, ~start, ~end, ~weeks,
  1L, as.Date("2022-10-09"), as.Date("2023-10-01"), 52L,
  2L, as.Date("2023-10-08"), as.Date("2024-09-29"), 52L,
  3L, as.Date("2024-10-06"), as.Date("2025-09-28"), 52L,
  4L, as.Date("2025-10-05"), as.Date("2026-10-04"), 53L
)

production_start <- as.Date("2026-10-11")
production_end <- as.Date("2027-10-03")

prediction_cols <- c(
  "date",
  "pred",
  "lower_95",
  "lower_90",
  "lower_80",
  "lower_50",
  "upper_50",
  "upper_80",
  "upper_90",
  "upper_95"
)

numeric_prediction_cols <- setdiff(prediction_cols, "date")

# =============================================================================
# 2. Helpers
# =============================================================================

api_headers <- function() {
  httr::add_headers(
    `X-UID-Key` = api_key,
    Accept = "application/json"
  )
}

parse_response_json <- function(response) {
  txt <- httr::content(
    response,
    as = "text",
    encoding = "UTF-8"
  )
  
  if (!nzchar(txt)) {
    return(NULL)
  }
  
  jsonlite::fromJSON(
    txt,
    simplifyVector = TRUE,
    flatten = TRUE
  )
}

fetch_registry <- function() {
  response <- httr::GET(
    api_base,
    query = list(
      page = 1,
      per_page = 300,
      model_owner = "dievillano",
      adm_level = 1,
      disease = "A90",
      imdc_year = 2026
    ),
    api_headers()
  )
  
  httr::stop_for_status(response)
  
  out <- parse_response_json(response)
  
  if (is.null(out$items)) {
    stop("Mosqlimate registry response did not contain `items`.")
  }
  
  if (
    !is.null(out$pagination$total_pages) &&
    as.integer(out$pagination$total_pages) != 1L
  ) {
    stop(
      "Registry query returned more than one page; increase `per_page` before proceeding."
    )
  }
  
  out$items |>
    dplyr::filter(
      model.repository == repository,
      as.integer(model.id) == model_id
    ) |>
    dplyr::mutate(
      id = as.integer(id),
      adm_1 = as.integer(adm_1),
      start = as.Date(start),
      end = as.Date(end)
    ) |>
    dplyr::arrange(start, adm_1, id)
}

write_registry_snapshot <- function(registry, path) {
  registry |>
    dplyr::select(
      id,
      model_id = model.id,
      repository = model.repository,
      disease,
      adm_level,
      adm_1,
      start,
      end,
      commit,
      description,
      published,
      created_at
    ) |>
    readr::write_csv(path)
}

validation_registry_records <- function(registry) {
  registry |>
    dplyr::inner_join(
      validation_windows |>
        dplyr::select(split_id, start, end, weeks),
      by = c("start", "end")
    ) |>
    dplyr::arrange(split_id, adm_1, id)
}

check_no_duplicate_keys <- function(records, label) {
  duplicates <- records |>
    dplyr::count(split_id, adm_1, name = "n") |>
    dplyr::filter(n != 1L)
  
  if (nrow(duplicates) > 0L) {
    print(duplicates)
    stop(label, " contains duplicate split/state records.")
  }
}

append_log_row <- function(row, path) {
  if (file.exists(path)) {
    existing <- readr::read_csv(path, show_col_types = FALSE)
    out <- dplyr::bind_rows(existing, row)
  } else {
    out <- row
  }
  
  readr::write_csv(out, path)
}

delete_prediction_api <- function(id) {
  url <- paste0(api_base, as.integer(id), "/")
  
  response <- httr::DELETE(
    url,
    api_headers()
  )
  
  status <- httr::status_code(response)
  body <- httr::content(
    response,
    as = "text",
    encoding = "UTF-8"
  )
  
  if (status != 200L) {
    stop(
      "Failed to delete prediction ",
      id,
      " (HTTP ",
      status,
      "): ",
      body
    )
  }
  
  invisible(body)
}

upload_prediction_api <- function(data, split_id, uf_code) {
  prediction_df <- data |>
    dplyr::arrange(date) |>
    dplyr::select(dplyr::all_of(prediction_cols)) |>
    dplyr::mutate(date = as.character(as.Date(date))) |>
    as.data.frame()
  
  prediction_payload <- lapply(
    seq_len(nrow(prediction_df)),
    function(i) {
      as.list(prediction_df[i, , drop = FALSE])
    }
  )
  
  body <- list(
    repository = repository,
    disease = "A90",
    description = paste0(
      "Validation split ",
      split_id,
      " state-level dengue forecasts from BSC-GHR legacy model ",
      "(corrected resubmission)."
    ),
    commit = corrected_commit,
    case_definition = "probable",
    published = TRUE,
    adm_level = 1L,
    adm_0 = "BRA",
    adm_1 = as.integer(uf_code),
    prediction = prediction_payload
  )
  
  body_json <- jsonlite::toJSON(
    body,
    auto_unbox = TRUE,
    null = "null",
    na = "null",
    digits = NA
  )
  
  response <- httr::POST(
    api_base,
    api_headers(),
    httr::content_type_json(),
    body = body_json,
    encode = "raw"
  )
  
  status <- httr::status_code(response)
  response_text <- httr::content(
    response,
    as = "text",
    encoding = "UTF-8"
  )
  
  if (status != 201L) {
    stop(
      "Upload failed for split ",
      split_id,
      ", state ",
      uf_code,
      " (HTTP ",
      status,
      "): ",
      response_text
    )
  }
  
  parsed <- jsonlite::fromJSON(response_text)
  
  if (is.null(parsed$id) || length(parsed$id) != 1L) {
    stop(
      "Upload succeeded but Mosqlimate did not return one prediction ID ",
      "for split ", split_id, ", state ", uf_code, "."
    )
  }
  
  as.integer(parsed$id)
}

# =============================================================================
# 3. Git provenance checks
# =============================================================================

commit_exists <- suppressWarnings(
  system2(
    "git",
    c("cat-file", "-e", paste0(corrected_commit, "^{commit}")),
    stdout = FALSE,
    stderr = FALSE
  )
)

if (commit_exists != 0L) {
  stop("Corrected prediction-generation commit was not found in this repository.")
}

commit_is_ancestor <- suppressWarnings(
  system2(
    "git",
    c("merge-base", "--is-ancestor", corrected_commit, "HEAD"),
    stdout = FALSE,
    stderr = FALSE
  )
)

if (commit_is_ancestor != 0L) {
  stop("Corrected prediction-generation commit is not an ancestor of HEAD.")
}

# =============================================================================
# 4. Submission QA
# =============================================================================

if (!file.exists(submission_path)) {
  stop("Submission file not found: ", submission_path)
}

submission <- readr::read_csv(
  submission_path,
  show_col_types = FALSE
) |>
  dplyr::mutate(
    .split_id = as.integer(.split_id),
    uf_code = as.integer(uf_code),
    date = as.Date(date)
  ) |>
  dplyr::arrange(.split_id, uf_code, date)

required_cols <- c(
  ".split_id",
  "uf_code",
  prediction_cols
)

missing_cols <- setdiff(required_cols, names(submission))

if (length(missing_cols) > 0L) {
  stop("Missing submission columns: ", paste(missing_cols, collapse = ", "))
}

if (nrow(submission) != 5434L) {
  stop("Expected 5434 submission rows but found ", nrow(submission), ".")
}

if (!setequal(unique(submission$uf_code), expected_states)) {
  stop("Submission state set is not the expected 26-state set.")
}

if (32L %in% submission$uf_code) {
  stop("Espírito Santo (UF 32) must not be present in this submission.")
}

if (anyNA(submission[c(".split_id", "uf_code", "date")])) {
  stop("Missing split/state/date identifiers in submission.")
}

if (
  any(
    vapply(
      submission[numeric_prediction_cols],
      function(x) anyNA(x) || any(!is.finite(x)) || any(x < 0),
      logical(1)
    )
  )
) {
  stop("Submission contains missing, non-finite, or negative predictions.")
}

if (
  !all(
    submission$lower_95 <= submission$lower_90,
    submission$lower_90 <= submission$lower_80,
    submission$lower_80 <= submission$lower_50,
    submission$lower_50 <= submission$pred,
    submission$pred <= submission$upper_50,
    submission$upper_50 <= submission$upper_80,
    submission$upper_80 <= submission$upper_90,
    submission$upper_90 <= submission$upper_95
  )
) {
  stop("Submission prediction intervals are not monotonically ordered.")
}

if (
  any(
    lubridate::wday(
      submission$date,
      week_start = 7
    ) != 1L
  )
) {
  stop("Submission contains dates that are not Sundays.")
}

submission_duplicates <- submission |>
  dplyr::count(.split_id, uf_code, date, name = "n") |>
  dplyr::filter(n != 1L)

if (nrow(submission_duplicates) > 0L) {
  print(submission_duplicates)
  stop("Submission contains duplicate split/state/date rows.")
}

submission_horizons <- submission |>
  dplyr::group_by(.split_id, uf_code) |>
  dplyr::summarise(
    start = min(date),
    end = max(date),
    weeks = dplyr::n(),
    .groups = "drop"
  ) |>
  dplyr::left_join(
    validation_windows,
    by = c(".split_id" = "split_id"),
    suffix = c("_actual", "_expected")
  )

if (
  nrow(submission_horizons) != 104L ||
  any(submission_horizons$start_actual != submission_horizons$start_expected) ||
  any(submission_horizons$end_actual != submission_horizons$end_expected) ||
  any(submission_horizons$weeks_actual != submission_horizons$weeks_expected)
) {
  print(submission_horizons)
  stop("Submission horizons do not match the four expected validation windows.")
}

exact_date_check <- submission |>
  dplyr::group_by(.split_id, uf_code) |>
  dplyr::summarise(
    dates = list(sort(date)),
    .groups = "drop"
  ) |>
  dplyr::left_join(
    validation_windows,
    by = c(".split_id" = "split_id")
  ) |>
  dplyr::mutate(
    expected_dates = purrr::map2(
      start,
      end,
      ~ seq(.x, .y, by = "7 days")
    ),
    dates_match = purrr::map2_lgl(
      dates,
      expected_dates,
      identical
    )
  )

if (!all(exact_date_check$dates_match)) {
  print(exact_date_check |>
          dplyr::filter(!dates_match))
  stop("At least one split/state does not contain the exact weekly date sequence.")
}

cat("Submission QA: PASS\n")

# =============================================================================
# 5. Live registry preflight
# =============================================================================

registry_before <- fetch_registry()
write_registry_snapshot(registry_before, before_registry_path)

if (nrow(registry_before) == 0L) {
  stop("No Mosqlimate records were returned for the expected model.")
}

production_before <- registry_before |>
  dplyr::filter(
    start == production_start,
    end == production_end
  ) |>
  dplyr::arrange(adm_1)

if (
  nrow(production_before) != 26L ||
  !setequal(production_before$adm_1, expected_states) ||
  any(production_before$commit != corrected_commit)
) {
  print(production_before)
  stop("Production forecast registry records are not in the expected state.")
}

production_ids_before <- sort(production_before$id)

all_validation_live <- validation_registry_records(registry_before)

unexpected_validation_commits <- setdiff(
  unique(all_validation_live$commit),
  c(old_validation_commit, corrected_commit)
)

if (length(unexpected_validation_commits) > 0L) {
  stop(
    "Unexpected commit(s) found in live validation records: ",
    paste(unexpected_validation_commits, collapse = ", ")
  )
}

old_live <- all_validation_live |>
  dplyr::filter(commit == old_validation_commit)

corrected_live <- all_validation_live |>
  dplyr::filter(commit == corrected_commit)

if (nrow(old_live) > 0L) {
  if (!file.exists(deletion_manifest_path)) {
    stop(
      "Deletion manifest is required before deleting existing validation records: ",
      deletion_manifest_path
    )
  }
  
  deletion_manifest <- readr::read_csv(
    deletion_manifest_path,
    show_col_types = FALSE
  ) |>
    dplyr::mutate(
      split_id = as.integer(split_id),
      id = as.integer(id),
      adm_1 = as.integer(adm_1),
      start = as.Date(start),
      end = as.Date(end)
    )
  
  if (
    nrow(deletion_manifest) != 104L ||
    !setequal(deletion_manifest$id, 8758:8861) ||
    any(deletion_manifest$commit != old_validation_commit) ||
    !setequal(deletion_manifest$adm_1, expected_states)
  ) {
    stop("Deletion manifest failed its fixed safety checks.")
  }
  
  if (!all(old_live$id %in% deletion_manifest$id)) {
    stop("Live old validation records include IDs not present in the approved manifest.")
  }
}

if (nrow(old_live) > 0L) {
  check_no_duplicate_keys(old_live, "Old validation registry set")
}

if (nrow(corrected_live) > 0L) {
  check_no_duplicate_keys(corrected_live, "Corrected validation registry set")
}

if (
  nrow(old_live) > 104L ||
  nrow(corrected_live) > 104L
) {
  stop("Unexpected number of live validation records.")
}

cat("\nMosqlimate preflight:\n")
cat("  Production records protected: ", nrow(production_before), "\n", sep = "")
cat("  Old validation records remaining: ", nrow(old_live), "\n", sep = "")
cat("  Corrected validation records already present: ", nrow(corrected_live), "\n", sep = "")

if (!execute_changes) {
  cat(
    "\nDRY RUN ONLY. No records were deleted or uploaded.\n",
    "Review the preflight output, then execute with:\n\n",
    "  Rscript dengue/state/10-submit_validation_forecasts.R --execute\n\n",
    sep = ""
  )
  
  quit(save = "no", status = 0L)
}

# =============================================================================
# 6. Delete remaining old validation records
# =============================================================================

if (nrow(old_live) > 0L) {
  cat("\nDeleting old validation predictions...\n")
  
  old_live <- old_live |>
    dplyr::arrange(split_id, adm_1)
  
  for (i in seq_len(nrow(old_live))) {
    row <- old_live[i, ]
    
    cat(
      "Deleting split ", row$split_id,
      ", state ", row$adm_1,
      ", prediction ID ", row$id,
      "...\n",
      sep = ""
    )
    
    delete_prediction_api(row$id)
    
    append_log_row(
      tibble::tibble(
        deleted_at = format(Sys.time(), tz = "UTC", usetz = TRUE),
        split_id = as.integer(row$split_id),
        id = as.integer(row$id),
        adm_1 = as.integer(row$adm_1),
        start = as.Date(row$start),
        end = as.Date(row$end),
        commit = as.character(row$commit)
      ),
      deletion_log_path
    )
  }
}

registry_after_delete <- fetch_registry()
validation_after_delete <- validation_registry_records(registry_after_delete)

old_after_delete <- validation_after_delete |>
  dplyr::filter(commit == old_validation_commit)

if (nrow(old_after_delete) != 0L) {
  print(old_after_delete)
  stop("Old validation predictions remain after deletion phase.")
}

cat("Old validation deletion: PASS\n")

# =============================================================================
# 7. Upload corrected validation predictions
# =============================================================================

corrected_existing <- validation_after_delete |>
  dplyr::filter(commit == corrected_commit)

if (nrow(corrected_existing) > 0L) {
  check_no_duplicate_keys(
    corrected_existing,
    "Corrected validation registry set before upload"
  )
}

existing_keys <- corrected_existing |>
  dplyr::transmute(
    key = paste(split_id, adm_1, sep = ":")
  ) |>
  dplyr::pull(key)

submission_groups <- submission |>
  dplyr::group_by(.split_id, uf_code) |>
  dplyr::group_split(.keep = TRUE)

if (length(submission_groups) != 104L) {
  stop("Expected 104 split/state submission groups.")
}

cat("\nUploading corrected validation predictions...\n")

for (data in submission_groups) {
  split_id <- unique(data$.split_id)
  uf_code <- unique(data$uf_code)
  key <- paste(split_id, uf_code, sep = ":")
  
  if (key %in% existing_keys) {
    cat(
      "Skipping split ", split_id,
      ", state ", uf_code,
      ": corrected prediction already exists.\n",
      sep = ""
    )
    next
  }
  
  expected_weeks <- validation_windows |>
    dplyr::filter(split_id == .env$split_id) |>
    dplyr::pull(weeks)
  
  if (nrow(data) != expected_weeks) {
    stop(
      "Unexpected number of weeks immediately before upload for split ",
      split_id,
      ", state ",
      uf_code,
      "."
    )
  }
  
  cat(
    "Uploading split ", split_id,
    ", state ", uf_code,
    ", ", nrow(data), " weeks...\n",
    sep = ""
  )
  
  new_id <- upload_prediction_api(
    data = data,
    split_id = split_id,
    uf_code = uf_code
  )
  
  append_log_row(
    tibble::tibble(
      uploaded_at = format(Sys.time(), tz = "UTC", usetz = TRUE),
      split_id = as.integer(split_id),
      id = as.integer(new_id),
      adm_1 = as.integer(uf_code),
      start = min(data$date),
      end = max(data$date),
      commit = corrected_commit
    ),
    upload_log_path
  )
  
  existing_keys <- c(existing_keys, key)
  
  cat("  -> new prediction ID: ", new_id, "\n", sep = "")
}

# =============================================================================
# 8. Final live-registry verification
# =============================================================================

registry_after <- fetch_registry()
write_registry_snapshot(registry_after, after_registry_path)

validation_after <- validation_registry_records(registry_after)

old_after <- validation_after |>
  dplyr::filter(commit == old_validation_commit)

corrected_after <- validation_after |>
  dplyr::filter(commit == corrected_commit)

if (nrow(old_after) != 0L) {
  stop("Old validation records are still present after resubmission.")
}

if (nrow(corrected_after) != 104L) {
  print(corrected_after)
  stop(
    "Expected 104 corrected validation registry records but found ",
    nrow(corrected_after),
    "."
  )
}

check_no_duplicate_keys(
  corrected_after,
  "Final corrected validation registry set"
)

final_summary <- corrected_after |>
  dplyr::group_by(split_id) |>
  dplyr::summarise(
    records = dplyr::n(),
    states = dplyr::n_distinct(adm_1),
    min_id = min(id),
    max_id = max(id),
    start = unique(start),
    end = unique(end),
    commits = paste(unique(commit), collapse = ", "),
    .groups = "drop"
  )

if (
  any(final_summary$records != 26L) ||
  any(final_summary$states != 26L) ||
  any(final_summary$commits != corrected_commit)
) {
  print(final_summary)
  stop("Final validation registry summary failed QA.")
}

if (!setequal(corrected_after$adm_1, expected_states)) {
  stop("Final corrected validation registry has an unexpected state set.")
}

production_after <- registry_after |>
  dplyr::filter(
    start == production_start,
    end == production_end
  ) |>
  dplyr::arrange(adm_1)

if (
  nrow(production_after) != 26L ||
  !identical(sort(production_after$id), production_ids_before) ||
  !setequal(production_after$adm_1, expected_states) ||
  any(production_after$commit != corrected_commit)
) {
  print(production_after)
  stop("Production prediction records changed during validation resubmission.")
}

cat("\n============================================================\n")
cat("Validation resubmission completed successfully.\n")
cat("============================================================\n\n")
print(final_summary)
cat("\nProduction records unchanged: PASS\n")
cat("Before-registry snapshot: ", before_registry_path, "\n", sep = "")
cat("After-registry snapshot:  ", after_registry_path, "\n", sep = "")
cat("Deletion log:             ", deletion_log_path, "\n", sep = "")
cat("Upload log:               ", upload_log_path, "\n", sep = "")

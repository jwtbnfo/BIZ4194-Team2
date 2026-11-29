# Run from the repository root:
# source("data/01_preprocess.R")
# prepared <- preprocess_claims()
# Or: Rscript R/01_preprocess.R data/raw/fraud_oracle.csv data/processed

clean_claims <- function(raw) {
  required <- c("FraudFound_P", "PolicyNumber", "RepNumber", "Year", "Age",
                "Deductible", "Month", "MonthClaimed", "DayOfWeekClaimed",
                "Fault", "NumberOfSuppliments", "PoliceReportFiled", "WitnessPresent")
  stopifnot(all(required %in% names(raw)))
  d <- raw
  for (v in names(d)) {
    if (is.character(d[[v]])) {
      d[[v]] <- trimws(d[[v]])
      d[[v]][d[[v]] == ""] <- NA_character_
    }
  }

  # "none" and "no change" are meaningful categories, NOT missing values
  for (v in c("Year", "PolicyNumber", "FraudFound_P", "Age", "Deductible")) {
    before <- as.character(d[[v]])
    d[[v]] <- suppressWarnings(as.numeric(before))
    if (any(!is.na(before) & is.na(d[[v]]))) stop("Non-numeric value in ", v)
  }
  if (anyNA(d$FraudFound_P) || !all(d$FraudFound_P %in% 0:1)) stop("Invalid target")
  if (anyNA(d$Year) || !all(d$Year %in% 1994:1996)) stop("Unexpected Year")
  if (anyNA(d$PolicyNumber) || anyDuplicated(d$PolicyNumber)) stop("Invalid/duplicate ID")
  
  # Working assumption: Age=0 is unknown, not a literal age
  d$Age_missing <- as.integer(is.na(d$Age) | d$Age == 0)
  d$Age[d$Age == 0] <- NA_real_

  # One source record uses 0 for claim month and weekday
  for (v in c("MonthClaimed", "DayOfWeekClaimed")) {
    d[[v]] <- as.character(d[[v]])
    d[[v]][d[[v]] == "0"] <- NA_character_
  }
  d
}

fit_recipe <- function(train, predictors) {
  numeric_vars <- intersect(c("Age", "Deductible", "Age_missing"), predictors)
  categorical_vars <- setdiff(predictors, numeric_vars)
  medians <- vapply(train[numeric_vars], function(x) {
    if (all(is.na(x))) stop("All-missing numeric predictor")
    median(x, na.rm = TRUE)
  }, numeric(1))
  levels_list <- lapply(train[categorical_vars], function(x) {
    x <- as.character(x)

    # Keep an explicit level for missing/unseen values, including future years
    sort(unique(c(x[!is.na(x)], "__UNKNOWN__")), method = "radix")
  })
  list(predictors = predictors, numeric = numeric_vars,
       categorical = categorical_vars, medians = medians, levels = levels_list)
}

apply_recipe <- function(d, recipe) {
  x <- d[, recipe$predictors, drop = FALSE]
  for (v in recipe$numeric) {
    x[[v]] <- as.numeric(x[[v]])
    x[[v]][is.na(x[[v]])] <- recipe$medians[[v]]
  }
  for (v in recipe$categorical) {
    z <- as.character(x[[v]])
    z[is.na(z) | !(z %in% recipe$levels[[v]])] <- "__UNKNOWN__"
    x[[v]] <- factor(z, levels = recipe$levels[[v]])
  }
  stopifnot(!anyNA(x))
  x
}

encode_numeric <- function(x, recipe) {
  # Full one-hot encoding: no artificial ordering of categorical labels
  pieces <- list()
  raw_names <- character()
  for (v in recipe$predictors) {
    if (v %in% recipe$numeric) {
      pieces[[length(pieces) + 1L]] <- as.numeric(x[[v]])
      raw_names <- c(raw_names, v)
    } else {
      for (lev in recipe$levels[[v]]) {
        pieces[[length(pieces) + 1L]] <- as.numeric(as.character(x[[v]]) == lev)
        raw_names <- c(raw_names, paste(v, lev, sep = "__"))
      }
    }
  }
  m <- do.call(cbind, pieces)
  colnames(m) <- make.names(raw_names, unique = TRUE)
  storage.mode(m) <- "double"
  m
}

prepare_feature_set <- function(splits, predictors) {
  recipe <- fit_recipe(splits$train, predictors)
  x_factor <- lapply(splits, apply_recipe, recipe = recipe)
  x_encoded <- lapply(x_factor, encode_numeric, recipe = recipe)

  # Only training data determine which columns to keep and how to scale them
  train_sd <- apply(x_encoded$train, 2, sd)
  keep <- is.finite(train_sd) & train_sd > 0
  if (!any(keep)) stop("No varying predictors")
  recipe$dropped_constant_columns <- colnames(x_encoded$train)[!keep]
  recipe$encoded_columns <- colnames(x_encoded$train)[keep]
  recipe$centers <- colMeans(x_encoded$train[, keep, drop = FALSE])
  recipe$scales <- train_sd[keep]

  # Scale continuous predictors only; keep one-hot columns and Age_missing 0/1.
  # This avoids giving extremely rare categories huge standardized magnitudes.
  scale_columns <- intersect(c("Age", "Deductible"), recipe$encoded_columns)
  recipe$scale_columns <- scale_columns
  result <- lapply(names(splits), function(split_name) {
    d <- splits[[split_name]]
    m <- x_encoded[[split_name]][, keep, drop = FALSE]
    for (v in scale_columns) {
      m[, v] <- (m[, v] - recipe$centers[[v]]) / recipe$scales[[v]]
    }
    stopifnot(all(is.finite(m)), nrow(m) == nrow(d))
    list(id = d$PolicyNumber, year = d$Year,
         y = factor(d$FraudFound_P, levels = c(0, 1)),
         y_numeric = as.integer(d$FraudFound_P),
         x_factor = x_factor[[split_name]], x_nn = m)
  })
  names(result) <- names(splits)
  result$recipe <- recipe
  result
}

preprocess_claims <- function(input = "src/raw/fraud_oracle.csv",
                              output = "src/processed",
                              exclude_months = TRUE) {
  raw <- read.csv(input, stringsAsFactors = FALSE, check.names = FALSE,
                  na.strings = c("", "NA"), fileEncoding = "UTF-8-BOM")
  if (anyDuplicated(names(raw))) stop("Duplicate column names")
  d <- clean_claims(raw)
  splits <- list(train = d[d$Year == 1994, , drop = FALSE],
                 valid = d[d$Year == 1995, , drop = FALSE],
                 test = d[d$Year == 1996, , drop = FALSE])
  if (any(vapply(splits, nrow, integer(1)) == 0L)) stop("Empty year split")

  additional <- c("Fault", "NumberOfSuppliments", "PoliceReportFiled", "WitnessPresent")
  
  # Year is for splitting only; identifiers are not model inputs
  excluded <- c("FraudFound_P", "PolicyNumber", "RepNumber", "Year")
  if (exclude_months) excluded <- c(excluded, "Month", "MonthClaimed")
  extended_predictors <- setdiff(names(d), excluded)
  basic_predictors <- setdiff(extended_predictors, additional)

  bundle <- list(
    settings = list(train_year = 1994, validation_year = 1995, test_year = 1996,
                    exclude_months = exclude_months, excluded = excluded,
                    additional_information = additional, oversampling = FALSE,
                    source_md5 = unname(tools::md5sum(input))),
    basic = prepare_feature_set(splits, basic_predictors),
    extended = prepare_feature_set(splits, extended_predictors)
  )
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  saveRDS(bundle, file.path(output, "preprocessed_claims.rds"))

  # RDS is authoritative: CSV does not preserve factor types or levels
  for (feature_set in c("basic", "extended")) {
    for (split_name in names(splits)) {
      b <- bundle[[feature_set]][[split_name]]
      meta <- data.frame(claim_id = b$id, Year = b$year, FraudFound_P = b$y_numeric)
      write.csv(cbind(meta, b$x_factor),
                file.path(output, paste0(feature_set, "_", split_name, "_factor.csv")),
                row.names = FALSE, na = "")
      write.csv(cbind(meta, b$x_nn),
                file.path(output, paste0(feature_set, "_", split_name, "_nn.csv")),
                row.names = FALSE, na = "")
    }
  }
  
  # Record row counts and feature-only quality checks; no test-label analysis
  quality <- data.frame(
    check = c("rows", "columns", "duplicate_rows", "Age_zero_assumed_unknown",
              "MonthClaimed_zero", "DayOfWeekClaimed_zero"),
    value = c(nrow(raw), ncol(raw), sum(duplicated(raw)),
              sum(raw$Age == 0, na.rm = TRUE),
              sum(raw$MonthClaimed == "0", na.rm = TRUE),
              sum(raw$DayOfWeekClaimed == "0", na.rm = TRUE)))
  write.csv(quality, file.path(output, "quality_checks.csv"), row.names = FALSE)
  split_counts <- data.frame(split = names(splits), year = c(1994, 1995, 1996),
                             rows = vapply(splits, nrow, integer(1)))
  write.csv(split_counts, file.path(output, "split_counts.csv"), row.names = FALSE)
  capture.output(sessionInfo(), file = file.path(output, "session_info.txt"))
  message("Saved: ", file.path(output, "preprocessed_claims.rds"))
  print(quality, row.names = FALSE)
  print(split_counts, row.names = FALSE)
  invisible(bundle)
}

# Source only defines functions; run explicitly from RStudio as shown below.
# prepared <- preprocess_claims()
# CLI executes immediately, using optional input and output arguments.
if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  input <- if (length(args) >= 1L) args[[1]] else "src/raw/fraud_oracle.csv"
  output <- if (length(args) >= 2L) args[[2]] else "src/processed"
  preprocess_claims(input, output)
}
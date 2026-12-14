# =============================================================================
# MERIDIAN — Enviromics & Adaptation Functions
# Environmental covariate analysis, typology, reaction norms
# =============================================================================

# ---------------------------------------------------------------------------
# Phenotypic Adaptation (GxE Based)
# ---------------------------------------------------------------------------

#' Run Mega-Environment Analysis (Which-won-where)
#' Natively computes winning genotypes per environment and groups them.
#' @param df Data frame
#' @param gen_col Genotype column name
#' @param env_col Environment column name
#' @param trait Trait column name
#' @return List with env_strat dataframe
#' @param direction Selection objective: higher or lower
#' @noRd
run_mega_envs <- function(df, gen_col, env_col, trait, direction = "higher") {
  d <- data.frame(GEN = as.character(df[[gen_col]]), ENV = as.character(df[[env_col]]), Y = df[[trait]])
  d <- d[is.finite(d$Y), , drop = FALSE]
  means <- stats::aggregate(Y ~ GEN + ENV, d, mean)
  out <- do.call(rbind, lapply(split(means, means$ENV), function(x) {
    best <- if (identical(direction, "lower")) min(x$Y) else max(x$Y)
    winners <- paste(sort(x$GEN[abs(x$Y-best) < 1e-10]), collapse = ", ")
    data.frame(ENV = x$ENV[1], MEGA_ENV = paste0("Winner: ", winners), MEAN = best,
               Winning_Genotype = winners, N_Genotypes = nrow(x),
               Coverage = nrow(x)/length(unique(d$GEN)))
  }))
  list(env_strat = out, method = "Exploratory grouping by observed winner; unequal coverage is reported, not validated mega-environments", direction = direction)
}

#' Run Finlay-Wilkinson Reaction Norms
#' Computes the environmental index and fits regressions for each genotype.
#' @param df Data frame
#' @param gen_col Genotype column name
#' @param env_col Environment column name
#' @param trait Trait column name
#' @return Data frame with fitted lines and scatter data
#' @noRd
run_finlay_wilkinson <- function(df, gen_col, env_col, trait) {
  input <- prepare_gge_data(df, gen_col, env_col, trait)
  M <- input$matrix
  env_mean <- colMeans(M)
  index <- env_mean - mean(env_mean)
  d <- data.frame(GEN = as.character(df[[gen_col]]), ENV = as.character(df[[env_col]]), mean_val = df[[trait]])
  d <- stats::aggregate(mean_val ~ GEN + ENV, d, mean)
  d$EI <- unname(index[as.character(d$ENV)])
  fits <- lapply(split(d, d$GEN), function(x) {
    fit <- if (nrow(x) >= 2 && stats::var(x$EI) > 1e-12) stats::lm(mean_val ~ EI, x) else NULL
    data.frame(GEN = x$GEN[1], slope = if (!is.null(fit)) unname(stats::coef(fit)[2]) else NA_real_,
               intercept = if (!is.null(fit)) unname(stats::coef(fit)[1]) else mean(x$mean_val), N_Envs = nrow(x))
  })
  slopes <- do.call(rbind, fits)
  names(d)[1:2] <- c(gen_col, env_col); names(slopes)[1] <- gen_col
  env_means <- data.frame(ENV = names(env_mean), env_mean = unname(env_mean), EI = unname(index))
  names(env_means)[1] <- env_col
  list(fw_data = d, gen_slopes = slopes, env_means = env_means, n_imputed = input$n_imputed,
       method = "Regression uses observed means only; environmental index uses the completed additive-imputation table")
}


# ---------------------------------------------------------------------------
# Enviromics Strategies (Covariate Based)
# ---------------------------------------------------------------------------

#' Compute Environmental Typology (PCA)
#' @param env_data Data frame with environmental covariates
#' @param env_col Column name representing environments
#' @return prcomp object and formatted data
#' @noRd
compute_env_pca <- function(env_data, env_col) {
  validate_covariate_keys(env_data, env_col)
  cols <- setdiff(names(env_data)[vapply(env_data, is.numeric, logical(1))], env_col)
  cols <- cols[vapply(env_data[cols], function(x) sum(is.finite(x)) >= 2 && stats::sd(x[is.finite(x)]) > 0, logical(1))]
  num <- env_data[cols]
  keep <- if (length(cols)) apply(as.matrix(num), 1, function(x) all(is.finite(x))) else rep(FALSE, nrow(env_data))
  num <- num[keep, , drop = FALSE]
  if (ncol(num) < 2 || nrow(num) < 2) return(NULL)
  nonconstant <- vapply(num, function(x) stats::sd(x) > 0, logical(1))
  num <- num[nonconstant]
  if (ncol(num) < 2) return(NULL)
  list(pca_res = stats::prcomp(num, scale. = TRUE), env_labels = env_data[[env_col]][keep],
       num_data = num, excluded_environments = env_data[[env_col]][!keep], excluded_columns = setdiff(cols, names(num)))
}


#' Compute Covariate-Phenotype Correlations
#' @param env_data Environmental covariates
#' @param env_means Data frame from run_finlay_wilkinson (contains env_mean)
#' @param env_col Column name for environments
#' @return Correlation matrix
#' @noRd
compute_covariate_correlations <- function(env_data, env_means, env_col) {
  validate_covariate_keys(env_data, env_col)
  validate_covariate_keys(env_means, env_col)
  env_data[[env_col]] <- as.character(env_data[[env_col]])
  env_means[[env_col]] <- as.character(env_means[[env_col]])
  merged <- dplyr::inner_join(env_data, env_means, by = env_col)
  cols <- setdiff(names(merged)[vapply(merged, is.numeric, logical(1))], env_col)
  num <- merged[cols]
  num[] <- lapply(num, function(x) { x[!is.finite(x)] <- NA_real_; x })
  keep <- vapply(num, function(x) sum(!is.na(x)) >= 2 && stats::sd(x, na.rm = TRUE) > 0, logical(1))
  num <- num[keep]
  if (ncol(num) < 2 || nrow(num) < 3) return(NULL)
  list(cor_mat = stats::cor(num, use = "pairwise.complete.obs"), merged_data = merged,
       pair_counts = crossprod(!is.na(as.matrix(num))))
}

validate_covariate_keys <- function(data, env_col) {
  if (!env_col %in% names(data)) stop("Environmental covariates must include the mapped environment column: ", env_col)
  x <- data[[env_col]]
  if (anyNA(x) || any(!nzchar(trimws(as.character(x)))) || anyDuplicated(x))
    stop("Environmental covariates require one uniquely identified row per environment.")
  invisible(TRUE)
}

# ---------------------------------------------------------------------------
# NASA POWER Weather Fetching & Indexing
# ---------------------------------------------------------------------------

#' Parse dates robustly from various formats
#' @param date_val Vector or single value of dates in char, factor, numeric, or date format
#' @return Date vector
#' @examples
#' parse_date_robustly(c("2026-05-21", "21/05/2026", "46163"))
#' @export
parse_date_robustly <- function(date_val) {
  if (is.null(date_val) || length(date_val) == 0) return(as.Date(character(0)))

  if (inherits(date_val, "Date")) {
    return(as.Date(date_val))
  }
  if (inherits(date_val, "POSIXt")) {
    tz <- attr(date_val, "tzone")
    if (!length(tz) || !nzchar(tz[1])) tz <- ""
    return(as.Date(date_val, tz = tz[1]))
  }

  date_char <- as.character(date_val)
  parsed_dates <- rep(as.Date(NA), length(date_char))

  formats_to_try <- c(
    "%Y-%m-%d", "%Y/%m/%d", "%d/%m/%Y", "%m/%d/%Y",
    "%Y%m%d", "%d-%m-%Y", "%m-%d-%Y"
  )

  for (i in seq_along(date_char)) {
    val <- date_char[i]
    if (is.na(val) || trimws(val) == "") next

    if (suppressWarnings(!is.na(as.numeric(val)))) {
      num_val <- as.numeric(val)
      if (num_val > 10000 && num_val < 60000) {
        parsed_dates[i] <- as.Date(num_val, origin = "1899-12-30")
        next
      }
    }

    for (fmt in formats_to_try) {
      d <- as.Date(val, format = fmt)
      if (!is.na(d)) {
        yr <- as.numeric(format(d, "%Y"))
        if (!is.na(yr) && yr >= 1900 && yr <= 2100) {
          parsed_dates[i] <- d
          break
        }
      }
    }

    if (is.na(parsed_dates[i])) {
      d <- tryCatch(as.Date(val), error = function(e) as.Date(NA))
      if (!is.na(d)) {
        yr <- as.numeric(format(d, "%Y"))
        if (!is.na(yr) && yr >= 1900 && yr <= 2100) {
          parsed_dates[i] <- d
        }
      }
    }
  }

  parsed_dates
}

#' Fetch daily weather parameters from NASA POWER API
#' @param lat Numeric latitude
#' @param lon Numeric longitude
#' @param start_date R Date object
#' @param end_date R Date object
#' @return A data frame with daily weather variables, or NULL for missing
#'   coordinates or dates. Raises an error when the weather service is unavailable.
#' @examples
#' \dontrun{
#' weather <- fetch_nasa_weather(
#'   52.13, -106.63, as.Date("2025-05-10"), as.Date("2025-05-15")
#' )
#' }
#' @export
fetch_nasa_weather <- function(lat, lon, start_date, end_date) {
  if (is.na(lat) || is.na(lon) || is.na(start_date) || is.na(end_date)) {
    return(NULL)
  }

  if (!requireNamespace("nasapower", quietly = TRUE)) {
    stop("Install the optional 'nasapower' package to retrieve weather.", call. = FALSE)
  }
  if (!is.finite(lat) || abs(lat) > 90 || !is.finite(lon) || abs(lon) > 180 || end_date < start_date) {
    stop("Check latitude, longitude and the order of the requested dates.", call. = FALSE)
  }
  s_str <- format(start_date, "%Y-%m-%d")
  e_str <- format(end_date, "%Y-%m-%d")

  max_retries <- 1
  daily_weather <- NULL

  for (attempt in seq_len(max_retries + 1)) {
    daily_weather <- tryCatch({
      nasapower::get_power(
        community = "ag",
        lonlat = c(as.numeric(lon), as.numeric(lat)),
        pars = c("T2M_MAX", "T2M_MIN", "PRECTOTCORR", "RH2M", "ALLSKY_SFC_SW_DWN"),
        dates = c(s_str, e_str),
        temporal_api = "daily"
      )
    }, error = function(e) {
      if (attempt <= max_retries) {
        Sys.sleep(1)
      }
      NULL
    })

    if (!is.null(daily_weather)) break
  }

  if (is.null(daily_weather) || nrow(daily_weather) == 0) {
    stop("NASA POWER API call failed or is unavailable. Please check your internet connection.", call. = FALSE)
  }

  as.data.frame(daily_weather)
}

#' Calculate summary agroclimatic indices from daily weather series
#' @param daily_weather Data frame containing daily variables
#' @param dtf_mean Mean days to flowering (optional)
#' @param dtm_mean Mean days to maturity (optional)
#' @return A single-row data frame with computed indices. Missing measurements
#'   and -999 are omitted. An index with no observed days is missing.
#'   Totals for incomplete series cover only observed days.
#' @details Growing degree days use a base temperature of 10 degrees Celsius.
#'   Reproductive heat-stress days count maximum temperatures above 30 degrees
#'   Celsius. These fixed thresholds are not crop-specific calibrations.
#' @examples
#' daily <- data.frame(
#'   T2M_MAX = c(25, 27, 24), T2M_MIN = c(15, 17, 14),
#'   PRECTOTCORR = c(2, 5, 0), RH2M = c(60, 70, 50),
#'   ALLSKY_SFC_SW_DWN = c(18, 20, 15)
#' )
#' calculate_enviromic_indices(daily)
#' @export
calculate_enviromic_indices <- function(daily_weather, dtf_mean = NULL, dtm_mean = NULL) {
  if (is.null(daily_weather) || nrow(daily_weather) == 0) {
    return(data.frame(
      MeanTemp_C = as.numeric(NA),
      TotalRainfall_mm = as.numeric(NA),
      GDD = as.numeric(NA),
      MeanRH_pct = as.numeric(NA),
      TotalSolar_MJ = as.numeric(NA)
    ))
  }

  # Missing observations, including the POWER fill value, are never zero rainfall.
  series <- function(name) {
    x <- daily_weather[[name]]
    if (is.null(x)) return(rep(NA_real_, nrow(daily_weather)))
    x <- as.numeric(as.character(x))
    x[!is.finite(x) | x == -999] <- NA_real_
    x
  }
  summarise_days <- function(x, fun) {
    if (all(is.na(x))) return(NA_real_)
    round(fun(x, na.rm = TRUE), 2)
  }
  tmax <- series("T2M_MAX")
  temp <- (tmax + series("T2M_MIN")) / 2
  rain <- series("PRECTOTCORR")
  degree_days <- pmax(temp - 10, 0)
  res <- data.frame(
    MeanTemp_C = summarise_days(temp, mean),
    TotalRainfall_mm = summarise_days(rain, sum),
    GDD = summarise_days(degree_days, sum),
    MeanRH_pct = summarise_days(series("RH2M"), mean),
    TotalSolar_MJ = summarise_days(series("ALLSKY_SFC_SW_DWN"), sum)
  )

  n <- nrow(daily_weather)
  boundary <- function(day, default) {
    if (is.null(day) || is.na(day)) return(default)
    if (!is.finite(day) || round(day) < 1) stop("Stage dates must be positive days from planting.")
    min(n, round(day))
  }
  flowering <- boundary(dtf_mean, 0)
  maturity <- boundary(dtm_mean, n)
  if (flowering > maturity) stop("Days to flowering cannot exceed days to maturity.")
  days <- seq_len(n)
  stages <- list()
  if (flowering > 0) stages$Veg <- days <= flowering
  if (flowering > 0 || (!is.null(dtm_mean) && !is.na(dtm_mean))) {
    stages$Rep <- days > flowering & days <= maturity
  }
  if (!is.null(dtm_mean) && !is.na(dtm_mean)) stages$Late <- days > maturity
  for (stage in names(stages)) {
    idx <- stages[[stage]]
    res[[paste0("GDD_", stage)]] <- summarise_days(degree_days[idx], sum)
    res[[paste0("TotalRainfall_", stage)]] <- summarise_days(rain[idx], sum)
    res[[paste0("MeanTemp_", stage)]] <- summarise_days(temp[idx], mean)
    if (stage == "Rep") res$HeatStressDays_Rep <- summarise_days(tmax[idx] > 30, sum)
  }
  res
}

environment_columns <- function(data) {
  patterns <- c(env = "^(env|site|loc)", lat = "^lat", lon = "^lon",
                planting = "plant", harvest = "harvest")
  vapply(patterns, function(pattern) {
    grep(pattern, names(data), ignore.case = TRUE, value = TRUE)[1L]
  }, character(1))
}

crop_duration <- function(planting, harvest) {
  days <- as.numeric(harvest - planting)
  valid <- days[is.finite(days) & days >= 30 & days <= 200]
  if (length(valid)) round(mean(valid)) else 120
}

#' Process environmental covariates table and calculate derived indices
#' @param env_data Input data frame with Environment, Latitude, Longitude, PlantingDate, HarvestDate
#' @param dtf_means Optional named numeric vector of mean days to flowering per environment
#' @param dtm_means Optional named numeric vector of mean days to maturity per environment
#' @param session Optional Shiny session object
#' @return One row per environment, including weather indices. In the absence
#'   of location or date columns the original data are returned.
#' @details Requests site coordinates and date ranges from 'NASA POWER' using
#'   the optional 'nasapower' package. Missing harvest dates use the mean
#'   observed duration between 30 and 200 days, or 120 days if none qualify.
#' @examples
#' \dontrun{
#' environments <- data.frame(
#'   Environment = "E1", Latitude = 52.13, Longitude = -106.63,
#'   PlantingDate = "2025-05-10", HarvestDate = "2025-09-15"
#' )
#' process_environmental_covariates(environments)
#' }
#' @export
process_environmental_covariates <- function(env_data, dtf_means = NULL, dtm_means = NULL, session = NULL) {
  if (is.null(env_data) || nrow(env_data) == 0) return(env_data)

  keys <- environment_columns(env_data)
  env_col <- keys[["env"]]
  if (is.na(env_col)) stop("An 'Environment' column is required in the environmental data.", call. = FALSE)
  if (anyNA(keys)) return(env_data)
  check <- validate_environmental_data(env_data)
  if (!check$valid) stop(paste(check$errors, collapse = " "), call. = FALSE)
  p_dates <- parse_date_robustly(env_data[[keys[["planting"]]]])
  h_dates <- parse_date_robustly(env_data[[keys[["harvest"]]]])
  missing <- is.na(h_dates)
  if (any(missing)) h_dates[missing] <- p_dates[missing] + crop_duration(p_dates, h_dates)

  n_envs <- nrow(env_data)
  indices_list <- vector("list", n_envs)
  latitudes <- as.numeric(as.character(env_data[[keys[["lat"]]]]))
  longitudes <- as.numeric(as.character(env_data[[keys[["lon"]]]]))
  for (i in seq_len(n_envs)) {
    env_name <- as.character(env_data[[env_col]][i])
    if (!is.null(session)) {
      shiny::incProgress(
        amount = 1 / n_envs,
        detail = paste("Fetching weather for", env_name), session = session
      )
    }

    stage <- function(x) if (env_name %in% names(x)) x[[env_name]] else NULL
    daily <- fetch_nasa_weather(latitudes[i], longitudes[i], p_dates[i], h_dates[i])
    indices_list[[i]] <- calculate_enviromic_indices(daily, stage(dtf_means), stage(dtm_means))
  }

  # Results are collected in input order. Avoid joining a second time on the
  # environment label, which would coerce numeric IDs or multiply repeated keys.
  indices <- dplyr::bind_rows(indices_list)
  sites <- data.frame(Environment = env_data[[env_col]], Latitude = latitudes,
                      Longitude = longitudes, PlantingDate = p_dates, HarvestDate = h_dates)
  names(sites)[1L] <- env_col
  extras <- setdiff(names(env_data), c(keys, names(indices)))
  data.frame(sites, indices, env_data[extras], check.names = FALSE, row.names = NULL)
}

# Use observed plot means for both the interactive and exported climate plots.
climate_means <- function(db, trait) {
  env <- db$env_data
  key <- environment_columns(env)[["env"]]
  validate_covariate_keys(env, key)
  env[[key]] <- as.character(env[[key]])
  means <- tapply(db$data[[trait]], db$data[[db$env_col]], mean, na.rm = TRUE)
  env$Trait_Mean <- as.numeric(means[match(env[[key]], names(means))])
  env[is.finite(env$Trait_Mean), , drop = FALSE]
}

climate_columns <- function(env) {
  numeric_cols <- names(env)[vapply(env, is.numeric, logical(1))]
  setdiff(numeric_cols, c(environment_columns(env), "Trait_Mean"))
}

climate_correlations <- function(env) {
  columns <- climate_columns(env)
  r <- vapply(columns, function(column) {
    keep <- is.finite(env[[column]]) & is.finite(env$Trait_Mean)
    x <- env[[column]][keep]
    y <- env$Trait_Mean[keep]
    if (length(x) < 3L || stats::sd(x) == 0 || stats::sd(y) == 0) return(NA_real_)
    stats::cor(x, y)
  }, numeric(1))
  r <- sort(r[is.finite(r)])
  data.frame(Covariate = factor(names(r), levels = names(r)), Correlation = unname(r))
}

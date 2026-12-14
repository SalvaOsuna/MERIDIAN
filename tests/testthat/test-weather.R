test_that("weather queries require a click and expire when stage inputs change", {
  requests <- new.env()
  requests$count <- 0L
  local_mocked_bindings(fetch_nasa_weather = function(...) {
    requests$count <- requests$count + 1L
    data.frame(T2M_MAX = rep(25, 100), T2M_MIN = 15, PRECTOTCORR = 1)
  })
  shiny::testServer(mod_data_upload_server, {
    load_example()
    session$setInputs(col_env = "Environment", col_pheno_flowering = "DaysToFlowering",
      col_gen = "Genotype", col_rep = "Rep", col_traits = "GrainYield")
    expect_equal(processed_env_data(), raw_env_data())
    expect_equal(requests$count, 0L)
    session$setInputs(fetch_weather = 1)
    expect_equal(requests$count, 5L)
    expect_true("GDD_Veg" %in% names(processed_env_data()))
    session$setInputs(col_traits = "PlantHeight")
    expect_true(weather_current())
    session$setInputs(col_pheno_flowering = "")
    expect_equal(processed_env_data(), raw_env_data())
    expect_equal(requests$count, 5L)
  })
})

test_that("site keys and dates are checked before retrieving weather", {
  env <- data.frame(Site = c(9, 2), Latitude = 45, Longitude = 15,
    PlantingDate = "2024-01-01", HarvestDate = c("2024-04-10", NA), Soil = c(1, 2))
  local_mocked_bindings(fetch_nasa_weather = function(lat, lon, start_date, end_date) {
    expect_equal(as.numeric(end_date - start_date), 100)
    data.frame(T2M_MAX = 25, T2M_MIN = 15)
  })
  out <- process_environmental_covariates(env)
  expect_identical(out$Site, env$Site)
  expect_identical(out$Soil, env$Soil)
  expect_equal(out$GDD, c(10, 10))
  expect_error(process_environmental_covariates(rbind(env, env)), "uniquely")
  env$HarvestDate[2] <- "bad date"
  expect_error(process_environmental_covariates(env), "invalid dates")
  env$Site <- NULL
  expect_false(validate_environmental_data(env)$valid)
})

test_that("weather gaps cannot be confused with zero precipitation", {
  daily <- data.frame(T2M_MAX = c(-999, 25), T2M_MIN = c(15, 15), PRECTOTCORR = c(NA, 0))
  values <- calculate_enviromic_indices(daily, 1, 2)
  expect_equal(values$MeanTemp_C, 20)
  expect_equal(values$TotalRainfall_mm, 0)
  expect_true(is.na(values$TotalRainfall_Veg))
  expect_true(is.na(values$TotalSolar_MJ))
  expect_equal(values$HeatStressDays_Rep, 0)
  expect_error(calculate_enviromic_indices(daily, 2, 1), "exceed")
})

test_that("numeric site IDs and different column names work throughout adaptation", {
  db <- example_bundle()
  db$data$Environment <- match(db$data$Environment, db$env_data$Environment)
  db$env_data$Site <- seq_len(nrow(db$env_data))
  db$env_data$Environment <- NULL
  db$env_data$constant <- 5
  db$env_data$absent <- NA_real_
  merged <- climate_means(db, "GrainYield")
  expect_equal(nrow(merged), 5L)
  results <- climate_correlations(merged)
  expect_true(all(is.finite(results$Correlation)))
  expect_false(any(c("constant", "absent", "Site") %in% results$Covariate))
  data_result <- list(data_bundle = shiny::reactive(db))
  shiny::testServer(mod_adaptation_server, args = list(data_result = data_result), {
    session$setInputs(trait = "GrainYield", direction = "higher", run_adaptation = 1,
                      climatic_covariate = "MeanTemp_C")
    expect_equal(nrow(adapt_results()$env_cor$merged_data), 5L)
    expect_match(output$plot_climatic_driver, "MeanTemp_C", fixed = TRUE)
    expect_match(output$plot_env_map, "Geo-Spatial Trial Map", fixed = TRUE)
  })
})

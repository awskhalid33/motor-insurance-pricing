source("R/reference_tariff.R")
source("R/training_exploration.R")
source("R/reference_reporting.R")

config <- targets::tar_read(config)

results <- analyse_training_rating_factors(
    targets::tar_read(training_data),
    config,
    targets::tar_read(large_loss_analysis)
)

path <- export_training_rating_factors(
    results,
    config$paths$tables
)

print(
    subset(
        results,
        Factor %in% c("DriverAge", "VehiclePower")
    ),
    row.names = FALSE
)

cat("\nResults saved to:", path, "\n")

source("R/reference_reporting.R")

config <- targets::tar_read(config)

results <- read.csv(
    file.path(
        config$paths$tables,
        "training_rating_factors.csv"
    )
)

paths <- export_training_rating_figures(
    results,
    config$paths$figures
)

print(paths)

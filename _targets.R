library(targets)

source("R/config.R")

# Read and validate the modelling assumptions
list(
    tar_target(
        config_file,
        "config.yml",
        format = "file"
    ),

    tar_target(
        config,
        read_config(config_file)
    )
)

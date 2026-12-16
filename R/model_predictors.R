# Define the permitted pricing predictors
pricing_predictors <- function() {

    c(
        "Area",
        "VehPower",
        "VehAge",
        "DrivAge",
        "BonusMalus",
        "VehBrand",
        "VehGas",
        "Density",
        "Region"
    )
}


# Extract the permitted explanatory variables
select_pricing_predictors <- function(data) {

    variables <- pricing_predictors()

    if (!all(variables %in% names(data))) {
        stop("Required pricing predictors are missing.",
             call. = FALSE)
    }

    predictors <- data[
        ,
        variables,
        drop = FALSE
    ]

    stopifnot(
        identical(names(predictors), variables),
        nrow(predictors) == nrow(data),
        !anyNA(predictors)
    )

    predictors
}

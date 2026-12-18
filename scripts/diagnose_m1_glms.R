source("R/m1_glm_checks.R")

run_m1_glm_checks <- function() {
    # Load project functions in a separate environment.
    project <- new.env(parent = globalenv())
    for (path in list.files("R", pattern = "[.]R$", full.names = TRUE)) {
        sys.source(path, envir = project)
    }
    training <- targets::tar_read(training_data)
    results <- diagnose_m1_glms(
        training, targets::tar_read(actuarial_tariff), targets::tar_read(config),
        project$initial_rating_groups(training$eligible)
    )
    headings <- c("Fitted models", "Residual distributions", "Frequency by exposure",
                  "Annual frequency by fitted band", "Capped severity by fitted band",
                  "Ten factor levels with the fewest recorded claims")
    for (i in seq_along(results)) {
        cat("\n", i, ". ", headings[i], "\n\n", sep = "")
        table <- results[[i]]
        if (names(results)[i] == "level_support") table <- head(table, 10L)
        print(table, digits = 6, row.names = FALSE)
    }
    cat("\nTraining GLM checks passed. No models or project files were changed.\n")
    invisible(results)
}

if (sys.nframe() == 0L) run_m1_glm_checks()

test_that("reconciliation tables are exported correctly", {

    root <- tempfile("table-export-")

    tryCatch({

        output_dir <- file.path(root, "tables")

        # Create synthetic actuarial results
        summary <- list(
            groups = data.frame(
                Group = "Eligible",
                Policies = 10
            ),
            portfolio = data.frame(
                Exposure = 7.5,
                RecordedLoss = 1250
            ),
            actuarial = data.frame(
                Metric = "Annual loss cost",
                Value = 1250 / 7.5
            )
        )

        sensitivity <- list(
            portfolio = data.frame(
                Scenario = "Primary",
                AnnualLossCost = 1250 / 7.5
            ),
            missing_losses = data.frame(
                AssumedProportion = 0.5,
                HypotheticalAdditionalLoss = 500
            )
        )

        expected <- list(
            reconciliation_groups = summary$groups,
            reconciliation_portfolio = summary$portfolio,
            reconciliation_actuarial = summary$actuarial,
            reconciliation_sensitivity = sensitivity$portfolio,
            missing_loss_sensitivity = sensitivity$missing_losses
        )

        paths <- export_reconciliation_tables(
            summary,
            sensitivity,
            output_dir
        )

        expect_identical(
            basename(paths),
            paste0(names(expected), ".csv")
        )

        expect_true(all(file.exists(paths)))

        # Compare the exported results with the original tables
        for (i in seq_along(paths)) {

            observed <- read.csv(
                paths[i],
                stringsAsFactors = FALSE
            )

            expect_identical(
                names(observed),
                names(expected[[i]])
            )

            expect_equal(
                observed,
                expected[[i]],
                tolerance = 1e-10
            )
        }

    }, finally = {

        unlink(root, recursive = TRUE)
    })
})

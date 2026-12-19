# Audit the training design before fitting the first boosted insurance model.
source("R/model_predictors.R")
source("R/m2_design.R")

config <- targets::tar_read(config)
training <- targets::tar_read(training_data)
plan <- m2_design(config)

cat("\n1. Fold rotation\n\n")
print(plan$rotation, row.names = FALSE)
cat("\n2. Frequency candidates\n\n")
print(plan$frequency, row.names = FALSE)
cat("\n3. Severity candidates\n\n")
print(plan$severity, row.names = FALSE)

results <- audit_m2_design(training, config)
cat("\n4. Fitting and scoring rows, encoded columns and caps\n\n")
print(results[, 1:7], row.names = FALSE, digits = 8)
cat("\n5. Unseen factor values mapped to the fitting mode\n\n")
print(colSums(results[, c("Area", "VehBrand", "VehGas", "Region")]))
unseen <- rowSums(results[, c("Area", "VehBrand", "VehGas", "Region")])
if (any(unseen > 0)) print(results[unseen > 0, ], row.names = FALSE)
cat("\n6. Assessment coverage\n\n")
print(aggregate(ScoringRows ~ Component, subset(results, Stage == "Assessment"), sum),
      row.names = FALSE)
cat("\nTraining design verified. No insurance models were fitted.\n")

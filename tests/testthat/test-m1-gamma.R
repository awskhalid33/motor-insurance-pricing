test_that("the ordinary fit is retained when the Gamma model converges", {
    claims <- data.frame(
        band = factor(rep(1:3, each = 4)),
        amount = c(100, 220, 80, 350, 175, 210, 310, 240, 500, 340, 440, 610)
    )
    original <- glm(amount ~ band, family = Gamma("log"), data = claims)
    fitted_model <- glm(
        amount ~ band, family = Gamma("log"), data = claims,
        method = fit_m1_gamma, model = FALSE
    )
    expect_false(fitted_model$severity_retry)
    expect_equal(coef(fitted_model), coef(original), tolerance = 1e-12)
    expect_equal(
        predict(fitted_model, newdata = claims, type = "response"),
        predict(original, newdata = claims, type = "response"),
        tolerance = 1e-12
    )
})

test_that("a retry preserves the fitted Gamma model and group means", {
    claims <- data.frame(
        band = factor(rep(1:2, each = 3)),
        amount = c(100, 110, 120, 200, 250, 300)
    )
    fitted_model <- suppressMessages(glm(
        amount ~ band, family = Gamma("log"), data = claims,
        method = fit_m1_gamma, control = glm.control(maxit = 1L)
    ))
    expect_true(fitted_model$severity_retry)
    expect_true(fitted_model$converged)
    expect_equal(fitted_model$family$family, "Gamma")
    expect_equal(fitted_model$family$link, "log")
    expect_equal(unname(fitted(fitted_model)), rep(c(110, 250), each = 3),
                 tolerance = 1e-7)
})

test_that("a large claim is retained when estimating severity", {
    claims <- expand.grid(a = factor(1:20), b = factor(1:20), k = 1:2)
    claims$amount <- 1000
    claims$amount[1] <- 4075400
    fitted_model <- suppressMessages(glm(
        amount ~ a + b, data = claims, family = Gamma("log"),
        control = glm.control(maxit = 100L), method = fit_m1_gamma
    ))
    expect_true(fitted_model$converged)
    expect_equal(nobs(fitted_model), nrow(claims))
    expect_equal(max(fitted_model$y), 4075400)
    expect_true(all(is.finite(coef(fitted_model))))
    expect_true(all(fitted(fitted_model) > 0))
})

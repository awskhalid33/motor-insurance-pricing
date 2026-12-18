# Establish the spline specifications using fitting observations
fit_actuarial_splines <- function(
    policies,
    geography = c("area", "density")
) {

    geography <- match.arg(geography)

    knots <- list(
        DrivAge = c(25, 50),
        VehAge = c(3, 10),
        BonusMalus = c(60, 100)
    )

    if (geography == "density") {

        knots$Density <- c(500, 2000)
    }

    specification <- lapply(
        names(knots),
        function(name) {

            values <- policies[[name]]

            stopifnot(
                is.numeric(values),
                all(is.finite(values))
            )

            boundaries <- range(values)

            stopifnot(
                boundaries[1] < min(knots[[name]]),
                boundaries[2] > max(knots[[name]])
            )

            list(
                knots = knots[[name]],
                boundaries = boundaries,
                logarithmic = name == "Density"
            )
        }
    )

    names(specification) <- names(knots)

    specification
}


# Construct the spline basis using the fitted specification
append_actuarial_splines <- function(
    rating,
    policies,
    specification
) {

    for (name in names(specification)) {

        spec <- specification[[name]]

        values <- policies[[name]]

        stopifnot(
            is.numeric(values),
            all(is.finite(values))
        )

        # Restrict predictions to the observed fitting range
        values <- pmin(
            pmax(values, spec$boundaries[1]),
            spec$boundaries[2]
        )

        knots <- spec$knots

        boundaries <- spec$boundaries

        if (spec$logarithmic) {

            stopifnot(all(values >= 0))

            values <- log1p(values)

            knots <- log1p(knots)

            boundaries <- log1p(boundaries)
        }

        basis <- splines::ns(
            values,
            knots = knots,
            Boundary.knots = boundaries,
            intercept = FALSE
        )

        colnames(basis) <- paste0(
            name,
            "Spline",
            seq_len(ncol(basis))
        )

        rating <- cbind(
            rating,
            as.data.frame(basis)
        )
    }

    rating
}


# Identify policies requiring a boundary restriction
spline_boundary_flags <- function(
    policies,
    specification
) {

    flagged <- rep(FALSE, nrow(policies))

    for (name in names(specification)) {

        boundaries <- specification[[name]]$boundaries

        flagged <- flagged |
            policies[[name]] < boundaries[1] |
            policies[[name]] > boundaries[2]
    }

    flagged
}

inference <- function(object, ...) {
    UseMethod("inference")
}

## --- translation helpers -----------------------------------------------------
## Text nodes keep R's English text (plain output and fallback) and carry a
## key under "inference.*" that the app translates. See the inference section
## of app/src/locales/*/common.json.

## "two.sided" etc. as a key id (key paths cannot contain ".")
hyp_relation <- function(alternative) {
    switch(alternative,
        "two.sided" = "notEqual",
        alternative
    )
}

## i18n_item() with English text, or a bare i18n_ref() when text is NULL
## (out_test() hypotheses, whose English is already in the node).
hyp_ref <- function(text, key, ...) {
    if (is.null(text)) i18n_ref(key, ...) else i18n_item(text, key, ...)
}

## "true mean is greater than 5": subject is a key under
## inference.hypothesis.subject, relation "equal" or hyp_relation().
hyp_compare <- function(text, subject, relation, value, ...) {
    hyp_ref(text, "inference.hypothesis.compare",
        subject = subject, relation = relation,
        value = as.character(value), ...
    )
}

## A fixed hypothesis statement, e.g. "true group means are all equal"
hyp_statement <- function(text, statement, ...) {
    hyp_ref(text, paste0("inference.hypothesis.", statement), ...)
}

## "          Null Hypothesis: ..." / "   Alternative Hypothesis: ..." lines;
## the statement is sent as a one-item list so it is translated in place.
out_hyp_line <- function(prefix, item, which = c("null", "alternative")) {
    which <- match.arg(which)
    out_text(paste0(prefix, item$text),
        .key = paste0("inference.hypothesis.", which, "Line"),
        .values = list(hypothesis = list(item))
    )
}

## "= 0.0123" or "< 0.0001": the p-value as it follows "p-value "
p_value_text <- function(p, formatted) {
    paste0(if (p < 2.2e-16) "" else "= ", formatted)
}

## Proportion and chi-square tests print: name, statistic line, then the
## hypotheses. Each argument is an i18n_item() (English text + key).
out_hypothesis_block <- function(name, statistic, null_hyp, alt_hyp) {
    node <- function(item) out_text(item$text, .key = item$key, .values = item$values)
    list(
        node(name),
        out_text(""),
        node(statistic),
        out_text(""),
        out_hyp_line("          Null Hypothesis: ", null_hyp, "null"),
        out_hyp_line("   Alternative Hypothesis: ", alt_hyp, "alternative"),
        out_text("")
    )
}


#' @export
inference.inzdot <- function(object, des, bs, opts, class, width,
                             vn, hypothesis, survey.options, ...) {
    toplot <- object$toplot
    inf <- object$inference.info

    if (is.character(inf)) {
        return(out_text("Sample too small to get inference",
            .key = "inference.errors.sampleTooSmall"))
    }

    if (is.null(inf[[1]]$conf)) {
        warning("Please specify `inference.type = conf` to get inference information.")
        return(out_text("No inference information available. Sample size too small?",
            .key = "inference.errors.noInformationSmallSample"))
    }

    is.survey <- !is.null(des)
    ci.width <- attr(inf, "ci.width")
    byFactor <- length(toplot) > 1
    digits <- opts$signif
    parts <- list()

    mean_mat <- inf$mean$conf[, c("mean", "lower", "upper"), drop = FALSE]
    mean_label <- if (byFactor) {
        if (is.survey) "Population Means" else "Group Means"
    } else {
        if (is.survey) "Population Mean" else "Mean"
    }
    parts[[length(parts) + 1L]] <- out_ci_section(
        estimates = mean_mat[, "mean"],
        lower = mean_mat[, "lower"],
        upper = mean_mat[, "upper"],
        label = mean_label,
        ci_width = ci.width,
        bootstrap = bs,
        by_factor = byFactor,
        factor_names = if (byFactor) names(toplot) else NULL,
        digits = digits,
        estimate_key = if (is.survey) "populationMean" else "mean"
    )

    if (bs) {
        if (is.survey) {
            return(out_text("Bootstrap inference not yet implemented for survey data.",
                .key = "inference.errors.bootstrapSurvey"))
        }

        med_mat <- inf$median$conf[, c("mean", "lower", "upper"), drop = FALSE]
        parts[[length(parts) + 1L]] <- out_blank()
        parts[[length(parts) + 1L]] <- out_ci_section(
            estimates = med_mat[, "mean"],
            lower = med_mat[, "lower"],
            upper = med_mat[, "upper"],
            label = if (byFactor) "Group Medians" else "Median",
            ci_width = ci.width,
            bootstrap = TRUE,
            by_factor = byFactor,
            factor_names = if (byFactor) names(toplot) else NULL,
            digits = digits,
            estimate_key = "median"
        )

        iqr_mat <- inf$iqr$conf[, c("mean", "lower", "upper"), drop = FALSE]
        parts[[length(parts) + 1L]] <- out_blank()
        parts[[length(parts) + 1L]] <- out_ci_section(
            estimates = iqr_mat[, "mean"],
            lower = iqr_mat[, "lower"],
            upper = iqr_mat[, "upper"],
            label = if (byFactor) {
                "Group Interquartile Ranges"
            } else {
                "Interquartile Range"
            },
            ci_width = ci.width,
            bootstrap = TRUE,
            by_factor = byFactor,
            factor_names = if (byFactor) names(toplot) else NULL,
            digits = digits,
            estimate_key = "iqr"
        )
    }

    if (byFactor && !bs) {
        if (!is.null(hypothesis)) {
            if (length(toplot) == 2 && hypothesis$test %in% c("default", "t.test")) {
                if (is.survey) {
                    test.out <- try(
                        svyttest(
                            if (is.numeric(des$variables$x)) x ~ y else y ~ x,
                            des,
                            na.rm = TRUE
                        ),
                        silent = TRUE
                    )
                } else {
                    test.out <- t.test(toplot[[1]]$x, toplot[[2]]$x,
                        mu = hypothesis$value,
                        alternative = hypothesis$alternative,
                        var.equal = hypothesis$var.equal
                    )
                }

                if (!inherits(test.out, "try-error")) {
                    test_name_ref <- if (is.survey) {
                        i18n_ref("inference.test.designBased", test = "twoSample")
                    } else if (hypothesis$var.equal) {
                        i18n_ref("inference.test.equalVariance")
                    } else {
                        i18n_ref("inference.test.welch")
                    }
                    test_name <- if (is.survey) {
                        "Design-based Two Sample T-test"
                    } else {
                        paste0(
                            if (hypothesis$var.equal) "" else "Welch ",
                            "Two Sample t-test",
                            if (hypothesis$var.equal) {
                                " assuming equal variance"
                            } else {
                                ""
                            }
                        )
                    }
                    alt_text <- if (test.out$alternative == "two.sided") {
                        "not equal to"
                    } else {
                        paste0(test.out$alternative, " than")
                    }

                    extras <- NULL
                    if (!is.survey && hypothesis$var.equal) {
                        ftest <- var.test(toplot[[1]]$x, toplot[[2]]$x)
                        svar <- sapply(toplot, function(d) var(d$x))
                        sn <- sapply(toplot, function(d) length(d$x))
                        var.pooled <- sum((sn - 1) * svar) / sum(sn - 1)
                        fpval <- format_pval(ftest$p.value, opts)
                        fstat <- format(ftest$statistic, digits = 5)
                        fdf <- format(ftest$parameter, digits = 5)
                        fp <- paste0(if (startsWith(fpval, "<")) "" else "= ", fpval)
                        pooled <- format(var.pooled, digits = 5)
                        extras <- list(
                            i18n_item(
                                paste0("          Pooled Variance: ", pooled),
                                "inference.test.pooledVariance",
                                value = pooled
                            ),
                            "",
                            i18n_item(
                                "F-test for equal variance [NOTE: very sensitive to non-normality]",
                                "inference.test.fTest"
                            ),
                            "",
                            i18n_item(
                                paste0(
                                    "   F = ", fstat,
                                    ", df = ", paste(fdf, collapse = " and "),
                                    ", p-value ", fp
                                ),
                                "inference.test.fLine",
                                statistic = fstat,
                                df1 = unname(fdf[1]), df2 = unname(fdf[2]),
                                p = fp
                            )
                        )
                    }

                    parts[[length(parts) + 1L]] <- out_blank()
                    parts[[length(parts) + 1L]] <- out_test(
                        name = test_name,
                        statistic = c(t = unname(test.out$statistic)),
                        parameter = c(df = unname(test.out$parameter)),
                        p_value = test.out$p.value,
                        null_hyp = paste0(
                            "true difference in means is equal to ",
                            test.out$null.value
                        ),
                        alt_hyp = paste0(
                            "true difference in means is ",
                            alt_text, " ", test.out$null.value
                        ),
                        extras = extras,
                        opts = opts,
                        .i18n = list(
                            name = test_name_ref,
                            null_hyp = hyp_compare(NULL, "meanDifference",
                                "equal", unname(test.out$null.value)),
                            alt_hyp = hyp_compare(NULL, "meanDifference",
                                hyp_relation(test.out$alternative),
                                unname(test.out$null.value))
                        )
                    )
                }
            }
        }

        dat <- do.call(
            rbind,
            lapply(
                names(toplot),
                function(t) {
                    if (is.null(toplot[[t]]$x)) {
                        NULL
                    } else {
                        data.frame(
                            x = toplot[[t]]$x, y = t,
                            stringsAsFactors = TRUE
                        )
                    }
                }
            )
        )
        if (is.survey) {
            fit <- try(
                if (is.numeric(des$variables$x)) {
                    svyglm(x ~ y, des)
                } else {
                    svyglm(y ~ x, des)
                },
                silent = TRUE
            )
        } else {
            fit <- lm(x ~ y, data = dat)
        }

        if (!is.null(hypothesis) &&
            (length(toplot) > 2 || hypothesis$test == "anova")) {
            if (is.survey) {
                fstat <- regTermTest(
                    fit,
                    if (is.numeric(des$variables$x)) ~y else ~x
                )
                Fval <- fstat$Ftest[1]
                Fdf <- c(fstat$df, fstat$ddf)
                fpval <- fstat$p[1]
                Fvar <- if (is.numeric(des$variables$x)) vn$y else vn$x
                Fname <- sprintf(
                    "Wald test for %s (ANOVA equivalent for survey design)",
                    Fvar
                )
                Fname_ref <- i18n_ref("inference.test.wald", variable = Fvar)
            } else {
                fstat <- summary(fit)$fstatistic
                Fval <- fstat[1]
                Fdf <- fstat[2:3]
                fpval <- pf(fstat[1], fstat[2], fstat[3], lower.tail = FALSE)
                Fname <- "One-way Analysis of Variance (ANOVA F-test)"
                Fname_ref <- i18n_ref("inference.test.anova")
            }

            parts[[length(parts) + 1L]] <- out_blank()
            parts[[length(parts) + 1L]] <- out_test(
                name = Fname,
                statistic = c(F = unname(Fval)),
                parameter = setNames(as.numeric(Fdf), rep("df", length(Fdf))),
                p_value = fpval,
                null_hyp = "true group means are all equal",
                alt_hyp = "true group means are not all equal",
                opts = opts,
                .i18n = list(
                    name = Fname_ref,
                    null_hyp = hyp_statement(NULL, "groupMeansEqual"),
                    alt_hyp = hyp_statement(NULL, "groupMeansDiffer")
                )
            )
        }

        if (length(toplot) == 2) {
            if (is.survey) {
                fmla <- if (is.numeric(des$variables$x)) x ~ y else y ~ x
                ttest <- try(
                    svyttest(fmla, design = des, na.rm = TRUE),
                    silent = TRUE
                )
                if (inherits(ttest, "try-error")) {
                    est <- lower <- upper <- NA_real_
                } else {
                    ## survey t-test is level[2] - level[1]; flip to level[1] - level[2]
                    ci <- confint(ttest, level = ci.width)
                    est <- -ttest$estimate[[1]]
                    lower <- -ci[[2]]
                    upper <- -ci[[1]]
                }
            } else {
                ttest <- t.test(toplot[[1]]$x, toplot[[2]]$x,
                    var.equal = if (is.null(hypothesis)) TRUE else hypothesis$var.equal,
                    conf.level = ci.width
                )
                est <- diff(rev(ttest$estimate))
                lower <- ttest$conf.int[1]
                upper <- ttest$conf.int[2]
            }

            parts[[length(parts) + 1L]] <- out_blank()
            if (!anyNA(c(est, lower, upper))) {
                parts[[length(parts) + 1L]] <- out_ci_section(
                    estimates = est,
                    lower = lower,
                    upper = upper,
                    label = sprintf(
                        "Difference in %s means",
                        if (is.survey) "population" else "group"
                    ),
                    ci_width = ci.width,
                    by_factor = FALSE,
                    factor_names = paste0(
                        names(toplot)[1], " - ", names(toplot)[2]
                    ),
                    digits = digits,
                    estimate_key = if (is.survey) {
                        "populationMeanDifference"
                    } else {
                        "meanDifference"
                    }
                )
            }
        } else if (length(toplot) > 2) {
            LEVELS <- levels(dat$y)

            if (is.survey) {
                mc <- summary(
                    emmeans::emmeans(fit,
                        if (is.numeric(des$variables$x)) pairwise ~ y else pairwise ~ x,
                        data = dat,
                        infer = c(TRUE, TRUE)
                    ),
                    level = ci.width
                )
                mc <- mc$contrasts
                rownames(mc) <- mc[, 1]
                mc <- mc[, c("estimate", "lower.CL", "upper.CL", "p.value")]
            } else {
                mc <- try(
                    s20x::multipleComp(fit, conf.level = ci.width),
                    silent = TRUE
                )
            }

            parts[[length(parts) + 1L]] <- out_blank()
            if (!inherits(mc, "try-error")) {
                mat <- matrix(
                    apply(
                        mc, 2,
                        function(col) {
                            format(col, digits = digits, justify = "right")
                        }
                    ),
                    nrow = nrow(mc)
                )
                mat[, 4] <- format_pval(as.numeric(mat[, 4]), opts)
                mat[grep("NA", mat)] <- ""

                rnames <- lapply(strsplit(rownames(mc), " - "), trimws)
                rnames <- do.call(rbind, rnames)
                rnames[, 1] <- format(rnames[, 1], justify = "right")
                rnames[, 2] <- format(rnames[, 2], justify = "left")
                rnames <- apply(rnames, 1, paste, collapse = " - ")
                mat <- cbind(format(rnames, justify = "left"), mat)
                mat <- rbind(
                    c("", "Estimate", "Lower", "Upper", "P-value"),
                    mat
                )

                parts[[length(parts) + 1L]] <- out_text(
                    sprintf(
                        "Pairwise differences in %sgroup means with %s%s Confidence Intervals and P-values",
                        if (is.survey) "population " else "",
                        ci.width * 100,
                        "%"
                    ),
                    .key = "inference.pairwiseMeans",
                    .values = c(
                        list(estimate = if (is.survey) "populationMean" else "mean"),
                        ci_values(ci.width)
                    )
                )
                parts[[length(parts) + 1L]] <- out_text(
                    "(The CIs and P-values have been adjusted for multiple comparisons)",
                    .key = "inference.note.adjusted"
                )
                parts[[length(parts) + 1L]] <- out_blank()
                parts[[length(parts) + 1L]] <- out_table_pairwise(
                    mat,
                    levels = LEVELS,
                    digits = digits,
                    indent = 1L
                )
                parts[[length(parts) + 1L]] <- out_blank()
                parts[[length(parts) + 1L]] <- out_hyp_line(
                    "          Null Hypothesis: ",
                    hyp_statement(
                        "true difference in group means is zero",
                        "noGroupMeanDifference"
                    ),
                    "null"
                )
                parts[[length(parts) + 1L]] <- out_hyp_line(
                    "   Alternative Hypothesis: ",
                    hyp_statement(
                        "true difference in group means is not zero",
                        "groupMeanDifference"
                    ),
                    "alternative"
                )
            } else {
                parts[[length(parts) + 1L]] <- out_text(
                    "Unable to compute confidence intervals and p-values.",
                    .key = "inference.errors.noIntervals"
                )
            }
        }
    } else if (!is.null(hypothesis) && !bs) {
        if (is.survey) {
            des <- eval(parse(text = "update(des, .h0 = x - hypothesis$value)"))
            test.out <- svyttest(.h0 ~ 1, des, na.rm = TRUE)
        } else {
            test.out <- t.test(toplot$all$x,
                alternative = hypothesis$alternative,
                mu = hypothesis$value
            )
        }
        alt_text <- if (test.out$alternative == "two.sided") {
            "not equal to"
        } else {
            paste0(test.out$alternative, " than")
        }

        parts[[length(parts) + 1L]] <- out_blank()
        parts[[length(parts) + 1L]] <- out_test(
            name = paste0(
                if (is.survey) "Design-based " else "",
                "One Sample t-test"
            ),
            statistic = c(t = unname(test.out$statistic)),
            parameter = c(df = unname(test.out$parameter)),
            p_value = test.out$p.value,
            null_hyp = paste0("true mean is equal to ", hypothesis$value),
            alt_hyp = paste0(
                "true mean is ", alt_text, " ", hypothesis$value
            ),
            opts = opts,
            .i18n = list(
                name = if (is.survey) {
                    i18n_ref("inference.test.designBased", test = "oneSample")
                } else {
                    i18n_ref("inference.test.oneSample")
                },
                null_hyp = hyp_compare(NULL, "mean", "equal", hypothesis$value),
                alt_hyp = hyp_compare(NULL, "mean",
                    hyp_relation(test.out$alternative), hypothesis$value)
            )
        )
    }

    do.call(out_group, parts)
}

formatTriMat <- function(mat, names, digits = 3) {
    ## Formats a (lower) triangular matrix nicely for display:

    mat[!lower.tri(mat)] <- NA
    mat <- mat[-1, , drop = FALSE]

    mat <- format(mat, digits = digits)
    # mat <- matrix(
    #     apply(
    #         mat, 2,
    #         function(col) {
    #             format(col, digits = digits)
    #         }
    #     ),
    #     nrow = nrow(mat)
    # )

    mat[grep("NA", mat)] <- ""
    mat[grep("NaN", mat)] <- ""

    mat <- cbind(
        c("", names[-1]),
        rbind(names, mat)
    )
    mat <- mat[, -ncol(mat)]

    mat <- matrix(
        apply(
            mat, 2,
            function(col) {
                format(col, justify = "right")
            }
        ),
        nrow = nrow(mat)
    )

    mat
}

formatMat <- function(mat, digits = 4) {
    dn <- dimnames(mat)

    mat <- apply(mat, 1, function(x) suppressWarnings(as.numeric(x)))
    ## If the matrix has a single column, apply returns a vector rather than a matrix
    if (is.matrix(mat)) {
        mat <- t(mat)
    } else {
        mat <- matrix(mat, ncol = 1)
    }

    mat <- format(mat, digits = digits)
    # mat <- matrix(
    #     apply(
    #         mat, 2,
    #         function(col) {
    #             format(col, digits = digits)
    #         }
    #     ),
    #     nrow = nrow(mat)
    # )
    mat[grep("NA", mat)] <- ""
    mat[grep("NaN", mat)] <- ""

    mat <- cbind(
        c("", dn[[1]]),
        rbind(dn[[2]], mat)
    )

    mat <- matrix(
        apply(
            mat, 2,
            function(col) {
                format(col, justify = "right")
            }
        ),
        nrow = nrow(mat)
    )

    mat
}


#' @export
inference.inzhist <- function(object, des, bs, opts, class, width, vn, hypothesis,
                              survey.options, ...) {
    inference.inzdot(
        object, des, bs, opts, class, width, vn, hypothesis,
        survey.options, ...
    )
}



#' @export
inference.inzbar <- function(object, des, bs, opts, nb, vn, hypothesis,
                             survey.options, epi.out = FALSE, ...) {
    phat <- object$phat
    inf <- object$inference.info
    is.survey <- !is.null(des)
    ci.width <- attr(inf, "ci.width")

    if (!"conf" %in% names(inf)) {
        stop("Please specify `inference.type = conf` to get inference information.")
    }

    if (is.null(inf$conf)) {
        return(out_text("Unable to obtain inference information.",
            .key = "inference.errors.noInformation"))
    }

    if (bs & sum(object$tab) < 10) {
        return(out_text("Not enough data to perform bootstraps.",
            .key = "inference.errors.bootstrapTooFew"))
    }

    twoway <- nrow(phat) > 1
    alpha <- 1 - (1 - ci.width) / 2

    ## "true proportion of travel = bike is (not equal to) 0.5"
    proportion_hyp <- function(relation) {
        relation_text <- switch(relation,
            equal = "",
            notEqual = "not equal to ",
            paste(relation, "than ")
        )
        hyp_compare(
            sprintf("true proportion of %s = %s is %s%s",
                vn$x, colnames(object$tab)[1], relation_text, hypothesis$value),
            "proportion", relation, hypothesis$value,
            variable = vn$x, level = colnames(object$tab)[1]
        )
    }

    if (!is.null(hypothesis) && !bs) {
        HypOut <- switch(hypothesis$test,
            "proportion" = {
                if (twoway) {
                    HypOut <- NULL
                } else if (is.survey) {
                    if (ncol(object$tab) == 2) {
                        pr <- survey::svymean(~x, des, na.rm = TRUE)
                        phat <- coef(pr)[[1]]
                        p <- hypothesis$value
                        se <- SE(pr)[[1]]
                        Z <- (phat - p) / se
                        prtest <- list(
                            statistic = Z,
                            p.value = switch(hypothesis$alternative,
                                "two.sided" = 2 * pnorm(abs(Z), lower.tail = FALSE),
                                "less" = pnorm(Z, lower.tail = TRUE),
                                "greater" = pnorm(Z, lower.tail = FALSE)
                            )
                        )

                        z <- format(signif(prtest$statistic, 5))
                        pz <- p_value_text(prtest$p.value,
                            format_pval(prtest$p.value, opts, digits = 5))
                        HypOut <- out_hypothesis_block(
                            name = i18n_item("One-sample test of a proportion",
                                "inference.test.proportion"),
                            statistic = i18n_item(
                                sprintf("   Z-score = %s, p-value %s", z, pz),
                                "inference.test.zLine", z = z, p = pz
                            ),
                            null_hyp = proportion_hyp("equal"),
                            alt_hyp = proportion_hyp(
                                hyp_relation(hypothesis$alternative))
                        )
                    } else {
                        HypOut <- NULL
                        ## Use anova.glm
                        # for fit0 <- quasipoisson(y~1)
                        # vs  fit1 <- quasipoisson(y~group)

                        # then Rao-Scott likelihood comparison
                    }
                } else {
                    if (ncol(object$tab) == 2) {
                        if (hypothesis$use.exact) {
                            prtest <- binom.test(object$tab,
                                p = hypothesis$value,
                                alternative = hypothesis$alternative
                            )
                        } else {
                            n <- sum(object$tab)
                            phat <- object$tab[1] / n
                            p <- hypothesis$value
                            Z <- (phat - p) / sqrt(p * (1 - p) / n)
                            prtest <- list(
                                statistic = Z,
                                p.value = switch(hypothesis$alternative,
                                    "two.sided" = 2 * pnorm(abs(Z), lower.tail = FALSE),
                                    "less" = pnorm(Z, lower.tail = TRUE),
                                    "greater" = pnorm(Z, lower.tail = FALSE)
                                )
                            )
                        }

                        pz <- p_value_text(prtest$p.value,
                            format_pval(prtest$p.value, opts, digits = 5))
                        HypOut <- out_hypothesis_block(
                            name = if (hypothesis$use.exact) {
                                i18n_item("Exact binomial test", "inference.test.binomial")
                            } else {
                                i18n_item("One-sample test of a proportion",
                                    "inference.test.proportion")
                            },
                            statistic = if (hypothesis$use.exact) {
                                i18n_item(
                                    sprintf(
                                        "   Number of successes = %s, number of trials = %s, p-value %s",
                                        prtest$statistic, prtest$parameter, pz
                                    ),
                                    "inference.test.binomialLine",
                                    successes = unname(prtest$statistic),
                                    trials = unname(prtest$parameter),
                                    p = pz
                                )
                            } else {
                                z <- format(signif(prtest$statistic, 5))
                                i18n_item(
                                    sprintf("   Z-score = %s, p-value %s", z, pz),
                                    "inference.test.zLine", z = z, p = pz
                                )
                            },
                            null_hyp = proportion_hyp("equal"),
                            alt_hyp = proportion_hyp(
                                hyp_relation(hypothesis$alternative))
                        )
                    } else {
                        HypOut <- NULL
                    }
                }
                HypOut
            },
            "chi2" = ,
            "default" = {
                chi2sim <- NULL
                if (is.survey) {
                    chi2 <- try(svychisq(~ y + x, des, na.rm = TRUE), TRUE)
                } else {
                    chi2 <- suppressWarnings(chisq.test(object$tab))
                    # from experimenting, tables bigger than this
                    # start taking too long to simulate the p-value
                    if (prod(dim(object$tab)) > 2000) {
                        hypothesis$simulated.p.value <- FALSE
                    }
                    if (any(chi2$expected < 5) || hypothesis$simulated.p.value) {
                        chi2 <- suppressWarnings(
                            chisq.test(object$tab, correct = FALSE)
                        )
                        chi2sim <- suppressWarnings(
                            chisq.test(object$tab, simulate.p.value = TRUE)
                        )
                    }
                }

                if (inherits(chi2, "try-error")) {
                    HypOut <- NULL
                } else {
                    piece1 <- if (twoway) {
                        hyp_statement(
                            sprintf("distribution of %s does not depend on %s", vn$x, vn$y),
                            "independent", x = vn$x, y = vn$y
                        )
                    } else {
                        hyp_statement("true proportions in each category are equal",
                            "proportionsEqual")
                    }
                    piece2 <- if (twoway) {
                        hyp_statement(
                            sprintf("distribution of %s changes with %s", vn$x, vn$y),
                            "dependent", x = vn$x, y = vn$y
                        )
                    } else {
                        hyp_statement("true proportions in each category are not equal",
                            "proportionsDiffer")
                    }

                    chi2out <- ""
                    simpval <- ""
                    if (!is.null(chi2sim) && any(chi2$expected < 5)) {
                        chi2out <- " (since some expected counts < 5)"
                    }
                    if (!is.null(chi2sim)) {
                        psim <- p_value_text(chi2sim$p.value,
                            format_pval(chi2sim$p.value, opts, digits = 5))
                        simpval <- sprintf("\n   Simulated p-value%s %s", chi2out, psim)
                    }

                    chi_stat <- format(signif(chi2$statistic, 5))
                    chi_df <- sprintf("%.4g", chi2$parameter)
                    chi_p <- p_value_text(chi2$p.value,
                        format_pval(chi2$p.value, opts, digits = 5))
                    chi_key <- if (is.null(chi2sim)) {
                        "chiSquareLine"
                    } else if (nzchar(chi2out)) {
                        "chiSquareSimulatedSmallLine"
                    } else {
                        "chiSquareSimulatedLine"
                    }
                    chi_values <- list(
                        statistic = chi_stat,
                        ## survey tests have two df: a list reads "a and b"
                        df = if (length(chi_df) > 1L) as.list(unname(chi_df)) else unname(chi_df),
                        p = chi_p
                    )
                    if (!is.null(chi2sim)) chi_values$simulatedP <- psim

                    HypOut <- out_hypothesis_block(
                        name = i18n_item(
                            sprintf("Chi-square test for equal %s",
                                ifelse(twoway, "distributions", "proportions")),
                            paste0("inference.test.chiSquare.",
                                if (twoway) "distributions" else "proportions")
                        ),
                        statistic = list(
                            text = paste0(
                                "   X^2 = ", chi_stat, ", ",
                                "df = ", paste(chi_df, collapse = " and "), ", ",
                                "p-value ", chi_p,
                                simpval
                            ),
                            key = paste0("inference.test.", chi_key),
                            values = chi_values
                        ),
                        null_hyp = piece1,
                        alt_hyp = piece2
                    )
                }
                HypOut
            }
        )
    } else {
        HypOut <- NULL
    }

    if (twoway) {
        parts <- list()
        dn <- dimnames(object$tab)

        ## A. Proportion estimate table
        mat <- inf$conf$estimate

        mat <- format(mat, digits = opts$signif)
        mat[grep("NA", mat)] <- ""
        mat[grep("NaN", mat)] <- ""

        mat <- cbind(mat, rep(1, nrow(phat)))

        parts[[length(parts) + 1]] <- out_text("Estimated Proportions",
            .key = "inference.estimate.proportions")
        parts[[length(parts) + 1]] <- out_blank()
        parts[[length(parts) + 1]] <- out_table(
            mat = mat,
            col_headers = c(dn[[2]], "Row sums"),
            row_headers = dn[[1]],
            .col_keys = c(rep(NA_character_, length(dn[[2]])), "inference.table.rowSums")
        )

        ## B. CI matrix (interleaved lower/upper rows)
        cis <- inf$conf
        cis <- rbind(cis$lower, cis$upper)
        cis <- cis[rep(1:nrow(phat), each = 2) + c(0, nrow(phat)), ]

        cis <- format(cis, digits = opts$signif)
        cis[grep("NA", cis)] <- ""
        cis[grep("NaN", cis)] <- ""

        # Row headers: interleaved row names with blank lines
        ci_row_headers <- c(rbind(dn[[1]], ""))

        bsCI <- ifelse(bs, " Percentile Bootstrap", "")
        parts[[length(parts) + 1]] <- out_blank()
        ci_twoway <- ci_values(ci.width, bs)
        parts[[length(parts) + 1]] <- out_text(
            paste0(100 * ci.width, "%", bsCI, " Confidence Intervals"),
            .key = paste0("inference.ci.", ci_twoway$method),
            .values = ci_twoway[c("level", "count")]
        )
        parts[[length(parts) + 1]] <- out_blank()
        parts[[length(parts) + 1]] <- out_table(
            mat = cis,
            col_headers = dn[[2]],
            row_headers = ci_row_headers
        )

        ## C. Hypothesis test output
        if (!is.null(HypOut)) {
            parts[[length(parts) + 1]] <- out_blank()
            parts <- c(parts, HypOut)
        }

        ## D. Comparing differences header
        parts[[length(parts) + 1]] <- out_blank()
        parts[[length(parts) + 1]] <- out_text(
            paste0(
                "Comparing differences in ",
                vn$x,
                "-distribution proportions between ",
                vn$y,
                " groups"
            ),
            .key = "inference.compareDistributions",
            .values = list(x = vn$x, y = vn$y)
        )
        parts[[length(parts) + 1]] <- out_text(
            "(Note: CIs are not adjusted for multiple comparisons)",
            .key = "inference.note.notAdjusted"
        )

        ## E. Bootstrap computation (no formatting changes)
        if (bs) {
            tab <- object$tab
            dat <- data.frame(
                x = rep(colnames(tab), times = colSums(tab)),
                y = rep(rep(rownames(tab), times = ncol(tab)), tab),
                stringsAsFactors = TRUE
            )

            b <- boot(dat,
                function(d, f) {
                    tt <- t(table(d[f, "x"], d[f, "y"]))
                    n1 <- nrow(tt)
                    n2 <- ncol(tt)
                    nn <- rowSums(tt)
                    pp <- sweep(tt, 1L, nn, "/")

                    cm <- utils::combn(n1, 2L)
                    t(apply(
                        cm, 2L,
                        function(x) {
                            pp[x[1], ] - pp[x[2], ]
                        }
                    ))
                },
                R = nb
            )
            bmat <- apply(
                b$t, 2L,
                function(x) {
                    c(mean(x), quantile(x, probs = c(1 - alpha, alpha)))
                }
            )
            b_mean <- matrix(bmat[1L, ], ncol = choose(nrow(tab), 2L), byrow = TRUE)
            b_low <- matrix(bmat[2L, ], ncol = choose(nrow(tab), 2L), byrow = TRUE)
            b_upp <- matrix(bmat[3L, ], ncol = choose(nrow(tab), 2L), byrow = TRUE)
        }

        ## TODO: work out correct value of M for adjusting alpha
        alpha_m <- (length(dn$x) - 1L) * choose(length(dn$y), 2L)
        alpha_m <- 2L
        alpha_adjusted <- 1 - (1 - ci.width) / alpha_m

        ## F. Per-column pairwise differences
        for (j in 1:ncol(phat)) {
            p <- phat[, j]
            n <- length(p)
            lev <- dn[[2]][j]
            sum <- rowSums(object$tab)

            if (bs) {
                diffs <- data.frame(
                    t(utils::combn(rownames(tab), 2L)),
                    b_mean[j, ],
                    b_low[j, ],
                    b_upp[j, ]
                )
            } else if (is.survey) {
                des$variables$x0 <- ifelse(des$variables$x == lev, 1L, 0L)
                fit <- survey::svyglm(x0 ~ y - 1L, design = des)
                diffs <- freq2way.survey(fit, dn[[1]], alpha_adjusted)
            } else {
                diffs <- freq2way(p, sum, alpha_adjusted)
            }

            # Format row names as "level1 - level2"
            rnames <- cbind(diffs[, 1], "-", diffs[, 2])
            rnames[, 1] <- format(rnames[, 1], justify = "right")
            rnames[, 3] <- format(rnames[, 3], justify = "left")
            rnames <- apply(rnames, 1, paste, collapse = " ")

            # Format data columns
            mat <- matrix(
                apply(
                    diffs[3:5], 2,
                    function(col) {
                        format(col, digits = opts$signif, justify = "right")
                    }
                ),
                nrow = nrow(diffs)
            )
            mat[grep("NA", mat)] <- ""

            mat <- cbind(format(rnames, justify = "left"), mat)

            # Add header row
            mat <- rbind(c("", "Estimate", "Lower", "Upper"), mat)
            mat <- matrix(
                apply(
                    mat, 2,
                    function(col) {
                        format(col, justify = "right")
                    }
                ),
                nrow = nrow(mat)
            )

            # Collapse to character vector with separator
            mat <- apply(
                mat, 1,
                function(x) paste(x, collapse = "   ")
            )
            # Insert separator line after header
            mat <- c(
                mat[1],
                paste(rep("-", nchar(mat[1])), collapse = ""),
                mat[-1]
            )

            # Wrap each line in out_text() with "  " prefix
            parts[[length(parts) + 1]] <- out_blank()
            parts[[length(parts) + 1]] <- out_text(
                paste0(
                    " # Pairwise differences in proportions of ",
                    vn$x,
                    " = ",
                    lev
                ),
                .key = "inference.pairwiseProportions",
                .values = list(variable = vn$x, level = lev)
            )
            parts[[length(parts) + 1]] <- out_blank()
            parts <- c(parts, lapply(paste("  ", mat), out_text))
            parts[[length(parts) + 1]] <- out_blank()
        }

        ## G. Epi calculations
        if (epi.out && ncol(object$tab) == 2) {
            or.mat <- vapply(
                2:nrow(object$tab),
                function(i) {
                    calculate_or(object$tab[c(1, i), ])
                },
                FUN.VALUE = numeric(4)
            )

            or.method <- "fisher"
            or.method.full <- c(
                "midp" = "median-unbiased estimation",
                "fisher" = "conditional maximum likelihood",
                "small" = "small sample adjustment"
            )

            hypo.mat <- matrix(
                c(
                    "Null Hypothesis:", "true odds ratio is equal to 1",
                    "Alternative Hypothesis:", "true odds ratio is not equal to 1"
                ),
                byrow = TRUE,
                ncol = 2
            )
            hypo.mat <- apply(hypo.mat, 2, function(x) format(x, justify = "right"))
            hypo.mat <- apply(hypo.mat, MARGIN = 1, paste0, collapse = " ")
            hypo.mat <- paste0("   ", hypo.mat)
            or_hyp <- list(
                hyp_compare("true odds ratio is equal to 1", "oddsRatio", "equal", 1),
                hyp_compare("true odds ratio is not equal to 1", "oddsRatio", "notEqual", 1)
            )
            ## hypo.mat keeps the aligned English; the key translates each line
            or_hyp_lines <- lapply(1:2, function(i) {
                out_text(hypo.mat[i],
                    .key = paste0("inference.hypothesis.",
                        c("nullLine", "alternativeLine")[i]),
                    .values = list(hypothesis = list(or_hyp[[i]]))
                )
            })

            ## "### Odds Ratio estimates for gender = male" and its baseline
            epi_heading <- function(text, measure) {
                list(
                    out_text(
                        sprintf("### %s estimates for %s = %s", text, vn$x, dn[[2]][2]),
                        .key = "inference.epi.estimates",
                        .values = list(measure = measure, variable = vn$x, level = dn[[2]][2])
                    ),
                    out_text(
                        sprintf("  (baseline: %s = %s)", vn$y, dn[[1]][1]),
                        .key = "inference.epi.baseline",
                        .values = list(variable = vn$y, level = dn[[1]][1])
                    )
                )
            }

            parts[[length(parts) + 1]] <- out_blank()
            parts[[length(parts) + 1]] <- out_blank()
            parts <- c(parts, epi_heading("Odds Ratio", "oddsRatio"))
            parts[[length(parts) + 1]] <- out_text(
                sprintf("  Using conditional maximum likelihood estimation"),
                .key = "inference.epi.method"
            )
            parts[[length(parts) + 1]] <- out_blank()
            parts[[length(parts) + 1]] <- out_text("  For each line:",
                .key = "inference.epi.forEachLine")
            parts <- c(parts, or_hyp_lines)
            parts[[length(parts) + 1]] <- out_blank()
            parts[[length(parts) + 1]] <- epi.format(or.mat, "OR", names = rownames(object$tab))

            #### RISK RATIO ####

            rr.mat <- vapply(
                2:nrow(object$tab),
                function(i) {
                    calculate_rr(object$tab[c(1, i), ])
                },
                FUN.VALUE = numeric(4)
            )

            parts[[length(parts) + 1]] <- out_blank()
            parts[[length(parts) + 1]] <- out_blank()
            parts <- c(parts, epi_heading("Risk Ratio", "riskRatio"))
            parts[[length(parts) + 1]] <- out_blank()
            parts[[length(parts) + 1]] <- epi.format(rr.mat, "RR", names = rownames(object$tab))

            #### RISK DIFF ####

            rd.mat <- vapply(
                2:nrow(object$tab),
                function(i) {
                    calculate_rd(object$tab[c(1, i), ])
                },
                FUN.VALUE = numeric(4)
            )

            parts[[length(parts) + 1]] <- out_blank()
            parts[[length(parts) + 1]] <- out_blank()
            parts <- c(parts, epi_heading("Risk Difference", "riskDifference"))
            parts[[length(parts) + 1]] <- out_blank()
            parts[[length(parts) + 1]] <- epi.format(rd.mat, "RD", names = rownames(object$tab), 0)
        }
        ##### END CALCS #####

        out <- do.call(out_group, parts)
    } else { ## one-way table
        parts <- list()

        ## Section A: Proportion CI table
        LEVELS <- colnames(object$tab)
        mat <- t(rbind(inf$conf$estimate, inf$conf$lower, inf$conf$upper))

        mat <- format(mat, digits = opts$signif)
        mat[grep("NA", mat)] <- ""
        mat[grep("NaN", mat)] <- ""

        bsCI <- ifelse(bs, " Percentile Bootstrap", "")
        caption <- paste0(
            sprintf(
                "Estimated %sProportions with %s%s",
                ifelse(is.survey, "Population ", ""),
                ci.width * 100, "%"
            ),
            bsCI,
            " Confidence Interval"
        )

        parts <- c(parts, list(
            out_text(caption,
                .key = "inference.withCi",
                .values = c(
                    list(estimate = if (is.survey) "populationProportions" else "proportions"),
                    ci_values(ci.width, bs, plural = FALSE)
                )
            ),
            out_blank(),
            out_table(
                mat = mat,
                col_headers = c("Estimate", "Lower", "Upper"),
                row_headers = LEVELS,
                .col_keys = ci_col_keys
            )
        ))

        ## Section B: Bootstrap or survey pairwise differences (computation only)
        if (bs) {
            ## This is about the only place we do bootstrapping within the inference function, as no such
            ## method is applicable to the plots themselves.
            ## All other inferences are generated by the plotting function, which are then displayed on the plot
            ## and hence match the output from this function.

            dat <- data.frame(
                x = rep(colnames(object$tab), times = object$tab),
                stringsAsFactors = TRUE
            )
            b <- boot(dat,
                function(d, f) {
                    tt <- table(d[f, ])
                    ni <- length(tt)
                    nn <- sum(tt)
                    pp <- tt / nn

                    d <- c()
                    for (ii in 2:ni) {
                        for (jj in 1:(ii - 1)) {
                            d <- c(d, pp[ii] - pp[jj])
                        }
                    }

                    d
                },
                R = nb
            )

            diffs <- apply(
                b$t, 2L,
                function(x) {
                    c(mean(x), quantile(x, probs = c(1 - alpha, alpha)))
                }
            )
            diffs <- data.frame(
                t(utils::combn(colnames(object$tab), 2L)),
                t(diffs)
            )
        } else {
            if (is.survey) {
                diffs <- freq1way.survey(des, ci.width)
            } else {
                diffs <- freq1way.edited(object$tab, conf.level = ci.width)
            }
        }

        ## Section C: Pairwise comparison table - keep existing formatting
        rnames <- cbind(diffs[, 1], "-", diffs[, 2])
        rnames[, 1] <- format(rnames[, 1], justify = "right")
        rnames[, 3] <- format(rnames[, 3], justify = "left")
        rnames <- apply(rnames, 1, paste, collapse = " ")

        mat <- matrix(
            apply(
                diffs[3:5], 2,
                function(col) {
                    format(col, digits = opts$signif, justify = "right")
                }
            ),
            nrow = nrow(diffs)
        )
        mat[grep("NA", mat)] <- ""

        mat <- cbind(format(rnames, justify = "left"), mat)

        mat <- rbind(c("", "Estimate", "Lower", "Upper"), mat)
        mat <- matrix(
            apply(
                mat, 2,
                function(col) {
                    format(col, justify = "right")
                }
            ),
            nrow = nrow(mat)
        )

        mat <- apply(
            mat, 1,
            function(x) paste(x, collapse = "   ")
        )
        mat <- c(
            mat[1],
            paste(rep("-", nchar(mat[1])), collapse = ""),
            mat[-1]
        )

        # add a new line each time the LHS changes
        rl <- (length(LEVELS) - 1L):1L
        rl <- cumsum(rl) + 2L
        mat[rl] <- paste0(mat[rl], "\n")

        parts <- c(parts, list(out_blank()))
        if (!is.null(HypOut)) {
            parts <- c(parts, HypOut)
        }
        parts <- c(parts, list(
            out_blank(),
            out_text(
                sprintf(
                    "### Difference in %sproportions of %s",
                    ifelse(is.survey, "population ", ""),
                    vn$x
                ),
                .key = paste0("inference.estimate.",
                    if (is.survey) "populationProportionDifference" else "proportionDifference"),
                .values = list(variable = vn$x)
            ),
            out_text(
                sprintf(
                    "    with %s%s %sConfidence Intervals%s",
                    ci.width * 100,
                    "%",
                    ifelse(bs, "Percentile Bootstrap ", ""),
                    ifelse(bs, "", " (adjusted for multiple comparisons)")
                ),
                ## bootstrap intervals are not adjusted
                .key = if (bs) "inference.with" else "inference.withAdjusted",
                .values = ci_values(ci.width, bs)
            ),
            out_blank()
        ))
        parts <- c(parts, lapply(paste0(" ", mat), out_text))

        out <- do.call(out_group, parts)
    }

    out
}

freq1way.edited <- function(tbl, conf.level = 0.95) {
    ## Before freq1way is called should output the variable name in the table
    level.names <- colnames(tbl)
    n <- sum(tbl)
    ncats <- length(tbl)
    ncatsC2 <- choose(ncats, 2)

    if (is.null(level.names)) level.names <- 1:ncats

    conf.pc <- conf.level * 100
    phat <- tbl / sum(tbl)

    qval.adjusted <- abs(qnorm((1 - conf.level) / (2 * ncatsC2)))

    tempw <- NA_real_

    lvlc <- utils::combn(level.names, 2L)
    comp_results <- data.frame(
        a = lvlc[1L, ],
        b = lvlc[2L, ],
        estimate = numeric(ncatsC2),
        lower = numeric(ncatsC2),
        upper = numeric(ncatsC2)
    )

    for (i in seq_len(ncatsC2)) {
        a <- comp_results[i, "a"]
        b <- comp_results[i, "b"]
        comp_results[i, "estimate"] <- phat[, a] - phat[, b]
        ci <- phat[, a] - phat[, b] +
            qval.adjusted * c(-1, 1) *
                sqrt(((phat[, a] + phat[, b]) - ((phat[, a] - phat[, b])^2)) / n)
        comp_results[i, "lower"] <- ci[1]
        comp_results[i, "upper"] <- ci[2]
    }

    comp_results
}

freq1way.survey <- function(des, conf.level = 0.95) {
    phat <- svymean(~x, des)
    lvls <- levels(des$variables$x)
    Nc <- length(lvls)
    cmb <- utils::combn(Nc, 2L)
    contrast_mat <- apply(cmb, 2L,
        function(x) {
            z <- rep(0L, Nc)
            z[x[1]] <- 1L
            z[x[2]] <- -1L
            z
        },
        simplify = FALSE
    )
    names(contrast_mat) <- apply(
        cmb, 2L,
        function(i) paste(lvls[i], collapse = " - ")
    )

    ctr <- svycontrast(phat, contrast_mat)

    alpha <- 1 - conf.level
    alpha_m <- alpha / length(contrast_mat)

    data.frame(
        lvls[cmb[1, ]],
        lvls[cmb[2, ]],
        coef(ctr),
        confint(ctr, level = 1 - alpha_m * 2)
    )
}

freq2way <- function(p, n, alpha) {
    cn <- utils::combn(names(p), 2L)
    data.frame(
        t(cn),
        t(apply(
            cn, 2L,
            function(x) {
                c(
                    p[x[1]] - p[x[2]],
                    pDiffCI(p[x[1]], p[x[2]], n[x[1]], n[x[2]], qnorm(alpha))
                )
            }
        ))
    )
}

freq2way.survey <- function(fit, lvls, alpha) {
    Nc <- length(lvls)
    cmb <- utils::combn(Nc, 2L)
    contrast_mat <- apply(cmb, 2L,
        function(x) {
            z <- rep(0L, Nc)
            z[x[1]] <- 1L
            z[x[2]] <- -1L
            z
        },
        simplify = FALSE
    )
    names(contrast_mat) <- apply(
        cmb, 2L,
        function(i) paste(lvls[i], collapse = " - ")
    )
    ctr <- try(svycontrast(fit, contrast_mat), silent = TRUE)
    if (inherits(ctr, "try-error")) {
        return(
            data.frame(
                lvls[cmb[1, ]],
                lvls[cmb[2, ]],
                sapply(contrast_mat, function(x) sum(coef(fit) * x)),
                rep(NA, length(contrast_mat)),
                rep(NA, length(contrast_mat))
            )
        )
    }
    data.frame(
        lvls[cmb[1, ]],
        lvls[cmb[2, ]],
        coef(ctr),
        confint(ctr, level = 1 - alpha * 2)
    )
}


pDiffCI <- function(p1, p2, n1, n2, z = 1.96) {
    p <- p1 - p2
    se <- sqrt(p1 * (1 - p1) / n1 + p2 * (1 - p2) / n2)

    p + c(-1, 1) * z * se
}

#' @export
inference.inzscatter <- function(object, des, bs, opts, nb, vn, survey.options, ...) {
    d <- data.frame(
        x = object$x,
        y = object$y,
        stringsAsFactors = TRUE
    )
    trend <- object$trend

    if (is.null(trend)) {
        return(out_text("Please specify a trend line to obtain inference information.",
            .key = "inference.errors.noTrend"))
    }

    if (bs & nrow(d) < 10) {
        return(out_text("Not enough observations to perform bootstrap simulation.",
            .key = "inference.errors.bootstrapTooFew"))
    }

    is.survey <- !is.null(des)
    ci.width <- object$ci.width

    ## Ensure the order is linear/quad/cubic
    allT <- c("linear", "quadratic", "cubic")
    tr <- (1:3)[allT %in% trend]
    ## allT[t] is also the trend's key id under inference.trend

    parts <- list()

    alpha <- 1 - (1 - ci.width) / 2

    for (t in tr) {
        if (nrow(d) <= t + 1) {
            parts <- c(
                parts,
                list(
                    out_blank(),
                    out_text(
                        "Not enough observations (n = ",
                        nrow(d),
                        ") to fit ",
                        switch(t,
                            "Linear",
                            "Quadratic",
                            "Cubic"
                        ),
                        " trend",
                        .key = "inference.errors.tooFewForTrend",
                        .values = list(n = nrow(d), trend = allT[t])
                    )
                )
            )
            break
        } else {
            if (bs) {
                if (is.survey) {
                    return(out_text("Bootstrap inference not yet implemented for survey data.",
                        .key = "inference.errors.bootstrapSurvey"))
                }

                b <- boot(d,
                    function(dat, f) {
                        fit <- switch(t,
                            lm(y ~ x, data = dat[f, ]),
                            lm(y ~ x + I(x^2), data = dat[f, ]),
                            lm(y ~ x + I(x^2) + I(x^3), data = dat[f, ])
                        )
                        c(
                            coef(fit),
                            if (t == 1) cor(d[f, "x"], d[f, "y"])
                        )
                    },
                    R = object$n.boot
                )
                mat <- cbind(
                    colMeans(b$t, na.rm = TRUE),
                    apply(b$t, 2, quantile, probs = 1 - alpha, na.rm = TRUE),
                    apply(b$t, 2, quantile, probs = alpha, na.rm = TRUE)
                )
            } else {
                if (is.survey) {
                    fit <- switch(t,
                        svyglm(y ~ x, des),
                        svyglm(y ~ x + I(x^2), des),
                        svyglm(y ~ x + I(x^2) + I(x^3), des)
                    )
                } else {
                    fit <- switch(t,
                        lm(y ~ x, data = d),
                        lm(y ~ x + I(x^2), data = d),
                        lm(y ~ x + I(x^2) + I(x^3), data = d)
                    )
                }

                cc <- summary(fit)$coef
                ci <- confint(fit, level = ci.width)

                ## data.frame keeps estimates numeric for client sf/dp; p as text
                mat <- data.frame(
                    Estimate = cc[, 1],
                    Lower = ci[, 1],
                    Upper = ci[, 2],
                    `p-value` = format_pval(cc[, 4], opts, digits = opts$signif),
                    check.names = FALSE,
                    stringsAsFactors = FALSE
                )
            }

            if (bs & t == 1) {
                covMat <- mat[3, , drop = FALSE]
                mat <- mat[1:2, , drop = FALSE]
            }

            rn <- format_trend_power_labels(vn$x, t)
            row_headers <- c("Intercept", rn)
            row_keys <- c("inference.table.intercept", rep(NA_character_, length(rn)))
            col_headers <- c("Estimate", "Lower", "Upper", if (!bs) "p-value")
            col_keys <- c(ci_col_keys, if (!bs) "inference.table.pValue")

            # Handle correlation row for bootstrap linear trend
            if (bs & t == 1) {
                mat <- rbind(mat, covMat)
                row_headers <- c(row_headers, "correlation")
                row_keys <- c(row_keys, "inference.table.correlation")
                separator_after <- 2L
            } else {
                separator_after <- NULL
            }

            parts <- c(
                parts,
                list(
                    out_blank(),
                    out_text(
                        switch(t,
                            "Linear",
                            "Quadratic",
                            "Cubic"
                        ),
                        " Trend Coefficients with ", ci.width * 100, "% ",
                        ifelse(bs, "Percentile Bootstrap ", ""),
                        "Confidence Intervals",
                        .key = "inference.withCi",
                        .values = c(
                            list(estimate = "trend", trend = allT[t]),
                            ci_values(ci.width, bs)
                        )
                    ),
                    out_blank(),
                    out_table(
                        mat,
                        col_headers = col_headers,
                        row_headers = row_headers,
                        separator_after = separator_after,
                        .col_keys = col_keys,
                        .row_keys = row_keys
                    )
                )
            )

            ## add a 'key' to the end of the output
            if (t == max(tr) & !bs) {
                parts <- c(
                    parts,
                    list(
                        out_blank(2L),
                        out_text(
                            "   p-values for the null hypothesis of no association, H0: beta = 0",
                            .key = "inference.note.trendPValues"
                        )
                    )
                )
            }
        }
    }

    do.call(out_group, parts)
}

#' @export
inference.inzgrid <- function(object, bs, opts, nboot, vn, survey.options, ...) {
    inference.inzscatter(object, bs, opts, nboot, vn, survey.options, ...)
}

#' @export
inference.inzhex <- function(object, bs, opts, nboot, vn, survey.options, ...) {
    inference.inzscatter(object, bs, opts, nboot, vn, survey.options, ...)
}

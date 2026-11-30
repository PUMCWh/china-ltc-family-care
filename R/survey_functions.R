# Purpose: Estimate directly standardised prevalence and annual change.
# Inputs: Survey-specific records, age-sex standard population, resampling weights.
# Outputs: Within-survey estimates and sampling intervals.
# Manuscript: Figure 3 and Appendix Tables S33-S35.

cc_schema <- c("analysis_id", "variant", "scenario", "linkage", "care_calibration", "prevalence_anchor", 
    "year", "sex", "age_group", "measure", "unit", "estimate", "lower", "upper", "n_unweighted", "n_psu", 
    "n_event")

cc_row <- function(id, s, sc, year, measure, unit, n, ev = NA_real_, age = "65+", psu = NA_real_, window = "") {
    data.frame(analysis_id = id, variant = s, scenario = sc, linkage = "", care_calibration = "", prevalence_anchor = window, 
        year = year, sex = "All", age_group = age, measure = measure, unit = unit, estimate = NA_real_, 
        lower = NA_real_, upper = NA_real_, n_unweighted = n, n_psu = psu, n_event = ev, row.names = NULL)[cc_schema]
}

cc_cell <- function(age, female) pmin((age - 65)%/%5L, 4L) + 1L + 5L * (1L - female)

cc_design <- function(age, female, yr) {
    a <- (age - 75)/10
    cbind(1, a, a * a, female, a * female, yr - 2020L)
}

cc_fit <- function(X, y, w) {
    keep <- w > 0
    w <- w[keep]
    if (length(w) < ncol(X) || !any(y[keep] > 0) || !any(y[keep] < 1)) 
        return(rep(NA_real_, ncol(X)))
    f <- suppressWarnings(glm.fit(X[keep, , drop = FALSE], y[keep], weights = w/mean(w), family = binomial(), 
        control = glm.control(maxit = 100)))
    if (!f$converged || any(!is.finite(f$coefficients))) 
        rep(NA_real_, ncol(X))
    else f$coefficients
}

survey_window_prepare <- function(a) {
    a$cell <- cc_cell(a$age, a$female)
    a$cell[is.na(a$cell)] <- 0
    g <- interaction(a$age, ifelse(is.na(a$female), -1, a$female), a$actual_year, drop = TRUE, lex.order = TRUE)
    r <- order(g)
    x <- a[r, ]
    g <- as.integer(g[r])
    first <- !duplicated(g)
    j <- x[first, ]
    X <- cc_design(j$age, j$female, j$actual_year)
    list(a = x, g = g, meta = j, X = X)
}

survey_window_aggregate <- function(q, m) {
    w <- q$a$w * m
    k <- rowsum(cbind(w, w * q$a$y), q$g, reorder = FALSE)
    list(n = k[, 1], a = k[, 2])
}

survey_window_windows <- function(s, ys) {
    if (s == "CLASS") 
        list(a = ys, b = ys[ys <= 2020L])
    else list(a = ys, b = ys[ys <= 2018L], c = ys[ys >= 2011L & ys <= 2018L])
}

survey_age_age <- c("65-79", "80+")

survey_age_labs <- c("year_coefficient", "year_OR", "annual_relative_change")

survey_age_units <- c("log_odds", "OR", "%")

survey_age_ok <- function(age, g) if (g == "65+") rep(TRUE, length(age)) else if (g == "65-79") age < 80 else age >= 
    80

survey_age_window <- function(yr, a, b) if (b == 2023L && tail(yr, 1) == 2021L) "2013-2023_actual_W6" else paste(a, 
    b, sep = "-")

survey_age_r <- function(beta, pop, g, a, b) {
    pp <- pop[survey_age_ok(pop$age, g), ]
    predict <- function(y) colSums(pp$p * plogis(cc_design(pp$age, pp$female, y) %*% beta))/sum(pp$p)
    rbind(beta[6, ], exp(beta[6, ]), 100 * ((predict(b)/predict(a))^(1/(b - a)) - 1))
}

survey_age_count <- function(a) if ("cid" %in% names(a)) length(unique(a$cid)) else NA_integer_

survey_age_meta <- function(q, s, def, y, m, u, g, w = "", cases = FALSE) {
    cc_row("survey_age_trend", s, def, y, m, u, nrow(q), if (cases) 
        sum(q$y)
    else NA_real_, g, survey_age_count(q), w)
}

survey_age_add_delta <- function(t, meta, groups) {
    if (!all(survey_age_age %in% groups)) 
        return(list(t = t, meta = meta))
    t <- rbind(t, t[6, ] - t[3, ])
    p <- meta[1, ]
    p$age_group <- "80+ minus 65-79"
    p$measure <- "annual_relative_change_difference"
    p$unit <- "pp/year"
    p$n_unweighted <- sum(meta$n_unweighted[c(1, 4)])
    list(t = t, meta = rbind(meta, p))
}

survey_age_ext <- function(q, s, full, pop) {
    def <- paste("five_item|main", if (s == "CLASS") 
        "unweighted"
    else "weighted", sep = "|")
    groups <- if (full) 
        "65+"
    else survey_age_age
    ys <- as.integer(names(q))
    win <- survey_window_windows(s, ys)
    wj <- lapply(win, function(z) match(z, ys))
    raw <- lapply(q, "[[", "a")
    mg <- lapply(wj, function(ix) do.call(rbind, lapply(raw[ix], function(a) a[!is.na(a$female), ])))
    tm <- lapply(seq_along(win), function(i) {
        v <- win[[i]]
        t <- do.call(rbind, lapply(groups, function(g) survey_age_meta(mg[[i]][survey_age_ok(mg[[i]]$age, g), ], s, 
            def, NA_integer_, survey_age_labs, survey_age_units, g, paste(range(v), collapse = "-"))))
        survey_age_add_delta(matrix(0, nrow(t), 1L), t, groups)$meta
    })
    pm <- if (full) 
        NULL
    else do.call(rbind, lapply(raw, function(a) do.call(rbind, lapply(groups, function(g) survey_age_meta(a[survey_age_ok(a$age, 
        g), ], s, def, a$year[1], c("crude", "standardized"), "%", g, cases = TRUE)))))
    cellw <- as.numeric(rowsum(pop$p, cc_cell(pop$age, pop$female)))
    cell_g <- list(`65-79` = c(1:3, 6:8), `80+` = c(4:5, 9:10))
    X <- do.call(rbind, lapply(q, "[[", "X"))
    wave <- rep(seq_along(q), vapply(q, function(a) nrow(a$X), integer(1)))
    age <- unlist(lapply(q, function(a) a$meta$age), use.names = FALSE)
    regs <- lapply(wj, function(v) lapply(groups, function(g) which(wave %in% v & !is.na(X[, 4]) & survey_age_ok(age, 
        g))))
    predict <- lapply(win, function(y) lapply(groups, function(g) {
        pp <- pop[survey_age_ok(pop$age, g), ]
        list(X0 = cc_design(pp$age, pp$female, min(y)), X1 = cc_design(pp$age, pp$female, max(y)), w = pp$p/sum(pp$p), 
            diff = diff(range(y)))
    }))
    f <- function(draw) {
        set.seed(cc_seed + draw)
        a <- lapply(q, function(x) {
            n <- nrow(x$a)
            m <- if (draw == 0L) 
                rep.int(1L, n)
            else tabulate(sample.int(n, n, replace = TRUE), nbins = n)
            survey_window_aggregate(x, m)
        })
        n <- unlist(lapply(a, "[[", "n"), use.names = FALSE)
        y <- unlist(lapply(a, "[[", "a"), use.names = FALSE)
        t <- unlist(lapply(seq_along(win), function(i) {
            z <- unlist(Map(function(k, P) {
                b <- cc_fit(X[k, , drop = FALSE], y[k]/n[k], n[k])
                s <- sum(P$w * plogis(P$X0 %*% b))
                e <- sum(P$w * plogis(P$X1 %*% b))
                c(b[6], exp(b[6]), 100 * ((e/s)^(1/P$diff) - 1))
            }, regs[[i]], predict[[i]]), use.names = FALSE)
            if (full) 
                z
            else c(z, z[6] - z[3])
        }), use.names = FALSE)
        if (full) 
            return(t)
        p <- unlist(Map(function(v, b) {
            bycell <- rowsum(cbind(b$n, b$a), v$meta$cell)
            s <- bycell[match(as.character(1:10), rownames(bycell)), , drop = FALSE]
            unlist(lapply(groups, function(g) {
                j <- survey_age_ok(v$meta$age, g)
                k <- cell_g[[g]]
                c(100 * sum(b$a[j])/sum(b$n[j]), 100 * sum(cellw[k] * s[k, 2]/s[k, 1])/sum(cellw[k]))
            }), use.names = FALSE)
        }, q, a), use.names = FALSE)
        c(t, p)
    }
    tm <- do.call(rbind, tm)
    d <- vapply(0:cc_b, f, numeric(nrow(tm) + NROW(pm)))
    counts <- if (full) 
        NULL
    else do.call(rbind, lapply(seq_along(win), function(i) do.call(rbind, lapply(split(mg[[i]], mg[[i]]$year), 
        function(a) do.call(rbind, lapply(groups, function(g) survey_age_meta(a[survey_age_ok(a$age, g), ], s, def, 
            a$year[1], "trend_sample", "count", g, paste(range(win[[i]]), collapse = "-"), TRUE)))))))
    list(t = tm, td = d[seq_len(nrow(tm)), , drop = FALSE], p = pm, pd = if (full) NULL else d[nrow(tm) + 
        seq_len(nrow(pm)), , drop = FALSE], count = counts)
}

survey_age_char <- function(q, def, full, pop, m) {
    groups <- if (full) 
        "65+"
    else survey_age_age
    q$y <- q$strict
    wins <- list(q[q$wave <= 2020L, ], q)
    ans <- lapply(wins, function(r) {
        a <- 2013L
        b <- max(r$source_year)
        win <- survey_age_window(r$wave, a, b)
        parts <- lapply(groups, function(g) {
            u <- r[survey_age_ok(r$age, g), ]
            X <- cbind(smooth_X(u$age, u$female), u$source_year - 2020L)
            s <- cluster_fit_stats(u, u$strict, X)
            b0 <- vapply(seq_len(ncol(m)), function(i) tryCatch(cluster_fit_fit(s, m[, i]), error = function(e) rep(NA_real_, 
                ncol(X))), numeric(ncol(X)))
            stopifnot(max(abs(b0[, 1] - fit_model(X, u$strict, u$w))) < 1e-07)
            list(t = survey_age_r(b0, pop, g, a, b), p = survey_age_meta(u, "CHARLS", def, NA_integer_, survey_age_labs, survey_age_units, 
                g, win))
        })
        z <- survey_age_add_delta(do.call(rbind, lapply(parts, "[[", "t")), do.call(rbind, lapply(parts, "[[", 
            "p")), groups)
        if (!full) 
            z$count <- do.call(rbind, lapply(split(r, r$wave), function(a) do.call(rbind, lapply(groups, 
                function(g) survey_age_meta(a[survey_age_ok(a$age, g), ], "CHARLS", def, a$wave[1], "trend_sample", 
                  "count", g, win, TRUE)))))
        z
    })
    r <- list(t = do.call(rbind, lapply(ans, "[[", "meta")), td = do.call(rbind, lapply(ans, "[[", "t")), 
        count = do.call(rbind, lapply(ans, "[[", "count")))
    if (full) 
        return(r)
    cellw <- as.numeric(rowsum(pop$p, cc_cell(pop$age, pop$female)))
    cell_g <- list(`65-79` = c(1:3, 6:8), `80+` = c(4:5, 9:10))
    v <- lapply(split(q, q$wave), function(a) {
        f <- factor(cc_cell(a$age, a$female) + (a$cid - 1L) * 10L, levels = seq_len(10L * 449L))
        s <- function(w) matrix(tapply(w, f, sum, default = 0), nrow = 10L) %*% m
        n <- s(a$w)
        y <- s(a$w * a$strict)
        p <- do.call(rbind, lapply(groups, function(g) {
            j <- cell_g[[g]]
            rbind(100 * colSums(y[j, , drop = FALSE])/colSums(n[j, , drop = FALSE]), 100 * colSums(cellw[j] * 
                y[j, , drop = FALSE]/n[j, , drop = FALSE])/sum(cellw[j]))
        }))
        meta <- do.call(rbind, lapply(groups, function(g) survey_age_meta(a[survey_age_ok(a$age, g), ], "CHARLS", def, 
            a$wave[1], c("crude", "standardized"), "%", g, cases = TRUE)))
        list(p = meta, pd = p)
    })
    r$p <- do.call(rbind, lapply(v, "[[", "p"))
    r$pd <- do.call(rbind, lapply(v, "[[", "pd"))
    r
}

cluster_fit_stats <- function(q, Y, X) {
    g <- interaction(as.data.frame(X), drop = TRUE)
    j <- match(levels(g), as.character(g))
    id <- as.integer(g)
    tab <- function(w) {
        a <- factor(id + (q$cid - 1L) * length(j), levels = seq_len(449L * length(j)))
        matrix(tapply(w, a, sum, default = 0), nrow = length(j))
    }
    list(a = tab(q$w * Y), n = tab(q$w), X = X[j, , drop = FALSE])
}

cluster_fit_fit <- function(z, m) {
    n <- as.numeric(z$n %*% m)
    k <- which(n > 0)
    a <- as.numeric(z$a %*% m)
    fit_model(z$X[k, , drop = FALSE], a[k]/n[k], n[k])
}

educ_group <- function(code, y, l, rule) {
    k <- c(1, 2, 2, 2, 3, rep(4, 6))[code]
    if (rule == "ruleB") 
        k[which(code == 2L & y >= 2018L & l %in% 2L)] <- 1
    k
}

educ_design <- function(q, kind) {
    X <- smooth_X(q$age, q$female)
    colnames(X) <- c("intercept", "age10", "age10_squared", "female", "age10_female")
    e <- vapply(2:4, function(i) as.numeric(q$edu == i), numeric(nrow(q)))
    colnames(e) <- paste0("edu_E", 2:4)
    if (kind == "trend0") 
        return(cbind(X, year = q$source_year - 2020L))
    X <- cbind(X, e)
    if (kind == "trend1") 
        return(cbind(X, year = q$source_year - 2020L))
    if (kind == "interaction") {
        z <- cbind(e * X[, "age10"], e * X[, "female"])
        colnames(z) <- paste0(rep(colnames(e), 2), ":", rep(c("age10", "female"), each = 3))
        return(cbind(X, z))
    }
    if (kind == "pooled") {
        t <- vapply(c(2015L, 2018L, 2020L, 2021L), function(y) as.numeric(q$wave == y), numeric(nrow(q)))
        colnames(t) <- c("wave2015", "wave2018", "wave2020", "waveW6")
        return(cbind(X, t))
    }
    X
}

educ_predict <- function(b, kind) {
    q <- expand.grid(age = 65:100, female = 1:0, edu = 1:4)
    q$wave <- 2020L
    q$source_year <- 2020L
    plogis(educ_design(q, kind) %*% b)
}

educ_wcde_array <- function(tab) {
    a <- expand.grid(age = 65:100, sex = c("Female", "Male"), stringsAsFactors = FALSE)
    max0 <- max(tab$age_start)
    stopifnot(setequal(tab$age_start, seq(65, max0, 5)), all(grepl("\\+$", tab$age[tab$age_start == max0])))
    res <- array(NA_real_, c(72, 4, length(years)))
    for (i in 1:72) {
        j <- which(tab$sex == a$sex[i] & tab$age_start == min(floor(a$age[i]/5) * 5, max0))
        p <- with(tab[j, ], tapply(population_thousands, list(edu, year), sum))
        p <- sweep(p, 2, colSums(p), "/")
        res[i, , ] <- t(apply(p, 1, function(v) approx(as.integer(colnames(p)), v, years)$y))
    }
    stopifnot(all(is.finite(res)), max(abs(apply(res, c(1, 3), sum) - 1)) < 1e-10)
    res
}

educ_mult <- function(w, p, yr) {
    start <- match(yr[1], years)
    idx <- match(yr, years)
    r <- matrix(0, 72, length(idx))
    for (i in 1:4) r <- r + matrix(w[, i, idx], 72) * p[, i]
    stopifnot(all(r[, 1] > 0))
    sweep(r, 1, r[, 1], "/")
}

crosswave_digits <- function(x, n) grepl(paste0("^[0-9]{", n, "}$"), x)

crosswave_w1_hh <- function(x) ifelse(crosswave_digits(x, 9), paste0(x, "0"), NA_character_)

crosswave_w1_id <- function(id, hh) ifelse(crosswave_digits(id, 11) & substr(id, 1, 9) == hh, paste0(crosswave_w1_hh(hh), 
    substr(id, 10, 11)), NA_character_)

child_profile_fig_prep <- function() {
    n <- d$nchildren
    cg <- ifelse(is.na(n), "Unknown", ifelse(n == 0, "Recorded_zero", ifelse(n >= 3, "3plus", as.character(n))))
    j <- i20[which(n[i20] > 0 & complete.cases(d[i20, c("partner", "urban", "severity", "age10", "female")]))]
    z <- d[j, ]
    z$count_group <- factor(cg[j], levels = c("1", "2", "3plus"))
    f <- ~count_group + age10 + I(age10^2) + female + partner + urban + severity
    X <- model.matrix(f, z)
    Xnew <- lapply(levels(z$count_group), function(k) {
        q <- z
        q$count_group <- factor(k, levels = levels(z$count_group))
        model.matrix(f, q)
    })
    list(i = j, cg = cg, X = X, Xnew = Xnew)
}

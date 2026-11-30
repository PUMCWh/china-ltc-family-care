# Purpose: Fit prevalence, family care, and linked projections.
# Inputs: Analytic samples and demographic schedules supplied by the driver.
# Outputs: Probabilities, projected counts, and planning contrasts.
# Manuscript: Table; Figures 1 and 4; Appendix Tables S10-S15.

wm <- function(x, w) sum(x * w)/sum(w)

fit_model <- function(X, y, w) {
    keep <- w > 0
    w <- w[keep]
    f <- suppressWarnings(glm.fit(X[keep, , drop = FALSE], y[keep], weights = w/mean(w), family = binomial(), 
        control = glm.control(maxit = 100)))
    if (!f$converged || any(!is.finite(f$coefficients))) 
        stop("Weighted response fit failed")
    f$coefficients
}

forms <- list(no_count = ~age10 + I(age10^2) + female + partner + urban + severity, raw_count = ~age10 + 
    I(age10^2) + female + partner + urban + severity + nsons + ndaughters, log_count = ~age10 + I(age10^2) + 
    female + partner + urban + severity + log1p(nsons) + log1p(ndaughters))

need_comm <- function(N) N - sweep(N, 2, colSums(N), "/") * rep(pmin(2530000, colSums(N)), each = 14)

prepare_profiles <- function(tier, w) {
    ix <- fitsets[[tier]]$ix
    idx <- ix[d$wave_year[ix] == 2020 & w[ix] > 0]
    out <- vector("list", 14)
    fallback <- 0L
    for (i in 1:14) {
        z <- idx[d$cell[idx] == i]
        if (!length(z)) {
            cand <- idx[d$sex[idx] == keys$sex[i]]
            avail <- sort(unique(d$cell[cand]))
            if (!length(avail)) 
                stop("No positive-weight profiles for sex")
            near <- avail[which.min(abs(avail - i))]
            z <- cand[d$cell[cand] == near]
            fallback <- fallback + 1L
        }
        nd <- d[z, , drop = FALSE]
        if (any(nd$cell != i)) 
            nd$age10 <- (age_mid[(i - 1)%%7 + 1] - 75)/10
        out[[i]] <- list(X = lapply(forms, model.matrix, data = nd), w = w[z]/sum(w[z]), sons = nd$nsons, 
            daughters = nd$ndaughters)
    }
    list(profiles = out, fallback = fallback)
}

etas_for <- function(profiles, b, nm) {
    lapply(1:14, function(i) {
        nd <- profiles[[i]]
        eta <- matrix(as.numeric(nd$X[[nm]] %*% b), length(nd$w), 31)
        if (nm == "raw_count") 
            eta <- eta + b["nsons"] * (outer(nd$sons, rs[i, ]) - nd$sons) + b["ndaughters"] * (outer(nd$daughters, 
                rd[i, ]) - nd$daughters)
        if (nm == "log_count") 
            eta <- eta + b["log1p(nsons)"] * (log1p(outer(nd$sons, rs[i, ])) - log1p(nd$sons)) + b["log1p(ndaughters)"] * 
                (log1p(outer(nd$daughters, rd[i, ])) - log1p(nd$daughters))
        eta
    })
}

cal_cells <- function(etas, profiles, a) {
    out <- matrix(NA_real_, 14, 31)
    boundary <- 0L
    for (i in 1:14) {
        if (a[i] %in% c(0, 1)) {
            out[i, ] <- a[i]
            boundary <- boundary + 1L
            next
        }
        eta <- etas[[i]]
        ww <- profiles[[i]]$w
        delta <- uniroot(function(x) sum(ww * plogis(eta[, 1] + x)) - a[i], c(-100, 100), tol = 1e-12)$root
        out[i, ] <- colSums(plogis(eta + delta) * ww)
    }
    list(cov = out, boundary = boundary)
}

complete <- function(wave = NULL) which(d$strict & !is.na(d$child) & !is.na(d$spouse) & (is.null(wave) | 
    d$wave_year %in% wave))

or_joint <- function(p, q, r) {
    A <- r - 1
    BB <- -r * (p + q) - (1 - p - q)
    C <- r * p * q
    x <- 2 * C/(-BB + sqrt(pmax(0, BB * BB - 4 * A * C)))
    x[C == 0] <- 0
    out <- pmin(pmin(p, q), pmax(pmax(p + q - 1, 0), x))
    stopifnot(all(is.finite(out)))
    out
}

child_curves <- function(a, resp) setNames(list(pmin(a * ratio, 1), cal_cells(resp$etas, resp$pf, a)$cov, 
    matrix(a, 14, 31)), scenarios)

spouse_curve <- function(q) {
    stopifnot(all(smat[, 1] > 0))
    pmin(q * (smat/smat[, 1]), 1)
}

joint_probs <- function(idx, w, sp = d$spouse) {
    p <- vapply(0:3, function(k) sum(w[idx][2 * d$child[idx] + sp[idx] == k]), numeric(1))
    stopifnot(sum(p) > 0)
    setNames(p/sum(p), labels)
}

marg <- function(p) cbind(child = p[, 3] + p[, 4], spouse = p[, 2] + p[, 4], union = 1 - p[, 1], both = p[, 
    4])

odds <- function(p) (p[, 1] * p[, 4])/(p[, 2] * p[, 3])

fit_E <- function(idx, w, sp = d$spouse) {
    s <- idx[w[idx] > 0]
    dat <- data.frame(y = factor(2 * d$child[s] + sp[s], levels = 0:3, labels = labels), age10 = d$age10[s], 
        female = d$female[s], wt = w[s]/mean(w[s]))
    stopifnot(all(table(dat$y) > 0))
    f <- nnet::multinom(y ~ age10 + I(age10^2) + female + age10:female, data = dat, weights = wt, trace = FALSE, 
        maxit = 1000, reltol = 1e-12, abstol = 1e-11)
    stopifnot(f$convergence == 0L)
    pr <- predict(f, pred14, type = "probs")[, labels, drop = FALSE]
    stopifnot(all(pr > 0), max(abs(rowSums(pr) - 1)) < 1e-12)
    list(prob = pr, beta = coef(f))
}

rake <- function(p, weights, target) {
    stopifnot(all(target > 0), all(weights >= 0), sum(weights) > 0, abs(sum(target) - 1) < 1e-12)
    weights <- weights/sum(weights)
    x <- p
    for (i in seq_len(10000L)) {
        x <- sweep(x, 2, target/colSums(x * weights), "*")
        x <- x/rowSums(x)
        if (max(abs(colSums(x * weights) - target)) < 1e-12) 
            return(x)
    }
    stop("Raking did not converge")
}

make_E <- function(p, N, mode, resp) {
    m <- marg(p)
    r <- odds(p)
    stopifnot(all(is.finite(r)), all(r > 0))
    list(c = child_curves(m[, "child"], resp), q = spouse_curve(m[, "spouse"]), r = r, prob = p, N = N)
}

outcomes <- function(N, c, q, r, Uoverride = NULL) {
    nc <- need_comm(N)
    joint <- or_joint(c, q, r)
    fam <- if (is.null(Uoverride)) 
        c + q - joint
    else Uoverride
    stopifnot(all(fam >= -1e-10), all(fam <= 1 + 1e-10))
    list(N_need = N, N_need_comm = nc, c_child = c, c_spouse = q, P_both = joint, Cov_fam = fam, U_family = nc * 
        (1 - fam), F_family = nc * fam)
}

annual <- function(o) {
    nc <- colSums(o$N_need_comm)
    cbind(N_need = colSums(o$N_need), N_need_comm = nc, F_family = colSums(o$F_family), U_family = colSums(o$U_family), 
        family_coverage = colSums(o$F_family)/nc, child_coverage = colSums(o$N_need_comm * o$c_child)/nc, 
        spouse_coverage = colSums(o$N_need_comm * o$c_spouse)/nc)
}

policy <- function(o) {
    u <- colSums(o$U_family)
    nc <- colSums(o$N_need_comm)
    z <- c(halve = u[31]/2, restore_rate = max(0, u[31] - nc[31] * u[1]/nc[1]), restore_number = max(0, 
        u[31] - u[1]), close = u[31])
    c(setNames(z, paste0("additional_", names(z))), setNames(z + 2530000, paste0("total_", names(z))))
}

shapley_bits <- function(fun) {
    v <- vapply(0:7, function(k) fun(1L + 30L * as.integer(intToBits(k)[1:3])), numeric(1))
    a <- numeric(3)
    for (j in 0:2) for (k in 0:7) if (bitwAnd(k, bitwShiftL(1L, j)) == 0L) {
        n <- sum(as.integer(intToBits(k)[1:3]))
        a[j + 1L] <- a[j + 1L] + factorial(n) * factorial(2 - n)/6 * (v[bitwOr(k, bitwShiftL(1L, j)) + 
            1L] - v[k + 1L])
    }
    stopifnot(abs(sum(a) - (v[8] - v[1])) < 1e-05)
    setNames(a, paste0("shapley_", c("need", "child", "spouse")))
}

coverage_mix_x <- function() cbind(1, d$age10, d$age10^2, d$female, d$age10 * d$female)

coverage_mix_p <- function(ix, y, w) {
    X <- coverage_mix_x()
    b <- fit_model(X[ix, , drop = FALSE], y[ix], w[ix])
    xp <- cbind(1, pred14$age10, pred14$age10^2, pred14$female, pred14$age10 * pred14$female)
    plogis(as.vector(xp %*% b))
}

coverage_mix_mix <- function(N, cp, cu, p, q, r, qpartner = NULL, rpartner = NULL) {
    c <- p * cp + (1 - p) * cu
    if (is.null(qpartner)) 
        return(outcomes(N, c, q, r))
    nc <- need_comm(N)
    both <- p * or_joint(cp, matrix(qpartner, nrow = nrow(cp), ncol = ncol(cp)), rpartner)
    q <- p * qpartner
    f <- c + q - both
    stopifnot(all(f >= -1e-12), all(f <= 1 + 1e-12))
    list(N_need = N, N_need_comm = nc, c_child = c, c_spouse = q, P_both = both, Cov_fam = f, U_family = nc * 
        (1 - f), F_family = nc * f)
}

stratum_idx <- function(tag) switch(tag, `2020` = i20, `2013-2020` = complete(), `2018` = complete(2018L))

solve_conditional <- function(a, pi, conditional) {
    x <- qlogis(conditional$partnered)
    y <- qlogis(conditional$unpartnered)
    stopifnot(all(is.finite(x)), all(is.finite(y)), all(pi > 0 & pi < 1))
    cp <- cu <- delta <- numeric(14)
    for (i in 1:14) {
        if (a[i] == 0 || a[i] == 1) {
            cp[i] <- cu[i] <- a[i]
            delta[i] <- if (a[i] == 0) 
                -Inf
            else Inf
        }
        else {
            f <- function(z) pi[i] * plogis(x[i] + z) + (1 - pi[i]) * plogis(y[i] + z) - a[i]
            delta[i] <- uniroot(f, c(-100, 100), tol = 1e-13)$root
            cp[i] <- plogis(x[i] + delta[i])
            cu[i] <- plogis(y[i] + delta[i])
        }
    }
    stopifnot(max(abs(pi * cp + (1 - pi) * cu - a)) < 1e-10)
    list(cp = cp, cu = cu, delta = delta)
}

linked_out <- function(m, a, sc, mode, avail = smat) {
    x <- m$par[[a]]
    if (mode == "unlinked") 
        return(outcomes(m$N, x$x$c[[sc]], avcurve(x$x$q[, 1], avail), x$x$r))
    pi <- avcurve(m$pi, avail)
    q <- avcurve(x$x$q[, 1], avail)
    if (mode == "structural") 
        coverage_mix_mix(m$N, x$cp[[sc]], x$cu[[sc]], pi, q, x$x$r, m$qp, m$ro)
    else coverage_mix_mix(m$N, x$cp[[sc]], x$cu[[sc]], pi, q, x$x$r)
}

link_dec <- function(m, a, sc, mode) {
    x <- m$par[[a]]
    if (mode == "unlinked") 
        return(decomp(m$N, x$x$c[[sc]], x$x$q, x$x$r))
    qp <- if (mode == "structural") 
        m$qp
    else NULL
    ro <- if (mode == "structural") 
        m$ro
    else NULL
    pi <- avcurve(m$pi)
    q <- avcurve(x$x$q[, 1])
    shapley_bits(function(j) sum(coverage_mix_mix(m$N[, j[1], drop = FALSE], x$cp[[sc]][, j[2], drop = FALSE], 
        x$cu[[sc]][, j[2], drop = FALSE], pi[, j[3], drop = FALSE], q[, j[3], drop = FALSE], x$x$r, qp, 
        ro)$U_family))
}

smooth_X <- function(age, female) {
    x <- (age - 75)/10
    cbind(1, x, x * x, female, x * female)
}

smooth_need <- function(w, y, i, p) {
    f <- fit_model(smooth_X(d$demo_age[i], d$female[i]), as.numeric(y[i]), w[i])
    rowsum(p$pop * as.vector(plogis(p$design %*% f)), p$group)
}

survey_record_adl <- paste0("adl_", c("dressing", "bathing", "eating", "bed_transfer", "toileting", "continence"))

survey_record_positive <- function(x) is.finite(x) & x > 0

survey_record_flag <- function(x) !is.na(x) & x

avcurve <- function(q, avail = smat) pmin(q * (avail/avail[, 1]), 1)

key_check_key <- function(id, y) paste(id, y, sep = ":")

response_coef <- function(w, ix = fitsets$strict$ix, X = response_design) {
    lapply(X, fit_model, y = d$child[ix], w = w[ix])
}

response_resp <- function(w, co, nm = "log_count") {
    pf <- prepare_profiles("strict", w)$profiles
    list(pf = pf, coef = co[[nm]], etas = etas_for(pf, co[[nm]], nm), model = nm)
}

response_cond <- function(resp, b) {
    setNames(lapply(1:0, function(p) vapply(resp$pf, function(pf) {
        X <- pf$X$no_count
        X[, "partner"] <- p
        sum(pf$w * plogis(as.vector(X %*% b)))
    }, numeric(1))), c("partnered", "unpartnered"))
}

response_ctx <- function(w, co, nm = "log_count") {
    r <- response_resp(w, co, nm)
    list(resp = r, pi = coverage_mix_p(i20, d$partner, w), cond = response_cond(r, co$no_count))
}

response_side <- function(z, p, r) {
    r$etas <- lapply(1:14, function(i) r$etas[[i]] + (p - r$pf[[i]]$X[[r$model]][, "partner"]) * r$coef["partner"])
    child_curves(z, r)
}

response_link <- function(N, E, ctx) {
    x <- make_E(E, N, "main", ctx$resp)
    a <- solve_conditional(x$c[[1]][, 1], ctx$pi, ctx$cond)
    list(N = N, pi = ctx$pi, par = list(E = list(x = x, cp = response_side(a$cp, 1, ctx$resp), cu = response_side(a$cu, 
        0, ctx$resp))))
}

response_cal <- function(ix, w, N, raw = fit_E(ix, w)$prob) {
    ww <- need_comm(N)[, 1]
    target <- joint_probs(ix, w)
    x <- rake(raw, ww, target)
    stopifnot(max(abs(colSums(x * (ww/sum(ww))) - target)) < 1e-10)
    x
}

h_weights <- function(b) {
    if (b == 0) 
        return(d$w)
    set.seed(cfg$seed + b)
    J <- length(h_frame)
    d$w * tabulate(sample.int(J, J, replace = TRUE), nbins = J)[d$cid]
}

h_prevalence_ix <- function(cal) which(!is.na(d$strict) & (cal != "2020" | d$wave_year == 2020L))

h_setup <- function(w, N, ctx, cal = "2020") {
    ix <- stratum_idx(cal)
    raw <- fit_E(ix, w)$prob
    pr <- response_cal(ix, w, N, raw)
    m <- response_link(N, pr, ctx)
    m$qp <- ctx$qp
    m$ro <- ctx$ro
    m$cal_ix <- ix
    m$raw <- raw
    m$raked <- pr
    m$target <- joint_probs(ix, w)
    m$rake_error <- max(abs(colSums(pr * (need_comm(N)[, 1]/sum(need_comm(N)[, 1]))) - m$target))
    m
}

h_frame_for <- function(p) sort(unique(p$analysis_psu[which(h_panel_ok(p) & p$demo_age >= 60)]))

h_panel_ok <- function(p, w = p$analysis_weight, psu = p$analysis_psu) p$demo_sex_canonical %in% c("female", 
    "male") & survey_record_flag(p$id_integrity_flag != 2) & survey_record_positive(w) & !is.na(psu)

h_build <- function(p, age = p$demo_age, frame = h_frame_for(p), drop = rep(FALSE, nrow(p))) {
    w <- p$analysis_weight
    psu <- p$analysis_psu
    j <- which(h_panel_ok(p, w, psu) & p$wave_year %in% cfg$waves & age >= 65 & !drop)
    outside <- sum(!psu[j] %in% frame)
    if (outside)
        stop(sprintf("Sensitivity adds %d eligible records outside final frame; no remapping rule.", 
            outside))
    j <- j[psu[j] %in% frame]
    sex <- ifelse(p$demo_sex_canonical[j] == "female", "Female", "Male")
    group <- as.character(cut(age[j], c(65, 70, 75, 80, 85, 90, 95, Inf), right = FALSE, labels = ages))
    cell <- match(paste(sex, group), paste(keys$sex, keys$age_group))
    d <- cbind(data.frame(id_person = p$id_person[j], wave_year = p$wave_year[j], demo_age = age[j], 
        age10 = (age[j] - 75)/10, female = as.integer(sex == "Female"), sex = sex, age_group = group, 
        cell = cell, cluster = psu[j], cid = match(psu[j], frame), w = w[j], nsons = as.numeric(p$fam_n_sons_alive[j]), 
        ndaughters = as.numeric(p$fam_n_daughters_alive[j]), nchildren = as.numeric(p$fam_n_children_alive[j]), 
        partner = ifelse(p$fam_spouse_alive[j] %in% 0:1, p$fam_spouse_alive[j], NA), urban = as.numeric(p$demo_urban[j]), 
        severity = rowSums(p[j, survey_record_adl] >= 2, na.rm = TRUE), child = as.numeric(p$care_from_child_family[j]), 
        spouse = as.numeric(p$care_from_spouse[j]), strict = p$strict_after[j]), p[j, survey_record_adl, drop = FALSE])
    stopifnot(!anyNA(d$cid), !anyNA(d$cell), !anyDuplicated(key_check_key(d$id_person, d$wave_year)))
    cc <- with(d, strict & !is.na(child) & is.finite(nsons) & is.finite(ndaughters) & nsons >= 0 & ndaughters >= 
        0 & !is.na(partner) & !is.na(urban))
    list(d = d, i20 = which(d$wave_year == 2020L & d$strict & complete.cases(d[c("child", "spouse")])), 
        fitsets = list(strict = list(ix = which(cc))), frame = frame, outside = outside)
}

units <- function(nms) ifelse(nms %in% c("family_coverage", "child_coverage", "spouse_coverage", "c_child", 
    "c_spouse", "P_both", "Cov_fam"), "%", "million")

scale_by <- function(v, u) v * ifelse(u %in% c("%", "pp"), 100, ifelse(u == "million", 1e-06, 1))

response_identity <- function(u, l) max(vapply(names(l), function(k) max(abs(scale_by(l[[k]][, 1] - u[[k]][, 
    1], units(k)))), numeric(1)))

baseline_care_care <- function(q, m) {
    f <- fit_E
    environment(f) <- list2env(list(d = q), parent = environment(f))
    w <- q$w * m[q$cid]
    z <- f(seq_len(nrow(q)), w)$prob
    r <- vapply(0:3, function(k) sum(w[2 * q$child + q$spouse == k]), numeric(1))
    list(raw = z, target = r/sum(r))
}

helper_sample_cases <- function(z, age = 65L) {
    z[which((if (age == 65L) 
        z$eligible65
    else z$eligible50) & z$strict %in% TRUE & if (all(z$w6 == 0L)) 
        complete.cases(z[c("child", "spouse")])
    else z$observed %in% TRUE), ]
}

y_band <- function(a) as.character(cut(a, c(65, 70, 75, 80, 85, 90, 95, Inf), right = FALSE, labels = ages))

y_w6_model <- function(q, kind = "U") {
    a <- helper_sample_cases(q)
    a$sex <- ifelse(a$female == 1, "Female", "Male")
    a$cell <- match(paste(a$sex, y_band(a$age)), paste(keys$sex, keys$age_group))
    a$demo_age <- a$age
    a$wave_year <- 2021L
    a$child <- a[[kind]]%/%2L
    a$spouse <- a[[kind]]%%2L
    a$severity <- a$severity_raw
    ix <- with(a, complete.cases(nsons, ndaughters, partner, urban, severity) & nsons >= 0 & ndaughters >= 
        0)
    a[ix, c("wave_year", "age", "demo_age", "age10", "female", "sex", "cell", "cid", "w", "child", "spouse", 
        "partner", "urban", "severity", "nsons", "ndaughters", "nchildren")]
}

y_specs <- function(q) lapply(forms, model.matrix, data = q)

baseline_projection_profiles <- function(q, w) {
    available <- which(w > 0)
    out <- lapply(1:14, function(i) {
        j <- available[q$cell[available] == i]
        if (!length(j)) {
            k <- available[q$sex[available] == keys$sex[i]]
            u <- sort(unique(q$cell[k]))
            stopifnot(length(u) > 0)
            j <- k[q$cell[k] == u[which.min(abs(u - i))]]
        }
        a <- q[j, ]
        if (any(a$cell != i)) 
            a$age10 <- (age_mid[(i - 1)%%7 + 1] - 75)/10
        list(X = y_specs(a), w = w[j]/sum(w[j]), sons = a$nsons, daughters = a$ndaughters)
    })
    out
}

baseline_projection_input <- function(prev, care, profile, year, variant, avail) {
    i <- which(years >= year)
    kin <- function(a) sweep(a[, i, drop = FALSE], 1, a[, i[1L]], "/")
    stopifnot(length(i) > 1L, all(avail[, i[1L]] > 0))
    prev$cell <- match(paste(ifelse(prev$female == 1, "Female", "Male"), y_band(prev$age)), paste(keys$sex, 
        keys$age_group))
    care$cell <- match(paste(ifelse(care$female == 1, "Female", "Male"), y_band(care$age10 * 10 + 75)), 
        paste(keys$sex, keys$age_group))
    list(prev = prev, care = care, profile = profile, yr = years[i], variant = variant, pop = h_pop$pop[, 
        i, drop = FALSE], kin = kin(ks + kd), sons = kin(ks), daughters = kin(kd), avail = sweep(avail[, 
        i, drop = FALSE], 1, avail[, i[1L]], "/"), X = smooth_X(prev$age, prev$female), Xp = cbind(1, 
        care$age10, care$age10^2, care$female, care$age10 * care$female), anchor = cbind(1, pred14$age10, 
        pred14$age10^2, pred14$female, pred14$age10 * pred14$female))
}

baseline_projection_fit <- function(z, m, co, override = NULL) {
    p <- z$prev
    c <- z$care
    w <- p$w * m[p$cid]
    wc <- c$w * m[c$cid]
    b <- fit_model(z$X, p$strict, w)
    N <- rowsum(z$pop * as.vector(plogis(h_pop$design %*% b)), h_pop$group)
    raw <- baseline_care_care(c, m)
    ww <- need_comm(N)[, 1]
    E <- rake(raw$raw, ww, raw$target)
    err <- max(abs(colSums(E * (ww/sum(ww))) - raw$target))
    stopifnot(err <= cfg$gate_tolerance)
    pi <- plogis(as.vector(z$anchor %*% fit_model(z$Xp, c$partner, wc)))
    pf <- baseline_projection_profiles(z$profile, z$profile$w * m[z$profile$cid])
    cond <- response_cond(list(pf = pf), co$no_count)
    beta <- if (is.null(override)) 
        co$log_count
    else override
    eta <- lapply(1:14, function(i) {
        q <- pf[[i]]
        matrix(as.numeric(q$X$log_count %*% beta), length(q$w), length(z$yr)) + beta["log1p(nsons)"] * 
            (log1p(outer(q$sons, z$sons[i, ])) - log1p(q$sons)) + beta["log1p(ndaughters)"] * (log1p(outer(q$daughters, 
            z$daughters[i, ])) - log1p(q$daughters))
    })
    marg0 <- marg(E)
    a <- marg0[, "child"]
    q0 <- marg0[, "spouse"]
    rr <- odds(E)
    adj <- solve_conditional(a, pi, cond)
    curve <- function(base, p) {
        cf <- lapply(1:14, function(i) {
            xx <- eta[[i]]
            if (!is.na(p)) 
                xx <- xx + (p - pf[[i]]$X$log_count[, "partner"]) * beta["partner"]
            if (base[i] %in% 0:1) 
                return(rep(base[i], length(z$yr)))
            w <- pf[[i]]$w
            shift <- uniroot(function(x) sum(w * plogis(xx[, 1] + x)) - base[i], c(-100, 100), tol = 1e-12)$root
            colSums(plogis(xx + shift) * w)
        })
        setNames(list(pmin(base * z$kin, 1), do.call(rbind, cf), matrix(base, 14, length(z$yr))), scenarios)
    }
    cp <- curve(adj$cp, 1)
    cu <- curve(adj$cu, 0)
    p0 <- pmin(pi * z$avail, 1)
    q <- pmin(q0 * z$avail, 1)
    err2 <- max(vapply(scenarios, function(sc) {
        o <- coverage_mix_mix(N[, 1, drop = FALSE], cp[[sc]][, 1, drop = FALSE], cu[[sc]][, 1, drop = FALSE], p0[, 
            1, drop = FALSE], q[, 1, drop = FALSE], rr)
        o0 <- outcomes(N[, 1, drop = FALSE], matrix(a, 14, 1), matrix(q0, 14, 1), rr)
        response_identity(o0, o)
    }, numeric(1)))
    stopifnot(err2 <= cfg$gate_tolerance)
    list(N = N, cp = cp, cu = cu, pi = p0, q = q, r = rr, error = max(err, err2))
}

baseline_projection_shap <- function(k, sc) {
    n <- ncol(k$N)
    i <- seq_len(n)
    base <- rep(1L, n)
    v <- vapply(0:7, function(j) {
        b <- as.integer(intToBits(j)[1:3])
        a <- if (b[1]) 
            i
        else base
        c <- if (b[2]) 
            i
        else base
        s <- if (b[3]) 
            i
        else base
        colSums(coverage_mix_mix(k$N[, a], k$cp[[sc]][, c], k$cu[[sc]][, c], k$pi[, s], k$q[, s], k$r)$U_family)
    }, numeric(n))
    a <- matrix(0, n, 3)
    for (j in 0:2) for (h in 0:7) if (bitwAnd(h, bitwShiftL(1L, j)) == 0) {
        n0 <- sum(as.integer(intToBits(h)[1:3]))
        a[, j + 1L] <- a[, j + 1L] + factorial(n0) * factorial(2 - n0)/6 * (v[, bitwOr(h, bitwShiftL(1L, 
            j)) + 1L] - v[, h + 1L])
    }
    stopifnot(max(abs(rowSums(a) - (v[, 8] - v[, 1]))) < 1e-05)
    colnames(a) <- paste0("shapley_", c("need", "child", "spouse"))
    a
}

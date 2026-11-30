# Purpose: Apply interviewer routing, calendar dates and cohort eligibility.
# Inputs: Authorised survey modules and intermediate files in private storage.
# Outputs: Inputs for the next harmonisation or estimation step.
# Manuscript: Study population, ADL dependence and family care; Appendix Tables S1-S7.
cfg$panel_waves<-c(2011L,2013L,2015L,2018L,2020L)
key_check_years<-cfg$panel_waves[-1]
ages<-c("65-69","70-74","75-79","80-84","85-89","90-94","95+")
path<-function(...)file.path(getwd(),...)
survey_record_files<-function(y,nm)path(paste0("CHARLS",y,"_Dataset"),nm)
check<-function(n,x)stopifnot(isTRUE(x))
survey_record_equal <- function(x, y) all((is.na(x) & is.na(y)) | (!is.na(x) & !is.na(y) & x == y))
survey_record_ids <- function(x) !is.na(x) & trimws(x) != ""
survey_record_health <- function(y, q) {
    f <- survey_record_files(y, "Health_Status_and_Functioning.dta")
    aa <- if (y == 2020)
        sprintf("db%03d", seq(1L, 11L, 2L))
    else sprintf("db%03d", 10:15)
    proxy <- if (y == 2020)
        "db045"
    else "db032"
    mobility <- if (y == 2020)
        character()
    else sprintf("db%03d", c(1L, 3:9))
    h <- survey_record_read(f, c("ID", aa, proxy, mobility))
    h <- h[survey_record_ids(h$ID), ]
    stopifnot(!anyDuplicated(h$ID))
    j <- match(q$id_person, h$ID)
    a <- vapply(aa, function(k) {
        z <- as.numeric(h[[k]][j])
        ifelse(z %in% 1:4, z - 1, NA_real_)
    }, numeric(nrow(q)))
    z <- as.numeric(h[[proxy]][j])
    q$proxy <- ifelse(z %in% 1:4, ifelse(z == 4, "full_proxy", "not_full_proxy"), "unknown")
    q$has_health <- !is.na(j)
    ordinary_missing <- vapply(aa, function(k) {
        v <- as.numeric(h[[k]][j])
        is.na(v) & !haven::is_tagged_na(v)
    }, logical(nrow(q)))
    q$all_ordinary_ADL_blank <- rowSums(ordinary_missing) == 6L & q$has_health
    q$skip_pattern_questionnaire <- q$skip_pattern_harmonised <- NA
    q$db003_ordinary_missing <- NA
    if (length(mobility)) {
        mo <- vapply(mobility, function(k) h[[k]][j] %in% 1, logical(nrow(q)))
        q$skip_pattern_harmonised <- rowSums(mo[, mobility != "db003", drop = FALSE]) == 7L
        qq <- if (y == 2018L)
            q$skip_pattern_harmonised
        else rowSums(mo) == 8L
        q$skip_pattern_questionnaire <- qq
        b <- as.numeric(h[["db003"]][j])
        q$db003_ordinary_missing <- is.na(b) & !haven::is_tagged_na(b)
    }
    q$adl_count <- rowSums(!is.na(a))
    q$strict <- ifelse(q$adl_count > 0, rowSums(a >= 2, na.rm = TRUE) > 0, NA)
    list(data = q, adl = a, source = data.frame(year = y, kind = "ADL and proxy", file = f, variables = paste(c("ID",
        aa, proxy, mobility), collapse = "; ")))
}
survey_record_weights <- function(y, q) {
    f <- survey_record_files(y, "Weights.dta")
    av <- names(haven::read_dta(f, n_max = 0))
    vars <- intersect(c("INDV_weight", "INDV_weight_ad1", "INDV_weight_ad2", "INDV_L_weight"), av)
    x <- survey_record_read(f, c("ID", "communityID", vars))
    labels0 <- setNames(lapply(vars, function(v) attr(x[[v]], "label", exact = TRUE)), vars)
    x <- x[survey_record_ids(x$ID), ]
    stopifnot(!anyDuplicated(x$ID))
    j <- match(q$id_person, x$ID)
    q$weight_row <- !is.na(j)
    for (v in vars) q[[v]] <- as.numeric(x[[v]][j])
    meta <- do.call(rbind, lapply(vars, function(v) data.frame(year = y, file = f, variable = v, label = if (length(labels0[[v]]))
        labels0[[v]]
    else NA_character_, positive_rows_in_file = sum(survey_record_positive(x[[v]])), scope = if (v == "INDV_L_weight")
        "longitudinal"
    else "cross-sectional")))
    list(data = q, vars = vars, labels = meta)
}
crosswave_digits <- function(x, n) grepl(paste0("^[0-9]{", n, "}$"), x)
crosswave_w1_hh <- function(x) ifelse(crosswave_digits(x, 9), paste0(x, "0"), NA_character_)
crosswave_w1_id <- function(id, hh) ifelse(crosswave_digits(id, 11) & substr(id, 1, 9) == hh, paste0(crosswave_w1_hh(hh), substr(id,
    10, 11)), NA_character_)
crosswave_demog_path <- function(y) survey_record_files(y, if (y == 2011) "demographic_background.dta" else "Demographic_Background.dta")
h_number <- function(x) as.numeric(x)
h_both <- function(x) survey_record_flag(x)
h_mode <- function(x) {
    z <- table(x)
    k <- as.numeric(names(z)[z == max(z)])
    if (length(k) != 1L)
        stop("Interview date mode is absent or tied; no rule to choose")
    k
}
h_birth_inputs <- function() {
    a <- list()
    for (y in cfg$panel_waves) {
        vars <- switch(as.character(y), `2011` = c("ba002_1", "ba002_2", "ba002_3", "ba003", "ba004"), `2013` = c("ba002_1",
            "ba002_2", "ba002_3", "ba003", "ba004", "xrtype", "zba002_1", "zba002_2", "ba001_w2_1"), `2015` = c("ba002_1",
            "ba002_2", "ba002_3", "ba003", "ba004_w3", "ba004_w3_1", "ba004_w3_2", "ba002"), `2018` = c("ba002_1",
            "ba002_2", "ba002_3", "ba003", "ba004_w3", "ba004_w3_1", "ba004_w3_2", "ba004_w3_3", "ba005_w4"),
            `2020` = c("ba003_1", "ba003_2", "zrbirthyear"))
        q <- survey_record_read(crosswave_demog_path(y), c("ID", "householdID", vars))
        q$key <- if (y == 2011L)
            crosswave_w1_id(q$ID, q$householdID)
        else q$ID
        stopifnot(!anyNA(q$key), !anyDuplicated(q$key))
        wf <- switch(as.character(y), `2011` = "weight.dta", `2013` = "Weights.dta", "Sample_Infor.dta")
        w <- survey_record_read(survey_record_files(y, wf), c("ID", "iyear", "imonth"))
        w <- w[survey_record_ids(w$ID), ]
        stopifnot(!anyDuplicated(w$ID))
        j <- match(q$ID, w$ID)
        for (k in c("iyear", "imonth")) {
            z <- h_number(w[[k]][j])
            valid <- if (k == "iyear")
                h_both(z >= 2011 & z <= 2022 & z == floor(z))
            else z %in% 1:12
            q[[paste0(k, "_filled")]] <- !valid
            q[[k]] <- ifelse(valid, z, h_mode(z[valid]))
        }
        q$year <- y
        a[[as.character(y)]] <- q
    }
    a
}
h_solar <- function(y, m, d, wave, look) {
    k <- which(!is.na(y) & !is.na(m) & !is.na(d))
    z <- rep(NA_character_, length(y))
    s <- sprintf("%04d%02d%02d", as.integer(y[k]), as.integer(m[k]), as.integer(d[k]))
    g <- as.Date(s, "%Y%m%d")
    normal <- h_both(format(g, "%Y%m%d") == s)
    special <- m[k] == 2 & d[k] %in% 29:30
    z[k[normal | special]] <- unname(look[s[normal | special]])
    j <- which(is.na(z[k]) & (normal | special))
    s2 <- format(g[j] - 1, "%Y%m%d")
    exc <- if (wave == 2013L)
        "1948"
    else if (wave == 2015L)
        c("1946", "1964")
    else "1964"
    ex <- s[j] %in% paste0(exc, "0230")
    s2[ex] <- sub("30$", "29", s[j][ex])
    z[k[j]] <- unname(look[s2])
    if (wave %in% c(2011L, 2018L)) {
        h <- which(is.na(z[k[j]]) & normal[j])
        z[k[j[h]]] <- unname(look[format(g[j[h]] - 2, "%Y%m%d")])
    }
    cbind(year = as.integer(substr(z, 1, 4)), month = as.integer(substr(z, 5, 6)))
}
h_birth_wave <- function(q, look) {
    y <- q$year[1]
    get <- function(v) if (v %in% names(q))
        h_number(q[[v]])
    else rep(NA_real_, nrow(q))
    report <- if (y == 2020L)
        "ba003_1"
    else "ba002_1"
    yr <- get(report)
    mo <- get(if (y == 2020L)
        "ba003_2"
    else "ba002_2")
    day <- get("ba002_3")
    cl <- get("ba003")
    hy <- get("ba004_w3_1")
    hm <- get("ba004_w3_2")
    zr <- get("zba002_1")
    confirm <- switch(as.character(y), `2013` = get("ba001_w2_1"), `2015` = get("ba002"), `2018` = get("ba005_w4"),
        get("unused"))
    route <- switch(as.character(y), `2013` = get("xrtype") %in% 1L | (get("xrtype") %in% 2L & (is.na(zr) | confirm %in%
        2L)), `2015` = get("ba004_w3") %in% 2L | confirm %in% 2L, `2018` = get("ba004_w3") %in% 2:3 | confirm %in%
        2L, rep(TRUE, nrow(q)))
    solar <- switch(as.character(y), `2011` = cl %in% 1L | haven::is_tagged_na(q$ba003, "d") | haven::is_tagged_na(q$ba003,
        "r"), `2018` = cl %in% 1L, `2020` = rep(TRUE, nrow(q)), cl %in% 1L | (is.na(cl) & !haven::is_tagged_na(q$ba003)))
    regular <- route & solar
    by <- ifelse(regular, yr, NA_real_)
    bm <- ifelse(regular & mo %in% 1:12, mo, NA_real_)
    field <- rep(report, nrow(q))
    if (y %in% c(2015L, 2018L)) {
        j <- which(confirm %in% 1L & (y == 2015L | solar) & !regular)
        by[j] <- hy[j]
        bm[j] <- ifelse(hm[j] %in% 1:12, hm[j], NA)
        field[j] <- "ba004_w3_1"
    }
    ly <- yr
    lm <- mo
    ld <- day
    lunar <- route & cl %in% 2L
    if (y == 2018L) {
        j <- which(confirm %in% 1L & cl %in% 2L & !route)
        lunar[j] <- TRUE
        ly[j] <- hy[j]
        lm[j] <- hm[j]
        ld[j] <- get("ba004_w3_3")[j]
        field[j] <- "ba004_w3_1"
    }
    if (any(lunar)) {
        i <- which(lunar)
        dy <- ifelse(h_both(ly[i] >= 1850 & ly[i] <= if (y == 2018L)
            2018
        else y + 1), ly[i], NA)
        mm <- ifelse(lm[i] %in% 1:12, lm[i], NA_real_)
        dd <- ifelse(ld[i] %in% 1:31, ld[i], NA_real_)
        fill <- function(x) x %in% 0 | (y >= 2015L & is.na(x))
        impute <- if (y == 2018L)
            route[i]
        else rep(TRUE, length(i))
        mm[impute & fill(lm[i])] <- 6
        dd[impute & fill(ld[i])] <- 15
        z <- h_solar(dy, mm, dd, y, look)
        by[i] <- z[, "year"]
        eligible_month <- if (y >= 2015L)
            !is.na(mo[i]) & mo[i] != 0
        else !mo[i] %in% 0
        bm[i] <- ifelse(eligible_month, z[, "month"], NA)
    }
    valid <- function(x) h_both(x >= 1850 & x < q$iyear & x == floor(x))
    by[!valid(by)] <- NA
    idyear <- if (y == 2013L)
        zr
    else hy
    fallback <- ifelse(valid(yr), yr, ifelse(valid(idyear) & !confirm %in% 2L, idyear, NA_real_))
    fallback_field <- ifelse(valid(yr), report, ifelse(y == 2013L, "zba002_1", "ba004_w3_1"))
    fallback_type <- ifelse(valid(yr), "reported_birth_year", ifelse(confirm %in% 1L, "confirmed_birth_year",
        "unconfirmed_birth_year"))
    lunar_unavailable <- lunar & valid(ly) & is.na(by)
    data.frame(key = q$key, year = y, iyear = q$iyear, by = by, bm = bm, field = field, lunar = lunar, year_shift = lunar &
        h_both(by != ly), month_shift = lunar & h_both(bm != lm), fallback = fallback, fallback_field = fallback_field,
        fallback_type = fallback_type, lunar_unavailable = lunar_unavailable, age_report = get("ba004"), zr = get("zrbirthyear"),
        ba2011 = if (y == 2011L)
            yr
        else NA_real_)
}
h_select_birth <- function(a, earliest = FALSE) {
    ys <- if (earliest)
        cfg$panel_waves
    else rev(cfg$panel_waves)
    ids <- sort(unique(a$key))
    iy <- tapply(a$iyear, a$key, min)[ids]
    ans <- data.frame(key = ids, by = NA_real_, bm = NA_real_, wave = NA_integer_, month_wave = NA_integer_,
        field = NA_character_, type = NA_character_, fallback_reason = NA_character_, year_shift = FALSE, month_shift = FALSE,
        stringsAsFactors = FALSE)
    ok <- function(x) h_both(x >= 1850 & x < iy & x == floor(x))
    life_cut <- if (earliest)
        2015L
    else 2013L
    life_mask <- rep(FALSE, length(ids))
    take <- function(q, fb = FALSE, reason = NA_character_) {
        j <- which(is.na(ans$by) & ok(if (fb)
            q$fallback
        else q$by))
        if (!length(j))
            return()
        ans$by[j] <<- if (fb)
            q$fallback[j]
        else q$by[j]
        ans$wave[j] <<- q$year[j]
        ans$field[j] <<- if (fb)
            q$fallback_field[j]
        else q$field[j]
        ans$type[j] <<- if (fb)
            q$fallback_type[j]
        else ifelse(q$field[j] == "ba004_w3_1", "confirmed_birth_year", "reported_birth_year")
        ans$year_shift[j] <<- !fb & q$year_shift[j]
        ans$fallback_reason[j] <<- reason
    }
    w <- setNames(lapply(ys, function(y) {
        z <- a[a$year == y, ]
        z[match(ids, z$key), ]
    }), ys)
    for (y in ys) {
        if (y == life_cut)
            life_mask <- is.na(ans$by)
        q <- w[[as.character(y)]]
        z <- q
        z$fallback[!q$lunar_unavailable %in% TRUE] <- NA
        take(q)
        take(z, TRUE, "lunar_table_no_match")
        j <- which(is.na(ans$bm) & q$bm %in% 1:12)
        ans$bm[j] <- q$bm[j]
        ans$month_wave[j] <- q$year[j]
        ans$month_shift[j] <- q$month_shift[j]
    }
    pending <- life_mask
    for (y in ys) {
        q <- w[[as.character(y)]]
        j <- which(pending & ok(q$fallback))
        if (length(j)) {
            ans$by[j] <- q$fallback[j]
            ans$wave[j] <- y
            ans$field[j] <- q$fallback_field[j]
            ans$type[j] <- q$fallback_type[j]
            ans$year_shift[j] <- FALSE
            ans$fallback_reason[j] <- "life_history_unavailable"
            same <- q$lunar[j] %in% TRUE & !is.na(q$by[j]) & q$field[j] == q$fallback_field[j]
            ans$by[j[same]] <- q$by[j[same]]
            ans$year_shift[j[same]] <- q$year_shift[j[same]]
            pending[j] <- FALSE
        }
    }
    for (y in intersect(ys, c(2011L, 2013L))) {
        q <- w[[as.character(y)]]
        by <- q$iyear - q$age_report
        j <- which(is.na(ans$by) & q$age_report >= 10 & q$age_report <= 120 & ok(by))
        ans$by[j] <- by[j]
        ans$wave[j] <- y
        ans$field[j] <- "ba004"
        ans$type[j] <- "age_inferred"
        ans$fallback_reason[j[life_mask[j]]] <- "life_history_unavailable"
    }
    q <- w[["2020"]]
    j <- which(is.na(ans$by) & ok(q$zr))
    ans$by[j] <- q$zr[j]
    ans$bm[j] <- NA
    ans$wave[j] <- 2020L
    ans$month_wave[j] <- NA
    ans$month_shift[j] <- FALSE
    ans$field[j] <- "zrbirthyear"
    ans$type[j] <- "prefill_last_resort"
    ans$type[is.na(ans$by)] <- "missing"
    ans$life_history_step_unavailable <- life_mask
    ans
}
panel_birth <- function(p, raw) {
    look <- h_lunar_lookup()
    a <- do.call(rbind, lapply(raw, h_birth_wave, look = look))
    x <- h_select_birth(a)
    z <- h_select_birth(a, TRUE)
    i <- match(p$id_person, x$key)
    j <- match(key_check_key(p$id_person, p$wave_year), key_check_key(a$key, a$year))
    stopifnot(!anyNA(i), !anyNA(j), identical(x$key, z$key), !any(grepl("xrage", x$field), na.rm = TRUE))
    p$demo_birth_year <- p$demo_birth_year_canonical <- x$by[i]
    p$demo_birth_month <- x$bm[i]
    p$birth_year_canonical_method <- paste(x$type[i], x$field[i], x$wave[i], sep = ":")
    p$birth_source_year <- x$wave[i]
    p$birth_source_field <- x$field[i]
    p$birth_source_type <- x$type[i]
    p$birth_month_source_year <- x$month_wave[i]
    p$birth_fallback_reason <- x$fallback_reason[i]
    p$birth_year_lunar_changed <- x$year_shift[i]
    p$birth_month_lunar_changed <- x$month_shift[i]
    p$birth_year_earliest <- z$by[i]
    p$birth_month_earliest <- z$bm[i]
    p$birth_earliest_source_field <- z$field[i]
    p$birth_earliest_source_year <- z$wave[i]
    p$birth_earliest_fallback_reason <- z$fallback_reason[i]
    p$birth_life_step_unavailable <- x$life_history_step_unavailable[i]
    p$birth_earliest_life_step_unavailable <- z$life_history_step_unavailable[i]
    p$interview_year <- a$iyear[j]
    p$interview_month <- unlist(lapply(raw, function(q) q$imonth), use.names = FALSE)[j]
    p$interview_year_filled <- unlist(lapply(raw, function(q) q$iyear_filled), use.names = FALSE)[j]
    p$interview_month_filled <- unlist(lapply(raw, function(q) q$imonth_filled), use.names = FALSE)[j]
    p
}
panel_age <- function(p) {
    p$demo_age_frozen <- p$demo_age
    p$demo_age <- h_completed_age(p$interview_year, p$interview_month, p$demo_birth_year_canonical, p$demo_birth_month)
    p$demo_age_nominal <- p$wave_year - p$demo_birth_year_canonical
    p$demo_age_earliest <- h_completed_age(p$interview_year, p$interview_month, p$birth_year_earliest, p$birth_month_earliest)
    p$age10 <- (p$demo_age - 75)/10
    p$demo_age_band_canonical <- as.character(cut(p$demo_age, c(45, 60, 70, 80, Inf), right = FALSE, labels = c("45-59",
        "60-69", "70-79", "80+")))
    p$age_group65 <- as.character(cut(p$demo_age, c(65, 70, 75, 80, 85, 90, 95, Inf), right = FALSE, labels = ages))
    p$age_recovered_F1 <- is.na(p$demo_age_frozen) & !is.na(p$demo_age)
    invisible(p)
}
panel_id <- function(p) {
    p$id_person_frozen <- p$id_person
    j <- which(p$wave_year == 2011L)
    p$id_person[j] <- crosswave_w1_id(p$id_person[j], p$id_household[j])
    stopifnot(!anyNA(p$id_person), !anyDuplicated(key_check_key(p$id_person, p$wave_year)))
    p
}
panel_sex <- function(p) {
    y <- which(p$demo_sex_canonical %in% c("female", "male"))
    x <- split(p$demo_sex_canonical[y], p$id_person[y])
    s <- vapply(x, function(q) {
        a <- unique(q)
        if (length(a) == 1L)
            a
        else NA_character_
    }, character(1))
    j <- which(is.na(p$demo_sex_canonical))
    p$demo_sex_canonical[j] <- unname(s[p$id_person[j]])
    if ("sex_canonical_method" %in% names(p)) {
        k <- j[!is.na(p$demo_sex_canonical[j])]
        p$sex_canonical_method[k] <- "connected_other_wave"
    }
    p
}
model_matrix_design <- function(p) {
    w <- survey_record_read(survey_record_files(2011, "weight.dta"), c("ID", "communityID", "mainr", "ind_weight_ad2"))
    stopifnot(!anyDuplicated(w$ID))
    i <- which(p$wave_year == 2011L)
    j <- match(p$id_person_frozen[i], w$ID)
    p$analysis_weight <- p$w_ad2_D1
    p$analysis_weight[i] <- h_number(w$ind_weight_ad2[j])
    f <- p[!is.na(p$wt_psu), c("id_person", "wave_year", "wt_psu")]
    f <- f[order(f$wave_year), ]
    f <- f[!duplicated(f$id_person), ]
    p$analysis_psu <- as.character(f$wt_psu[match(p$id_person, f$id_person)])
    stopifnot(all(p$analysis_psu[i[!is.na(p$wt_psu[i])]] == as.character(p$wt_psu[i[!is.na(p$wt_psu[i])]])))
    p
}
review_counts<-function(p){
inputs<-setNames(vapply(c(2015,2018,2020),function(y)survey_record_files(y,"Family_Information.dta"),character(1)),paste0("f",c(2015,2018,2020)))
cols <- c("fam_n_children_alive", "fam_n_sons_alive", "fam_n_daughters_alive")
meta <- c("children_fill_stage", "children_fill_source", "children_fill_source_wave")
old <- p[c("id_person", "id_household", "wave", "wave_year", cols, meta)]
check("unique person-wave keys", !anyDuplicated(paste(p$id_person, p$wave)))
risk <- p$children_fill_stage %in% c("same_wave_roster_absent_zero", "cross_wave_person_carried")
p$children_count_review_status <- ifelse(is.na(p$fam_n_children_alive), "previously_missing", "existing_observed")
p$children_count_review_status[risk] <- "unconfirmed_no_same_wave_evidence"
for (v in cols) p[[v]][risk] <- NA_real_
p$children_fill_stage[risk] <- "source_review_unconfirmed"
p$children_fill_source[risk] <- NA_character_
p$children_fill_source_wave[risk] <- NA_real_
eligible_hh <- (p$hh_single_member | p$hh_two_person_spouse_like) %in% TRUE
evidence <- list()
for (y in c(2015, 2018, 2020)) {
    f <- read_dta(inputs[paste0("f", y)])
    check(paste("unique raw household", y), !anyDuplicated(f$householdID))
    ix <- which(p$wave_year == y)
    m <- match(p$id_household[ix], as.character(f$householdID))
    direct <- if ("ID" %in% names(f))
        p$id_person[ix] == as.character(f$ID[m])
    else rep(FALSE, length(ix))
    link <- !is.na(m) & (eligible_hh[ix] | direct %in% TRUE)
    total <- sons <- daughters <- rep(NA_real_, nrow(f))
    if (y == 2015) {
        z <- f$xchildnum_alive %in% 0 & f$cb051_w3_1 %in% 0
        total[z] <- sons[z] <- daughters[z] <- 0
        label <- "2015_current_roster_zero_and_explicit_additional_zero"
    }
    else if (y == 2018) {
        z <- f$cb050_w3 %in% 0
        total[z] <- sons[z] <- daughters[z] <- 0
        label <- "2018_explicit_all_living_children_zero"
    }
    else {
        ac <- grep("^xchildalive_[0-9]+_$", names(f), value = TRUE)
        ids <- as.integer(sub("^xchildalive_([0-9]+)_$", "\\1", ac))
        am <- sapply(ac, function(v) as.numeric(f[[v]]))
        gm <- sapply(ids, function(i) as.numeric(f[[paste0("xchildgender_", i, "_")]]))
        check("2020 alive flags binary", all(is.na(am) | am %in% 0:1))
        n <- rowSums(am == 1, na.rm = TRUE)
        ns <- rowSums(am == 1 & gm == 1, na.rm = TRUE)
        nd <- rowSums(am == 1 & gm == 2, na.rm = TRUE)
        ok <- !is.na(f$xchildalivenum) & n == f$xchildalivenum & n == ns + nd
        total[ok] <- n[ok]
        sons[ok] <- ns[ok]
        daughters[ok] <- nd[ok]
        label <- "2020_current_preloaded_roster_complete_sex"
    }
    candidate <- risk[ix] | is.na(old$fam_n_children_alive[ix])
    use <- which(candidate & link & !is.na(total[m]))
    rows <- ix[use]
    fm <- m[use]
    p$fam_n_children_alive[rows] <- total[fm]
    p$fam_n_sons_alive[rows] <- sons[fm]
    p$fam_n_daughters_alive[rows] <- daughters[fm]
    p$children_count_review_status[rows] <- label
    p$children_fill_stage[rows] <- "source_review_same_wave"
    p$children_fill_source[rows] <- label
    p$children_fill_source_wave[rows] <- p$wave[rows]
    evidence[[as.character(y)]] <- data.frame(year = y, raw_households = nrow(f), with_accepted_source = sum(!is.na(total)),
        panel_rows_restored = length(rows), positive_restored = sum(total[fm] > 0), zero_restored = sum(total[fm] ==
            0))
    rm(f)
    invisible(gc())
}
p$fam_childless <- ifelse(is.na(p$fam_n_children_alive), NA, p$fam_n_children_alive == 0)
p$fam_only_child_parent <- ifelse(is.na(p$fam_n_children_alive), NA, p$fam_n_children_alive == 1)
check("known counts nonnegative integer", all(vapply(cols, function(v) all(is.na(p[[v]]) | (p[[v]] >= 0 & p[[v]] ==
    floor(p[[v]]))), logical(1))))
check("known totals equal sex counts", all(is.na(p$fam_n_children_alive) | p$fam_n_children_alive == p$fam_n_sons_alive +
    p$fam_n_daughters_alive))
check("no unconfirmed risk record retains a count", all(is.na(p$fam_n_children_alive[p$children_count_review_status ==
    "unconfirmed_no_same_wave_evidence"])))
same <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)
p
}
p5<-as.data.frame(arrow::read_parquet("data/processed/charls_panel_long_sources.parquet"))
p<-review_counts(p5)
key <- key_check_key(p$id_person, p$wave_year)
stopifnot(!anyDuplicated(key), all(!c("strict_before", "strict_after", "adl_skip_corrected") %in% names(p)))
p$strict_before <- ifelse(rowSums(!is.na(p[survey_record_adl])) > 0, rowSums(p[survey_record_adl] >= 2, na.rm = TRUE) > 0, NA)
p$adl_skip_corrected <- FALSE
p$ordinary_ADL_blanks_raw <- FALSE
p$w_ad2_D1 <- NA_real_
f <- p[!is.na(p$wt_psu), c("id_person", "wt_psu", "wave_year")]
f <- f[order(f$wave_year), ]
f <- f[!duplicated(f$id_person), ]
p$cluster_D1 <- as.character(f$wt_psu[match(p$id_person, f$id_person)])
for (y in key_check_years) {
    i <- which(p$wave_year == y)
    h <- survey_record_health(y, p[i, c("id_person"), drop = FALSE])
    w <- survey_record_weights(y, h$data)$data
    for (k in seq_along(survey_record_adl)) stopifnot(survey_record_equal(p[[survey_record_adl[k]]][i], h$adl[, k]))
    p$w_ad2_D1[i] <- w$INDV_weight_ad2
    p$ordinary_ADL_blanks_raw[i] <- w$all_ordinary_ADL_blank
    if (y == 2020L)
        next
    j <- i[which(w$all_ordinary_ADL_blank & w$skip_pattern_harmonised)]
    stopifnot(all(is.na(p$strict_before[j])), all(rowSums(is.na(p[j, survey_record_adl])) == 6L))
    p[j, survey_record_adl] <- 0
    p$adl_skip_corrected[j] <- TRUE
}
p$strict_after <- ifelse(rowSums(!is.na(p[survey_record_adl])) > 0, rowSums(p[survey_record_adl] >= 2, na.rm = TRUE) > 0, NA)
new <- which(p$adl_skip_corrected)
stopifnot(identical(p$strict_before[-new], p$strict_after[-new]), all(!p$strict_after[new]), !any(p$wave_year[new] %in%
    c(2011, 2020)))
p<-panel_id(p)
p<-panel_birth(p,h_birth_inputs())
p<-panel_age(p)
p<-panel_sex(p)
m <- read.csv(path("output/reports/validation_tables/caregiver_rebuild_crosswalk.csv"))
m <- m[which(m$wave == 2 & tolower(m$include_in_primary_rebuild) == "true" & m$rebuild_category == "spouse"),
    ]
b <- grepl("Sibling of spouse", m$code_label, ignore.case = TRUE)
r <- survey_record_read(survey_record_files(2013, "Health_Status_and_Functioning.dta"), c("ID", unique(m$source_variable)))
stopifnot(any(b), !anyDuplicated(r$ID))
event <- function(a) Reduce(`|`, lapply(unique(a$source_variable), function(x) r[[x]] %in% a$code[a$source_variable ==
    x]))
i <- which(p$wave_year == 2013 & !is.na(p$care_from_spouse))
j <- match(p$id_person[i], r$ID)
stopifnot(!anyNA(j), all(event(m)[j] == p$care_from_spouse[i]))
old <- p$care_from_spouse
p$care_from_spouse[i] <- as.integer(event(m[!b, ])[j])
p<-model_matrix_design(p)
q0<-as.data.frame(arrow::read_parquet("data/processed/charls_panel_long_attributes.parquet"))
kin<-arrow::read_parquet("data/processed/charls_kin_roster.parquet")
j<-match(key_check_key(q0$id_person,q0$wave_year),key_check_key(p$id_person_frozen,p$wave_year))
stopifnot(!anyNA(j))
q0$demo_age<-p$demo_age[j]
updated<-derive_counts(tibble::as_tibble(q0),kin)
k<-match(key_check_key(p5$id_person,p5$wave_year),key_check_key(updated$id_person,updated$wave_year))
stopifnot(!anyNA(k))
cols<-c("fam_n_children_alive","fam_n_sons_alive","fam_n_daughters_alive")
for(v in c(cols,"children_fill_stage","children_fill_source","children_fill_source_wave","hh_single_member","hh_two_person_spouse_like"))p5[[v]]<-updated[[v]][k]
revised<-review_counts(p5)
k<-match(key_check_key(p$id_person_frozen,p$wave_year),key_check_key(revised$id_person,revised$wave_year))
stopifnot(!anyNA(k))
for(v in cols)p[[v]]<-revised[[v]][k]
vars<-c("id_person","wave_year","id_household","demo_birth_year_canonical","demo_birth_month","demo_age","demo_sex_canonical","id_integrity_flag","analysis_weight","analysis_psu","fam_spouse_alive","demo_urban","strict_after",survey_record_adl,"care_from_child_family","care_from_spouse",cols)
stopifnot(nrow(p)==96616L,!anyDuplicated(key_check_key(p$id_person,p$wave_year)),sum(p$adl_skip_corrected)==17806L)
arrow::write_parquet(p[vars],"historical_sample.parquet")

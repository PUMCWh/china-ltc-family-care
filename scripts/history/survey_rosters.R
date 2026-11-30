# Purpose: Align wave-specific respondent records and reconstruct household rosters.
# Inputs: Authorised survey modules and intermediate files in private storage.
# Outputs: Inputs for the next harmonisation or estimation step.
# Manuscript: Study population, ADL dependence and family care; Appendix Tables S1-S7.
suppressPackageStartupMessages({
    library(dplyr)
    library(tidyr)
    library(readr)
    library(stringr)
    library(purrr)
})
WAVES <- tibble::tibble(wave = 1:5, wave_id = paste0("w", 1:5), wave_year = c(2011, 2013, 2015, 2018, 2020),
    dir = file.path(CHARLS_ROOT, paste0("CHARLS", c(2011, 2013, 2015, 2018, 2020), "_Dataset")), demog = c("demographic_background.dta",
        "Demographic_Background.dta", "Demographic_Background.dta", "Demographic_Background.dta", "Demographic_Background.dta"),
    health = c("health_status_and_functioning.dta", "Health_Status_and_Functioning.dta", "Health_Status_and_Functioning.dta",
        "Health_Status_and_Functioning.dta", "Health_Status_and_Functioning.dta"), cognition = c(NA, NA, NA,
        "Cognition.dta", NA), weights = c("weight.dta", "Weights.dta", "Weights.dta", "Weights.dta", "Weights.dta"),
    sample = c(NA, NA, "Sample_Infor.dta", "Sample_Infor.dta", "Sample_Infor.dta"))
read_dta_safe <- function(path, n_max = Inf) {
    if (!file.exists(path)) {
        add_unresolved(path, NA, "source file not found", "Check extracted CHARLS directory")
        return(tibble::tibble())
    }
    log_step(sprintf("Reading %s", path))
    haven::read_dta(path, n_max = n_max) %>% tibble::as_tibble()
}
as_num <- function(x) {
    if (is.null(x))
        return(NA_real_)
    suppressWarnings(as.numeric(x))
}
col_or_na <- function(df, candidates) {
    hit <- candidates[candidates %in% names(df)][1]
    if (is.na(hit))
        return(rep(NA_real_, nrow(df)))
    as_num(df[[hit]])
}
char_col_or_na <- function(df, candidates) {
    hit <- candidates[candidates %in% names(df)][1]
    if (is.na(hit))
        return(rep(NA_character_, nrow(df)))
    as.character(df[[hit]])
}
first_present <- function(df, candidates) {
    hit <- candidates[candidates %in% names(df)][1]
    if (is.na(hit))
        NA_character_
    else hit
}
strict_rowsum <- function(mat) {
    if (ncol(mat) == 0)
        return(rep(NA_real_, nrow(mat)))
    out <- rowSums(mat, na.rm = FALSE)
    out
}
partial_rowsum <- function(mat, max_missing) {
    if (ncol(mat) == 0)
        return(rep(NA_real_, nrow(mat)))
    miss <- rowSums(is.na(mat))
    out <- rowSums(mat, na.rm = TRUE)
    out[miss > max_missing] <- NA_real_
    out
}
recode_yes_no <- function(x) {
    x <- as_num(x)
    dplyr::case_when(x == 1 ~ 1, x %in% c(0, 2) ~ 0, TRUE ~ NA_real_)
}
recode_ordinal_0_3 <- function(x) {
    x <- as_num(x)
    dplyr::case_when(x == 1 ~ 0, x == 2 ~ 1, x == 3 ~ 2, x == 4 ~ 3, TRUE ~ NA_real_)
}
recode_cesd <- function(x, reverse = FALSE) {
    out <- recode_ordinal_0_3(x)
    if (reverse)
        out <- ifelse(is.na(out), NA_real_, 3 - out)
    out
}
binary_from_multi_select <- function(df, patterns) {
    cols <- names(df)[Reduce(`|`, lapply(patterns, function(p) grepl(p, names(df), ignore.case = TRUE)))]
    if (length(cols) == 0)
        return(rep(NA_real_, nrow(df)))
    x <- df[, cols, drop = FALSE] %>% mutate(across(everything(), as_num))
    as.numeric(rowSums(!is.na(x) & x != 0 & x != 99 & x != 97, na.rm = TRUE) > 0)
}
row_to_record <- function(row) {
    as.list(row[1, ])
}
build_wave_panel <- function(wave_row) {
    rec <- row_to_record(wave_row)
    log_step(sprintf("Stage: clean wave %s (%s)", rec$wave, rec$wave_year))
    demog <- read_dta_safe(file.path(rec$dir, rec$demog))
    health <- read_dta_safe(file.path(rec$dir, rec$health))
    cognition <- if (!is.na(rec$cognition))
        read_dta_safe(file.path(rec$dir, rec$cognition))
    else tibble::tibble()
    weights <- read_dta_safe(file.path(rec$dir, rec$weights))
    sample <- if (!is.na(rec$sample))
        read_dta_safe(file.path(rec$dir, rec$sample))
    else tibble::tibble()
    base <- demog %>% transmute(id_person = as.character(ID), id_household = char_col_or_na(demog, c("householdID",
        "hhid")), id_community = char_col_or_na(demog, c("communityID")), wave = rec$wave, wave_year = rec$wave_year,
        id_county = substr(id_community, 1, 6), meta_cleaned_at = as.character(Sys.time()), meta_source = paste0("raw_w",
            rec$wave))
    demo_birth_year <- col_or_na(demog, c("ba002_1", "ba004_w3_1", "ba003_1", "zrbirthyear"))
    demo_birth_month <- col_or_na(demog, c("ba002_2", "ba004_w3_2", "ba003_2"))
    demo_age <- col_or_na(demog, c("ba004", "xrage"))
    demo_age <- ifelse(is.na(demo_age) & !is.na(demo_birth_year), rec$wave_year - demo_birth_year, demo_age)
    sex_raw <- col_or_na(demog, c("rgender", "ba000_w2_3", "xrgender", "xr20gender", "xr18gender", "ba001", "ba002",
        "zrgender"))
    demo_sex <- case_when(sex_raw == 1 ~ "male", sex_raw == 2 ~ "female", TRUE ~ NA_character_)
    hukou_raw <- col_or_na(demog, c("bc001", "bc002_w3_1", "ba009"))
    education_raw <- col_or_na(demog, c("bd001", "zbd001", "bd001_w2_4", "ba010"))
    marital_raw <- col_or_na(demog, c("be001", "ba011"))
    ethnicity_raw <- col_or_na(demog, c("ba007_w2_1"))
    panel <- base %>% mutate(demo_age_raw = demo_age, demo_birth_year = demo_birth_year, demo_birth_month = demo_birth_month,
        demo_age = ifelse(!is.na(demo_age) & demo_age >= 30 & demo_age <= 120, demo_age, NA_real_), demo_sex = demo_sex,
        demo_hukou_raw = hukou_raw, demo_hukou = case_when(hukou_raw == 1 ~ "agricultural", hukou_raw == 2 ~
            "non_agricultural", TRUE ~ NA_character_), demo_education_level_raw = education_raw, demo_education_level = as.character(education_raw),
        demo_marital_raw = marital_raw, demo_marital = as.character(marital_raw), demo_ethnicity_raw = ethnicity_raw,
        demo_urban = NA_character_, demo_province = NA_character_, demo_region = NA_character_)
    if (nrow(weights) > 0) {
        w_small <- weights %>% transmute(id_person = as.character(ID), wt_individual = col_or_na(weights, c("ind_weight",
            "INDV_weight", "INDV_weight_ad1", "INDV_weight_ad2")), wt_household = col_or_na(weights, c("HH_weight",
            "HH_weight_ad1")), wt_psu = char_col_or_na(weights, c("communityID")), wt_strata = NA_character_)
        panel <- panel %>% left_join(w_small, by = "id_person")
    }
    else {
        panel <- panel %>% mutate(wt_individual = NA_real_, wt_household = NA_real_, wt_psu = NA_character_,
            wt_strata = NA_character_)
    }
    h <- health
    adl_cols <- if (rec$wave == 5) {
        c(dressing = "db001", bathing = "db003", eating = "db005", bed_transfer = "db007", toileting = "db009",
            continence = "db011")
    }
    else {
        c(dressing = "db010", bathing = "db011", eating = "db012", bed_transfer = "db013", toileting = "db014",
            continence = "db015")
    }
    iadl_cols <- if (rec$wave == 5) {
        c(housework = "db012", cooking = "db014", shopping = "db016", phone = "db018", medication = "db020",
            money = "db022")
    }
    else {
        c(housework = "db016", cooking = "db017", shopping = "db018", money = "db019", medication = "db020",
            phone = "db035")
    }
    health_clean <- h %>% transmute(id_person = as.character(ID))
    for (nm in names(adl_cols)) {
        src <- adl_cols[[nm]]
        raw_name <- paste0("adl_", nm, "_raw")
        out_name <- paste0("adl_", nm)
        health_clean[[raw_name]] <- if (src %in% names(h))
            as_num(h[[src]])
        else NA_real_
        health_clean[[out_name]] <- recode_ordinal_0_3(health_clean[[raw_name]])
        if (!(src %in% names(h)))
            add_unresolved(paste0("w", rec$wave, "_health"), src, "ADL source variable not found")
    }
    for (nm in names(iadl_cols)) {
        src <- iadl_cols[[nm]]
        raw_name <- paste0("iadl_", nm, "_raw")
        out_name <- paste0("iadl_", nm)
        health_clean[[raw_name]] <- if (src %in% names(h))
            as_num(h[[src]])
        else NA_real_
        health_clean[[out_name]] <- recode_ordinal_0_3(health_clean[[raw_name]])
    }
    adl_item_names <- paste0("adl_", names(adl_cols))
    iadl_item_names <- paste0("iadl_", names(iadl_cols))
    health_clean$adl_score_sum <- strict_rowsum(as.matrix(health_clean[, adl_item_names, drop = FALSE]))
    health_clean$adl_score_weighted <- health_clean$adl_score_sum/(length(adl_item_names) * 3)
    health_clean$adl_any_difficulty <- ifelse(is.na(health_clean$adl_score_sum), NA_real_, as.numeric(health_clean$adl_score_sum >
        0))
    health_clean$adl_severe <- as.numeric(rowSums(as.matrix(health_clean[, adl_item_names, drop = FALSE]) >=
        2, na.rm = TRUE) >= 3)
    health_clean$iadl_score_sum <- strict_rowsum(as.matrix(health_clean[, iadl_item_names, drop = FALSE]))
    health_clean$iadl_any_difficulty <- ifelse(is.na(health_clean$iadl_score_sum), NA_real_, as.numeric(health_clean$iadl_score_sum >
        0))
    disease_map <- if (rec$wave == 5) {
        c(dis_hypertension = "da003_1_", dis_dyslipidemia = "da003_2_", dis_diabetes = "da003_3_", dis_cancer = "da003_4_",
            dis_lung_disease = "da003_5_", dis_liver_disease = "da003_6_", dis_heart_disease = "da003_7_", dis_stroke = "da003_8_",
            dis_kidney_disease = "da003_9_", dis_digestive = "da003_10_", dis_emotional = "da003_11_", dis_memory_disease = "da003_12_",
            dis_arthritis = "da003_13_", dis_asthma = "da003_14_")
    }
    else {
        c(dis_hypertension = "da007_1_", dis_dyslipidemia = "da007_2_", dis_diabetes = "da007_3_", dis_cancer = "da007_4_",
            dis_lung_disease = "da007_5_", dis_liver_disease = "da007_6_", dis_heart_disease = "da007_7_", dis_stroke = "da007_8_",
            dis_kidney_disease = "da007_9_", dis_digestive = "da007_10_", dis_emotional = "da007_11_", dis_memory_disease = "da007_12_",
            dis_arthritis = "da007_13_", dis_asthma = "da007_14_")
    }
    for (nm in names(disease_map)) {
        src <- disease_map[[nm]]
        health_clean[[nm]] <- if (src %in% names(h))
            recode_yes_no(h[[src]])
        else NA_real_
        if (!(src %in% names(h)))
            add_unresolved(paste0("w", rec$wave, "_health"), src, "disease source variable not found")
    }
    disease_names <- names(disease_map)
    health_clean$dis_n_chronic <- partial_rowsum(as.matrix(health_clean[, disease_names, drop = FALSE]), max_missing = 4)
    health_clean$dis_multimorbidity <- ifelse(is.na(health_clean$dis_n_chronic), NA_real_, as.numeric(health_clean$dis_n_chronic >=
        2))
    cesd_src <- if (rec$wave == 5) {
        c(bothered = "dc016", concentration = "dc017", depressed = "dc018", effort = "dc019", hopeful = "dc020",
            fearful = "dc021", sleep = "dc022", happy = "dc023", lonely = "dc024", motivation = "dc025")
    }
    else {
        c(bothered = "dc009", concentration = "dc010", depressed = "dc011", effort = "dc012", hopeful = "dc013",
            fearful = "dc014", sleep = "dc015", happy = "dc016", lonely = "dc017", motivation = "dc018")
    }
    cesd_source_df <- if (nrow(cognition) > 0)
        cognition
    else h
    if (!("ID" %in% names(cesd_source_df)))
        cesd_source_df <- h
    cesd_clean <- cesd_source_df %>% transmute(id_person = as.character(ID))
    cesd_final <- c(bothered = "cesd_item1_bothered", concentration = "cesd_item2_concentration", depressed = "cesd_item3_depressed",
        effort = "cesd_item4_effort", hopeful = "cesd_item5_hopeful", fearful = "cesd_item6_fearful", sleep = "cesd_item7_sleep",
        happy = "cesd_item8_happy", lonely = "cesd_item9_lonely", motivation = "cesd_item10_motivation")
    for (nm in names(cesd_src)) {
        src <- cesd_src[[nm]]
        final <- cesd_final[[nm]]
        cesd_clean[[paste0(final, "_raw")]] <- if (src %in% names(cesd_source_df))
            as_num(cesd_source_df[[src]])
        else NA_real_
        cesd_clean[[final]] <- recode_cesd(cesd_clean[[paste0(final, "_raw")]], reverse = nm %in% c("hopeful",
            "happy"))
        if (!(src %in% names(cesd_source_df)))
            add_unresolved(paste0("w", rec$wave, "_cesd"), src, "CES-D source variable not found")
    }
    cesd_item_names <- unname(cesd_final)
    cesd_clean$cesd_score_total <- strict_rowsum(as.matrix(cesd_clean[, cesd_item_names, drop = FALSE]))
    cesd_nonmissing <- rowSums(!is.na(cesd_clean[, cesd_item_names, drop = FALSE]))
    cesd_clean$cesd_score_total_prorated <- partial_rowsum(as.matrix(cesd_clean[, cesd_item_names, drop = FALSE]),
        max_missing = 2) * 10/cesd_nonmissing
    cesd_clean$cesd_score_total_prorated[cesd_nonmissing == 0] <- NA_real_
    cesd_clean$cesd_depression_cutoff <- ifelse(is.na(cesd_clean$cesd_score_total), NA_real_, as.numeric(cesd_clean$cesd_score_total >=
        10))
    cog_source <- if (nrow(cognition) > 0)
        cognition
    else h
    cog_clean <- cog_source %>% transmute(id_person = as.character(ID))
    if (rec$wave == 4) {
        orient_src <- c(year = "dc001_w4", season = "dc002_w4", day = "dc003_w4", dayofweek = NA, month = "dc006_w4")
        serial_src <- paste0("dc014_w4_", 1:5)
        draw_src <- "dc024_w4"
        im_patterns <- c("^dc028_w4_s[1-9]$", "^dc028_w4_s10$")
        dl_patterns <- c("^dc047_w4_s[1-9]$", "^dc047_w4_s10$")
    }
    else if (rec$wave == 5) {
        orient_src <- c(year = "dc001", season = "dc002", day = "dc003", dayofweek = "dc004", month = "dc005")
        serial_src <- paste0("dc007_", 1:5)
        draw_src <- "dc009"
        im_patterns <- c("^dc012_s[1-9]$", "^dc012_s10$", "^dc013_s[1-9]$", "^dc013_s10$", "^dc014_s[1-9]$",
            "^dc014_s10$")
        dl_patterns <- c("^dc028_s[1-9]$", "^dc028_s10$")
    }
    else if (rec$wave == 2) {
        orient_src <- c(year = "dc001s1", month = "dc001s2", day = "dc001s3", dayofweek = NA, season = NA)
        serial_src <- paste0("dc019", 0:4)
        draw_src <- "dc025"
        im_patterns <- c("^dc006_[123]_s[1-9]$", "^dc006_[123]_s10$")
        dl_patterns <- c("^dc027s[1-9]$", "^dc027s10$")
    }
    else {
        orient_src <- c(year = "dc001s1", month = "dc001s2", day = "dc001s3", dayofweek = NA, season = NA)
        serial_src <- paste0("dc019", 0:4)
        draw_src <- "dc025"
        im_patterns <- c("^dc006s[1-9]$", "^dc006s10$")
        dl_patterns <- c("^dc027s[1-9]$", "^dc027s10$")
    }
    orient_names <- c("cog_orient_year", "cog_orient_month", "cog_orient_day", "cog_orient_dayofweek", "cog_orient_season")
    orient_sources <- c(orient_src["year"], orient_src["month"], orient_src["day"], orient_src["dayofweek"],
        orient_src["season"])
    for (i in seq_along(orient_names)) {
        src <- orient_sources[[i]]
        cog_clean[[orient_names[[i]]]] <- if (!is.na(src) && src %in% names(cog_source))
            recode_yes_no(cog_source[[src]])
        else NA_real_
    }
    cog_clean$cog_orient_total <- partial_rowsum(as.matrix(cog_clean[, orient_names, drop = FALSE]), max_missing = 1)
    im_cols <- names(cog_source)[Reduce(`|`, lapply(im_patterns, function(p) grepl(p, names(cog_source))))]
    dl_cols <- names(cog_source)[Reduce(`|`, lapply(dl_patterns, function(p) grepl(p, names(cog_source))))]
    cog_clean$cog_word_immediate <- if (length(im_cols) > 0)
        rowSums(cog_source[, im_cols, drop = FALSE] == 1, na.rm = TRUE)
    else NA_real_
    cog_clean$cog_word_delayed <- if (length(dl_cols) > 0)
        rowSums(cog_source[, dl_cols, drop = FALSE] == 1, na.rm = TRUE)
    else NA_real_
    for (i in 1:5) {
        src <- serial_src[[i]]
        cog_clean[[paste0("cog_serial7_step", i)]] <- if (src %in% names(cog_source))
            recode_yes_no(cog_source[[src]])
        else NA_real_
    }
    serial_names <- paste0("cog_serial7_step", 1:5)
    cog_clean$cog_serial7_total <- partial_rowsum(as.matrix(cog_clean[, serial_names, drop = FALSE]), max_missing = 2)
    cog_clean$cog_drawing <- if (draw_src %in% names(cog_source))
        recode_yes_no(cog_source[[draw_src]])
    else NA_real_
    cog_clean$cog_score_total <- partial_rowsum(as.matrix(cog_clean[, c("cog_orient_total", "cog_word_immediate",
        "cog_word_delayed", "cog_serial7_total", "cog_drawing"), drop = FALSE]), max_missing = 2)
    care_clean <- h %>% transmute(id_person = as.character(ID))
    help_cols_adl <- if (rec$wave == 5)
        c("db002", "db004", "db006", "db008", "db010", "db013")
    else c("db010_w2", "db011_w2", "db012_w2", "db013_w2", "db014_w2")
    help_cols_iadl <- if (rec$wave == 5)
        c("db015", "db017", "db019", "db021", "db023")
    else c("db016_w2", "db017_w2", "db018_w2", "db019_w2", "db020_w2", "db035_w2")
    care_clean$care_any_received_adl <- if (any(help_cols_adl %in% names(h))) {
        as.numeric(rowSums(as.data.frame(lapply(help_cols_adl[help_cols_adl %in% names(h)], function(c) recode_yes_no(h[[c]]))) ==
            1, na.rm = TRUE) > 0)
    }
    else {
        rel <- binary_from_multi_select(h, c("^db022", "^db023", "^db024", "^db025"))
        ifelse(is.na(rel), NA_real_, rel)
    }
    care_clean$care_any_received_iadl <- if (any(help_cols_iadl %in% names(h))) {
        as.numeric(rowSums(as.data.frame(lapply(help_cols_iadl[help_cols_iadl %in% names(h)], function(c) recode_yes_no(h[[c]]))) ==
            1, na.rm = TRUE) > 0)
    }
    else {
        NA_real_
    }
    helper_cols <- names(h)[grepl("^db0(22|23|24|25|26|27|31)|^db022_|^db023_|^db024_|^db025_", names(h))]
    helper_mat <- if (length(helper_cols) > 0) {
        as.matrix(as.data.frame(lapply(helper_cols, function(c) as_num(h[[c]]))))
    }
    else {
        matrix(nrow = nrow(h), ncol = 0)
    }
    helper_in <- function(vals) matrix(helper_mat %in% vals, nrow = nrow(helper_mat), ncol = ncol(helper_mat))
    care_clean$care_n_helpers <- if (length(helper_cols) > 0)
        rowSums(!is.na(helper_mat) & helper_mat != 0, na.rm = TRUE)
    else NA_real_
    care_clean$care_main_helper_relation <- NA_character_
    care_clean$care_from_spouse <- if (length(helper_cols) > 0)
        as.numeric(rowSums(helper_mat == 1, na.rm = TRUE) > 0)
    else NA_real_
    care_clean$care_from_son <- if (length(helper_cols) > 0)
        as.numeric(rowSums(helper_in(7:14), na.rm = TRUE) > 0)
    else NA_real_
    care_clean$care_from_daughter <- care_clean$care_from_son
    care_clean$care_from_daughter_in_law <- if (length(helper_cols) > 0)
        as.numeric(rowSums(helper_in(32:38), na.rm = TRUE) > 0)
    else NA_real_
    care_clean$care_from_son_in_law <- care_clean$care_from_daughter_in_law
    care_clean$care_from_grandchild <- if (length(helper_cols) > 0)
        as.numeric(rowSums(helper_in(c(60, 61)), na.rm = TRUE) > 0)
    else NA_real_
    care_clean$care_from_other_relative <- if (length(helper_cols) > 0)
        as.numeric(rowSums(helper_in(c(3:6, 57:62)), na.rm = TRUE) > 0)
    else NA_real_
    care_clean$care_from_paid <- if (length(helper_cols) > 0)
        as.numeric(rowSums(helper_in(c(37, 63)), na.rm = TRUE) > 0)
    else NA_real_
    care_clean$care_from_neighbor_friend <- if (length(helper_cols) > 0)
        as.numeric(rowSums(helper_in(66), na.rm = TRUE) > 0)
    else NA_real_
    care_clean$care_from_institutional <- if (length(helper_cols) > 0)
        as.numeric(rowSums(helper_in(c(64, 65)), na.rm = TRUE) > 0)
    else NA_real_
    care_clean$care_hours_per_week <- NA_real_
    care_clean$care_days_per_month <- NA_real_
    care_clean$care_duration_months <- NA_real_
    care_clean$care_payment_yuan <- NA_real_
    care_clean$care_unmet_need <- NA_real_
    panel <- panel %>% left_join(health_clean, by = "id_person") %>% left_join(cesd_clean, by = "id_person") %>%
        left_join(cog_clean, by = "id_person") %>% left_join(care_clean, by = "id_person") %>% mutate(care_unmet_need_derived = ifelse(adl_any_difficulty ==
        1 & care_any_received_adl == 0, 1, ifelse(adl_any_difficulty == 0, 0, NA_real_)))
    panel
}
normalise_child_roster <- function(df, wave, wave_year) {
    if (nrow(df) == 0)
        return(tibble::tibble())
    tibble::tibble(id_person = as.character(df$ID), id_household = if ("householdID" %in% names(df))
        as.character(df$householdID)
    else NA_character_, id_community = if ("communityID" %in% names(df))
        as.character(df$communityID)
    else NA_character_, wave = wave, wave_year = wave_year, child_index = as.character(col_or_na(df, c("childID"))),
        child_sex = col_or_na(df, c("gender", "cb049", "a002")), child_age = col_or_na(df, c("age")), child_birth_year = col_or_na(df,
            c("byear", "cb051_1", "a003_1")), child_marital = col_or_na(df, c("cb063", "a004")), child_coresid = ifelse(!is.na(col_or_na(df,
            c("HHmemberID"))), 1, NA_real_), child_distance = col_or_na(df, c("cb053_2", "ca016_2")), child_contact_freq = NA_real_,
        child_education = col_or_na(df, c("cb060", "cb052_w3", "a015")), child_alive = if ("alive" %in% names(df))
            recode_yes_no(df$alive)
        else NA_real_)
}
normalise_parent_roster <- function(df, wave, wave_year) {
    if (nrow(df) == 0)
        return(tibble::tibble())
    tibble::tibble(id_person = as.character(df$ID), wave = wave, wave_year = wave_year, parent_index = as.character(col_or_na(df,
        c("parentID"))), parent_alive = if ("alive" %in% names(df))
        recode_yes_no(df$alive)
    else recode_yes_no(col_or_na(df, c("ca001", "zca001"))), parent_birth_year = col_or_na(df, c("byear", "ca007",
        "zca007")), parent_coresid = ifelse(!is.na(col_or_na(df, c("HHmemberID"))), 1, NA_real_))
}
normalise_hhmember_roster <- function(df, wave, wave_year) {
    if (nrow(df) == 0)
        return(tibble::tibble())
    tibble::tibble(id_person = as.character(df$ID), wave = wave, wave_year = wave_year, member_id = as.character(col_or_na(df,
        c("HHmemberID"))), member_sex = col_or_na(df, c("a002", "a005_w3")), member_birth_year = col_or_na(df,
        c("a003_1", "a006_w3_1")), member_relation = col_or_na(df, c("a006", "member_type")), member_coresid = 1)
}
indexed_col <- function(df, prefix, idx, fallback_prefix = NULL) {
    candidates <- c(sprintf("%s%d_", prefix, idx), sprintf("%s_%d_", prefix, idx), sprintf("%s%d", prefix, idx),
        sprintf("%s_%d", prefix, idx))
    if (!is.null(fallback_prefix)) {
        candidates <- c(candidates, sprintf("%s%d_", fallback_prefix, idx), sprintf("%s_%d_", fallback_prefix,
            idx), sprintf("%s%d", fallback_prefix, idx), sprintf("%s_%d", fallback_prefix, idx))
    }
    hit <- candidates[candidates %in% names(df)][1]
    if (is.na(hit))
        rep(NA_real_, nrow(df))
    else as_num(df[[hit]])
}
attach_family_respondent_id <- function(df, wave, id_source_df = NULL) {
    if (nrow(df) == 0 || "ID" %in% names(df))
        return(df)
    if (wave == 5 && all(c("householdID", "ca001") %in% names(df)) && !is.null(id_source_df) && all(c("ID", "householdID") %in%
        names(id_source_df))) {
        valid_ids <- as.character(id_source_df$ID)
        household_ids <- id_source_df %>% transmute(id_household = as.character(householdID), id_person = as.character(ID)) %>%
            group_by(id_household) %>% summarise(n_person_ids = n_distinct(id_person), single_person_id = ifelse(n_person_ids ==
            1, first(id_person), NA_character_), .groups = "drop")
        family_r_code <- as.integer(as_num(df$ca001))
        candidate_id <- ifelse(!is.na(family_r_code), paste0(as.character(df$householdID), sprintf("%02d", family_r_code)),
            NA_character_)
        matched_ca001 <- !is.na(candidate_id) & candidate_id %in% valid_ids
        match_tbl <- tibble::tibble(row_index = seq_len(nrow(df)), id_household = as.character(df$householdID),
            ca001_family_respondent = family_r_code, ca001_candidate_id = candidate_id, ca001_match = matched_ca001) %>%
            left_join(household_ids, by = "id_household") %>% mutate(safe_single_id = !ca001_match & n_person_ids ==
            1, matched_id_person = dplyr::case_when(ca001_match ~ ca001_candidate_id, safe_single_id ~ single_person_id,
            TRUE ~ NA_character_), match_method = dplyr::case_when(ca001_match ~ "householdID_ca001", safe_single_id ~
            "single_demographic_id", is.na(n_person_ids) ~ "no_demographic_household", TRUE ~ "ambiguous_household"))
        readr::write_csv(match_tbl %>% count(match_method, name = "n_households") %>% arrange(match_method),
            file.path(OUTPUT_REPORTS, "w5_family_id_match_diagnostic.csv"))
        df$ID <- match_tbl$matched_id_person
        df$family_id_match_method <- match_tbl$match_method
        skipped <- sum(is.na(df$ID))
        if (skipped > 0) {
            add_unresolved("w5_family_respondent_id", "householdID + ca001", sprintf("%d Family_Information household rows remained ambiguous after ca001 and single-ID fallback",
                skipped), "Rows without a validated person-level respondent ID are excluded from person-level equivalent rosters; see output/reports/w5_family_id_match_diagnostic.csv")
        }
        return(df)
    }
    add_unresolved(paste0("w", wave, "_family_respondent_id"), "Family_Information ID", "source has no person-level ID and no validated respondent-ID derivation was available",
        "Keep household-level records separate unless an official respondent/person key is identified")
    df
}
normalise_equiv_child_roster <- function(df, wave, wave_year) {
    if (nrow(df) == 0)
        return(tibble::tibble())
    if (!("ID" %in% names(df))) {
        add_unresolved(paste0("w", wave, "_children_equiv"), "Family_Information child block", "source has no person-level ID, so child roster cannot be safely joined to id_person",
            "Resolve by identifying the official respondent/person key for this household-level file")
        return(tibble::tibble())
    }
    idx <- sort(unique(as.integer(stringr::str_match(names(df), "child(?:alive|birth|gender|edu)_([0-9]+)_")[,
        2])))
    idx <- idx[!is.na(idx)]
    if (length(idx) == 0)
        return(tibble::tibble())
    purrr::map_dfr(idx, function(i) {
        alive_raw <- indexed_col(df, "xchildalive_", i, "zchildalive_")
        birth_year <- indexed_col(df, "xchildbirth_", i, "zchildbirth_")
        gender <- indexed_col(df, "xchildgender_", i, "zchildgender_")
        education <- indexed_col(df, "xchildedu_", i, "zchildedu_")
        marital <- if (wave == 5)
            indexed_col(df, "ca010_", i)
        else indexed_col(df, "cb063_", i)
        contact <- if (wave == 5)
            indexed_col(df, "ca015_", i)
        else NA_real_
        living_place <- if (wave == 4)
            indexed_col(df, "cb053_", i)
        else NA_real_
        has_record <- !is.na(alive_raw) | !is.na(birth_year) | !is.na(gender) | !is.na(education) | !is.na(marital) |
            !is.na(contact) | !is.na(living_place)
        tibble::tibble(id_person = as.character(df$ID), id_household = if ("householdID" %in% names(df))
            as.character(df$householdID)
        else NA_character_, id_community = if ("communityID" %in% names(df))
            as.character(df$communityID)
        else NA_character_, wave = wave, wave_year = wave_year, child_index = as.character(i), child_sex = gender,
            child_age = ifelse(!is.na(birth_year) & birth_year > 1900 & birth_year <= wave_year, wave_year -
                birth_year, NA_real_), child_birth_year = birth_year, child_marital = marital, child_coresid = NA_real_,
            child_distance = NA_real_, child_contact_freq = contact, child_education = education, child_alive = recode_yes_no(alive_raw),
            source_equivalent = paste0("Family_Information_w", wave), source_id_match_method = if ("family_id_match_method" %in%
                names(df))
                as.character(df$family_id_match_method)
            else NA_character_) %>% filter(has_record, !is.na(id_person))
    })
}
normalise_equiv_parent_roster <- function(df, wave, wave_year) {
    if (nrow(df) == 0)
        return(tibble::tibble())
    if (!("ID" %in% names(df))) {
        add_unresolved(paste0("w", wave, "_parent_equiv"), "Family_Information parent block", "source has no person-level ID for parent equivalent roster",
            "Resolve with an official person key before joining parent fields")
        return(tibble::tibble())
    }
    idx <- sort(unique(as.integer(stringr::str_match(names(df), "xpar(?:exist|birth|alive)_([0-9]+)_")[, 2])))
    idx <- idx[!is.na(idx)]
    if (length(idx) == 0) {
        add_unresolved(paste0("w", wave, "_parent_equiv"), "xparexist/xparbirth/xparalive", "no wave-specific equivalent parent fields found in Family_Information",
            "Keep earlier constructed Parent.dta waves only unless another official W5 parent source is supplied")
        return(tibble::tibble())
    }
    purrr::map_dfr(idx, function(i) {
        exists_raw <- indexed_col(df, "xparexist_", i)
        birth_year <- indexed_col(df, "xparbirth_", i, "zparbirth_")
        alive_raw <- indexed_col(df, "xparalive_", i)
        has_record <- exists_raw == 1 | !is.na(birth_year) | !is.na(alive_raw)
        tibble::tibble(id_person = as.character(df$ID), wave = wave, wave_year = wave_year, parent_index = as.character(i),
            parent_alive = recode_yes_no(alive_raw), parent_birth_year = birth_year, parent_coresid = NA_real_,
            parent_exists = recode_yes_no(exists_raw), source_equivalent = paste0("Family_Information_w", wave),
            source_id_match_method = if ("family_id_match_method" %in% names(df))
                as.character(df$family_id_match_method)
            else NA_character_) %>% filter(has_record, !is.na(id_person))
    })
}
normalise_equiv_hhmember_roster <- function(df, wave, wave_year) {
    if (nrow(df) == 0)
        return(tibble::tibble())
    if (!("ID" %in% names(df))) {
        add_unresolved(paste0("w", wave, "_hhmember_equiv"), "Family_Information household-member block", "source has no person-level ID for household-member equivalent roster",
            "Resolve with an official person key before joining household-member fields")
        return(tibble::tibble())
    }
    if (wave == 4) {
        idx <- sort(unique(as.integer(stringr::str_match(names(df), "a005_w4_([0-9]+)_")[, 2])))
        idx <- idx[!is.na(idx)]
        return(purrr::map_dfr(idx, function(i) {
            age <- indexed_col(df, "a005_w4_", i)
            sex <- indexed_col(df, "a005_w3_", i)
            child_spouse <- indexed_col(df, "a007_w4_", i)
            child_parent <- indexed_col(df, "a008_w4_", i)
            has_record <- !is.na(age) | !is.na(sex) | !is.na(child_spouse) | !is.na(child_parent)
            tibble::tibble(id_person = as.character(df$ID), wave = wave, wave_year = wave_year, member_id = as.character(i),
                member_sex = sex, member_birth_year = ifelse(!is.na(age) & age >= 0 & age <= 120, wave_year -
                  age, NA_real_), member_relation = NA_real_, member_coresid = 1, member_age = age, member_child_spouse_index = child_spouse,
                member_child_parent_index = child_parent, source_equivalent = paste0("Family_Information_w",
                  wave), source_id_match_method = if ("family_id_match_method" %in% names(df)) as.character(df$family_id_match_method) else NA_character_) %>%
                filter(has_record, !is.na(id_person))
        }))
    }
    if (wave == 5) {
        other_idx <- sort(unique(as.integer(stringr::str_match(names(df), "cb00[3-7]_([0-9]+)_")[, 2])))
        other_idx <- other_idx[!is.na(other_idx)]
        other <- purrr::map_dfr(other_idx, function(i) {
            sex <- indexed_col(df, "cb003_", i)
            age <- indexed_col(df, "cb004_", i)
            relation <- indexed_col(df, "cb005_", i)
            child_spouse <- indexed_col(df, "cb006_", i)
            child_parent <- indexed_col(df, "cb007_", i)
            has_record <- !is.na(sex) | !is.na(age) | !is.na(relation) | !is.na(child_spouse) | !is.na(child_parent)
            tibble::tibble(id_person = as.character(df$ID), wave = wave, wave_year = wave_year, member_id = paste0("other_",
                i), member_sex = sex, member_birth_year = ifelse(!is.na(age) & age >= 0 & age <= 120, wave_year -
                age, NA_real_), member_relation = relation, member_coresid = 1, member_age = age, member_child_spouse_index = child_spouse,
                member_child_parent_index = child_parent, source_equivalent = paste0("Family_Information_w",
                  wave, "_other"), source_id_match_method = if ("family_id_match_method" %in% names(df))
                  as.character(df$family_id_match_method)
                else NA_character_) %>% filter(has_record, !is.na(id_person))
        })
        resident_idx <- sort(unique(as.integer(stringr::str_match(names(df), "xhhmemberage_([0-9]+)_")[, 2])))
        resident_idx <- resident_idx[!is.na(resident_idx)]
        resident <- purrr::map_dfr(resident_idx, function(i) {
            age <- indexed_col(df, "xhhmemberage_", i)
            tibble::tibble(id_person = as.character(df$ID), wave = wave, wave_year = wave_year, member_id = paste0("resident_",
                i), member_sex = NA_real_, member_birth_year = ifelse(!is.na(age) & age >= 0 & age <= 120, wave_year -
                age, NA_real_), member_relation = NA_real_, member_coresid = 1, member_age = age, member_child_spouse_index = NA_real_,
                member_child_parent_index = NA_real_, source_equivalent = paste0("Family_Information_w", wave,
                  "_resident_age"), source_id_match_method = if ("family_id_match_method" %in% names(df))
                  as.character(df$family_id_match_method)
                else NA_character_) %>% filter(!is.na(age), !is.na(id_person))
        })
        return(bind_rows(other, resident))
    }
    tibble::tibble()
}
first_nonmissing_value <- function(x) {
    x <- x[!is.na(x)]
    if (length(x) == 0)
        NA_real_
    else x[1]
}
parent_alive_by_index <- function(parent_index, parent_alive, wanted) {
    first_nonmissing_value(parent_alive[parent_index %in% wanted])
}
build_rosters <- function() {
    log_step("Stage: build kin and household rosters")
    child_sources <- list(list(w = 1, y = 2011, f = file.path(CHARLS_ROOT, "CHARLS2011_Dataset", "构建的数据集_2011",
        "child.dta")), list(w = 2, y = 2013, f = file.path(CHARLS_ROOT, "CHARLS2013_Dataset", "Child.dta")),
        list(w = 3, y = 2015, f = file.path(CHARLS_ROOT, "CHARLS2015_Dataset", "构建的数据集_2015", "Child.dta")))
    parent_sources <- list(list(w = 1, y = 2011, f = file.path(CHARLS_ROOT, "CHARLS2011_Dataset", "构建的数据集_2011",
        "parent.dta")), list(w = 2, y = 2013, f = file.path(CHARLS_ROOT, "CHARLS2013_Dataset", "Parent.dta")),
        list(w = 3, y = 2015, f = file.path(CHARLS_ROOT, "CHARLS2015_Dataset", "构建的数据集_2015", "Parent.dta")))
    member_sources <- list(list(w = 1, y = 2011, f = file.path(CHARLS_ROOT, "CHARLS2011_Dataset", "构建的数据集_2011",
        "hhmember.dta")), list(w = 2, y = 2013, f = file.path(CHARLS_ROOT, "CHARLS2013_Dataset", "Other_HHmember.dta")),
        list(w = 3, y = 2015, f = file.path(CHARLS_ROOT, "CHARLS2015_Dataset", "构建的数据集_2015", "Household_Member.dta")))
    fam_w4 <- read_dta_safe(file.path(CHARLS_ROOT, "CHARLS2018_Dataset", "Family_Information.dta"))
    fam_w5_raw <- read_dta_safe(file.path(CHARLS_ROOT, "CHARLS2020_Dataset", "Family_Information.dta"))
    w5_ids <- read_dta_safe(file.path(CHARLS_ROOT, "CHARLS2020_Dataset", "Demographic_Background.dta"))
    fam_w5 <- attach_family_respondent_id(fam_w5_raw, 5, w5_ids)
    children <- purrr::map_dfr(child_sources, function(s) normalise_child_roster(read_dta_safe(s$f), s$w, s$y))
    child_w4 <- normalise_equiv_child_roster(fam_w4, 4, 2018)
    child_w5 <- normalise_equiv_child_roster(fam_w5, 5, 2020)
    if (nrow(child_w4) > 0) {
        arrow::write_parquet(child_w4, file.path(INTERIM_DATA, "children_db_w4_equiv.parquet"))
    }
    if (nrow(child_w5) > 0) {
        arrow::write_parquet(child_w5, file.path(INTERIM_DATA, "children_db_w5_equiv.parquet"))
    }
    children <- bind_rows(children %>% mutate(source_equivalent = NA_character_), child_w4, child_w5)
    parents <- purrr::map_dfr(parent_sources, function(s) normalise_parent_roster(read_dta_safe(s$f), s$w, s$y))
    members <- purrr::map_dfr(member_sources, function(s) normalise_hhmember_roster(read_dta_safe(s$f), s$w,
        s$y))
    parent_w4 <- normalise_equiv_parent_roster(fam_w4, 4, 2018)
    parent_w5 <- normalise_equiv_parent_roster(fam_w5, 5, 2020)
    member_w4 <- normalise_equiv_hhmember_roster(fam_w4, 4, 2018)
    member_w5 <- normalise_equiv_hhmember_roster(fam_w5, 5, 2020)
    if (nrow(parent_w4) > 0) {
        arrow::write_parquet(parent_w4, file.path(INTERIM_DATA, "parent_db_w4_equiv.parquet"))
    }
    if (nrow(member_w4) > 0) {
        arrow::write_parquet(member_w4, file.path(INTERIM_DATA, "hhmember_db_w4_equiv.parquet"))
    }
    if (nrow(member_w5) > 0) {
        arrow::write_parquet(member_w5, file.path(INTERIM_DATA, "hhmember_db_w5_equiv.parquet"))
    }
    parents <- bind_rows(parents, parent_w4, parent_w5)
    members <- bind_rows(members, member_w4, member_w5)
    arrow::write_parquet(children, file.path(INTERIM_DATA, "charls_children_panel.parquet"))
    arrow::write_parquet(parents, file.path(INTERIM_DATA, "charls_parent_panel.parquet"))
    arrow::write_parquet(members, file.path(INTERIM_DATA, "charls_household_members_panel.parquet"))
    arrow::write_parquet(children, file.path(OUTPUT_DATA, "charls_kin_roster.parquet"))
    saveRDS(children, file.path(OUTPUT_DATA, "charls_kin_roster.rds"))
    fam_from_children <- children %>% group_by(id_person, wave) %>% summarise(fam_n_children_alive = sum(child_alive ==
        1 | is.na(child_alive), na.rm = TRUE), fam_n_sons_alive = sum(child_sex == 1 & (child_alive == 1 | is.na(child_alive)),
        na.rm = TRUE), fam_n_daughters_alive = sum(child_sex == 2 & (child_alive == 1 | is.na(child_alive)),
        na.rm = TRUE), fam_n_children_deceased = sum(child_alive == 0, na.rm = TRUE), fam_n_grandchildren = NA_real_,
        .groups = "drop") %>% mutate(fam_childless = as.numeric(fam_n_children_alive == 0), fam_only_child_parent = as.numeric(fam_n_children_alive ==
        1))
    fam_from_parents <- parents %>% group_by(id_person, wave) %>% summarise(fam_father_alive = if (first(wave) ==
        4) {
        parent_alive_by_index(parent_index, parent_alive, c("3", "1"))
    }
    else {
        parent_alive_by_index(parent_index, parent_alive, c("1", "1.0"))
    }, fam_mother_alive = if (first(wave) == 4) {
        parent_alive_by_index(parent_index, parent_alive, c("4", "2"))
    }
    else {
        parent_alive_by_index(parent_index, parent_alive, c("2", "2.0"))
    }, fam_father_in_law_alive = if (first(wave) == 4)
        parent_alive_by_index(parent_index, parent_alive, c("7", "5"))
    else NA_real_, fam_mother_in_law_alive = if (first(wave) == 4)
        parent_alive_by_index(parent_index, parent_alive, c("8", "6"))
    else NA_real_, fam_n_living_parents = sum(parent_index %in% c("1", "1.0", "2", "2.0", "3", "4") & parent_alive ==
        1, na.rm = TRUE), fam_n_living_parents_in_law = if (first(wave) == 4) {
        sum(parent_index %in% c("5", "6", "7", "8") & parent_alive == 1, na.rm = TRUE)
    }
    else {
        NA_real_
    }, .groups = "drop")
    fam_from_members <- members %>% group_by(id_person, wave) %>% summarise(fam_n_coresid = n_distinct(member_id,
        na.rm = TRUE), fam_spouse_coresid = as.numeric(any(member_relation %in% c(1, 2, 3, 4, 5), na.rm = TRUE)),
        .groups = "drop") %>% mutate(fam_living_alone = as.numeric(fam_n_coresid <= 1), fam_spouse_alive = fam_spouse_coresid)
    fam <- fam_from_children %>% full_join(fam_from_parents, by = c("id_person", "wave")) %>% full_join(fam_from_members,
        by = c("id_person", "wave")) %>% mutate(fam_n_siblings_alive = NA_real_, fam_n_brothers_alive = NA_real_,
        fam_n_sisters_alive = NA_real_)
    fam
}
log_step <- function(...) invisible(NULL)
add_unresolved <- function(...) invisible(NULL)
CHARLS_ROOT<-getwd()
INTERIM_DATA<-"intermediate"
OUTPUT_DATA<-"data/processed"
for(dir in c(INTERIM_DATA,OUTPUT_DATA))dir.create(dir,recursive=TRUE,showWarnings=FALSE)
fam<-build_rosters()
panel_long<-purrr::map_dfr(seq_len(nrow(WAVES)),function(i)build_wave_panel(WAVES[i,]))
panel_long<-dplyr::arrange(dplyr::left_join(panel_long,fam,by=c("id_person","wave")),id_person,wave)
missing_fam_vars <- c("fam_spouse_alive", "fam_spouse_coresid", "fam_n_children_alive", "fam_n_sons_alive", "fam_n_daughters_alive",
    "fam_n_children_deceased", "fam_childless", "fam_only_child_parent", "fam_n_siblings_alive", "fam_n_brothers_alive",
    "fam_n_sisters_alive", "fam_father_alive", "fam_mother_alive", "fam_father_in_law_alive", "fam_mother_in_law_alive",
    "fam_n_grandchildren", "fam_n_coresid", "fam_living_alone")
for (v in setdiff(missing_fam_vars, names(panel_long))) panel_long[[v]] <- NA_real_
arrow::write_parquet(panel_long,file.path(OUTPUT_DATA,"charls_panel_long.parquet"))

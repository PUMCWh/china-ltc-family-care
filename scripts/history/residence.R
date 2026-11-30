# Purpose: Assign residence and functional status from official survey modules.
# Inputs: Authorised survey modules and intermediate files in private storage.
# Outputs: Inputs for the next harmonisation or estimation step.
# Manuscript: Study population, ADL dependence and family care; Appendix Tables S1-S7.
library(arrow)
library(dplyr)
library(haven)
library(readr)
library(tibble)
library(tidyr)
processed_dir <- "data/processed"
long_children_path <- file.path(processed_dir, "charls_panel_long_children.parquet")
panel_children <- read_parquet(long_children_path) %>% as_tibble()
stopifnot(nrow(panel_children) == 96616)
safe_num <- function(x) suppressWarnings(as.numeric(x))
read_dta_keep <- function(path, vars) {
    if (!file.exists(path)) {
        stop("Missing required file: ", path)
    }
    df <- haven::read_dta(path)
    missing_vars <- setdiff(vars, names(df))
    if (length(missing_vars) > 0) {
        stop("Missing variables in ", path, ": ", paste(missing_vars, collapse = ", "))
    }
    df %>% select(all_of(vars))
}
mode_first <- function(values, waves = NULL) {
    ok <- !is.na(values)
    values <- values[ok]
    waves <- if (is.null(waves))
        seq_along(ok)[ok]
    else waves[ok]
    if (length(values) == 0)
        return(NA_character_)
    tab <- sort(table(as.character(values)), decreasing = TRUE)
    top <- names(tab)[tab == max(tab)]
    tied <- which(as.character(values) %in% top)
    as.character(values[tied[which.min(waves[tied])]])
}
row_sum_if_any <- function(df, cols) {
    m <- as.matrix(df[, cols, drop = FALSE])
    n_nonmissing <- rowSums(!is.na(m))
    out <- rowSums(m, na.rm = TRUE)
    out[n_nonmissing == 0] <- NA_real_
    out
}
w1_province <- read_dta_keep("CHARLS2011_Dataset/psu.dta", c("communityID", "province_eng")) %>% transmute(communityID = as.character(communityID),
    province_eng_w1 = as.character(province_eng))
psu_map <- bind_rows(read_dta_keep("CHARLS2011_Dataset/psu.dta", c("communityID", "province", "province_eng",
    "urban_nbs")) %>% mutate(psu_source_wave = 1), read_dta_keep("CHARLS2013_Dataset/PSU.dta", c("communityID",
    "province", "urban_nbs")) %>% mutate(communityID = as.character(communityID)) %>% left_join(w1_province,
    by = "communityID") %>% mutate(province_eng = province_eng_w1, psu_source_wave = 2) %>% select(-province_eng_w1)) %>%
    mutate(id_community = as.character(communityID), urban_nbs_num = safe_num(urban_nbs), demo_urban_psu = case_when(urban_nbs_num ==
        1 ~ 1, urban_nbs_num == 0 ~ 0, TRUE ~ NA_real_), demo_province_psu = as.character(province_eng), demo_region_psu = case_when(demo_province_psu %in%
        c("Beijing", "Tianjin", "Hebei", "Shanghai", "Jiangsu", "Zhejiang", "Fujian", "Shandong", "Guangdong",
            "Hainan") ~ "east", demo_province_psu %in% c("Shanxi", "Anhui", "Jiangxi", "Henan", "Hubei", "Hunan") ~
        "central", demo_province_psu %in% c("Inner Mongolia", "Neimenggu", "Guangxi", "Chongqing", "Sichuan",
        "Guizhou", "Yunnan", "Tibet", "Shaanxi", "Gansu", "Qinghai", "Ningxia", "Xinjiang") ~ "west", demo_province_psu %in%
        c("Liaoning", "Jilin", "Heilongjiang") ~ "northeast", TRUE ~ NA_character_)) %>% arrange(id_community,
    psu_source_wave) %>% group_by(id_community) %>% summarise(demo_urban_psu = first(na.omit(demo_urban_psu)),
    demo_province_psu = first(na.omit(demo_province_psu)), demo_region_psu = first(na.omit(demo_region_psu)),
    demo_psu_source_wave = first(psu_source_wave), .groups = "drop")
recode_edu_10cat <- function(x) {
    x <- safe_num(x)
    case_when(x %in% 1:9 ~ x, x %in% c(10, 11) ~ 10, TRUE ~ NA_real_)
}
raw_education <- bind_rows(read_dta_keep("CHARLS2011_Dataset/demographic_background.dta", c("ID", "bd001")) %>%
    transmute(id_person = as.character(ID), wave = 1, raw_edu_candidate = recode_edu_10cat(bd001), raw_edu_source = "w1_bd001"),
    read_dta_keep("CHARLS2013_Dataset/Demographic_Background.dta", c("ID", "bd001", "bd001_w2_1", "bd001_w2_2",
        "bd001_w2_3", "bd001_w2_4")) %>% transmute(id_person = as.character(ID), wave = 2, raw_edu_candidate = coalesce(recode_edu_10cat(bd001),
        ifelse((safe_num(bd001_w2_1) == 2 | safe_num(bd001_w2_2) == 1), recode_edu_10cat(bd001_w2_3), NA_real_),
        recode_edu_10cat(bd001_w2_4)), raw_edu_source = "w2_bd001_or_followup"), read_dta_keep("CHARLS2015_Dataset/Demographic_Background.dta",
        c("ID", "bd001_w2_4")) %>% transmute(id_person = as.character(ID), wave = 3, raw_edu_candidate = recode_edu_10cat(bd001_w2_4),
        raw_edu_source = "w3_bd001_w2_4"), read_dta_keep("CHARLS2018_Dataset/Demographic_Background.dta", c("ID",
        "bd001_w2_4")) %>% transmute(id_person = as.character(ID), wave = 4, raw_edu_candidate = recode_edu_10cat(bd001_w2_4),
        raw_edu_source = "w4_bd001_w2_4"), read_dta_keep("CHARLS2020_Dataset/Demographic_Background.dta", c("ID",
        "ba010")) %>% transmute(id_person = as.character(ID), wave = 5, raw_edu_candidate = recode_edu_10cat(ba010),
        raw_edu_source = "w5_ba010"))
education_long <- panel_children %>% select(id_person, wave, demo_education_level) %>% left_join(raw_education, by = c("id_person",
    "wave")) %>% mutate(children_edu_num = recode_edu_10cat(demo_education_level), row_edu_candidate = coalesce(children_edu_num,
    raw_edu_candidate))
education_by_person <- education_long %>% group_by(id_person) %>% summarise(demo_education_level_canonical_chr = mode_first(row_edu_candidate,
    wave), education_source = case_when(any(!is.na(children_edu_num)) ~ "children_existing_person_mode", any(!is.na(raw_edu_candidate)) ~
    "raw_demographic_person_mode", TRUE ~ "unresolved_missing"), .groups = "drop") %>% mutate(demo_education_level_canonical = safe_num(demo_education_level_canonical_chr)) %>%
    select(-demo_education_level_canonical_chr)
panel_covariates <- panel_children %>% mutate(demo_urban_children = demo_urban, demo_province_children = demo_province, demo_region_children = demo_region,
    fam_spouse_alive_children = fam_spouse_alive, fam_spouse_coresid_children = fam_spouse_coresid, demo_education_level_children = demo_education_level,
    adl_score_sum_children = adl_score_sum, iadl_score_sum_children = iadl_score_sum, adl_any_difficulty_children = adl_any_difficulty,
    iadl_any_difficulty_children = iadl_any_difficulty) %>% left_join(psu_map, by = "id_community") %>% left_join(education_by_person,
    by = "id_person") %>% mutate(demo_urban = coalesce(safe_num(demo_urban), demo_urban_psu), demo_province = coalesce(as.character(demo_province),
    demo_province_psu), demo_region = coalesce(as.character(demo_region), demo_region_psu), marital_chr = as.character(demo_marital),
    fam_spouse_alive = case_when(marital_chr %in% c("1", "2", "3") ~ 1, !is.na(marital_chr) ~ 0, TRUE ~ NA_real_),
    fam_spouse_coresid = case_when(marital_chr %in% c("1", "3") ~ 1, marital_chr %in% c("2") ~ 0, !is.na(marital_chr) ~
        0, TRUE ~ NA_real_), demo_education_level = coalesce(demo_education_level_canonical, recode_edu_10cat(demo_education_level)))
adl_items <- c("adl_dressing", "adl_bathing", "adl_eating", "adl_bed_transfer", "adl_toileting", "adl_continence")
iadl_items <- c("iadl_housework", "iadl_cooking", "iadl_shopping", "iadl_money", "iadl_medication", "iadl_phone")
missing_adl_items <- setdiff(adl_items, names(panel_covariates))
missing_iadl_items <- setdiff(iadl_items, names(panel_covariates))
if (length(missing_adl_items) > 0 || length(missing_iadl_items) > 0) {
    stop("Missing ADL/IADL item columns: ", paste(c(missing_adl_items, missing_iadl_items), collapse = ", "))
}
panel_covariates <- panel_covariates %>% mutate(adl_score_from_items = row_sum_if_any(pick(everything()), adl_items), iadl_score_from_items = row_sum_if_any(pick(everything()),
    iadl_items), adl_score_sum = ifelse(is.na(adl_score_sum) & !is.na(adl_score_from_items), adl_score_from_items,
    adl_score_sum), iadl_score_sum = ifelse(wave %in% 2:4 & is.na(iadl_score_sum) & !is.na(iadl_score_from_items),
    iadl_score_from_items, iadl_score_sum), adl_any_difficulty = case_when(is.na(adl_any_difficulty) & !is.na(adl_score_sum) ~
    as.numeric(adl_score_sum > 0), TRUE ~ adl_any_difficulty), iadl_any_difficulty = case_when(wave %in% 2:4 &
    is.na(iadl_any_difficulty) & !is.na(iadl_score_sum) ~ as.numeric(iadl_score_sum > 0), TRUE ~ iadl_any_difficulty),
    fam_n_siblings_alive = fam_n_siblings_alive, fam_n_brothers_alive = fam_n_brothers_alive, fam_n_sisters_alive = fam_n_sisters_alive) %>%
    select(-marital_chr)
stopifnot(nrow(panel_covariates) == nrow(panel_children))
panel_out <- panel_covariates %>% select(-demo_urban_psu, -demo_province_psu, -demo_region_psu)
write_parquet(panel_out, file.path(processed_dir, "charls_panel_long_covariates.parquet"))

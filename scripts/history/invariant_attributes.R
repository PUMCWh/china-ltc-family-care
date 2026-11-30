# Purpose: Reconcile age and sex and identify inconsistent records.
# Inputs: Authorised survey modules and intermediate files in private storage.
# Outputs: Inputs for the next harmonisation or estimation step.
# Manuscript: Study population, ADL dependence and family care; Appendix Tables S1-S7.
library(arrow)
library(dplyr)
library(tidyr)
library(readr)
library(stringr)
project_root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
processed_dir <- file.path(project_root, "data", "processed")
panel_path <- file.path(processed_dir, "charls_panel_long.parquet")
panel <- read_parquet(panel_path) %>% as_tibble()
valid_chr <- function(x) {
    x <- as.character(x)
    x[is.na(x) | x == ""] <- NA_character_
    x
}
mode_with_tie <- function(values, waves) {
    values <- valid_chr(values)
    keep <- !is.na(values)
    if (!any(keep)) {
        return(list(value = NA_character_, has_unique_mode = FALSE, method = "all_missing"))
    }
    v <- values[keep]
    w <- waves[keep]
    tab <- sort(table(v), decreasing = TRUE)
    top_n <- as.integer(tab[[1]])
    top_values <- names(tab)[tab == top_n]
    has_unique <- length(top_values) == 1
    if (has_unique) {
        return(list(value = top_values[[1]], has_unique_mode = TRUE, method = "unique_mode"))
    }
    w1_value <- v[w == 1][1]
    if (!is.na(w1_value) && w1_value %in% top_values) {
        return(list(value = w1_value, has_unique_mode = FALSE, method = "tie_w1_priority"))
    }
    earliest <- v[order(w)][1]
    list(value = earliest, has_unique_mode = FALSE, method = "tie_earliest_wave")
}
mode_numeric_with_tie <- function(values, waves) {
    keep <- !is.na(values)
    if (!any(keep)) {
        return(list(value = NA_real_, has_unique_mode = FALSE, method = "all_missing"))
    }
    v <- values[keep]
    w <- waves[keep]
    tab <- sort(table(v), decreasing = TRUE)
    top_n <- as.integer(tab[[1]])
    top_values <- as.numeric(names(tab)[tab == top_n])
    has_unique <- length(top_values) == 1
    if (has_unique) {
        return(list(value = top_values[[1]], has_unique_mode = TRUE, method = "unique_mode"))
    }
    w1_value <- v[w == 1][1]
    if (!is.na(w1_value) && w1_value %in% top_values) {
        return(list(value = w1_value, has_unique_mode = FALSE, method = "tie_w1_priority"))
    }
    earliest <- v[order(w)][1]
    list(value = earliest, has_unique_mode = FALSE, method = "tie_earliest_wave")
}
sex_do_lines <- "bbxleyec.do:5271-5278"
birth_age_do_lines <- "bbxleyec.do:5297-5306;5667-5679"
sex_person <- panel %>% arrange(id_person, wave) %>% group_by(id_person) %>% summarise(waves_present = paste(wave,
    collapse = ";"), sex_sequence = paste(ifelse(is.na(demo_sex), "NA", demo_sex), collapse = ";"), n_observed_sex = sum(!is.na(demo_sex)),
    n_distinct_sex = n_distinct(demo_sex[!is.na(demo_sex)]), .groups = "drop") %>% filter(n_distinct_sex > 1)
sex_canonical <- panel %>% arrange(id_person, wave) %>% group_by(id_person) %>% summarise(canonical = list(mode_with_tie(demo_sex,
    wave)), .groups = "drop") %>% mutate(demo_sex_canonical = vapply(canonical, `[[`, character(1), "value"),
    sex_mode_unique = vapply(canonical, `[[`, logical(1), "has_unique_mode"), sex_canonical_method = vapply(canonical,
        `[[`, character(1), "method")) %>% select(-canonical)
sex_detail <- panel %>% select(id_person, wave, wave_year, demo_sex) %>% left_join(sex_canonical, by = "id_person") %>%
    mutate(sex_differs_from_canonical = !is.na(demo_sex) & !is.na(demo_sex_canonical) & demo_sex != demo_sex_canonical)
sex_counts <- sex_detail %>% filter(!is.na(demo_sex)) %>% count(id_person, demo_sex, name = "n_sex_value") %>%
    group_by(id_person) %>% summarise(sex_value_counts = paste(paste0(demo_sex, "=", n_sex_value), collapse = ";"),
    max_count = max(n_sex_value), n_values_tied_for_mode = sum(n_sex_value == max_count), .groups = "drop")
sex_diag <- sex_person %>% left_join(sex_canonical, by = "id_person") %>% left_join(sex_counts, by = "id_person") %>%
    left_join(sex_detail %>% filter(sex_differs_from_canonical) %>% group_by(id_person) %>% summarise(anomalous_waves = paste(wave,
        collapse = ";"), n_anomalous_waves = n(), .groups = "drop"), by = "id_person") %>% mutate(sex_inconsistency_class = case_when(!sex_mode_unique ~
    "multi_wave_split_no_unique_mode", n_anomalous_waves == 1 ~ "single_wave_exception_rest_consistent", TRUE ~
    "multi_wave_split_with_mode"), do_lines = sex_do_lines) %>% arrange(desc(sex_inconsistency_class == "multi_wave_split_no_unique_mode"),
    id_person)
age_pairs <- panel %>% filter(!is.na(demo_age), !is.na(wave_year)) %>% arrange(id_person, wave_year, wave) %>%
    group_by(id_person) %>% mutate(prev_wave = lag(wave), prev_wave_year = lag(wave_year), prev_demo_age = lag(demo_age),
    expected_age_delta = wave_year - prev_wave_year, actual_age_delta = demo_age - prev_demo_age, age_delta_deviation = actual_age_delta -
        expected_age_delta) %>% ungroup() %>% filter(!is.na(prev_wave), !is.na(age_delta_deviation))
age_diag <- age_pairs %>% filter(age_delta_deviation != 0) %>% mutate(abs_deviation = abs(age_delta_deviation),
    deviation_bucket = case_when(abs_deviation >= 1 & abs_deviation <= 2 ~ "+/-1-2 years: likely birth-year/self-report noise",
        abs_deviation >= 3 & abs_deviation <= 5 ~ "+/-3-5 years: suspicious", abs_deviation > 5 ~ ">5 years: possible ID/pipeline error",
        TRUE ~ "exact"), do_lines = birth_age_do_lines) %>% select(id_person, prev_wave, wave, prev_wave_year,
    wave_year, prev_demo_age, demo_age, actual_age_delta, expected_age_delta, age_delta_deviation, abs_deviation,
    deviation_bucket, do_lines) %>% arrange(desc(abs_deviation), id_person, wave)
age_person_summary <- age_diag %>% group_by(id_person) %>% summarise(n_age_problem_pairs = n(), max_abs_age_deviation = max(abs_deviation,
    na.rm = TRUE), worst_deviation_bucket = deviation_bucket[which.max(abs_deviation)], affected_waves = paste(sort(unique(wave)),
    collapse = ";"), .groups = "drop")
birth_candidates <- panel %>% mutate(birth_year_valid = ifelse(!is.na(demo_birth_year) & demo_birth_year >= 1850 &
    demo_birth_year <= wave_year, demo_birth_year, NA_real_), birth_year_from_age = ifelse(!is.na(demo_age) &
    !is.na(wave_year) & demo_age >= 10 & demo_age <= 150, wave_year - demo_age, NA_real_)) %>% arrange(id_person,
    wave)
birth_canonical <- birth_candidates %>% group_by(id_person) %>% summarise(byear_mode = list(mode_numeric_with_tie(birth_year_valid,
    wave)), age_derived_mode = list(mode_numeric_with_tie(birth_year_from_age, wave)), .groups = "drop") %>%
    mutate(byear_value = vapply(byear_mode, `[[`, numeric(1), "value"), byear_unique = vapply(byear_mode, `[[`,
        logical(1), "has_unique_mode"), byear_method = vapply(byear_mode, `[[`, character(1), "method"), age_derived_value = vapply(age_derived_mode,
        `[[`, numeric(1), "value"), age_derived_unique = vapply(age_derived_mode, `[[`, logical(1), "has_unique_mode"),
        age_derived_method = vapply(age_derived_mode, `[[`, character(1), "method"), demo_birth_year_canonical = ifelse(!is.na(byear_value),
            byear_value, age_derived_value), birth_year_canonical_method = ifelse(!is.na(byear_value), paste0("birth_year_",
            byear_method), paste0("age_derived_", age_derived_method))) %>% select(id_person, demo_birth_year_canonical,
    birth_year_canonical_method, birth_year_mode_unique = byear_unique, age_derived_mode_unique = age_derived_unique)
canonical <- sex_canonical %>% full_join(birth_canonical, by = "id_person") %>% left_join(sex_diag %>% select(id_person,
    sex_inconsistency_class, n_anomalous_waves), by = "id_person") %>% left_join(age_person_summary, by = "id_person") %>%
    mutate(sex_flag = case_when(is.na(sex_inconsistency_class) ~ 0L, sex_inconsistency_class == "multi_wave_split_no_unique_mode" ~
        2L, TRUE ~ 1L), age_flag = case_when(is.na(max_abs_age_deviation) ~ 0L, max_abs_age_deviation > 5 ~ 2L,
        max_abs_age_deviation >= 3 ~ 1L, TRUE ~ 0L), id_integrity_flag = pmax(sex_flag, age_flag, na.rm = TRUE),
        id_integrity_reason = case_when(id_integrity_flag == 2 & sex_flag == 2 & age_flag == 2 ~ "severe sex split without unique mode and age deviation >5",
            id_integrity_flag == 2 & sex_flag == 2 ~ "severe sex split without unique mode", id_integrity_flag ==
                2 & age_flag == 2 ~ "age deviation >5", id_integrity_flag == 1 & sex_flag == 1 & age_flag ==
                1 ~ "sex anomaly with mode and age deviation 3-5", id_integrity_flag == 1 & sex_flag == 1 ~ "sex anomaly with mode",
            id_integrity_flag == 1 & age_flag == 1 ~ "age deviation 3-5", TRUE ~ "normal or only +/-1-2 age noise")) %>%
    select(id_person, demo_sex_canonical, demo_birth_year_canonical, sex_canonical_method, birth_year_canonical_method,
        sex_inconsistency_class, n_anomalous_waves, n_age_problem_pairs, max_abs_age_deviation, worst_deviation_bucket,
        id_integrity_flag, id_integrity_reason)
panel_attributes <- panel %>% left_join(canonical, by = "id_person") %>% mutate(demo_sex_raw = demo_sex, demo_birth_year_raw = demo_birth_year,
    demo_age_precanonical_raw = demo_age, demo_sex = demo_sex_canonical, demo_birth_year = demo_birth_year_canonical,
    demo_age = ifelse(!is.na(demo_birth_year_canonical), wave_year - demo_birth_year_canonical, NA_real_), demo_age = ifelse(!is.na(demo_age) &
        demo_age >= 0 & demo_age <= 150, demo_age, NA_real_), demo_age_band_canonical = case_when(demo_age >=
        45 & demo_age <= 59 ~ "45-59", demo_age >= 60 & demo_age <= 69 ~ "60-69", demo_age >= 70 & demo_age <=
        79 ~ "70-79", demo_age >= 80 ~ "80+", TRUE ~ NA_character_))
panel_attributes <- panel_attributes %>% relocate(demo_sex_canonical, .after = demo_sex) %>% relocate(demo_birth_year_canonical,
    .after = demo_birth_year) %>% relocate(demo_age_band_canonical, .after = demo_age) %>% relocate(id_integrity_flag,
    id_integrity_reason, .after = demo_age_band_canonical)
write_parquet(panel_attributes, file.path(processed_dir, "charls_panel_long_attributes.parquet"))

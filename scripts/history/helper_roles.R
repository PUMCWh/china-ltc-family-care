# Purpose: Incorporate additional helper roles from the health interview.
# Inputs: Authorised survey modules and intermediate files in private storage.
# Outputs: Inputs for the next harmonisation or estimation step.
# Manuscript: Study population, ADL dependence and family care; Appendix Tables S1-S7.
library(dplyr)
library(tidyr)
library(readr)
library(haven)
library(arrow)
library(tibble)
library(stringr)
validation_dir <- "output/reports/validation_tables"
crosswalk <- read_csv(file.path(validation_dir, "caregiver_rebuild_crosswalk.csv"), show_col_types = FALSE)
all_helper_field_mapping <- crosswalk %>% filter(grepl("who|help|care|helper|relationship", paste(source_variable,
    variable_label, code_label), ignore.case = TRUE)) %>% group_by(wave, wave_year, source_variable, variable_label,
    field_type) %>% summarise(observed_rows = sum(observed_n, na.rm = TRUE), include_primary = any(include_in_primary_rebuild),
    include_child_sex = any(include_in_child_sex_rebuild), categories = paste(sort(unique(downstream_main4_category)),
        collapse = ";"), sample_value_labels = paste(head(unique(code_label[code_label != ""]), 8), collapse = " | "),
    .groups = "drop") %>% mutate(current_destination = case_when(include_primary ~ "primary relation",
    include_child_sex ~ "child detail", field_type == "future_intention_exclude" ~ "future intention",
    field_type == "amount_count_duration_exclude" ~ "duration or count", field_type == "screen_or_count_exclude" ~
        "screen or count", grepl("paid|pay|cost", variable_label, ignore.case = TRUE) ~ "payment",
    TRUE ~ "unassigned"), potential_actual_provider = grepl("Who Help|Who in .*Help|Which Child.*Help|Which Sibling.*Help|Relationship to You|Helper\\[[0-9]+\\]$",
    variable_label, ignore.case = TRUE), omission_risk = potential_actual_provider & current_destination == "unassigned") %>%
    arrange(desc(omission_risk), wave, source_variable)
write_csv(all_helper_field_mapping, file.path(validation_dir, "caregiver_all_helper_field_mapping.csv"))
library(dplyr)
library(tidyr)
library(readr)
library(haven)
library(arrow)
library(tibble)
library(stringr)
validation_dir <- "output/reports/validation_tables"
dir.create(validation_dir, recursive = TRUE, showWarnings = FALSE)
health_files <- tibble(wave = 1:5, wave_year = c(2011, 2013, 2015, 2018, 2020), file = c("CHARLS2011_Dataset/health_status_and_functioning.dta",
    "CHARLS2013_Dataset/Health_Status_and_Functioning.dta", "CHARLS2015_Dataset/Health_Status_and_Functioning.dta",
    "CHARLS2018_Dataset/Health_Status_and_Functioning.dta", "CHARLS2020_Dataset/Health_Status_and_Functioning.dta"))
as_num <- function(x) suppressWarnings(as.numeric(x))
label_text <- function(x) {
    lab <- attr(x, "label")
    if (is.null(lab))
        ""
    else as.character(lab)
}
value_label_text <- function(x) {
    labs <- attr(x, "labels")
    if (is.null(labs))
        return("")
    paste(head(paste(names(labs), as.numeric(labs), sep = "="), 16), collapse = " | ")
}
get_id_col <- function(df) {
    hit <- intersect(c("ID", "id"), names(df))
    if (length(hit) == 0)
        stop("No raw ID column found.")
    hit[[1]]
}
read_health_wave <- function(w) read_dta((health_files %>% filter(wave == w))$file)
panel_helpers <- read_parquet("data/processed/charls_panel_long_helpers.parquet") %>% mutate(id_person = as.character(id_person),
    need_care_sources = coalesce(adl_any_difficulty == 1, FALSE) | coalesce(iadl_any_difficulty == 1, FALSE), sample_report_sample_sources = demo_age >=
        65 & need_care_sources & coalesce(id_integrity_flag != 2, TRUE))
kin <- read_parquet("data/processed/charls_kin_roster.parquet") %>% mutate(id_person = as.character(id_person),
    wave = as.integer(wave), child_index = as.integer(as_num(child_index)), child_sex_num = as.integer(as_num(child_sex))) %>%
    filter(!is.na(child_index)) %>% select(id_person, wave, child_index, child_sex, child_sex_num)
all_helper_mapping <- read_csv(file.path(validation_dir, "caregiver_all_helper_field_mapping.csv"), show_col_types = FALSE)
omitted <- all_helper_mapping %>% filter(omission_risk)
classify_omitted_field <- function(wave, var, label) {
    txt <- tolower(paste(var, label))
    case_when(grepl("future|will help|possible helper", txt) ~ "future_or_intention_exclude", wave == 3 & grepl("^db023_w3_1s",
        var) ~ "actual_provider_detail_other_relative", wave == 3 & grepl("^db023_w3_2s", var) ~ "actual_provider_detail_child_family",
        wave == 3 & grepl("^db023_w3_4s", var) ~ "actual_provider_detail_other_relative", wave == 3 & var %in%
            c("db023_w3_6", "db023_w3_7") ~ "actual_provider_unresolved_relation_no_patch", wave == 4 & grepl("^db023_w3_1_s",
            var) ~ "actual_provider_detail_other_relative", wave == 4 & grepl("^db023_w3_2_s", var) ~ "actual_provider_detail_child_family",
        wave == 4 & grepl("^db023_w3_4_s", var) ~ "actual_provider_detail_other_relative", wave == 4 & grepl("^db023_w3_5_",
            var) ~ "actual_provider_detail_other_relative", wave == 5 & grepl("^db025_s", var) ~ "actual_provider_detail_broad_relation",
        wave == 5 & grepl("^db026_s", var) ~ "actual_provider_detail_child_family", TRUE ~ "redundant_or_unclassified_no_patch")
}
field_classification <- omitted %>% mutate(sources_classification = classify_omitted_field(wave, source_variable,
    variable_label), sources_destination = case_when(sources_classification == "actual_provider_detail_child_family" ~
    "patch care_from_child_family; use for son/daughter if child sex resolves", sources_classification == "actual_provider_detail_other_relative" ~
    "patch care_from_other_relative", sources_classification == "actual_provider_detail_broad_relation" ~ "patch according to broad relation value labels",
    sources_classification == "future_or_intention_exclude" ~ "exclude: future/intention", sources_classification ==
        "actual_provider_unresolved_relation_no_patch" ~ "no patch: actual helper field but relationship/category cannot be read from labels",
    TRUE ~ "no-op: redundant/unclassified; no reliable new broad category")) %>% select(wave, wave_year, source_variable,
    original_question = variable_label, field_type, observed_rows, sample_value_labels, sources_classification,
    sources_destination) %>% arrange(wave, source_variable)
map_broad_category <- function(code) {
    case_when(code == 1 ~ "care_from_spouse", code == 2 ~ "care_from_other_relative", code == 3 ~ "care_from_child_family",
        code %in% c(4, 5) ~ "care_from_other_relative", code == 6 ~ "care_from_paid", code == 7 ~ "care_from_other_informal",
        code %in% c(8, 9) ~ "care_from_institutional", TRUE ~ NA_character_)
}
read_patch_events <- function(w) {
    df <- read_health_wave(w)
    id_col <- get_id_col(df)
    patch_vars <- field_classification %>% filter(wave == w, grepl("^actual_provider_detail", sources_classification)) %>%
        pull(source_variable) %>% unique()
    patch_vars <- intersect(patch_vars, names(df))
    if (length(patch_vars) == 0)
        return(tibble())
    df %>% select(all_of(id_col), all_of(patch_vars)) %>% rename(id_person = all_of(id_col)) %>% mutate(id_person = as.character(id_person)) %>%
        pivot_longer(-id_person, names_to = "source_variable", values_to = "raw_value") %>% mutate(wave = as.integer(w),
        value = as_num(raw_value), inferred_outcome = case_when(wave == 3 & grepl("^db023_w3_1s", source_variable) ~
            "care_from_other_relative", wave == 3 & grepl("^db023_w3_2s", source_variable) ~ "care_from_child_family",
            wave == 3 & grepl("^db023_w3_4s", source_variable) ~ "care_from_other_relative", wave == 4 & grepl("^db023_w3_1_s",
                source_variable) ~ "care_from_other_relative", wave == 4 & grepl("^db023_w3_2_s", source_variable) ~
                "care_from_child_family", wave == 4 & grepl("^db023_w3_4_s", source_variable) ~ "care_from_other_relative",
            wave == 4 & grepl("^db023_w3_5_", source_variable) ~ "care_from_other_relative", wave == 5 & grepl("^db025_s",
                source_variable) ~ map_broad_category(value), wave == 5 & grepl("^db026_s", source_variable) ~
                "care_from_child_family", TRUE ~ NA_character_), child_index = case_when(wave == 3 & grepl("^db023_w3_2s",
            source_variable) ~ as.integer(value), wave == 4 & grepl("^db023_w3_2_s", source_variable) ~ as.integer(str_match(source_variable,
            "^db023_w3_2_s([0-9]+)$")[, 2]), wave == 5 & grepl("^db026_s", source_variable) ~ as.integer(str_match(source_variable,
            "^db026_s([0-9]+)$")[, 2]), TRUE ~ NA_integer_)) %>% filter(!is.na(value), value != 0, !is.na(inferred_outcome)) %>%
        distinct(id_person, wave, source_variable, value, inferred_outcome, child_index)
}
patch_events <- bind_rows(lapply(3:5, read_patch_events))
patch_broad <- patch_events %>% distinct(id_person, wave, inferred_outcome) %>% mutate(flag = 1L) %>% pivot_wider(names_from = inferred_outcome,
    values_from = flag, values_fill = 0L)
for (nm in c("care_from_child_family", "care_from_other_relative", "care_from_spouse", "care_from_paid", "care_from_institutional",
    "care_from_other_informal")) {
    if (!nm %in% names(patch_broad))
        patch_broad[[nm]] <- integer(nrow(patch_broad))
}
patch_broad <- patch_broad %>% rename(patch_child_family = care_from_child_family, patch_other_relative = care_from_other_relative,
    patch_spouse = care_from_spouse, patch_paid = care_from_paid, patch_institutional = care_from_institutional,
    patch_other_informal = care_from_other_informal)
patch_child_sex_events <- patch_events %>% filter(inferred_outcome == "care_from_child_family", !is.na(child_index),
    child_index >= 1) %>% left_join(kin, by = c("id_person", "wave", "child_index")) %>% mutate(resolved_sex = child_sex_num %in%
    c(1L, 2L), patch_son = as.integer(child_sex_num == 1L), patch_daughter = as.integer(child_sex_num == 2L))
patch_sex <- patch_child_sex_events %>% filter(resolved_sex) %>% group_by(id_person, wave) %>% summarise(patch_son = as.integer(any(patch_son ==
    1, na.rm = TRUE)), patch_daughter = as.integer(any(patch_daughter == 1, na.rm = TRUE)), .groups = "drop")
panel_sources <- panel_helpers %>% left_join(patch_broad, by = c("id_person", "wave")) %>% left_join(patch_sex, by = c("id_person",
    "wave")) %>% mutate(care_from_child_family = ifelse(need_care_sources, as.integer(coalesce(care_from_child_family,
    0) == 1 | coalesce(patch_child_family, 0) == 1), NA_integer_), care_from_other_relative = ifelse(need_care_sources,
    as.integer(coalesce(care_from_other_relative, 0) == 1 | coalesce(patch_other_relative, 0) == 1), NA_integer_),
    care_from_son = ifelse(need_care_sources & wave != 1, as.integer(coalesce(care_from_son, 0) == 1 | coalesce(patch_son,
        0) == 1), NA_integer_), care_from_daughter = ifelse(need_care_sources & wave != 1, as.integer(coalesce(care_from_daughter,
        0) == 1 | coalesce(patch_daughter, 0) == 1), NA_integer_)) %>% select(-any_of(c("patch_child_family",
    "patch_other_relative", "patch_spouse", "patch_paid", "patch_institutional", "patch_other_informal", "patch_son",
    "patch_daughter", "need_care_sources", "sample_report_sample_sources")))
write_parquet(panel_sources, "data/processed/charls_panel_long_sources.parquet")

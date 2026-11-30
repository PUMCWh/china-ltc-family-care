# Purpose: Classify reported helpers and assign household care sources.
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
value_label_pairs <- function(x) {
    labs <- attr(x, "labels")
    if (is.null(labs))
        return(tibble(code = numeric(), code_label = character()))
    tibble(code = as.numeric(labs), code_label = names(labs)) %>% arrange(code)
}
source_type_for <- function(wave, variable, variable_label, code_label = "") {
    txt <- paste(variable, variable_label, code_label)
    case_when(grepl("^db0(30|31|36|38|39|40)|future|will help", txt, ignore.case = TRUE) ~ "future_intention_exclude",
        grepl("^xhelper", variable) ~ "screen_or_count_exclude", grepl("Does Anyone Else Help You", txt, ignore.case = TRUE) ~
            "screen_or_count_exclude", grepl("Number of|How many|Hours|Days|Month|Yuan|Payment|Cost", txt, ignore.case = TRUE) ~
            "amount_count_duration_exclude", wave == 1 & grepl("^db022s[0-9]+$", variable) ~ "primary_relation",
        wave == 2 & grepl("^db022_w2_.*_s[0-9]+$", variable) ~ "primary_relation", wave %in% 3:4 & grepl("^db022_w3_1_?s[0-9]+$",
            variable) ~ "primary_relation", wave == 5 & grepl("^db024_s[0-9]+$", variable) ~ "primary_relation",
        wave == 3 & grepl("^db023_w3_3_[0-9]+_s[0-9]+$", variable) ~ "child_family_detail", wave == 4 & grepl("^db023_w3_2_s[0-9]+$",
            variable) ~ "child_family_detail", wave == 4 & grepl("^db023_w3_3_[0-9]+__s[0-9]+$", variable) ~
            "child_family_detail", wave == 5 & grepl("^db026_s[0-9]+$", variable) ~ "child_family_detail", wave ==
            5 & grepl("^db027_[0-9]+__s[0-9]+$", variable) ~ "child_family_detail", grepl("Who in Child|Which Child|Child\\[[0-9]+\\].*Family|Helper From Children",
            txt, ignore.case = TRUE) ~ "child_family_detail", grepl("Who Help|Helper\\[|Helps You Often|Who Help You Most",
            txt, ignore.case = TRUE) ~ "helper_related_manual_review", TRUE ~ "exclude_not_caregiver_relation")
}
map_primary_category <- function(wave, code, code_label) {
    lab <- tolower(code_label)
    case_when(code == 0 ~ "no_helper_exclude", wave == 1 & code == 1 ~ "spouse", wave == 1 & code %in% 6:30 ~
        "child_family", wave == 1 & code %in% c(34, 35) ~ "child_family", wave == 1 & code %in% c(2, 3, 4, 5,
        31, 32, 33, 36) ~ "other_relative", wave == 1 & code == 37 ~ "paid", wave == 1 & code == 38 ~ "other_informal",
        wave == 1 & code == 39 ~ "other_informal", wave == 1 & code == 40 ~ "no_helper_exclude", wave == 2 &
            grepl("flchild|child|grandson|granddaughter|grandchild", lab) ~ "child_family", wave == 2 & grepl("spouse",
            lab) & !grepl("child", lab) ~ "spouse", wave == 2 & grepl("other relative|sibling|brother|sister|father|mother|parent|relative",
            lab) ~ "other_relative", wave == 2 & grepl("paid|nanny", lab) ~ "paid", wave == 2 & grepl("nursing|institution|facility",
            lab) ~ "institutional", wave == 2 & grepl("neighbor|friend|volunteer|community|other", lab) ~ "other_informal",
        wave == 2 & code == 1 ~ "spouse", wave == 2 & code %in% 7:14 ~ "child_family", wave == 2 & code %in%
            32:42 ~ "child_family", wave == 2 & code %in% c(60, 61) ~ "child_family", wave == 2 & code %in% c(2:6,
            15:17, 57:59, 62) ~ "other_relative", wave == 2 & code == 63 ~ "paid", wave == 2 & code == 64 ~ "other_informal",
        wave == 2 & code == 65 ~ "institutional", wave == 2 & code == 66 ~ "other_informal", wave %in% 3:4 &
            code == 1 ~ "spouse", wave %in% 3:4 & code == 2 ~ "other_relative", wave %in% 3:4 & code == 3 ~ "child_family",
        wave %in% 3:4 & code %in% c(4, 5) ~ "other_relative", wave %in% 3:4 & code == 6 ~ "paid", wave %in% 3:4 &
            code == 7 ~ "other_informal", wave %in% 3:4 & code == 8 ~ "institutional", wave %in% 3:4 & code %in%
            c(9, 10) ~ "other_informal", wave == 5 & code == 1 ~ "spouse", wave == 5 & code == 2 ~ "other_relative",
        wave == 5 & code == 3 ~ "child_family", wave == 5 & code %in% c(4, 5) ~ "other_relative", wave == 5 &
            code == 6 ~ "paid", wave == 5 & code == 7 ~ "other_informal", wave == 5 & code %in% c(8, 9) ~ "institutional",
        wave == 5 & code %in% c(10, 11) ~ "other_informal", grepl("spouse", lab) & !grepl("child|sibling|brother|sister",
            lab) ~ "spouse", grepl("child|children|grandson|granddaughter|grandchild", lab) ~ "child_family",
        grepl("paid|nanny", lab) ~ "paid", grepl("nursing|facility|home-based nursing", lab) ~ "institutional",
        grepl("volunteer|community|other", lab) ~ "other_informal", grepl("relative|mother|father|sibling|brother|sister|law",
            lab) ~ "other_relative", TRUE ~ "manual_review")
}
map_detail_role <- function(wave, code, code_label) {
    lab <- tolower(code_label)
    case_when(grepl("Preload XChild|Other Child", code_label) ~ "child_family_selected_child_index", wave %in%
        3:5 & code == 1 ~ "child_self", wave %in% 3:5 & code == 2 ~ "child_spouse", wave %in% 3:5 & code == 3 ~
        "grandchild", grepl("himself|herself", lab) ~ "child_self", grepl("spouse", lab) ~ "child_spouse", grepl("child",
        lab) ~ "grandchild_or_child_family_detail", TRUE ~ "manual_review")
}
make_crosswalk_for_wave <- function(i) {
    df <- read_dta(health_files$file[i])
    wave <- health_files$wave[i]
    wave_year <- health_files$wave_year[i]
    raw_file <- health_files$file[i]
    helper_cols <- names(df)[grepl("^db0(22|23|24|25|26|27|30|31|36|38|39|40)|^db022_|^db023_|^db024_|^db025_|^db026_|^db027_|^db030|^db031|^db036|^db038|^db039|^db040|^xhelper",
        names(df))]
    bind_rows(lapply(helper_cols, function(v) {
        x <- df[[v]]
        variable_label <- label_text(x)
        pairs <- value_label_pairs(x)
        vals <- sort(unique(as_num(x[!is.na(x)])))
        observed_pairs <- tibble(code = vals, observed_n = as.integer(tabulate(match(vals, vals), nbins = length(vals)))) %>%
            mutate(observed_n = vapply(code, function(cd) sum(as_num(x) == cd, na.rm = TRUE), integer(1)))
        if (nrow(pairs) == 0) {
            pairs <- observed_pairs %>% mutate(code_label = "")
        }
        else {
            pairs <- full_join(pairs, observed_pairs, by = "code") %>% mutate(observed_n = coalesce(observed_n,
                0L))
        }
        if (nrow(pairs) == 0) {
            pairs <- tibble(code = NA_real_, code_label = "", observed_n = 0L)
        }
        pairs %>% mutate(wave = wave, wave_year = wave_year, raw_file = raw_file, source_variable = v, variable_label = variable_label,
            field_type = source_type_for(wave, v, variable_label, code_label), rebuild_category = case_when(field_type ==
                "primary_relation" ~ map_primary_category(wave, code, code_label), field_type == "child_family_detail" ~
                "child_family", field_type == "future_intention_exclude" ~ "exclude_future_intention", TRUE ~
                "exclude"), detail_role = ifelse(field_type == "child_family_detail", map_detail_role(wave, code,
                code_label), NA_character_), include_in_primary_rebuild = field_type == "primary_relation" &
                rebuild_category %in% c("spouse", "child_family", "other_relative", "paid", "institutional",
                  "other_informal"), include_in_child_family_linkage = field_type == "child_family_detail" &
                detail_role %in% c("child_self", "child_spouse", "grandchild", "child_family_selected_child_index"),
            include_in_child_sex_rebuild = field_type == "child_family_detail" & detail_role %in% c("child_self",
                "child_spouse"), downstream_main4_category = case_when(rebuild_category %in% c("spouse", "child_family",
                "paid", "other_relative", "institutional", "other_informal") ~ rebuild_category, TRUE ~ "exclude"),
            decision_note = case_when(field_type == "future_intention_exclude" ~ "Exclude: future/intention helper, not actual received care.",
                field_type == "child_family_detail" & detail_role == "child_family_selected_child_index" ~ "Use only as secondary child-family index/linkage support; do not count as primary relationship code or sex-specific source by itself.",
                field_type == "child_family_detail" ~ "Use only as secondary child-family role detail/sex split; do not count as primary relationship code.",
                field_type == "primary_relation" & rebuild_category == "child_family" ~ "Actual helper primary relation; child/child-spouse/grandchild mapped to broad child_family.",
                field_type == "primary_relation" & rebuild_category == "institutional" ~ "Actual helper primary relation; institutional/facility/nursing-home source kept separate from family care.",
                field_type == "primary_relation" & rebuild_category == "other_informal" ~ "Actual helper primary relation; volunteer/community/other non-family source kept separate from family care.",
                field_type == "primary_relation" ~ "Actual helper primary relation.", TRUE ~ "Exclude from care_from rebuild.")) %>%
            select(wave, wave_year, raw_file, source_variable, variable_label, field_type, code, code_label,
                observed_n, rebuild_category, downstream_main4_category, detail_role, include_in_primary_rebuild,
                include_in_child_family_linkage, include_in_child_sex_rebuild, decision_note)
    }))
}
crosswalk <- bind_rows(lapply(seq_len(nrow(health_files)), make_crosswalk_for_wave)) %>% arrange(wave, source_variable,
    code)
write_csv(crosswalk, file.path(validation_dir, "caregiver_rebuild_crosswalk.csv"))
panel_covariates_path <- "data/processed/charls_panel_long_covariates.parquet"
kin_path <- "data/processed/charls_kin_roster.parquet"
panel_covariates <- read_parquet(panel_covariates_path)
kin <- read_parquet(kin_path) %>% mutate(id_person = as.character(id_person), wave = as.integer(wave), child_index = as.integer(as_num(child_index)),
    child_sex_num = as.integer(as_num(child_sex))) %>% filter(!is.na(child_index)) %>% select(id_person, wave,
    child_index, child_sex, child_sex_num)
w1_child_labels <- crosswalk %>% filter(wave == 1, grepl("^db022s[0-9]+$", source_variable), code %in% 6:30) %>%
    distinct(code, code_label) %>% arrange(code)
w1_child_codes_pure <- nrow(w1_child_labels) == 25 && all(grepl("HMemberChildren\\[[0-9]+\\]", w1_child_labels$code_label))
if (!w1_child_codes_pure) {
    stop("W1 db022s* codes 6-30 are not pure HMemberChildren labels. Stop before rebuilding.")
}
read_health_wave <- function(w) {
    row <- health_files %>% filter(wave == w)
    read_dta(row$file)
}
get_id_col <- function(df) {
    candidates <- c("ID", "id", "ID_w2", "ID_w3")
    hit <- candidates[candidates %in% names(df)]
    if (length(hit) == 0)
        stop("No respondent ID column found in raw health file.")
    hit[[1]]
}
primary_map <- crosswalk %>% filter(include_in_primary_rebuild) %>% transmute(wave = as.integer(wave), source_variable,
    value = as.numeric(code), category = downstream_main4_category) %>% distinct()
read_primary_events <- function(w) {
    df <- read_health_wave(w)
    id_col <- get_id_col(df)
    vars <- primary_map %>% filter(wave == w) %>% pull(source_variable) %>% unique()
    vars <- intersect(vars, names(df))
    if (length(vars) == 0) {
        return(tibble(id_person = character(), wave = integer(), source_variable = character(), value = numeric(),
            category = character()))
    }
    df %>% select(all_of(id_col), all_of(vars)) %>% rename(id_person = all_of(id_col)) %>% mutate(id_person = as.character(id_person)) %>%
        pivot_longer(-id_person, names_to = "source_variable", values_to = "raw_value") %>% mutate(wave = as.integer(w),
        value = as.numeric(as_num(raw_value))) %>% filter(!is.na(value)) %>% inner_join(primary_map, by = c("wave",
        "source_variable", "value")) %>% filter(category %in% c("spouse", "child_family", "other_relative", "paid",
        "institutional", "other_informal")) %>% distinct(id_person, wave, source_variable, value, category)
}
primary_events <- bind_rows(lapply(1:5, read_primary_events))
primary_outcomes <- primary_events %>% distinct(id_person, wave, category) %>% mutate(outcome = paste0("care_from_",
    category), event = 1L) %>% select(id_person, wave, outcome, event) %>% pivot_wider(names_from = outcome,
    values_from = event, values_fill = 0L)
read_w2_child_sex_events <- function() {
    df <- read_health_wave(2)
    id_col <- get_id_col(df)
    w2_child_map <- crosswalk %>% filter(wave == 2, include_in_primary_rebuild, rebuild_category == "child_family",
        grepl("FLChild(Name)?\\[[0-9]+\\]", code_label), !grepl("Spouse", code_label, ignore.case = TRUE)) %>%
        transmute(source_variable, value = as.numeric(code), child_index = as.integer(str_match(code_label, "FLChild(?:Name)?\\[([0-9]+)\\]")[,
            2])) %>% filter(!is.na(child_index)) %>% distinct()
    vars <- w2_child_map %>% pull(source_variable) %>% unique()
    vars <- intersect(vars, names(df))
    if (length(vars) == 0)
        return(tibble())
    df %>% select(all_of(id_col), all_of(vars)) %>% rename(id_person = all_of(id_col)) %>% mutate(id_person = as.character(id_person)) %>%
        pivot_longer(-id_person, names_to = "source_variable", values_to = "raw_value") %>% mutate(wave = 2L,
        value = as.numeric(as_num(raw_value))) %>% inner_join(w2_child_map, by = c("source_variable", "value")) %>%
        filter(child_index >= 1) %>% left_join(kin, by = c("id_person", "wave", "child_index")) %>% mutate(sex_resolved = child_sex_num %in%
        c(1L, 2L), care_from_son_event = as.integer(child_sex_num == 1L), care_from_daughter_event = as.integer(child_sex_num ==
        2L), sex_split_source = "primary_child_code")
}
extract_child_index_from_role_var <- function(wave, variable) {
    if (wave == 3) {
        as.integer(str_match(variable, "^db023_w3_3_([0-9]+)_s[0-9]+$")[, 2])
    }
    else if (wave == 4) {
        as.integer(str_match(variable, "^db023_w3_3_([0-9]+)__s[0-9]+$")[, 2])
    }
    else if (wave == 5) {
        as.integer(str_match(variable, "^db027_([0-9]+)__s[0-9]+$")[, 2])
    }
    else {
        NA_integer_
    }
}
read_w35_child_sex_events <- function(w) {
    df <- read_health_wave(w)
    id_col <- get_id_col(df)
    role_vars <- crosswalk %>% filter(wave == w, include_in_child_sex_rebuild, detail_role == "child_self") %>%
        pull(source_variable) %>% unique()
    role_vars <- intersect(role_vars, names(df))
    if (length(role_vars) == 0)
        return(tibble())
    df %>% select(all_of(id_col), all_of(role_vars)) %>% rename(id_person = all_of(id_col)) %>% mutate(id_person = as.character(id_person)) %>%
        pivot_longer(-id_person, names_to = "source_variable", values_to = "raw_value") %>% mutate(wave = as.integer(w),
        value = as.numeric(as_num(raw_value)), child_index = extract_child_index_from_role_var(w, source_variable)) %>%
        filter(value == 1, !is.na(child_index), child_index >= 1) %>% left_join(kin, by = c("id_person", "wave",
        "child_index")) %>% mutate(sex_resolved = child_sex_num %in% c(1L, 2L), care_from_son_event = as.integer(child_sex_num ==
        1L), care_from_daughter_event = as.integer(child_sex_num == 2L), sex_split_source = "child_family_detail_role")
}
sex_events <- bind_rows(read_w2_child_sex_events(), read_w35_child_sex_events(3), read_w35_child_sex_events(4),
    read_w35_child_sex_events(5))
sex_outcomes <- sex_events %>% filter(sex_resolved) %>% group_by(id_person, wave) %>% summarise(care_from_son = as.integer(any(care_from_son_event ==
    1, na.rm = TRUE)), care_from_daughter = as.integer(any(care_from_daughter_event == 1, na.rm = TRUE)), .groups = "drop")
rebuilt_outcome_cols <- c("care_from_spouse", "care_from_child_family", "care_from_other_relative", "care_from_paid",
    "care_from_institutional", "care_from_other_informal", "care_from_son", "care_from_daughter")
panel_helpers <- panel_covariates %>% mutate(id_person_chr_helpers = as.character(id_person), need_care_helpers = coalesce(adl_any_difficulty ==
    1, FALSE) | coalesce(iadl_any_difficulty == 1, FALSE))
old_care_cols <- grep("^care_from_", names(panel_helpers), value = TRUE)
for (col in old_care_cols) {
    old_col <- paste0(col, "_covariatesold")
    if (!old_col %in% names(panel_helpers)) {
        panel_helpers[[old_col]] <- panel_helpers[[col]]
    }
}
panel_helpers <- panel_helpers %>% left_join(primary_outcomes %>% rename_with(~paste0(.x, "_primary"), -c(id_person, wave)),
    by = c(id_person_chr_helpers = "id_person", wave = "wave")) %>% left_join(sex_outcomes %>% rename_with(~paste0(.x,
    "_sex"), -c(id_person, wave)), by = c(id_person_chr_helpers = "id_person", wave = "wave"))
for (col in rebuilt_outcome_cols[1:6]) {
    primary_col <- paste0(col, "_primary")
    panel_helpers[[col]] <- ifelse(panel_helpers$need_care_helpers, as.integer(coalesce(panel_helpers[[primary_col]], 0L)), NA_integer_)
}
for (col in c("care_from_son", "care_from_daughter")) {
    sex_col <- paste0(col, "_sex")
    panel_helpers[[col]] <- ifelse(panel_helpers$need_care_helpers & panel_helpers$wave != 1, as.integer(coalesce(panel_helpers[[sex_col]],
        0L)), NA_integer_)
}
for (col in c("care_from_daughter_in_law", "care_from_son_in_law", "care_from_grandchild", "care_from_neighbor_friend")) {
    if (col %in% names(panel_helpers)) {
        panel_helpers[[col]] <- NA_integer_
    }
}
drop_tmp <- c("id_person_chr_helpers", "need_care_helpers", grep("_primary$|_sex$", names(panel_helpers), value = TRUE))
panel_helpers <- panel_helpers %>% select(-any_of(drop_tmp))
if (nrow(panel_helpers) != nrow(panel_covariates)) {
    stop("helpers row count changed: covariates=", nrow(panel_covariates), " helpers=", nrow(panel_helpers))
}
write_parquet(panel_helpers, "data/processed/charls_panel_long_helpers.parquet")

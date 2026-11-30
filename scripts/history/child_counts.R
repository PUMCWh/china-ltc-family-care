# Purpose: Count surviving children using person and household links.
# Inputs: Authorised survey modules and intermediate files in private storage.
# Outputs: Inputs for the next harmonisation or estimation step.
# Manuscript: Study population, ADL dependence and family care; Appendix Tables S1-S7.
library(arrow)
library(dplyr)
library(tidyr)
library(readr)
library(haven)
library(tibble)
processed_dir <- "data/processed"
panel_path <- file.path(processed_dir, "charls_panel_long_attributes.parquet")
kin_path <- file.path(processed_dir, "charls_kin_roster.parquet")
panel <- read_parquet(panel_path) %>% as_tibble()
kin_raw <- read_parquet(kin_path) %>% as_tibble()
derive_counts<-function(panel,kin_raw){
mode_numeric <- function(x) {
    x <- x[!is.na(x)]
    if (length(x) == 0)
        return(NA_real_)
    as.numeric(names(sort(table(x), decreasing = TRUE)[1]))
}
nearest_source_row <- function(waves, values_children, values_sons, values_daughters, target_wave) {
    ok <- !is.na(values_children)
    if (!any(ok)) {
        return(c(children = NA_real_, sons = NA_real_, daughters = NA_real_, source_wave = NA_real_))
    }
    idx_all <- which(ok)
    distances <- abs(waves[idx_all] - target_wave)
    min_dist <- min(distances)
    tied <- idx_all[distances == min_dist]
    previous_tied <- tied[waves[tied] <= target_wave]
    idx <- if (length(previous_tied) > 0) {
        previous_tied[which.max(waves[previous_tied])]
    }
    else {
        tied[which.min(waves[tied])]
    }
    c(children = values_children[idx], sons = values_sons[idx], daughters = values_daughters[idx], source_wave = waves[idx])
}
is_married_like <- function(x) {
    x_chr <- as.character(x)
    x_chr %in% c("1", "married", "married_spouse_present") | x == 1
}
w1_child_file <- "CHARLS2011_Dataset/构建的数据集_2011/child.dta"
w1_sex_fallback <- if (file.exists(w1_child_file)) {
    haven::read_dta(w1_child_file) %>% transmute(wave = 1, id_person = as.character(ID), child_index = as.character(childID),
        child_sex_a002 = as.numeric(a002))
} else {
    tibble(wave = numeric(), id_person = character(), child_index = character(), child_sex_a002 = numeric())
}
kin <- kin_raw %>% left_join(w1_sex_fallback, by = c("wave", "id_person", "child_index")) %>% mutate(id_household_cross_wave_key = ifelse(wave ==
    1, paste0(id_household, "0"), id_household), child_sex_for_count_step1 = ifelse(!is.na(child_sex), child_sex,
    child_sex_a002)) %>% group_by(id_household_cross_wave_key, child_birth_year) %>% mutate(child_sex_cross_wave_birth_year_mode = ifelse(all(is.na(child_birth_year)),
    NA_real_, mode_numeric(child_sex_for_count_step1)), child_sex_for_count_step2 = ifelse(!is.na(child_sex_for_count_step1),
    child_sex_for_count_step1, child_sex_cross_wave_birth_year_mode)) %>% ungroup() %>% group_by(id_household_cross_wave_key,
    child_index, child_birth_year) %>% mutate(child_sex_cross_wave_index_mode = mode_numeric(child_sex_for_count_step2),
    child_sex_for_count = ifelse(!is.na(child_sex_for_count_step2), child_sex_for_count_step2, child_sex_cross_wave_index_mode)) %>%
    ungroup() %>% mutate(child_counted_alive = child_alive == 1 | is.na(child_alive), child_sex_known_for_count = child_sex_for_count %in%
    c(1, 2))
kin_counts <- kin %>% filter(child_counted_alive, child_sex_known_for_count) %>% group_by(wave, wave_year, id_household) %>%
    summarise(n_children_counted = n(), n_sons_counted = sum(child_sex_for_count == 1, na.rm = TRUE), n_daughters_counted = sum(child_sex_for_count ==
        2, na.rm = TRUE), count_source = "kin_roster_living_sex_resolved", .groups = "drop")
kin_households_any_child_rows <- kin_raw %>% distinct(wave, id_household) %>% mutate(has_any_child_roster_rows = TRUE)
panel_households <- panel %>% distinct(wave, wave_year, id_household)
household_counts <- panel_households %>% left_join(kin_counts, by = c("wave", "wave_year", "id_household")) %>%
    left_join(kin_households_any_child_rows, by = c("wave", "id_household")) %>% mutate(has_any_child_roster_rows = coalesce(has_any_child_roster_rows,
    FALSE), count_source = case_when(!is.na(n_children_counted) ~ count_source, !has_any_child_roster_rows ~
    "no_child_roster_rows_assumed_zero", TRUE ~ "missing_unknown"), n_children_counted = ifelse(count_source ==
    "no_child_roster_rows_assumed_zero", 0, n_children_counted), n_sons_counted = ifelse(count_source == "no_child_roster_rows_assumed_zero",
    0, n_sons_counted), n_daughters_counted = ifelse(count_source == "no_child_roster_rows_assumed_zero", 0,
    n_daughters_counted))
household_member_context <- panel %>% group_by(wave, id_household) %>% mutate(hh_panel_members = n(), hh_age_min = ifelse(all(is.na(demo_age)),
    NA_real_, min(demo_age, na.rm = TRUE)), hh_age_max = ifelse(all(is.na(demo_age)), NA_real_, max(demo_age,
    na.rm = TRUE)), hh_age_diff = hh_age_max - hh_age_min, hh_n_married_like = sum(is_married_like(demo_marital) |
    fam_spouse_alive == 1, na.rm = TRUE), hh_n_sex_known = sum(!is.na(demo_sex_canonical)), hh_n_male = sum(demo_sex_canonical ==
    "male", na.rm = TRUE), hh_n_female = sum(demo_sex_canonical == "female", na.rm = TRUE), hh_two_person_spouse_like = hh_panel_members ==
    2 & hh_n_married_like == 2 & hh_age_diff < 20 & (hh_n_sex_known < 2 | (hh_n_male == 1 & hh_n_female == 1)),
    hh_single_member = hh_panel_members == 1) %>% ungroup()
panel_work <- household_member_context %>% left_join(household_counts %>% select(wave, wave_year, id_household,
    hh_n_children_counted = n_children_counted, hh_n_sons_counted = n_sons_counted, hh_n_daughters_counted = n_daughters_counted,
    hh_child_count_source = count_source), by = c("wave", "wave_year", "id_household")) %>% mutate(fam_n_children_alive_attributes = fam_n_children_alive,
    fam_n_sons_alive_attributes = fam_n_sons_alive, fam_n_daughters_alive_attributes = fam_n_daughters_alive, children_fill_stage = ifelse(!is.na(fam_n_children_alive),
        "original_attributes_nonmissing", "missing_original_attributes"), children_fill_source = ifelse(!is.na(fam_n_children_alive),
        "attributes", NA_character_), children_fill_source_wave = ifelse(!is.na(fam_n_children_alive), wave, NA_real_),
    children_sex_split_fix = "none")
same_wave_eligible <- coalesce(panel_work$hh_single_member | panel_work$hh_two_person_spouse_like, FALSE) & coalesce(panel_work$hh_child_count_source %in%
    c("kin_roster_living_sex_resolved", "no_child_roster_rows_assumed_zero"), FALSE)
fill_same_wave <- coalesce(is.na(panel_work$fam_n_children_alive) & same_wave_eligible & !is.na(panel_work$hh_n_children_counted),
    FALSE)
panel_work$fam_n_children_alive[fill_same_wave] <- panel_work$hh_n_children_counted[fill_same_wave]
panel_work$fam_n_sons_alive[fill_same_wave & is.na(panel_work$fam_n_sons_alive)] <- panel_work$hh_n_sons_counted[fill_same_wave &
    is.na(panel_work$fam_n_sons_alive)]
panel_work$fam_n_daughters_alive[fill_same_wave & is.na(panel_work$fam_n_daughters_alive)] <- panel_work$hh_n_daughters_counted[fill_same_wave &
    is.na(panel_work$fam_n_daughters_alive)]
panel_work$children_fill_stage[fill_same_wave] <- ifelse(panel_work$hh_child_count_source[fill_same_wave] ==
    "no_child_roster_rows_assumed_zero", "same_wave_roster_absent_zero", "same_wave_spouse_or_single_propagated")
panel_work$children_fill_source[fill_same_wave] <- panel_work$hh_child_count_source[fill_same_wave]
panel_work$children_fill_source_wave[fill_same_wave] <- panel_work$wave[fill_same_wave]
sex_split_fix_pre_carry <- coalesce(!is.na(panel_work$fam_n_children_alive) & !is.na(panel_work$hh_n_children_counted) &
    panel_work$hh_n_children_counted == panel_work$fam_n_children_alive & !is.na(panel_work$hh_n_sons_counted) &
    !is.na(panel_work$hh_n_daughters_counted) & panel_work$hh_n_sons_counted + panel_work$hh_n_daughters_counted ==
    panel_work$fam_n_children_alive & coalesce(panel_work$fam_n_sons_alive, 0L) + coalesce(panel_work$fam_n_daughters_alive,
    0L) != panel_work$fam_n_children_alive, FALSE)
panel_work$fam_n_sons_alive[sex_split_fix_pre_carry] <- panel_work$hh_n_sons_counted[sex_split_fix_pre_carry]
panel_work$fam_n_daughters_alive[sex_split_fix_pre_carry] <- panel_work$hh_n_daughters_counted[sex_split_fix_pre_carry]
panel_work$children_sex_split_fix[sex_split_fix_pre_carry] <- "same_wave_kin_roster_sex_split_corrected_pre_carry"
carried <- panel_work %>% arrange(id_person, wave) %>% group_by(id_person) %>% mutate(carry_pack = lapply(seq_len(n()),
    function(i) {
        nearest_source_row(waves = wave, values_children = fam_n_children_alive, values_sons = fam_n_sons_alive,
            values_daughters = fam_n_daughters_alive, target_wave = wave[i])
    }), carry_children = vapply(carry_pack, function(x) x["children"], numeric(1)), carry_sons = vapply(carry_pack,
    function(x) x["sons"], numeric(1)), carry_daughters = vapply(carry_pack, function(x) x["daughters"], numeric(1)),
    carry_source_wave = vapply(carry_pack, function(x) x["source_wave"], numeric(1))) %>% ungroup() %>% select(id_person,
    wave, carry_children, carry_sons, carry_daughters, carry_source_wave)
panel_work <- panel_work %>% left_join(carried, by = c("id_person", "wave"))
fill_carry <- is.na(panel_work$fam_n_children_alive) & !is.na(panel_work$carry_children)
panel_work$fam_n_children_alive[fill_carry] <- panel_work$carry_children[fill_carry]
panel_work$fam_n_sons_alive[fill_carry & is.na(panel_work$fam_n_sons_alive)] <- panel_work$carry_sons[fill_carry &
    is.na(panel_work$fam_n_sons_alive)]
panel_work$fam_n_daughters_alive[fill_carry & is.na(panel_work$fam_n_daughters_alive)] <- panel_work$carry_daughters[fill_carry &
    is.na(panel_work$fam_n_daughters_alive)]
panel_work$children_fill_stage[fill_carry] <- "cross_wave_person_carried"
panel_work$children_fill_source[fill_carry] <- "person_nearest_wave_nonmissing"
panel_work$children_fill_source_wave[fill_carry] <- panel_work$carry_source_wave[fill_carry]
sex_split_fix_post_carry <- coalesce(!is.na(panel_work$fam_n_children_alive) & !is.na(panel_work$hh_n_children_counted) &
    panel_work$hh_n_children_counted == panel_work$fam_n_children_alive & !is.na(panel_work$hh_n_sons_counted) &
    !is.na(panel_work$hh_n_daughters_counted) & panel_work$hh_n_sons_counted + panel_work$hh_n_daughters_counted ==
    panel_work$fam_n_children_alive & coalesce(panel_work$fam_n_sons_alive, 0L) + coalesce(panel_work$fam_n_daughters_alive,
    0L) != panel_work$fam_n_children_alive, FALSE)
panel_work$fam_n_sons_alive[sex_split_fix_post_carry] <- panel_work$hh_n_sons_counted[sex_split_fix_post_carry]
panel_work$fam_n_daughters_alive[sex_split_fix_post_carry] <- panel_work$hh_n_daughters_counted[sex_split_fix_post_carry]
panel_work$children_sex_split_fix[sex_split_fix_post_carry] <- "same_wave_kin_roster_sex_split_corrected_post_carry"
unresolved_sex_split <- coalesce(!is.na(panel_work$fam_n_children_alive) & coalesce(panel_work$fam_n_sons_alive,
    0L) + coalesce(panel_work$fam_n_daughters_alive, 0L) != panel_work$fam_n_children_alive, FALSE)
panel_work$fam_n_children_alive[unresolved_sex_split] <- NA_real_
panel_work$fam_n_sons_alive[unresolved_sex_split] <- NA_real_
panel_work$fam_n_daughters_alive[unresolved_sex_split] <- NA_real_
panel_work$children_fill_stage[unresolved_sex_split] <- "missing_unresolved_child_sex_split"
panel_work$children_fill_source[unresolved_sex_split] <- "unresolved_child_sex"
panel_work$children_fill_source_wave[unresolved_sex_split] <- NA_real_
panel_work$children_sex_split_fix[unresolved_sex_split] <- "set_counts_na_due_unresolved_child_sex"
panel_children <- panel_work %>% mutate(fam_n_children_alive = ifelse(!is.na(fam_n_children_alive), as.integer(fam_n_children_alive),
    NA_integer_), fam_n_sons_alive = ifelse(!is.na(fam_n_sons_alive), as.integer(fam_n_sons_alive), NA_integer_),
    fam_n_daughters_alive = ifelse(!is.na(fam_n_daughters_alive), as.integer(fam_n_daughters_alive), NA_integer_),
    fam_childless = case_when(is.na(fam_n_children_alive) ~ NA_real_, fam_n_children_alive == 0 ~ 1, TRUE ~ 0),
    fam_only_child_parent = case_when(is.na(fam_n_children_alive) ~ NA_real_, fam_n_children_alive == 1 ~ 1,
        TRUE ~ 0)) %>% select(-any_of(c("hh_age_min", "hh_age_max", "hh_n_married_like", "hh_n_sex_known", "hh_n_male",
    "hh_n_female", "carry_pack", "carry_children", "carry_sons", "carry_daughters", "carry_source_wave")))
panel_children
}
panel_children<-derive_counts(panel,kin_raw)
arrow::write_parquet(panel_children,file.path(processed_dir,"charls_panel_long_children.parquet"))

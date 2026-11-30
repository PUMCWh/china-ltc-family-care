# Purpose: Assemble follow-up records aligned to the roster interview year.
# Inputs: Official follow-up archives, historical demographics and calendar conversion table.
# Outputs: An in-memory respondent file. Extract data only in private temporary storage.
# Manuscript: Follow-up baseline, Figure 3 and Appendix Tables S26-S32.
survey_record_read <- function(f,vars) as.data.frame(haven::read_dta(f,col_select=tidyselect::all_of(vars))) 
h_lunar_lookup <- function() {
    f <- cfg$lunar_calendar
    b <- readBin(f, "raw", n = file.info(f)$size)
    sig <- as.raw(c(77, 65, 84, 0, 83))
    off <- which(b == sig[1])
    off <- off[vapply(off, function(i) identical(b[i + (0:4)], sig), logical(1))]
    stopifnot(length(off) == 2L)
    con <- rawConnection(b, "rb")
    on.exit(close(con))
    seek(con, off[1] + 4L)
    dim <- readBin(con, integer(), n = 2, size = 4, endian = "little")
    stopifnot(identical(dim, c(49949L, 2L)))
    mat <- matrix(readBin(con, "raw", n = 12 * prod(dim)), nrow = 12L)
    stopifnot(all(mat[1, ] == as.raw(8)), all(mat[2:4, ] == as.raw(0)))
    z <- vapply(seq_len(ncol(mat)), function(i) rawToChar(mat[5:12, i]), character(1))
    m <- matrix(z, ncol = 2L, byrow = TRUE)
    stopifnot(all(grepl("^[0-9]{8}$", m)), !anyDuplicated(m[, 2]), m[1, 2] == "19000101", m[1, 1] == "19000131")
    setNames(m[, 1], m[, 2])
} 
h_completed_age <- function(iy, im, by, bm) {
    m <- ifelse(is.na(bm), 6, bm)
    floor(((iy - by) * 12 + im - m)/12)
} 
followup_roster_birth <- function(a, new) {
    take <- a$ba004 %in% 1L & a$ba005 %in% 1L
    yy <- ifelse(take, a$ba004_1, a$ba006_1)
    mm <- ifelse(take, a$ba004_2, a$ba006_2)
    dd <- ifelse(take, a$ba004_3, a$ba006_3)
    ok <- new & survey_record_flag(yy >= 1850 & yy < a$iyear & yy == floor(yy))
    yy[!ok] <- NA_real_
    bm_ok <- mm %in% 1:12
    dd[!dd %in% 1:31] <- NA_real_
    mm[!bm_ok] <- NA_real_
    field <- ifelse(take, "W6_ID_confirmed", "W6_reported")
    l <- which(a$ba007 %in% 2 & ok)
    calendar_unresolved <- rep(FALSE, nrow(a))
    if (length(l)) {
        k <- sprintf("%04d%02d%02d", as.integer(yy[l]), as.integer(ifelse(is.na(mm[l]), 6, mm[l])), as.integer(ifelse(is.na(dd[l]), 
            15, dd[l])))
        b <- unname(h_lunar_lookup()[k])
        calendar_unresolved[l] <- is.na(b)
        yy[l] <- as.integer(substr(b, 1, 4))
        mm[l] <- ifelse(bm_ok[l], as.integer(substr(b, 5, 6)), NA)
        field[l] <- paste0(field[l], "_lunar_to_solar")
    }
    ii <- which(new & !calendar_unresolved & is.na(yy) & a$zrbirthyear >= 1850 & a$zrbirthyear < a$iyear)
    yy[ii] <- a$zrbirthyear[ii]
    mm[ii] <- NA_real_
    field[ii] <- "W6_prefill_last_resort"
    field[is.na(yy)] <- "missing"
    mm[is.na(yy)] <- NA_real_
    list(y = yy, m = mm, source = field, calendar_unresolved = calendar_unresolved)
} 
followup_roster_child <- function(f) {
    v <- names(haven::read_dta(f, n_max = 0))
    ac <- grep("^xchildalive_[0-9]+_$", v, value = TRUE)
    gc <- sub("alive", "gender", ac, fixed = TRUE)
    stopifnot(length(ac) > 0L, all(gc %in% v))
    q <- survey_record_read(f, c("householdID", "xchildalivenum", ac, gc))
    stopifnot(!anyDuplicated(q$householdID))
    a <- as.matrix(q[ac])
    g <- as.matrix(q[gc])
    stopifnot(all(is.na(a) | a == 1 | a == 2), all(is.na(g) | g == 1 | g == 2))
    n <- rowSums(a == 1, na.rm = TRUE)
    s <- rowSums(a == 1 & g == 1, na.rm = TRUE)
    d <- rowSums(a == 1 & g == 2, na.rm = TRUE)
    ok <- survey_record_flag(q$xchildalivenum == n) & n == s + d
    data.frame(hh = q$householdID, children = ifelse(ok, n, NA), sons = ifelse(ok, s, NA), daughters = ifelse(ok, 
        d, NA), known = ok)
} 
health_wave_health <- function(f, w6) {
    helped <- sprintf("db%03d", c(seq(2L, 10L, 2L), seq(13L, 23L, 2L)))
    difficult <- sprintf("db%03d", c(seq(1L, 11L, 2L), seq(12L, 22L, 2L)))
    named <- paste0("db024_s", 1:11)
    v <- names(haven::read_dta(f, n_max = 0))
    add <- grep("^db026_s[0-9]+$", v, value = TRUE)
    stopifnot(length(add) > 0L)
    allv <- c("ID", "householdID", difficult, helped, named, add, if (w6) c("db053", "proxy", "dproxy") else "db045")
    q <- survey_record_read(f, allv)
    stopifnot(!anyDuplicated(q$ID))
    a <- as.matrix(q[difficult])
    h <- as.matrix(q[helped])
    g <- as.matrix(q[named])
    stopifnot(all(is.na(a) | a %in% 1:4), all(is.na(h) | h %in% 1:2))
    for (i in seq_len(ncol(g))) stopifnot(all(is.na(g[, i]) | g[, i] %in% c(0, i)))
    a5 <- a[, 1:5]
    h5 <- h[, 1:5]
    y <- rowSums(a[, 1:6] >= 3, na.rm = TRUE)
    strict <- ifelse(rowSums(!is.na(a[, 1:6])) > 0, y > 0, NA)
    ob <- rowSums(a >= 2, na.rm = TRUE) > 0L
    A1 <- rowSums(h5 == 1, na.rm = TRUE) > 0L
    C <- a[, 6] %in% 2:4
    N <- rowSums(g[, -c(1, 3)] > 0, na.rm = TRUE) > 0L
    H11 <- rowSums(h == 1, na.rm = TRUE) > 0L
    HW <- if (w6) 
        q$db053 %in% 1L
    else rep(FALSE, nrow(q))
    sp <- g[, 1] %in% 1L
    ch <- g[, 3] %in% 3L | rowSums(as.matrix(q[add]) != 0, na.rm = TRUE) > 0L
    code <- as.integer(sp) + 2L * ch
    D1 <- !A1 & rowSums(is.na(h5) & !is.na(a5) & a5 >= 2) > 0L
    data.frame(ID = q$ID, householdID = q$householdID, strict_raw = strict, observed = ob, severity_raw = ifelse(is.na(strict), 
        NA_real_, y), H11 = H11, HW = HW, A1 = A1, C = C, N = N, named = code, U = code * H11, L = code * 
        (H11 & !N), M2a = code * (A1 | C | D1), M2b = code * (A1 & !N), missing_difficulty = rowSums(is.na(a[, 
        1:6])) > 0, help_after_no_difficulty = rowSums(h5 == 1 & a5 == 1, na.rm = TRUE) > 0, DB024_any_blank = rowSums(is.na(g)) > 
        0, DB024_entirely_blank = rowSums(is.na(g)) == 11L, dproxy = if (w6) 
        as.numeric(q$dproxy)
    else NA_real_, proxy = if (w6) 
        as.numeric(q$proxy)
    else as.numeric(q$db045))
} 
read_followup <- function(){
w_ys <- 2021:2023
w_dir<-tempfile("followup_",tmpdir=cfg$private_work_dir);dir.create(w_dir)
f<-lapply(setNames(w_ys,w_ys),function(y){
 file<-cfg$demographics[[as.character(y)]]
 ent<-unzip(file,list=TRUE)$Name
 ent<-ent[endsWith(ent,".dta")]
 stopifnot(length(ent)==if(y==2023L)15L else 13L,all(grepl(paste0("^CHARLS-W6-",y,"/[A-Za-z_]+[.]dta$"),ent)))
 pp<-unzip(file,files=ent,exdir=w_dir)
 setNames(pp,tools::file_path_sans_ext(basename(pp)))
})
survey_record_files <- function(y,nm) file.path(dirname(cfg$demographics[[as.character(y)]]),nm)
v<-c("id_person","wave_year","demo_sex_canonical","id_integrity_flag","demo_birth_year_canonical","demo_birth_month","analysis_weight","analysis_psu","demo_age")
p<-as.data.frame(arrow::read_parquet(cfg$historical_panel,col_select=tidyselect::all_of(v))) 
frame <- h_frame_for(p) 
stopifnot(length(frame) == 449L) 
s <- survey_record_read(f[["2023"]][["Sample_Infor"]], c("ID", "householdID", "communityID", "res_wave", "crosssection", 
    "died", "iyear", "imonth", "versionID")) 
wt <- survey_record_read(f[["2023"]][["Weights"]], c("ID", "INDV_weight_ad2", "versionID")) 
stopifnot(nrow(s) == 19037L, !anyDuplicated(s$ID), !anyDuplicated(wt$ID), nrow(wt) == 16377L) 
for (v in c("res_wave", "iyear", "imonth", "crosssection", "died")) s[[v]] <- as.integer(s[[v]]) 
stopifnot(all(s$res_wave %in% w_ys), all(s$res_wave == s$iyear), all(s$imonth %in% 1:12)) 
s$w <- as.numeric(wt$INDV_weight_ad2[match(s$ID, wt$ID)]) 
s$source_year <- as.integer(s$res_wave) 
dvars <- c("ID", "householdID", "communityID", "ba001", "ba002", "ba004", "ba004_1", "ba004_2", "ba004_3", 
    "ba005", "ba006_1", "ba006_2", "ba006_3", "ba007", "bd001", "bd002", "xrgender", "xrage", "zrgender", 
    "zrbirthyear", "versionID") 
adl <- sprintf("db%03d", seq(1, 11, 2)) 
help <- sprintf("db%03d", seq(2, 10, 2)) 
zvars <- c("ID", "householdID", "communityID", adl, help, "db052", "db053", "dproxy", "proxy", paste0("db024_s", 
    1:11), paste0("db025_s", 1:4), "versionID") 
dm <- hl <- kids <- seen <- list() 
files <- list() 
absent <- list() 
read_year <- function(path0, vars, y, core) {
    v <- names(haven::read_dta(path0, n_max = 0))
    stopifnot(all(core %in% v))
    m <- setdiff(vars, v)
    if (length(m)) 
        absent[[length(absent) + 1L]] <<- data.frame(source_year = y, module = basename(path0), field = m)
    t <- survey_record_read(path0, intersect(vars, v))
    for (k in m) t[[k]] <- NA_real_
    for (k in setdiff(vars, c("ID", "householdID", "communityID", "versionID"))) t[[k]] <- as.numeric(t[[k]])
    t[vars]
} 
for (y in w_ys) {
    g <- f[[as.character(y)]]
    r <- read_year(g[["Demographics"]], dvars, y, c("ID", "householdID", "communityID", "xrgender", "xrage"))
    h <- read_year(g[["Health_Status_and_Functioning"]], zvars, y, c("ID", "householdID", adl, "db053", "db024_s1", 
        "db024_s3"))
    stopifnot(!anyDuplicated(r$ID), !anyDuplicated(h$ID))
    dm[[as.character(y)]] <- transform(r, source_year = y)
    hl[[as.character(y)]] <- transform(h, source_year = y)
    kids[[as.character(y)]] <- transform(followup_roster_child(g[["Family_Information"]]), source_year = y)
    a <- lapply(g[!names(g) %in% c("Sample_Infor", "Weights")], function(path0) {
        cols <- names(haven::read_dta(path0, n_max = 0))
        if (!"ID" %in% cols) 
            return(NULL)
        t <- survey_record_read(path0, intersect(c("ID", "communityID"), cols))
        if (!"communityID" %in% names(t)) 
            t$communityID <- NA_character_
        t
    })
    seen[[as.character(y)]] <- transform(unique(do.call(rbind, a)), source_year = y)
    files[[as.character(y)]] <- data.frame(source_year = y, zip = sprintf("CHARLS-W6-%d.zip", y), modules = length(g), 
        demo_n = nrow(r), health_n = nrow(h), demo_version = paste(unique(r$versionID), collapse = ";"), 
        health_version = paste(unique(h$versionID), collapse = ";"))
} 
r <- do.call(rbind, dm) 
h <- do.call(rbind, hl) 
ch <- do.call(rbind, kids) 
allr <- do.call(rbind, seen) 
key <- key_check_key(s$ID, s$source_year) 
jj <- match(key, key_check_key(r$ID, r$source_year)) 
kk <- match(key, key_check_key(h$ID, h$source_year)) 
stopifnot(sum(!is.na(jj)) == 18133L) 
t <- r[jj, ] 
s$demog_present <- !is.na(jj) 
s$health_present <- !is.na(kk) 
old <- match(s$ID, p$id_person) 
in_panel <- !is.na(old) 
pp <- split(seq_len(nrow(p)), p$id_person) 
get <- function(v) {
    x <- p[[v]]
    z <- lapply(pp, function(i) unique(x[i][!is.na(x[i])]))
    z[s$ID]
} 
gender <- get("demo_sex_canonical") 
flags <- lapply(get("id_integrity_flag"), function(x) unique(x == 2L)) 
first <- function(x, numeric = TRUE) vapply(x, function(z) if (length(z) == 1L) z else if (numeric) NA_real_ else NA_character_, 
    if (numeric) numeric(1) else character(1)) 
unique_gender <- first(gender, FALSE) 
unique_flag <- vapply(flags, function(x) if (length(x) == 1L) x else NA, logical(1)) 
s$panel_sex_conflict <- in_panel & lengths(gender) > 1L 
s$panel_flag_conflict <- in_panel & lengths(flags) > 1L 
b <- followup_roster_birth(cbind(t, iyear = s$iyear), !in_panel) 
s$birth_year <- ifelse(in_panel, first(get("demo_birth_year_canonical")), b$y) 
s$birth_month <- ifelse(in_panel, first(get("demo_birth_month")), b$m) 
s$birth_source <- ifelse(in_panel, ifelse(is.na(s$birth_year), "panel_missing", "panel"), b$source) 
s$age <- h_completed_age(s$iyear, s$imonth, s$birth_year, s$birth_month) 
published <- ifelse(t$xrgender %in% 1L, "male", ifelse(t$xrgender %in% 2L, "female", NA_character_)) 
s$sex <- ifelse(in_panel, unique_gender, published) 
s$panel_flag2 <- ifelse(in_panel, unique_flag, FALSE) 
cp <- allr[!is.na(allr$communityID) & nzchar(allr$communityID), ] 
cp <- cp[order(cp$source_year), ] 
first_year <- cp$source_year[match(cp$ID, cp$ID)] 
c0 <- split(cp$communityID[first_year == cp$source_year], cp$ID[first_year == cp$source_year]) 
cp0 <- lapply(c0, unique)[s$ID] 
s$psu_new_conflict <- !in_panel & lengths(cp0) > 1L 
s$psu <- ifelse(in_panel, first(get("analysis_psu"), FALSE), first(cp0, FALSE)) 
s$cid <- match(s$psu, frame) 
m <- h[kk, ] 
mat <- as.matrix(m[adl]) 
mat[!is.na(mat) & (mat < 1 | mat > 4)] <- NA_real_ 
s$strict <- ifelse(rowSums(!is.na(mat)) > 0, rowSums(mat >= 3, na.rm = TRUE) > 0, NA) 
s[adl] <- mat 
s$marital <- as.numeric(t$bd001) 
s$partner <- ifelse(s$marital %in% 1:6, as.integer(s$marital %in% 1:3), NA) 
s$urban <- NA_real_ 
for (y in c(2013L, 2011L)) {
    z <- survey_record_read(survey_record_files(y, if (y == 2011L) 
        "psu.dta"
    else "PSU.dta"), c("communityID", "urban_nbs"))
    x <- as.numeric(z$urban_nbs[match(t$communityID, z$communityID)])
    s$urban[x %in% 0:1] <- x[x %in% 0:1]
} 
latest <- p[order(p$wave_year, decreasing = TRUE), ] 
latest <- latest[!duplicated(latest$id_person), ] 
k <- match(s$ID, latest$id_person) 
conflict <- s$panel_sex_conflict | s$panel_flag_conflict 
s$sex[conflict] <- latest$demo_sex_canonical[k[conflict]] 
s$panel_flag2[conflict] <- latest$id_integrity_flag[k[conflict]] == 2 
s$female <- ifelse(s$sex %in% c("female", "male"), as.integer(s$sex == "female"), NA_integer_) 
base <- s$crosssection %in% 1L & !s$died %in% 1L & survey_record_positive(s$w) 
age50 <- base & survey_record_flag(s$age >= 50) 
sx <- s$sex %in% c("female", "male") 
flag <- s$panel_flag2 %in% FALSE 
s$eligible50 <- age50 & sx & flag & !is.na(s$cid) 
s$eligible65 <- s$eligible50 & survey_record_flag(s$age >= 65) 
s$hh<-s$householdID
s$w6<-1L
s$age10<-(s$age-75)/10
he<-do.call(rbind,lapply(w_ys,function(y)transform(health_wave_health(f[[as.character(y)]][["Health_Status_and_Functioning"]],TRUE),source_year=y)))
j<-match(key_check_key(s$ID,s$source_year),key_check_key(he$ID,he$source_year))
stopifnot(identical(as.logical(s$strict),as.logical(he$strict_raw[j])))
for(n in c("U","L","observed","severity_raw","H11","A1","C","N","M2a","M2b"))s[[n]]<-he[[n]][j]
hh <- key_check_key(s$hh, s$source_year) 
j <- which(s$demog_present & !s$died %in% 1L) 
hk <- split(j, hh[j]) 
safe <- vapply(hk, function(i) length(i) == 1L || (length(i) == 2L && all(s$partner[i] %in% 1L) && !anyNA(s$age[i]) && 
    diff(range(s$age[i])) < 20 && (anyNA(s$sex[i]) || length(unique(s$sex[i])) == 2L)), logical(1)) 
m <- match(hh, key_check_key(ch$hh, ch$source_year)) 
ok <- unname(safe[hh]) %in% TRUE & ch$known[m] %in% TRUE 
s$nchildren <- ifelse(ok, ch$children[m], NA) 
s$nsons <- ifelse(ok, ch$sons[m], NA) 
s$ndaughters <- ifelse(ok, ch$daughters[m], NA) 
attr(s,"modules")<-f
s
}

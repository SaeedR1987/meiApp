# Generate dummy test datasets for the CBS and RHS mortality XLSForms.
#
# Output (Kobo "XML values" xlsx export layout, no group prefixes):
#   inst/resources/CBS_Mortality_Dummy_Data_v1.0.xlsx
#     sheets: survey, preg_rpt, death_rpt, mig_rpt
#   inst/resources/RHS_Mortality_Dummy_Data_v1.0.xlsx
#     sheets: survey, ppl_rpt, preg_rpt, death_rpt, mig_rpt
#
# Every value respects the forms' choice lists, constraints, required flags and
# relevant logic. Repeat sheets link to the survey sheet through
# _submission__id (= survey$_id) and _parent_index (= survey$_index), as in a
# Kobo export. The 999 / ND / "Don't know" codes appear at low rates so the
# cleaning steps have something to recode.
#
# Run from the package root:  source("data-raw/make_dummy_mortality_data.R")

library(writexl)

set.seed(20261210)

out_dir <- file.path("inst", "resources")

# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

pick <- function(x, n = 1, p = NULL) {
  if (length(x) == 1) return(rep(x, n))
  sample(x, n, replace = TRUE, prob = p)
}

rdate <- function(lo, hi) {
  lo <- as.Date(lo); hi <- as.Date(hi)
  if (hi <= lo) return(lo)
  lo + sample.int(as.integer(hi - lo) + 1L, 1) - 1L
}

fmt_date <- function(d) format(as.Date(d), "%Y-%m-%d")

uuid <- function() {
  h <- function(n) paste(sample(c(0:9, letters[1:6]), n, TRUE), collapse = "")
  paste0(h(8), "-", h(4), "-4", h(3), "-", pick(c("8", "9", "a", "b")), h(3),
         "-", h(12))
}

# Kobo-style start/end/submission timestamps for an interview on date d
kobo_times <- function(d) {
  t0 <- as.POSIXct(paste(fmt_date(d), "00:00:00"), tz = "UTC") +
    sample(7:16, 1) * 3600 + sample(0:3599, 1)
  dur <- sample(8:45, 1) * 60 + sample(0:59, 1)
  t1 <- t0 + dur
  sub <- t1 + sample(60:(6 * 3600), 1) - 3 * 3600     # device is UTC+3
  list(start = paste0(format(t0, "%Y-%m-%dT%H:%M:%S"), ".000+03:00"),
       end   = paste0(format(t1, "%Y-%m-%dT%H:%M:%S"), ".000+03:00"),
       sub   = format(sub, "%Y-%m-%dT%H:%M:%S"))
}

# Age in (years, months) following the form rule: years = 0 -> months 0-59;
# otherwise years 5-109; 999 = don't know.
# u5_p: probability of being under 5. adult_ages / adult_p: distribution 5+.
gen_age <- function(u5_p, infant_p = 0.4, dk_p = 0.015,
                    adult_ages = 5:95, adult_p = NULL) {
  if (runif(1) < dk_p) return(c(y = 999, m = NA))
  if (runif(1) < u5_p) {
    m <- if (runif(1) < infant_p) sample(0:11, 1) else sample(12:59, 1)
    if (runif(1) < dk_p) m <- 999
    return(c(y = 0, m = m))
  }
  c(y = pick(adult_ages, 1, adult_p), m = NA)
}

# Weights favouring a young population for 5+ ages
pop_w   <- function(a) exp(-a / 22)
death_w <- function(a) 0.4 + exp((a - 60) / 12)          # skewed to the elderly

# Free-text pools
txt_death_other <- c("Snake bite", "Burns", "Measles", "Drowning", "Epilepsy",
                     "Tetanus")
txt_move_other  <- c("Marriage", "Medical treatment", "Family reunification",
                     "Looking for pasture", "Funeral")
txt_death_cmt   <- c("Fever for 3 days before death",
                     "Died on the way to the health center",
                     "Sick for several weeks", "Sudden death at night",
                     "Was treated at home with traditional medicine")
txt_mig_cmt     <- c("Went to stay with relatives", "Seasonal work in town",
                     "Came back after the rains", "Fled insecurity")
txt_open        <- c("Water point is far from the village",
                     "Many children are sick with fever",
                     "No health worker has visited this month",
                     "Food prices have increased")
txt_notes       <- c("Respondent was the household head",
                     "Interview interrupted, completed later",
                     "Neighbour helped with dates of events")
maybe <- function(pool, p) if (runif(1) < p) pick(pool) else NA_character_

# Choice lists (names, as exported with XML values)
ch <- list(
  zone       = c("Zone_1", "Zone_2", "Zone_3"),
  village    = c("Village_A", "Village_B", "Village_C"),
  sex        = c("Male", "Female", "ND"),
  yes_no_dk  = c(1, 0, 999),
  mig_type   = c("Arrival", "Departure", "Both"),
  move_reas  = c("Visit", "Work", "Displaced", "Move", "Separation_Divorce",
                 "Return", "Study", "Kidnap_Disappear", "Other", "ND"),
  preg       = c("Birth", "Ongoing", "Loss", "Stillborn", "Abortion", "ND"),
  cause      = c("Malaria", "Diarrhea", "Vomiting", "Respiratory_Infection",
                 "Malnutrition", "Violence", "During_Pregnancy",
                 "During_Birth", "After_Birth", "Trauma_Accident", "Old_Age",
                 "Hypertension", "Diabetes", "Hernia", "Unknown", "Other",
                 "ND"),
  place      = c("Health_Center", "Hospital", "Home", "In_Transit", "Other",
                 "Unknown"),
  care_place = c("Health_Center", "Hospital", "Home", "Traditional", "Other"),
  care_no    = c("No_Money", "No_Permission", "No_Time", "Distance",
                 "Not_Necessary", "Other", "Unknown")
)
p_sex      <- c(0.49, 0.49, 0.02)
p_preg     <- c(0.55, 0.25, 0.07, 0.04, 0.06, 0.03)
p_mig_type <- c(0.45, 0.40, 0.15)
p_move     <- c(0.15, 0.16, 0.22, 0.12, 0.06, 0.12, 0.05, 0.03, 0.05, 0.04)
p_cause    <- c(0.18, 0.13, 0.04, 0.12, 0.08, 0.05, 0.02, 0.02, 0.04, 0.06,
                0.10, 0.03, 0.02, 0.02, 0.05, 0.05, 0.02)
p_place    <- c(0.20, 0.12, 0.55, 0.06, 0.03, 0.04)
p_care_pl  <- c(0.40, 0.20, 0.10, 0.25, 0.05)
p_care_no  <- c(0.28, 0.08, 0.08, 0.28, 0.12, 0.06, 0.10)
p_birth_pl <- c(0.34, 0.15, 0.43, 0.03, 0.02, 0.03)

# ---------------------------------------------------------------------------
# Repeat-record generators (shared by both forms)
# lo = earliest allowed event date, hi = interview date (today() in the form)
# ---------------------------------------------------------------------------

gen_preg <- function(lo, hi) {
  stat <- pick(ch$preg, 1, p_preg)
  age  <- if (runif(1) < 0.02) 999 else
    pick(14:45, 1, dnorm(14:45, 26, 7))
  birth <- stat == "Birth"
  list(
    preg_age_y  = age,
    preg_stat   = stat,
    preg_date   = if (stat != "Ongoing") fmt_date(rdate(lo, hi)) else NA,
    birth_sex   = if (birth) pick(ch$sex, 1, p_sex) else NA,
    birth_place = if (birth) pick(ch$place, 1, p_birth_pl) else NA
  )
}

gen_death <- function(lo, hi) {
  a   <- gen_age(u5_p = 0.35, infant_p = 0.55, adult_ages = 5:100,
                 adult_p = death_w(5:100))
  sex <- pick(ch$sex, 1, p_sex)
  y   <- unname(a["y"])
  cause <- if (y == 0) {
    pick(c("Malaria", "Diarrhea", "Respiratory_Infection", "Malnutrition",
           "After_Birth", "During_Birth", "Vomiting", "Unknown", "Other",
           "ND"), 1, c(.24, .20, .18, .14, .09, .04, .03, .05, .02, .01))
  } else if (sex == "Female" && y > 13 && y < 50 && runif(1) < 0.15) {
    pick(c("During_Pregnancy", "During_Birth", "After_Birth"))
  } else {
    p <- p_cause
    names(p) <- ch$cause
    if (y < 50) p[c("Old_Age", "Hypertension", "Diabetes")] <- 0.005
    if (y < 13 || y == 999 || sex != "Female")
      p[c("During_Pregnancy", "During_Birth", "After_Birth")] <- 0
    pick(ch$cause, 1, p)
  }
  care <- pick(ch$yes_no_dk, 1, c(0.55, 0.40, 0.05))
  list(
    death_age_y      = y,
    death_age_m      = if (y == 0) unname(a["m"]) else NA,
    death_sex        = sex,
    death_date       = fmt_date(rdate(lo, hi)),
    death_cause      = cause,
    death_other      = if (cause == "Other") pick(txt_death_other) else NA,
    death_place      = pick(ch$place, 1, p_place),
    death_care       = care,
    death_care_where = if (care == 1) pick(ch$care_place, 1, p_care_pl) else NA,
    death_care_no    = if (care == 0) pick(ch$care_no, 1, p_care_no) else NA,
    death_preg       = if (sex == "Female" && y > 13 && y < 60) {
      if (cause %in% c("During_Pregnancy", "During_Birth", "After_Birth")) 1
      else pick(ch$yes_no_dk, 1, c(0.12, 0.80, 0.08))
    } else NA,
    death_comment    = maybe(txt_death_cmt, 0.25)
  )
}

gen_mig <- function(lo, hi) {
  a    <- gen_age(u5_p = 0.15, adult_ages = 5:80, adult_p = pop_w(5:80))
  y    <- unname(a["y"])
  type <- pick(ch$mig_type, 1, p_mig_type)
  arr  <- type %in% c("Arrival", "Both")
  dep  <- type %in% c("Departure", "Both")
  d1 <- rdate(lo, hi); d2 <- rdate(lo, hi)
  if (type == "Both" && d1 == d2) d2 <- min(as.Date(hi), d1 + 15)
  ar <- if (arr) pick(ch$move_reas, 1, p_move) else NA
  dr <- if (dep) pick(ch$move_reas, 1, p_move) else NA
  list(
    mig_age_y         = y,
    mig_age_m         = if (y == 0) unname(a["m"]) else NA,
    mig_sex           = pick(ch$sex, 1, p_sex),
    mig_type          = type,
    arrive_date       = if (arr) fmt_date(d1) else NA,
    arrive_reas       = ar,
    arrive_reas_other = if (arr && ar == "Other") pick(txt_move_other) else NA,
    depart_date       = if (dep) fmt_date(d2) else NA,
    depart_reas       = dr,
    depart_reas_other = if (dep && dr == "Other") pick(txt_move_other) else NA,
    mig_comment       = maybe(txt_mig_cmt, 0.2)
  )
}

gen_person <- function(head = FALSE) {
  a <- if (head) c(y = sample(20:70, 1), m = NA) else
    gen_age(u5_p = 0.19, infant_p = 0.22, adult_ages = 5:95,
            adult_p = pop_w(5:95))
  y <- unname(a["y"])
  list(age_y = y,
       age_m = if (y == 0) unname(a["m"]) else NA,
       sex   = pick(ch$sex, 1, c(0.495, 0.495, 0.01)))
}

# ---------------------------------------------------------------------------
# Kobo framing
# ---------------------------------------------------------------------------

bind <- function(rows, cols) {
  if (length(rows) == 0) {
    df <- as.data.frame(setNames(replicate(length(cols), logical(0),
                                           simplify = FALSE), cols))
    return(df)
  }
  df <- do.call(rbind, lapply(rows, function(r) {
    r <- setNames(lapply(cols, function(cn) {
      v <- r[[cn]]
      if (is.null(v) || length(v) == 0) NA else v
    }), cols)
    as.data.frame(r, stringsAsFactors = FALSE, check.names = FALSE)
  }))
  rownames(df) <- NULL
  df
}

repeat_meta <- function(sub, idx, parent_index, table) {
  list(`_index` = idx,
       `_parent_table_name` = table,
       `_parent_index` = parent_index,
       `_submission__id` = sub$`_id`,
       `_submission__uuid` = sub$`_uuid`,
       `_submission__submission_time` = sub$`_submission_time`,
       `_submission__validation_status` = NA,
       `_submission__notes` = NA,
       `_submission__status` = "submitted_via_web",
       `_submission__submitted_by` = NA,
       `_submission___version__` = sub$`__version__`,
       `_submission__tags` = NA)
}
meta_cols_rpt <- names(repeat_meta(list(), 1, 1, "x"))

survey_meta <- function(id, index, version, sub_time) {
  list(`_id` = id, `_uuid` = uuid(), `_submission_time` = sub_time,
       `_validation_status` = NA, `_notes` = NA,
       `_status` = "submitted_via_web", `_submitted_by` = NA,
       `__version__` = version, `_tags` = NA, `_index` = index)
}
meta_cols_svy <- names(survey_meta(1, 1, "v", "t"))

cols_preg  <- c("preg_age_y", "preg_stat", "preg_date", "birth_sex",
                "birth_place")
cols_death <- c("death_age_y", "death_age_m", "death_sex", "death_date",
                "death_cause", "death_other", "death_place", "death_care",
                "death_care_where", "death_care_no", "death_preg",
                "death_comment")
cols_mig   <- c("mig_age_y", "mig_age_m", "mig_sex", "mig_type",
                "arrive_date", "arrive_reas", "arrive_reas_other",
                "depart_date", "depart_reas", "depart_reas_other",
                "mig_comment")
cols_ppl   <- c("age_y", "age_m", "sex")

dev_ids <- paste0("collect:", replicate(8, paste(sample(c(LETTERS, 0:9), 16,
                                                        TRUE), collapse = "")))
enums   <- c("AB", "MK", "FS", "OD", "HY", "TN", "RA", "JL")

# ---------------------------------------------------------------------------
# CBS: community notifications, 2025-01-01 to today
# ---------------------------------------------------------------------------

make_cbs <- function(n_sub = 160, lo = "2025-01-01", hi = "2026-12-10") {
  version <- "vCbsDummy2026"
  ids  <- sort(sample(600000000:609999999, n_sub))
  subd <- sort(as.Date(lo) + 7 + sort(sample.int(
    as.integer(as.Date(hi) - as.Date(lo)) - 6, n_sub, replace = TRUE)))
  # villages report from a fixed zone
  vil_zone <- c(Village_A = "Zone_1", Village_B = "Zone_2", Village_C = "Zone_3")

  svy <- list(); pr <- list(); dr <- list(); mr <- list()
  for (i in seq_len(n_sub)) {
    d   <- subd[i]
    tm  <- kobo_times(d)
    vil <- pick(ch$village)
    meta <- survey_meta(ids[i], i, version, tm$sub)
    # events in the reporting window before this notification
    e_lo <- max(as.Date(lo), d - 30)
    n_p <- pick(0:3, 1, c(.45, .35, .15, .05))
    n_d <- pick(0:3, 1, c(.40, .40, .15, .05))
    n_m <- pick(0:4, 1, c(.40, .30, .17, .09, .04))
    # at least one event per notification
    if (n_p + n_d + n_m == 0) n_d <- 1

    for (k in seq_len(n_p)) pr[[length(pr) + 1]] <- c(
      gen_preg(e_lo, d), repeat_meta(meta, length(pr) + 1, i, "survey"))
    for (k in seq_len(n_d)) dr[[length(dr) + 1]] <- c(
      gen_death(e_lo, d), repeat_meta(meta, length(dr) + 1, i, "survey"))
    for (k in seq_len(n_m)) mr[[length(mr) + 1]] <- c(
      gen_mig(e_lo, d), repeat_meta(meta, length(mr) + 1, i, "survey"))

    svy[[i]] <- c(list(
      deviceid = pick(dev_ids[1:4]), start = tm$start, end = tm$end,
      today = fmt_date(d), zone = unname(vil_zone[vil]), village = vil,
      enum = pick(enums[1:4]),
      preg_nb = n_p, death_nb = n_d, mig_nb = n_m,
      open_question = maybe(txt_open, 0.1), notes = maybe(txt_notes, 0.1)),
      meta)
  }
  svy_cols <- c("start", "end", "today", "deviceid", "zone", "village", "enum",
                "preg_nb", "death_nb", "mig_nb", "open_question", "notes",
                meta_cols_svy)
  list(survey    = bind(svy, svy_cols),
       preg_rpt  = bind(pr, c(cols_preg, meta_cols_rpt)),
       death_rpt = bind(dr, c(cols_death, meta_cols_rpt)),
       mig_rpt   = bind(mr, c(cols_mig, meta_cols_rpt)))
}

# ---------------------------------------------------------------------------
# RHS: cluster household survey, recall period 2024-12-01 to interview date
# ---------------------------------------------------------------------------

make_rhs <- function(n_clusters = 30, hh_per_cluster = 12,
                     lo = "2024-12-01", fieldwork = c("2026-11-16",
                                                      "2026-12-05")) {
  version <- "vRhsDummy2026"
  days <- seq(as.Date(fieldwork[1]), as.Date(fieldwork[2]), by = "day")
  cl_zone <- rep(ch$zone, length.out = n_clusters)
  cl_vil  <- rep(ch$village, length.out = n_clusters)
  cl_day  <- sort(sample(days, n_clusters, replace = TRUE))
  cl_team <- sample(seq(1, length(enums), by = 2), n_clusters, TRUE)

  svy <- list(); pp <- list(); pr <- list(); dr <- list(); mr <- list()
  idx <- 0
  ids <- sort(sample(700000000:709999999, n_clusters * hh_per_cluster))
  for (cl in seq_len(n_clusters)) {
    d <- cl_day[cl]
    for (h in seq_len(hh_per_cluster)) {
      idx <- idx + 1
      tm  <- kobo_times(d)
      meta <- survey_meta(ids[idx], idx, version, tm$sub)
      elig <- pick(1:3, 1, c(0.90, 0.07, 0.03))
      base <- list(
        deviceid = dev_ids[cl_team[cl]], start = tm$start, end = tm$end,
        today = fmt_date(d), zone = cl_zone[cl], village = cl_vil[cl],
        cluster = cl, hh_nb = h, hh_eligib = elig,
        enum = enums[cl_team[cl] + pick(0:1)])
      if (elig != 1) {
        svy[[idx]] <- c(base, meta)
        next
      }
      # status
      move <- pick(c(1, 0), 1, c(0.15, 0.85))
      mreas <- if (move == 1) pick(ch$move_reas, 1, p_move) else NA
      status <- list(
        age_y_rep = if (runif(1) < 0.01) 999 else sample(18:75, 1),
        sex_rep = pick(c("Male", "Female"), 1),
        hh_move = move,
        hh_move_date = if (move == 1) fmt_date(rdate(lo, d)) else NA,
        hh_move_reas = mreas,
        hh_move_other = if (move == 1 && mreas == "Other")
          pick(txt_move_other) else NA,
        hh_move_details = if (move == 1) maybe(txt_mig_cmt, 0.4) else NA)

      n_ppl <- min(30, 1 + rpois(1, 5))
      for (k in seq_len(n_ppl)) pp[[length(pp) + 1]] <- c(
        gen_person(head = k == 1), repeat_meta(meta, length(pp) + 1, idx,
                                               "survey"))
      n_p <- pick(0:2, 1, c(.70, .25, .05))
      n_d <- pick(0:3, 1, c(.80, .15, .04, .01))
      n_m <- pick(0:3, 1, c(.70, .20, .07, .03))
      for (k in seq_len(n_p)) pr[[length(pr) + 1]] <- c(
        gen_preg(lo, d), repeat_meta(meta, length(pr) + 1, idx, "survey"))
      for (k in seq_len(n_d)) dr[[length(dr) + 1]] <- c(
        gen_death(lo, d), repeat_meta(meta, length(dr) + 1, idx, "survey"))
      for (k in seq_len(n_m)) mr[[length(mr) + 1]] <- c(
        gen_mig(lo, d), repeat_meta(meta, length(mr) + 1, idx, "survey"))

      svy[[idx]] <- c(base, status, list(
        ppl_nb = n_ppl, preg_nb = n_p, death_nb = n_d, mig_nb = n_m,
        open_question = maybe(txt_open, 0.08),
        notes = maybe(txt_notes, 0.08)), meta)
    }
  }
  svy_cols <- c("start", "end", "today", "deviceid", "zone", "village",
                "cluster", "hh_nb", "hh_eligib", "enum", "age_y_rep",
                "sex_rep", "hh_move", "hh_move_date", "hh_move_reas",
                "hh_move_other", "hh_move_details", "ppl_nb", "preg_nb",
                "death_nb", "mig_nb", "open_question", "notes", meta_cols_svy)
  list(survey    = bind(svy, svy_cols),
       ppl_rpt   = bind(pp, c(cols_ppl, meta_cols_rpt)),
       preg_rpt  = bind(pr, c(cols_preg, meta_cols_rpt)),
       death_rpt = bind(dr, c(cols_death, meta_cols_rpt)),
       mig_rpt   = bind(mr, c(cols_mig, meta_cols_rpt)))
}

cbs <- make_cbs()
rhs <- make_rhs()

write_xlsx(cbs, file.path(out_dir, "CBS_Mortality_Dummy_Data_v1.0.xlsx"))
write_xlsx(rhs, file.path(out_dir, "RHS_Mortality_Dummy_Data_v1.0.xlsx"))

invisible(list(cbs = cbs, rhs = rhs))

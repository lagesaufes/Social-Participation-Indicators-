## =============================================================================
## Social participation indicators (SPIs) in sanitation planning, Espirito Santo, Brazil
## Analysis script: reproduces every statistic, table and figure reported in the manuscript.
##
## Run from the repository root:   Rscript R/analysis.R
## Inputs : data/dataset_stage_level.csv   (counts by municipality and stage)
##          data/expert_ratings_long.csv   (10 evaluators x 11 statements x 7 indicators)
## Outputs: output/tables/*.csv, output/figures/*.png|pdf, output/results_summary.txt
## No local paths, no hand-typed p-values, no missing-to-zero replacement.
## =============================================================================
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(ggplot2)
  library(lme4); library(emmeans); library(patchwork)
})
set.seed(20261130)
emm_options(lmer.df = "asymptotic")
B_BOOT <- 5000   # bootstrap / permutation replicates

if (!file.exists("data/dataset_stage_level.csv"))
  stop("Run this script from the repository root (the folder that contains data/ and R/).")
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)

IND   <- c("AOI", "TRI", "RI1", "RI2", "RI3", "MI", "CCI")      # order used in Table 2 and in all figures
STAGE <- c("PD", "PPA", "PH")
write_tab <- function(x, f) write_csv(x, file.path("output/tables", f), na = "")

## ---------------------------------------------------------------- 1. data
raw  <- read_csv("data/dataset_stage_level.csv", show_col_types = FALSE)
held <- raw %>% filter(stage_status == "held_recorded") %>%
  mutate(stage = factor(stage, STAGE, ordered = FALSE))

## indicators are always recomputed from counts; stored ratios are only used as an integrity check
compute_ind <- function(df, cap = FALSE, ri1_zero = FALSE, forms_based = FALSE, s2_den = FALSE) {
  df %>% mutate(
    AOI = attendees / (if (s2_den) outreach_den_S2 else outreach_total),
    TRI = localities_rep / localities_total,
    RI1 = if (ri1_zero) ifelse(orgs_total == 0, 0, orgs_rep / orgs_total)
          else ifelse(orgs_total > 0, orgs_rep / orgs_total, NA_real_),
    RI2 = agencies_rep / agencies_total,
    RI3 = 100 * attendees / population,
    MI  = if (forms_based) mi_yes / mi_forms else mi_yes / attendees,
    CCI = if (forms_based) cci_yes / cci_forms else cci_yes / attendees
  ) %>% { if (cap) mutate(., TRI = pmin(TRI, 1), RI1 = pmin(RI1, 1), RI2 = pmin(RI2, 1)) else . }
}
main <- compute_ind(held)
chk  <- max(sapply(IND, function(v) max(abs(main[[v]] - held[[v]]), na.rm = TRUE)))
stopifnot(chk < 1e-9)       # all seven recomputed indicators equal the stored values

longify <- function(df) df %>% select(municipality, stage, wave, instrument, all_of(IND)) %>%
  pivot_longer(all_of(IND), names_to = "indicator", values_to = "value") %>%
  mutate(indicator = factor(indicator, IND))
L_main <- longify(main)

complete_ids <- main %>% count(municipality) %>% filter(n == 3) %>% pull(municipality)

## ------------------------------------------------ 2. sample and completion
samp <- held %>% group_by(stage) %>%
  summarise(n_municipalities = n(), attendance_records = sum(attendees),
            median_attendance = median(attendees), min_attendance = min(attendees),
            max_attendance = max(attendees), .groups = "drop")
write_tab(bind_rows(samp, tibble(stage = "All", n_municipalities = n_distinct(held$municipality),
                                 attendance_records = sum(held$attendees))), "T01_sample_by_stage.csv")
status <- raw %>% group_by(municipality) %>%
  summarise(stages_recorded = paste(stage[stage_status == "held_recorded"], collapse = "+"),
            wave = first(wave), .groups = "drop")
write_tab(status, "T02_stages_by_municipality.csv")

compl <- held %>% mutate(
  ret_cci = cci_forms / attendees, ret_mi = mi_forms / attendees) %>%
  group_by(stage, instrument) %>%
  summarise(n = sum(!is.na(ret_cci)), median_return_rate_cci_item = median(ret_cci, na.rm = TRUE),
            median_return_rate_mi_item = median(ret_mi, na.rm = TRUE),
            min_rate = min(pmin(ret_cci, ret_mi), na.rm = TRUE),
            max_rate = max(pmax(ret_cci, ret_mi), na.rm = TRUE), .groups = "drop")
write_tab(compl, "T03_form_return_rates.csv")
write_tab(held %>% group_by(stage) %>% summarise(
  yes_share_of_forms_cci = sum(cci_yes, na.rm = TRUE) / sum(cci_forms, na.rm = TRUE),
  yes_share_of_forms_mi = sum(mi_yes, na.rm = TRUE) / sum(mi_forms, na.rm = TRUE),
  yes_share_of_attendees_cci = sum(cci_yes) / sum(attendees), yes_share_of_attendees_mi = sum(mi_yes) / sum(attendees),
  .groups = "drop"), "T04_pooled_response_shares.csv")

## PH attendees who had attended an earlier stage (self-selection / repeated individuals)
## Tallies exist for 16 of the 17 hearings (none for Viana). Earlier = PD + PPA - both; the sheet total = earlier + none.
## In six sheets the total differs from the recorded attendance (see decision_log.csv); they are reported but kept apart.
ov <- held %>% filter(stage == "PH", !is.na(ph_overlap_total)) %>%
  transmute(municipality, venue_type, ph_attendees = attendees, overlap_total = ph_overlap_total,
            attended_PD = ph_prev_PD, attended_PPA = ph_prev_PPA, attended_both = ph_prev_both,
            attended_none = ph_prev_none, attended_earlier = ph_overlap_total - ph_prev_none,
            share_previous = (ph_overlap_total - ph_prev_none) / ph_overlap_total,
            tally_equals_attendance = as.logical(ph_overlap_matches_attendance))
write_tab(ov, "T05_public_hearing_overlap.csv")
summ_ov <- function(d, lab) d %>% summarise(set = lab, n_hearings = n(), total = sum(overlap_total), earlier = sum(attended_earlier),
                                            share_earlier_pooled = earlier / total, median_share_hearing = median(share_previous))
write_tab(bind_rows(summ_ov(ov, "all hearings with a tally"),
                    summ_ov(ov %>% filter(tally_equals_attendance), "tally equals recorded attendance")),
          "T05b_public_hearing_overlap_summary.csv")

## ------------------------------------------------------ 3. descriptives
q <- function(x, p) unname(quantile(x, p, na.rm = TRUE, type = 7))
desc_fun <- function(L, label) L %>% filter(!is.na(value)) %>% group_by(indicator, stage) %>%
  summarise(sample = label, n = n(), median = median(value), q1 = q(value, .25), q3 = q(value, .75),
            min = min(value), max = max(value), .groups = "drop")
desc_all  <- desc_fun(L_main, "all available")
desc_comp <- desc_fun(L_main %>% filter(municipality %in% complete_ids), "17 complete municipalities")
write_tab(bind_rows(desc_all, desc_comp), "T06_descriptives_by_stage.csv")

## ------------------------------------------------ 4. stage comparisons
## (a) linear mixed model, random intercept for municipality, all available observations
## (b) Friedman + Wilcoxon signed-rank (Holm) in municipalities with the three stages
stage_tests <- function(L, label) {
  res <- list(); pw <- list()
  for (ind in IND) {
    d <- L %>% filter(indicator == ind, !is.na(value))
    uselog <- ind %in% c("AOI", "RI3")
    d$y <- if (uselog) log(d$value) else d$value
    m1  <- lmer(y ~ stage + (1 | municipality), data = d, REML = FALSE)
    m0  <- lmer(y ~ 1     + (1 | municipality), data = d, REML = FALSE)
    lrt <- anova(m0, m1)
    mr  <- lmer(y ~ stage + (1 | municipality), data = d, REML = TRUE)
    em  <- emmeans(mr, "stage")
    ct  <- as.data.frame(confint(contrast(em, "revpairwise", adjust = "holm")))
    p_ct <- as.data.frame(contrast(em, "revpairwise", adjust = "holm"))$p.value
    sw  <- tryCatch(shapiro.test(resid(mr))$p.value, error = function(e) NA_real_)
    res[[ind]] <- tibble(sample = label, indicator = ind, scale = ifelse(uselog, "log (ratio of geometric means)", "original"),
                         n_obs = nrow(d), n_municipalities = n_distinct(d$municipality),
                         LRT_chisq = lrt$Chisq[2], LRT_df = lrt$Df[2], LRT_p = lrt$`Pr(>Chisq)`[2],
                         municipality_variance = as.numeric(VarCorr(mr)$municipality[1]),
                         residual_variance = sigma(mr)^2, singular_fit = isSingular(mr),
                         shapiro_p_residuals = sw)
    f <- if (uselog) exp else identity
    lcl <- grep("LCL|lower", names(ct), value = TRUE)[1]; ucl <- grep("UCL|upper", names(ct), value = TRUE)[1]
    pw[[ind]] <- tibble(sample = label, indicator = ind, contrast = ct$contrast,
                        estimate = f(ct$estimate), ci_low = f(ct[[lcl]]), ci_high = f(ct[[ucl]]),
                        type = ifelse(uselog, "ratio", "difference"), p_holm = p_ct)
  }
  list(omnibus = bind_rows(res) %>% mutate(LRT_p_holm_across_indicators = p.adjust(LRT_p, "holm")),
       pairwise = bind_rows(pw))
}
st_all <- stage_tests(L_main, "all available observations")
write_tab(st_all$omnibus, "T07_stage_LMM_omnibus.csv")
write_tab(st_all$pairwise, "T08_stage_LMM_pairwise.csv")

friedman_tests <- function(L) {
  out <- list(); pw <- list()
  for (ind in IND) {
    w <- L %>% filter(indicator == ind) %>% select(municipality, stage, value) %>%
      pivot_wider(names_from = stage, values_from = value) %>% drop_na()
    n <- nrow(w)
    fr <- friedman.test(as.matrix(w[, STAGE]))
    out[[ind]] <- tibble(indicator = ind, n_municipalities = n, friedman_chisq = unname(fr$statistic),
                         df = unname(fr$parameter), p = fr$p.value,
                         kendall_W = unname(fr$statistic) / (n * (length(STAGE) - 1)))
    for (pr in list(c("PD", "PPA"), c("PD", "PH"), c("PPA", "PH"))) {
      wt <- suppressWarnings(wilcox.test(w[[pr[2]]], w[[pr[1]]], paired = TRUE, conf.int = TRUE, exact = FALSE))
      pw[[paste(ind, pr[1], pr[2])]] <- tibble(indicator = ind, contrast = paste(pr[2], "-", pr[1]), n = n,
        median_difference = median(w[[pr[2]]] - w[[pr[1]]]), hodges_lehmann = unname(wt$estimate),
        ci_low = wt$conf.int[1], ci_high = wt$conf.int[2], p_wilcoxon = wt$p.value)
    }
  }
  list(omnibus = bind_rows(out) %>% mutate(p_holm_across_indicators = p.adjust(p, "holm")),
       pairwise = bind_rows(pw) %>% group_by(indicator) %>% mutate(p_holm_within_indicator = p.adjust(p_wilcoxon, "holm")) %>% ungroup())
}
fr <- friedman_tests(L_main)
write_tab(fr$omnibus, "T09_stage_friedman_complete_cases.csv")
write_tab(fr$pairwise, "T10_stage_wilcoxon_complete_cases.csv")

## ------------------------------------------------------- 5. correlations
boot_rho <- function(x, y, B = B_BOOT) {
  ok <- complete.cases(x, y); x <- x[ok]; y <- y[ok]; n <- length(x)
  if (n < 5 || sd(x) == 0 || sd(y) == 0) return(c(n = n, rho = NA, lo = NA, hi = NA))
  rho <- suppressWarnings(cor(x, y, method = "spearman"))
  bs <- replicate(B, { i <- sample.int(n, n, replace = TRUE); suppressWarnings(cor(x[i], y[i], method = "spearman")) })
  c(n = n, rho = rho, lo = unname(quantile(bs, .025, na.rm = TRUE)), hi = unname(quantile(bs, .975, na.rm = TRUE)))
}
cor_table <- function(df, label) {
  res <- list()
  for (st in STAGE) {
    s <- df %>% filter(stage == st)
    for (i in 1:(length(IND) - 1)) for (j in (i + 1):length(IND)) {
      r <- boot_rho(s[[IND[i]]], s[[IND[j]]])
      res[[paste(st, i, j)]] <- tibble(sample = label, stage = st, x = IND[i], y = IND[j],
                                      n = r["n"], rho = r["rho"], ci_low = r["lo"], ci_high = r["hi"])
    }
  }
  bind_rows(res)
}
cors <- cor_table(main, "main")
write_tab(cors, "T11_spearman_by_stage.csv")
## largest coefficients per stage (answers the 'strongest association' wording)
write_tab(cors %>% group_by(stage) %>% arrange(desc(abs(rho)), .by_group = TRUE) %>% slice_head(n = 5), "T12_top_associations_by_stage.csv")

## ------------- 6. associations expected from the construction of the ratios
## Permutation null that keeps attendance (A, shared by several indicators) fixed and permutes the other components
## (outreach total, population, positive responses) across municipalities of the same stage.
comp_ind <- function(A, Tt, P, mi, cci) list(AOI = A / Tt, RI3 = 100 * A / P, MI = mi / A, CCI = cci / A)
coupled <- list(c("AOI", "RI3"), c("AOI", "MI"), c("AOI", "CCI"), c("RI3", "MI"), c("RI3", "CCI"), c("MI", "CCI"))
null_tab <- list()
for (st in STAGE) {
  s <- held %>% filter(stage == st)
  A <- s$attendees; Tt <- s$outreach_total; P <- s$population; mi <- s$mi_yes; cc <- s$cci_yes
  obs <- comp_ind(A, Tt, P, mi, cc)
  for (pr in coupled) {
    o <- suppressWarnings(cor(obs[[pr[1]]], obs[[pr[2]]], method = "spearman"))
    nl <- replicate(B_BOOT, {
      v <- comp_ind(A, sample(Tt), sample(P), sample(mi), sample(cc))
      suppressWarnings(cor(v[[pr[1]]], v[[pr[2]]], method = "spearman"))
    })
    null_tab[[paste(st, pr[1], pr[2])]] <- tibble(stage = st, x = pr[1], y = pr[2], n = length(A), observed_rho = o,
      null_median = median(nl), null_low = unname(quantile(nl, .025)), null_high = unname(quantile(nl, .975)),
      observed_outside_null_95 = (o < quantile(nl, .025)) | (o > quantile(nl, .975)),
      outside_direction = ifelse(o < quantile(nl, .025), "below", ifelse(o > quantile(nl, .975), "above", "inside")),
      p_permutation_two_sided = (1 + sum(abs(nl) >= abs(o))) / (B_BOOT + 1))
  }
}
write_tab(bind_rows(null_tab), "T13_construction_null_permutation.csv")
## Second reference distribution for the pairs that combine an attendance-based ratio with MI or CCI. The null above treats the
## counts of positive answers as unrelated to attendance, which overstates the arithmetic coupling because positive answers
## rise with attendance. Here the SHARES (MI, CCI) are permuted instead, so the shares are independent of attendance.
## The random-number state is saved and restored so that the rest of the analysis is unaffected.
rng_state <- get(".Random.seed", envir = globalenv())
set.seed(20260607)
comp_sh <- function(A, Tt, P, mis, ccs) list(AOI = A / Tt, RI3 = 100 * A / P, MI = mis, CCI = ccs)
coupled_sh <- list(c("AOI", "MI"), c("AOI", "CCI"), c("RI3", "MI"), c("RI3", "CCI"))
null_sh <- list()
for (st in STAGE) {
  s <- held %>% filter(stage == st)
  A <- s$attendees; Tt <- s$outreach_total; P <- s$population; mis <- s$mi_yes / A; ccs <- s$cci_yes / A
  obs <- comp_sh(A, Tt, P, mis, ccs)
  for (pr in coupled_sh) {
    o <- suppressWarnings(cor(obs[[pr[1]]], obs[[pr[2]]], method = "spearman"))
    nl <- replicate(B_BOOT, {
      v <- comp_sh(A, sample(Tt), sample(P), sample(mis), sample(ccs))
      suppressWarnings(cor(v[[pr[1]]], v[[pr[2]]], method = "spearman"))
    })
    null_sh[[paste(st, pr[1], pr[2])]] <- tibble(stage = st, x = pr[1], y = pr[2], n = length(A), observed_rho = o,
      null_median = median(nl), null_low = unname(quantile(nl, .025)), null_high = unname(quantile(nl, .975)),
      observed_outside_null_95 = (o < quantile(nl, .025)) | (o > quantile(nl, .975)),
      outside_direction = ifelse(o < quantile(nl, .025), "below", ifelse(o > quantile(nl, .975), "above", "inside")))
  }
}
write_tab(bind_rows(null_sh), "T13b_construction_null_shares_independent_of_attendance.csv")
assign(".Random.seed", rng_state, envir = globalenv())

## ------------------------------------------------------ 7. sensitivity
## cells whose recorded attendance differs between sources (variable "attendees" in the decision log)
flagged_att <- read_csv("data/decision_log.csv", show_col_types = FALSE) %>% filter(variable == "attendees") %>%
  distinct(municipality, stage) %>% mutate(stage = factor(stage, STAGE))
write_tab(flagged_att %>% mutate(stage = as.character(stage)), "T27_cells_excluded_in_flagged_sensitivity.csv")
sens_defs <- list(
  main = main,
  indicators_capped_at_1 = compute_ind(held, cap = TRUE),
  RI1_undefined_coded_zero = compute_ind(held, ri1_zero = TRUE),
  MI_CCI_over_returned_forms = compute_ind(held, forms_based = TRUE),
  AOI_with_S2_outreach_denominators = compute_ind(held, s2_den = TRUE),
  first_wave_instrument_only = compute_ind(held %>% filter(instrument == "A")),
  exclude_flagged_attendance_cells = compute_ind(held %>% anti_join(flagged_att, by = c("municipality", "stage")))
)
key_pairs <- list(c("AOI", "RI3"), c("MI", "CCI"), c("AOI", "MI"), c("AOI", "CCI"), c("RI3", "TRI"), c("RI2", "RI3"))
sens <- list()
for (nm in names(sens_defs)) {
  df <- sens_defs[[nm]]
  for (st in STAGE) {
    s <- df %>% filter(stage == st)
    for (pr in key_pairs) {
      if (nm == "main") {     # reuse the main-analysis estimates so that the two tables agree exactly
        r0 <- cors %>% filter(stage == st, (x == pr[1] & y == pr[2]) | (x == pr[2] & y == pr[1]))
        r <- c(n = unname(r0$n), rho = unname(r0$rho), lo = unname(r0$ci_low), hi = unname(r0$ci_high))
      } else {
        r <- boot_rho(s[[pr[1]]], s[[pr[2]]], B = B_BOOT)
      }
      sens[[paste(nm, st, pr[1], pr[2])]] <- tibble(analysis = nm, stage = st, pair = paste(pr, collapse = "-"),
        n = r["n"], rho = r["rho"], ci_low = r["lo"], ci_high = r["hi"])
    }
  }
}
write_tab(bind_rows(sens), "T14_sensitivity_correlations.csv")
med_sens <- list()
for (nm in names(sens_defs)) {
  L <- longify(sens_defs[[nm]]) %>% filter(!is.na(value), indicator %in% c("RI3", "MI", "CCI", "RI1", "RI2", "TRI", "AOI"))
  med_sens[[nm]] <- bind_rows(
    L %>% group_by(indicator, stage) %>% summarise(analysis = nm, sample = "all available", n = n(), median = median(value), .groups = "drop"),
    L %>% filter(municipality %in% complete_ids) %>% group_by(indicator, stage) %>%
      summarise(analysis = nm, sample = "complete cases", n = n(), median = median(value), .groups = "drop"))
}
write_tab(bind_rows(med_sens), "T15_sensitivity_stage_medians.csv")
## first-wave vs second-wave instrument at diagnosis
pd_inst <- main %>% filter(stage == "PD") %>% group_by(instrument) %>%
  summarise(n = n(), median_MI = median(MI), median_CCI = median(CCI),
            rho_MI_CCI = cor(MI, CCI, method = "spearman"), .groups = "drop")
write_tab(pd_inst, "T16_diagnosis_by_instrument.csv")

## ---------------------- 7b. calendar, venue type and outreach by stage
cal_tab <- held %>% group_by(stage, wave) %>%
  summarise(n_municipalities = n(), first_meeting = min(meeting_date), last_meeting = max(meeting_date), .groups = "drop")
write_tab(cal_tab, "T22_meeting_calendar_by_stage_and_wave.csv")
write_tab(held %>% group_by(stage) %>% summarise(n = sum(!is.na(outreach_total)), median_instruments = median(outreach_total, na.rm = TRUE),
          q1 = q(outreach_total, .25), q3 = q(outreach_total, .75), min = min(outreach_total, na.rm = TRUE),
          max = max(outreach_total, na.rm = TRUE), .groups = "drop"), "T23_outreach_instruments_by_stage.csv")
ph_v <- main %>% filter(stage == "PH") %>% group_by(venue_type) %>%
  summarise(n = n(), attendees_total = sum(attendees), median_attendees = median(attendees),
            median_RI3 = median(RI3), median_AOI = median(AOI), median_TRI = median(TRI),
            median_MI = median(MI), median_CCI = median(CCI), .groups = "drop")
write_tab(ph_v, "T24_public_hearing_by_venue_type.csv")
## stage medians within the two hearing-venue groups (all municipalities with a public hearing)
vg <- main %>% filter(stage == "PH") %>% distinct(municipality, hearing_venue = venue_type)
write_tab(main %>% inner_join(vg, by = "municipality") %>% group_by(hearing_venue, stage) %>%
  summarise(n = n(), median_RI3 = median(RI3), median_TRI = median(TRI), median_AOI = median(AOI), .groups = "drop"),
  "T26_stage_medians_by_hearing_venue_group.csv")
## Spearman within venue type (ranks taken inside each venue group, then pooled)
rho_strata <- function(df, x, y, g) {
  d <- df %>% select(all_of(c(x, y, g))) %>% drop_na() %>% group_by(.data[[g]]) %>%
    mutate(rx = rank(.data[[x]]) - mean(rank(.data[[x]])), ry = rank(.data[[y]]) - mean(rank(.data[[y]]))) %>% ungroup()
  cor(d$rx, d$ry)
}
phd <- main %>% filter(stage == "PH")
write_tab(bind_rows(lapply(coupled, function(pr) tibble(pair = paste(pr, collapse = "-"), n = nrow(phd),
  rho_pooled = cor(phd[[pr[1]]], phd[[pr[2]]], method = "spearman"),
  rho_within_venue_type = rho_strata(phd, pr[1], pr[2], "venue_type")))), "T25_public_hearing_rho_within_venue_type.csv")

## ------------------------------------------------- 8. expert panel
ex <- read_csv("data/expert_ratings_long.csv", show_col_types = FALSE) %>%
  mutate(indicator = factor(ifelse(indicator == "CEI", "AOI", indicator), IND),   # AOI = former label CEI (appraised as CEI)
         domain = factor(domain, c("CC", "OC", "UT")))
stopifnot(!any(is.na(ex$rating)), nrow(ex) == 770)
rwg <- function(x, A = 5) { v <- var(x); max(0, 1 - v / ((A^2 - 1) / 12)) }
ev_mean <- ex %>% group_by(indicator, evaluator) %>% summarise(m = mean(rating), .groups = "drop")
ex_sum <- ex %>% group_by(indicator) %>% summarise(
  n_ratings = n(), mean = mean(rating), sd = sd(rating), median = median(rating), q1 = q(rating, .25), q3 = q(rating, .75),
  min = min(rating), pct_rating_4_or_5 = 100 * mean(rating >= 4), pct_rating_5 = 100 * mean(rating == 5), .groups = "drop") %>%
  left_join(ev_mean %>% group_by(indicator) %>% summarise(
    mean_of_evaluator_means = mean(m), ci_low_t = mean(m) - qt(.975, 9) * sd(m) / sqrt(10),
    ci_high_t = mean(m) + qt(.975, 9) * sd(m) / sqrt(10), .groups = "drop"), by = "indicator") %>%
  left_join(ex %>% group_by(indicator, statement) %>% summarise(r = rwg(rating), .groups = "drop") %>%
              group_by(indicator) %>% summarise(mean_rwg = mean(r), .groups = "drop"), by = "indicator")
write_tab(ex_sum, "T17_expert_panel_by_indicator.csv")
ex_dom <- ex %>% group_by(indicator, domain) %>% summarise(n = n(), mean = mean(rating), median = median(rating),
  pct_rating_4_or_5 = 100 * mean(rating >= 4), .groups = "drop")
write_tab(ex_dom, "T18_expert_panel_by_domain.csv")
wide_ev <- ev_mean %>% pivot_wider(names_from = indicator, values_from = m)
fr_ex <- friedman.test(as.matrix(wide_ev[, IND]))
write_tab(tibble(test = "Friedman, evaluators as blocks, 7 indicators", n_evaluators = nrow(wide_ev),
                 chisq = unname(fr_ex$statistic), df = unname(fr_ex$parameter), p = fr_ex$p.value,
                 kendall_W = unname(fr_ex$statistic) / (nrow(wide_ev) * 6)), "T19_expert_panel_friedman.csv")
ex_all <- tibble(n_ratings = nrow(ex), mean = mean(ex$rating), median = median(ex$rating), pct_rating_4_or_5 = 100 * mean(ex$rating >= 4),
                 n_ratings_below_4 = sum(ex$rating < 4), min = min(ex$rating))
write_tab(ex_all, "T20_expert_panel_overall.csv")
## correlations among item-level mean ratings are NOT reported as evidence about participation (appraisal scores only)

## ------------------------------------------------------------ 9. figures
theme_spi <- theme_bw(base_size = 11) + theme(panel.grid.minor = element_blank(), strip.background = element_rect(fill = "grey92"))
save2 <- function(p, name, w, h) {
  ggsave(file.path("output/figures", paste0(name, ".png")), p, width = w, height = h, dpi = 300)
  ggsave(file.path("output/figures", paste0(name, ".pdf")), p, width = w, height = h)
}
## Figure 1: expert appraisal (evaluator means per indicator and domain)
f1d <- ex %>% group_by(indicator, domain, evaluator) %>% summarise(m = mean(rating), .groups = "drop")
f1s <- f1d %>% group_by(indicator, domain) %>% summarise(mean = mean(m), se = sd(m) / sqrt(n()),
        lo = mean - qt(.975, 9) * se, hi = mean + qt(.975, 9) * se, .groups = "drop")
dom_lab <- c(CC = "Conceptual coherence (3 statements)", OC = "Operational coherence (4 statements)", UT = "Utility (4 statements)")
p1 <- ggplot() +
  geom_jitter(data = f1d, aes(indicator, m), width = .12, height = 0, colour = "grey55", size = 1.2, alpha = .8) +
  geom_pointrange(data = f1s, aes(indicator, mean, ymin = lo, ymax = hi), size = .45, colour = "black") +
  geom_hline(yintercept = 4, linetype = "dashed", colour = "grey30") +
  facet_wrap(~domain, ncol = 3, labeller = labeller(domain = dom_lab)) +
  scale_y_continuous(limits = c(2.5, 5), breaks = 3:5) +
  labs(x = "Indicator (order as in Table 2)", y = "Mean rating per evaluator (1-5)") + theme_spi
save2(p1, "Fig1_expert_appraisal", 9, 3.6)
## Figure 2: Spearman matrices per stage
mk_mat <- function(st) {
  cc <- cors %>% filter(stage == st)
  full <- bind_rows(cc %>% select(x, y, rho, n), cc %>% transmute(x = y, y = x, rho, n),
                    tibble(x = IND, y = IND, rho = 1, n = NA_real_))
  full %>% mutate(stage = st, x = factor(x, IND), y = factor(y, rev(IND)))
}
f2 <- bind_rows(lapply(STAGE, mk_mat))
nlab <- f2 %>% filter(x != y) %>% group_by(stage) %>% summarise(nmin = min(n), nmax = max(n), .groups = "drop") %>%
  mutate(lab = paste0(c(PD = "Diagnosis (PD)", PPA = "Planning (PPA)", PH = "Public hearing (PH)")[stage],
                      ", n = ", ifelse(nmin == nmax, nmax, paste0(nmin, "-", nmax))))
f2$stage_lab <- nlab$lab[match(f2$stage, nlab$stage)]
f2$stage_lab <- factor(f2$stage_lab, nlab$lab[match(STAGE, nlab$stage)])
p2 <- ggplot(f2, aes(x, y, fill = rho)) + geom_tile(colour = "white") +
  geom_text(aes(label = ifelse(x == y, "", sprintf("%.2f", rho))), size = 2.6) +
  scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B", limits = c(-1, 1), name = "Spearman rho") +
  facet_wrap(~stage_lab) + coord_equal() + labs(x = NULL, y = NULL) + theme_spi +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank())
save2(p2, "Fig3_spearman_by_stage", 11, 4.2)
## Figure 3: stage comparison
f3 <- L_main %>% filter(!is.na(value)) %>% mutate(complete = municipality %in% complete_ids)
p3 <- ggplot(f3, aes(stage, value)) +
  geom_line(data = f3 %>% filter(complete), aes(group = municipality), colour = "grey70", linewidth = .35) +
  geom_boxplot(width = .35, outlier.shape = NA, fill = NA, colour = "black", linewidth = .45) +
  geom_point(aes(shape = complete), colour = "grey25", size = 1.1) +
  scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1), labels = c(`TRUE` = "stage records of the 17 complete municipalities", `FALSE` = "municipalities with missing stages"), name = NULL) +
  facet_wrap(~indicator, scales = "free_y", ncol = 4) + labs(x = "Stage", y = "Indicator value") + theme_spi + theme(legend.position = "bottom")
save2(p3, "Fig2_stage_comparison", 11, 6)
## Figure 4: public hearing, outreach vs reported understanding / motivation
ph <- compute_ind(held %>% filter(stage == "PH")) %>% mutate(CCI_f = cci_yes / cci_forms, MI_f = mi_yes / mi_forms,
        venue = ifelse(grepl("regional", venue_type), "Joint hearing in Colatina", "Local hearing"))
rr <- function(x, y) { ok <- complete.cases(x, y); sprintf("rho = %.2f (n = %d)", cor(x[ok], y[ok], method = "spearman"), sum(ok)) }
mkp <- function(yv, ylab, ttl) ggplot(ph %>% filter(!is.na(.data[[yv]])), aes(AOI, .data[[yv]])) +
  geom_point(aes(shape = venue), size = 2) + geom_smooth(method = "lm", se = FALSE, colour = "black", linewidth = .4) +
  scale_shape_manual(values = c("Joint hearing in Colatina" = 1, "Local hearing" = 16), name = NULL) +
  annotate("text", x = Inf, y = -Inf, hjust = 1.05, vjust = -0.6, label = rr(ph$AOI, ph[[yv]]), size = 3.2) +
  labs(title = ttl, x = "AOI (attendees per outreach instrument)", y = ylab) + theme_spi + theme(plot.title = element_text(size = 9))
p4 <- (mkp("CCI", "CCI: yes-answers / attendees", "(a) Understanding over attendees") |
       mkp("CCI_f", "CCI: yes-answers / returned forms", "(b) Understanding over returned forms")) +
  plot_layout(guides = "collect") & theme(legend.position = "bottom")
save2(p4, "Fig4_PH_AOI_vs_CCI", 8.5, 4)
## Supplementary scatterplots (all pairs with |rho| >= 0.5 within each stage, plus the pairs discussed in the text)
sc_pairs <- cors %>% filter(abs(rho) >= .5) %>% arrange(stage, desc(abs(rho)))
write_tab(sc_pairs, "T21_pairs_for_supplementary_scatterplots.csv")
mk_sc <- function(st, x, y) {
  s <- main %>% filter(stage == st); ggplot(s, aes(.data[[x]], .data[[y]])) + geom_point(size = 1) +
    geom_smooth(method = "lm", se = FALSE, colour = "black", linewidth = .3) + labs(title = paste0(st, ": ", x, " vs ", y), x = x, y = y) + theme_spi +
    theme(plot.title = element_text(size = 8))
}
for (st in STAGE) {
  pp <- sc_pairs %>% filter(stage == st)
  if (nrow(pp) > 0) save2(wrap_plots(lapply(seq_len(nrow(pp)), function(i) mk_sc(st, pp$x[i], pp$y[i])), ncol = 3),
                          paste0("FigS_scatter_", st), 9, 3 * ceiling(nrow(pp) / 3))
}

## ------------------------------------------------------- 10. summary
sink("output/results_summary.txt")
cat("Social participation indicators - analysis summary\n")
cat("Date: ", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n\n")
cat("Municipalities with all three stages:", length(complete_ids), "\n")
print(samp); cat("\nTotal attendance records:", sum(held$attendees), "\n\n")
cat("Expert panel overall:\n"); print(as.data.frame(ex_all)); cat("\n")
print(as.data.frame(ex_sum %>% select(indicator, mean, median, q1, q3, pct_rating_4_or_5, mean_rwg)))
cat("\nFriedman across indicators (evaluators as blocks):\n"); print(fr_ex)
cat("\nStage descriptives (complete cases):\n"); print(as.data.frame(desc_comp %>% filter(indicator %in% c("RI3", "MI", "CCI", "AOI"))))
cat("\nMixed-model omnibus tests:\n"); print(as.data.frame(st_all$omnibus %>% select(indicator, n_obs, LRT_chisq, LRT_p, LRT_p_holm_across_indicators)))
cat("\nFriedman (complete cases):\n"); print(as.data.frame(fr$omnibus))
cat("\nTop associations by stage:\n"); print(as.data.frame(cors %>% group_by(stage) %>% arrange(desc(abs(rho)), .by_group = TRUE) %>% slice_head(n = 5)))
cat("\nConstruction null:\n"); print(as.data.frame(bind_rows(null_tab)))
cat("\nSession info:\n"); print(sessionInfo())
sink()
message("Done. See output/results_summary.txt")

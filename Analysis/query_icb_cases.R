# Extract case leads from the existing duration-model data; never refit or alter models.
# Run from the project root:
# source("Analysis/query_icb_cases.R")
# Optional environment variables: ICB_CASE_OUTPUT and ICB_CASE_MODEL_RUN.
suppressPackageStartupMessages(library(dplyr))
project <- here::here()
model_run <- Sys.getenv("ICB_CASE_MODEL_RUN", "duration_models_20261113_191430_b0636c91d9ef")
model_dir <- file.path(project, "Output", model_run, "tables")
out <- Sys.getenv("ICB_CASE_OUTPUT", file.path(project, "Output", "case_queries_20261116"))
dir.create(out, recursive = TRUE, showWarnings = FALSE)
long_years <- 5
short_years <- 2

# Execute only upstream data-construction chunks, stopping before model estimation.
lines <- readLines(file.path(project, "Analysis", "Duration_for run.Rmd"), warn = FALSE)
starts <- grep('^```\\{r\\} *$', lines)
ends <- grep('^``` *$', lines)
build <- new.env(parent = environment())
for (i in starts) {
  j <- min(ends[ends > i])
  code <- lines[seq.int(i + 1L, j - 1L)]
  if (any(grepl("^#Model", code))) break
  eval(parse(text = code), envir = build)
}
module <- new.env(parent = environment())
sys.source(file.path(project, "Analysis", "duration_models_updated.R"), envir = module)
audit <- module$.dm_prepare(build$crisis_dyad_duration)$audit
saved <- read.csv(file.path(model_dir, "spell_audit.csv"))
stopifnot(identical(as.character(audit$spell_id), as.character(saved$spell_id)),
          identical(audit$event, saved$event),
          isTRUE(all.equal(audit$time, saved$time)))
# Verify that the exported cases correspond to the selected saved run, including covariates.
for (v in module$.dm_covariates) {
  stopifnot(isTRUE(all.equal(as.character(audit[[v]]), as.character(saved[[v]]))) ||
            isTRUE(all.equal(as.numeric(as.character(audit[[v]])), as.numeric(as.character(saved[[v]])))))
}
membership <- read.csv(file.path(model_dir, "model_sample_membership.csv"))
member <- function(model) audit$spell_id %in% membership$spell_id[membership$model == model]
audit <- audit %>% mutate(in_cox_main = member("cox_main_regime_intervener"),
                          in_dt_main = member("dt_main_regime_intervener"),
                          in_cox_ties = member("cox_ties_regime_intervener"),
                          in_dt_ties = member("dt_ties_regime_intervener"))
q_milex <- unname(quantile(audit$milex_int[audit$in_cox_main], .25))
q_trans <- unname(quantile(audit$v2x_freexp_altinf[audit$in_cox_main], .75))
q_pers <- unname(quantile(audit$v2xnp_pres[audit$in_cox_main], .25))
flat <- function(x) paste(unique(x[!is.na(x)]), collapse = "; ")
spells <- build$crisis_dyad_duration %>%
  distinct(dyadnum, combined_crisno, .keep_all = TRUE) %>%
  transmute(spell_id = paste(dyadnum, combined_crisno, sep = "_"),
            spell_crisis_name = combined_crisname,
            spell_start_date = trg_date,
            source_crisis_ids = vapply(crisno, flat, character(1)),
            source_crisis_names = vapply(crisname, flat, character(1)),
            source_crisis_count = vapply(crisno, function(x) n_distinct(x), integer(1)),
            all_recorded_interveners = vapply(intervener, flat, character(1)))
next_names <- build$crisis_dyad_duration %>%
  distinct(dyadnum, combined_crisno, .keep_all = TRUE) %>%
  transmute(spell_id = paste(dyadnum, combined_crisno, sep = "_"), next_crisno, next_crisname)
spell_cols <- audit %>%
  rename(peace_years = time, recurrence_observed = event, spell_end_date = trm_date,
         model_milex_mean = milex_int, model_regime_any = regime_intervener,
         model_ties_any = ties_to_both, model_personalism = v2xnp_pres,
         model_human_rights = v2x_civlib, model_electoral_democracy = v2x_polyarchy,
         model_transparency = v2x_freexp_altinf) %>%
  select(-dyadnum, -combined_crisno, -all_of(module$.dm_controls)) %>%
  left_join(spells, by = "spell_id") %>% left_join(next_names, by = "spell_id")
raw_labels <- read.csv(file.path(project, "Data", "icb_interveners_prompt_run_20241122.csv")) %>%
  mutate(intervener_COW = as.integer(cracid)) %>%
  filter(!intervener_category_id %in% c(1, 5), !actor %in% build$DROP_INTERVENERS) %>%
  distinct(crisno, intervener_COW, .keep_all = TRUE) %>%
  select(crisno, intervener_COW, category_label_source = intervener_category)
cat_map <- c(`2` = "assurance intervener", `3` = "diplomatic intervener", `4` = "intimidation intervener", `6` = "none of the above")
is_yes <- function(x) !is.na(x) & x
safe_ratio <- function(a, b) ifelse(!is.na(a) & !is.na(b) & b > 0, a / b, NA_real_)
d <- build$icb_dyad8 %>%
  mutate(spell_id = paste(dyadnum, combined_crisno, sep = "_")) %>%
  inner_join(spell_cols, by = "spell_id") %>%
  filter(!is.na(intervener_COW)) %>%
  left_join(raw_labels, by = c("crisno", "intervener_COW")) %>%
  mutate(record_id = paste(spell_id, crdynum, intervener_COW, sep = ":"),
    attribute_year = trmyrdy,
    phase_start_date = as.Date(sprintf("%04d-%02d-%02d", trgyrdy, trgmody, trgdady)),
    phase_end_date = as.Date(sprintf("%04d-%02d-%02d", trmyrdy, trmmody, trmdady)),
    individual_log_milex = ifelse(milex_int > 0, log(ifelse(milex_int > 0, milex_int, NA_real_)), NA_real_),
    model_log_milex_mean = ifelse(model_milex_mean > 0, log(model_milex_mean), NA_real_),
    ratio_to_a = safe_ratio(milex_int, milex_a), ratio_to_b = safe_ratio(milex_int, milex_b),
    ratio_to_stronger = safe_ratio(milex_int, pmax(milex_a, milex_b)),
    ratio_to_weaker = safe_ratio(milex_int, pmin(milex_a, milex_b)),
    category_by_id = unname(cat_map[as.character(intervener_category_id)]),
    category_label_mismatch = trimws(category_label_source) != category_by_id &
       !(intervener_category_id == 6 & trimws(category_label_source) == "none of above"),
    category_6 = intervener_category_id == 6,
    intervener_is_disputant = intervener_COW == statea_COW | intervener_COW == stateb_COW,
    multi_phase = source_crisis_count > 1,
    peace_description = ifelse(recurrence_observed == 1,
      paste0(sprintf("%.3f", peace_years), " years to recurrence"),
      paste0("At least ", sprintf("%.3f", peace_years), " years (right-censored)")),
    long_peace = peace_years >= long_years,
    short_peace = recurrence_observed == 1 & peace_years <= short_years,
    low_model_milex = is_yes(model_milex_mean <= q_milex),
    weak_vs_both = is_yes(ratio_to_weaker < 1),
    weak_vs_stronger = is_yes(ratio_to_stronger < 1),
    A_dem_ties_long = is_yes(regime_intervener == 1 & ties_to_both == 1 & long_peace),
    B1_low_model_dem_short = is_yes(regime_intervener == 1 & low_model_milex & milex_int <= q_milex & short_peace),
    B2_weaker_both_dem_short = is_yes(regime_intervener == 1 & weak_vs_both & short_peace),
    B3_weaker_strong_dem_short = is_yes(regime_intervener == 1 & weak_vs_stronger & short_peace),
    C_communication_long = is_yes(regime_intervener == 1 & model_transparency >= q_trans & model_personalism <= q_pers & long_peace),
    D_deterrence_long = is_yes(regime_intervener == 1 & ratio_to_stronger >= 1 & intervener_category_id %in% c(2,4) & long_peace),
    E_dem_ties_short = is_yes(regime_intervener == 1 & ties_to_both == 1 & short_peace),
    F_weak_both_dem_long = is_yes(regime_intervener == 1 & weak_vs_both & long_peace),
    G_communication_short = is_yes(regime_intervener == 1 & model_transparency >= q_trans & model_personalism <= q_pers & short_peace))
stopifnot(!anyDuplicated(d$record_id))
rules <- c(A_dem_ties_long = "A. Democratic intervener with alliance ties to both sides and long peace",
           B1_low_model_dem_short = "B1. Democratic intervener, low model-average spending, and short peace",
           B2_weaker_both_dem_short = "B2. Democratic intervener spends less than both sides and peace is short",
           B3_weaker_strong_dem_short = "B3. Democratic intervener spends less than the higher-spending side and peace is short",
           C_communication_long = "C. High transparency, low personalism, and long peace",
           D_deterrence_long = "D. Military spending advantage, assurance or intimidation, and long peace",
           E_dem_ties_short = "E. Alliance ties to both sides and short peace (comparison)",
           F_weak_both_dem_long = "F. Lower military spending than both sides and long peace (comparison)",
           G_communication_short = "G. High transparency, low personalism, and short peace (comparison)")
d$query_groups <- apply(d[names(rules)], 1, function(z) paste(unname(rules[as.logical(z)]), collapse = " | "))
d$record_notes <- vapply(seq_len(nrow(d)), function(i) {
  z <- d[i, ]; n <- character()
  if (z$category_6) n <- c(n, "Category 6: none of the listed intervention types. Verify the actor’s role.")
  if (isTRUE(z$category_label_mismatch)) n <- c(n, "Source category label and numeric code differ.")
  if (isTRUE(z$intervener_is_disputant)) n <- c(n, "This country is also a disputant in this dyad.")
  if (!z$in_cox_main) n <- c(n, "Outside the current main model sample.")
  if (!z$in_cox_ties) n <- c(n, "Outside the current alliance interaction model sample.")
  if (z$multi_phase) n <- c(n, "Merged crisis. Country attributes are measured at the end of the original phase.")
  if (z$num_of_intervener > 1) n <- c(n, "Multiple interveners. Individual attributes and model averages are reported separately.")
  if (is.na(z$milex_int)) n <- c(n, "Individual military spending is missing.")
  if (!is.na(z$milex_int) && z$milex_int == 0) n <- c(n, "Recorded military spending is zero. Its natural logarithm is undefined.")
  paste(n, collapse = " | ")
}, character(1))
front <- c("query_groups", "record_id", "spell_id", "crisno", "crisname", "combined_crisno", "crdynum", "namea", "nameb", "intervener",
           "attribute_year", "spell_end_date", "peace_description", "peace_years", "recurrence_observed", "next_crisno", "next_crisname", "next_trg_date",
           "intervener_category_id", "category_label_source", "regime_intervener", "ties_to_both", "alliance_with_a", "alliance_with_b", "milex_int", "individual_log_milex",
           "milex_a", "milex_b", "ratio_to_a", "ratio_to_b", "ratio_to_stronger", "ratio_to_weaker", "v2xnp_pres", "v2x_civlib", "v2x_polyarchy", "v2x_freexp_altinf",
           "model_milex_mean", "model_log_milex_mean", "model_regime_any", "model_ties_any", "model_personalism", "model_human_rights", "model_electoral_democracy", "model_transparency",
           "num_of_intervener", "all_recorded_interveners", "in_cox_main", "in_cox_ties", "record_notes")
d <- d %>% select(all_of(front), everything()) %>% arrange(crisno, crdynum, intervener_COW)
candidate <- d %>% filter(query_groups != "")
counts <- bind_rows(lapply(names(rules), function(rule) {
  z <- d[d[[rule]], ]; z_main <- z[z$in_cox_main, ]; z_ties <- z[z$in_cox_ties, ]
  data.frame(rule, description = unname(rules[[rule]]), rows = nrow(z),
    peace_spells = n_distinct(z$spell_id), icb_crises = n_distinct(z$crisno),
    main_sample_spells = n_distinct(z_main$spell_id), ties_sample_spells = n_distinct(z_ties$spell_id),
    main_sample_active_rows = sum(z_main$intervener_category_id %in% c(2,3,4)))
}))

# Explicit review priorities, not additional statistical restrictions or evidence of mechanisms.
choices <- data.frame(
  spell_id = c(rep("5_413",4), "8_287", "8_295", "12_64", "88_64", "140_180", "167_397", "170_397", "376_235", "376_235", "174_423", "187_458", "187_458"),
  intervener_COW = c(160,140,155,2,2,2,2,2,200,212,212,94,2,2,220,375),
  review_reason = c(rep("Priority for A. Each democratic intervener had alliance ties to both parties. All four are coded as assurance interveners.",4),
    "Compare with Beagle Channel II. The same U.S. intervener had alliance ties to both parties, and the first peace spell was short.",
    "Compare with Beagle Channel I. The second peace spell was longer, and the coded intervention type and mix of recorded interveners changed.",
    "Candidate for B. U.S. military spending was below that of Britain and Germany, and model-average spending was in the bottom quartile. The U.S. is a case of lower relative spending.",
    "Another dyad in the Munich crisis. U.S. spending was below Germany’s only. Analyze this dyad separately from Britain–Germany.",
    "Broader candidate for B. British military spending was about one tenth of U.S. spending and exceeded North Vietnam’s.",
    "Candidate for B pending historical review. Luxembourg spent less than both sides. Its category 6 code leaves its mediation role open.",
    "Long-peace comparison from a different dyad in the same crisis, outside the main model sample.",
    "Costa Rica spent less than either party and had alliance ties to both. Peace lasted at least 10 years and the U.S. also intervened.",
    "Same peace spell as Costa Rica. Both countries participated and the outcome is shared.",
    "Deterrence lead. A democratic intervener with high relative military spending, ties to both sides, and an intimidation code was present before a long peace spell.",
    "Communication lead. The diplomatic intervener had high transparency and low personalism. Verify which treaties underlie the coded alliance ties to both sides.",
    "Same Russia–Georgia crisis. Finland spent less than Russia and more than Georgia. Multiple countries intervened."),
  stringsAsFactors = FALSE)
choices$review_order <- seq_len(nrow(choices))
shortlist <- choices %>% inner_join(d, by = c("spell_id", "intervener_COW")) %>% arrange(review_order)
stopifnot(nrow(shortlist) == nrow(choices))

notes <- data.frame(topic = c("Data version", "Source tables and unit of observation", "Long peace", "Short peace", "Right censoring", "Recurrence", "Democracy", "Alliance ties to both parties", "Same intervener requirement", "B1. Low model-average spending", "B2. Lower spending than both parties", "B3. Lower spending than the higher-spending party", "Nominal military expenditure", "Model-average and individual expenditure", "C and G. Institutional thresholds", "D. Deterrence lead", "Category 6", "Source category labels", "Interveners also listed as disputants", "Merged crises", "Estimation samples", "Multiple interveners", "Model results and case selection", "Mechanism evidence", "Scope of the extract", "Rerunning the queries"),
  explanation = c(
    paste0("Data rebuilt on November 16, 2026 and checked against ", model_run, " for duration, event status, and covariates across all 805 peace spells."),
    "The icb_dyad8 table from Duration_for run.Rmd, which retains individual attributes, is joined to the crisis summary and the spell audit produced by .dm_prepare. Each row identifies an original crisis, dyad record, and intervener. Multiple rows can describe one crisis.",
    paste0("Adjustable screening threshold: at least ", long_years, " observed years of peace. This cutoff is for case selection."),
    paste0("The next ICB crisis is observed within ", short_years, " years, inclusive. A spell censored before the cutoff does not qualify as short peace."),
    "Follow-up is capped at 10 elapsed years and can end sooner, including at the December 31, 2020 study cutoff. Event = 0 indicates the dyad remained free of an observed recurrence at least through the recorded duration.",
    "Recurrence is the next ICB crisis involving the same dyad. The next crisis can involve a different dispute or issue and need not be an armed conflict.",
    "The existing model codes an individual intervener as democratic when v2x_regime_amb > 4.",
    "ties_to_both = 1 indicates the COW alliance data record ties between the intervener and each party in the crisis termination year. Coverage follows the original missing-data coding from 2013 onward.",
    "Query A requires regime_intervener = 1 and ties_to_both = 1 on the same individual intervener record.",
    paste0("The 25th percentile of mean intervener spending across the 510 main-model spells is ", format(q_milex, scientific=FALSE), ". B1 requires both model-average spending and individual democratic intervener spending at or below this cutoff, plus recurrence within two years. This cutoff measures low spending in the model sample."),
    "The democratic intervener’s military spending is below the smaller of the two parties’ expenditures. The comparison requires both parties to have positive, observed values.",
    "The democratic intervener’s military spending is below the larger of the two parties’ expenditures. This includes B2 and cases where the intervener outspends only the lower-spending party.",
    "Military spending is reported in original nominal NMC units. Cross-year comparisons are sensitive to price changes. Zero spending is retained and its logarithm is blank.",
    "The model averages military spending across intervener and phase records in each spell before taking the natural logarithm. Individual spending is also available.",
    paste0("Across main-model peace spells, mean Transparency is at or above the 75th percentile (", signif(q_trans,6), "), and mean Personalism is at or below the 25th percentile (", signif(q_pers,6), "). Query C selects long peace spells and G selects short ones for comparison."),
    "The democratic intervener spends at least as much as each party, is coded as category 2 (assurance) or 4 (intimidation), and is associated with a long peace spell.",
    "Category 6 (none of the above) is retained and flagged. Review the historical record for the actor’s role.",
    "Original text and numeric category codes are retained. Differences are flagged. Query D uses the existing numeric codes. The historical coding in the prompt_run source has not been independently verified here.",
    "Source records listing a country both as an intervener and as a party to that dyad are flagged.",
    "For merged crises, the peace spell starts at the end of the combined crisis. Individual covariates come from the end year of the original phase. Both sets of dates and the original crisis IDs are available.",
    "Records outside the fitted samples are retained and flagged. The main model has 510 spells and the alliance interaction model has 504.",
    "Multiple interveners share the same peace outcome. The record does not identify the contribution of each country.",
    "The democracy main effect and democracy-by-alliance interaction are statistically insignificant. The democracy-by-log-expenditure coefficient is positive. Higher transparency and lower personalism have more consistent associations with lower recurrence. See Model Results.",
    "Use these records to identify historical sources and comparison cases. Establishing communication, deterrence, or relationship change requires evidence about what happened during or after the intervention. Baseline alliances describe preexisting ties.",
    "This extract uses the existing data construction and fitted model results.",
    "Run Analysis/query_icb_cases.R from the project root to regenerate the CSVs. The script defines the duration cutoffs in long_years and short_years. ICB_CASE_MODEL_RUN selects the saved model run. The workbook is a snapshot of this extract."), stringsAsFactors=FALSE)
coef <- read.csv(file.path(model_dir, "coefficients_cluster_robust.csv"))
model_reference <- coef %>% filter(
  (grepl("_main_", model) & term %in% names(module$.dm_traits)) |
  (model %in% c("dt_milex_regime_intervener", "cox_milex_regime_intervener", "dt_ties_regime_intervener", "cox_ties_regime_intervener") & grepl(":", term)))
write_csv <- function(z, name) write.csv(z, file.path(out, paste0(name, ".csv")), row.names = FALSE, na = "", fileEncoding = "UTF-8")
write_csv(d, "all_intervener_spell_records")
write_csv(candidate, "candidate_records")
write_csv(d %>% filter(A_dem_ties_long), "A_democratic_ties_long")
write_csv(d %>% filter(B1_low_model_dem_short | B2_weaker_both_dem_short | B3_weaker_strong_dem_short), "B_weak_democratic_short")
write_csv(shortlist, "shortlist")
write_csv(counts, "query_counts")
write_csv(notes, "screening_notes")
write_csv(model_reference, "selected_model_results")
write_csv(membership, "model_sample_membership")
cat("Output:", out, "\nRows:", nrow(d), "Candidates:", nrow(candidate), "Shortlist:", nrow(shortlist), "\n")
print(counts, row.names=FALSE)

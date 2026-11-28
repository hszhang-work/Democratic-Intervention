# Model-only module. The supplied crisis_dyad_duration is never overwritten.
# Run from the Democratic-Intervention R project:
# source(here::here("Analysis", "duration_models_updated.R"))
# duration_results <- run_duration_models(crisis_dyad_duration)
#
# References: Beardsley (2008), pp. 730, 733, Figure 3;
# Box-Steffensmeier & Jones (2004), chapters 5, 7, 8 and 10.
# https://stat.ethz.ch/R-manual/R-devel/library/survival/html/coxph.html
# https://stat.ethz.ch/R-manual/R-devel/library/survival/html/survfit.coxph.html
# https://sandwich.r-forge.r-project.org/reference/vcovCL.html

.dm_traits <- c(
  regime_intervener = "Regime Type",
  v2xnp_pres = "Personalism",
  v2x_civlib = "Human Rights",
  v2x_polyarchy = "Electoral Democracy",
  v2x_freexp_altinf = "Transparency"
)
.dm_controls <- c("regime_diff", "coldwar", "milexratio",
                  "contiguous_intervener", "contiguous_actors", "gravcr", "protrac")
.dm_covariates <- unique(c(names(.dm_traits), .dm_controls, "ties_to_both", "milex_int"))

.dm_check <- function(ok, message) {
  if (!isTRUE(ok)) stop(message, call. = FALSE)
}

.dm_prepare <- function(panel, horizon = 10, study_end = as.Date("2020-12-31")) {
  required <- c("dyadnum", "combined_crisno", "year", "duration", "onset",
                "trm_date", "next_trg_date", "num_of_intervener", .dm_covariates)
  missing <- setdiff(required, names(panel))
  .dm_check(!length(missing), paste("Missing panel columns:", paste(missing, collapse = ", ")))
  .dm_check(nrow(panel) > 0, "The input panel is empty.")
  .dm_check(!any(vapply(panel[required], is.list, logical(1))),
            "A required scalar column is a list. Do not use crdynum as the spell ID.")
  .dm_check(inherits(panel$trm_date, "Date") && inherits(panel$next_trg_date, "Date"),
            "trm_date and next_trg_date must be Date columns.")
  keys <- c("dyadnum", "combined_crisno", "year", "duration", "onset", "trm_date")
  .dm_check(all(stats::complete.cases(panel[keys])), "Missing time, event or ID values.")
  numeric_cols <- setdiff(required, c("trm_date", "next_trg_date", "regime_diff"))
  .dm_check(all(vapply(panel[numeric_cols], is.numeric, logical(1))),
            "Required numeric variables must be numeric, not character/factor.")
  .dm_check(!any(vapply(panel[c(numeric_cols, "trm_date", "next_trg_date")],
                       function(x) any(is.infinite(x)), logical(1))),
            "Infinite values found. Resolve these in the supplied panel before modeling.")
  .dm_check(all(panel$duration %in% 0:horizon), "duration must be an integer from 0 to 10.")
  .dm_check(all(panel$onset %in% 0:1), "onset must be 0 or 1.")
  .dm_check(all(panel$year == as.integer(format(panel$trm_date, "%Y")) + panel$duration),
            "year is inconsistent with trm_date + duration.")
  d <- as.data.frame(panel[required])
  d$us_intervener <- if ("intervener_COW" %in% names(panel))
    vapply(panel$intervener_COW, function(x) {
      if (!length(x) || all(is.na(x))) return(NA)
      any(x == 2, na.rm = TRUE)
    }, logical(1)) else NA
  d$regime_diff <- as.character(d$regime_diff)
  .dm_check(all(is.na(d$regime_diff) | d$regime_diff %in% c("0", "1", "2")),
            "regime_diff must be 0, 1 or 2 (or NA).")
  binary <- c("regime_intervener", "coldwar", "ties_to_both", "contiguous_intervener",
              "contiguous_actors", "gravcr", "protrac")
  .dm_check(all(vapply(d[binary], function(x) all(is.na(x) | x %in% 0:1), logical(1))),
            "A binary covariate contains a value other than 0, 1 or NA.")
  .dm_check(all(is.na(d$num_of_intervener) |
                  (d$num_of_intervener >= 0 & d$num_of_intervener %% 1 == 0)),
            "num_of_intervener must be a nonnegative count.")
  .dm_check(all(is.na(d$milex_int) | d$milex_int >= 0), "Negative military expenditure found.")
  .dm_check(all(is.na(d$milexratio) | d$milexratio >= 1), "milexratio must be at least 1.")
  d$spell_id <- paste(d$dyadnum, d$combined_crisno, sep = "_")
  .dm_check(!anyDuplicated(d[c("spell_id", "duration")]),
            "Duplicate spell-duration rows found. They cannot be counted twice.")
  d <- d[order(d$dyadnum, d$trm_date, d$combined_crisno, d$duration), ]
  groups <- split(seq_len(nrow(d)), d$spell_id)
  fixed <- c(.dm_covariates, "trm_date", "next_trg_date", "num_of_intervener", "us_intervener")
  for (ii in groups) {
    z <- d[ii, ]
    .dm_check(identical(as.integer(z$duration), 0L:as.integer(max(z$duration))),
              paste("Incomplete duration sequence for spell", z$spell_id[1]))
    .dm_check(sum(z$onset) <= 1 && (!any(z$onset == 1) || tail(z$onset, 1) == 1),
              paste("Event is repeated or followed by risk rows in spell", z$spell_id[1]))
    bad <- fixed[vapply(z[fixed], function(x) dplyr::n_distinct(x) != 1L, logical(1))]
    .dm_check(!length(bad), paste("Covariates vary within spell", z$spell_id[1],
                                ":", paste(bad, collapse = ", ")))
    if (any(z$onset == 1)) {
      .dm_check(!is.na(z$next_trg_date[1]), "An observed recurrence has no next_trg_date.")
      .dm_check(z$next_trg_date[1] >= z$trm_date[1], "A recurrence predates crisis termination.")
      .dm_check(as.integer(format(z$next_trg_date[1], "%Y")) == tail(z$year, 1),
                "An event year disagrees with next_trg_date.")
    }
  }
  d$regime_diff <- factor(d$regime_diff, levels = c("0", "1", "2"))
  d$time_at_risk <- as.numeric(d$duration)
  spells <- dplyr::bind_rows(lapply(groups, function(ii) {
    z <- d[ii, ]
    s <- z[1, setdiff(names(z), c("year", "duration", "onset", "time_at_risk")), drop = FALSE]
    s$panel_event <- max(z$onset)
    s$last_duration <- max(z$duration)
    s$last_year <- max(z$year)
    s
  }))
  spells <- spells[order(spells$dyadnum, spells$trm_date, spells$combined_crisno), ]
  # Count retained spells before selecting intervened cases or complete cases.
  spells$observed_spell_order <- ave(seq_len(nrow(spells)), spells$dyadnum, FUN = seq_along)
  spells$spell_order_group <- factor(pmin(spells$observed_spell_order, 5), levels = 1:5)
  spells$has_intervener <- !is.na(spells$num_of_intervener) & spells$num_of_intervener > 0
  obs_end <- pmin(as.Date(paste0(spells$last_year, "-12-31")), study_end)
  censor_years <- pmin(horizon, as.numeric(obs_end - spells$trm_date) / 365.25)
  .dm_check(all(censor_years >= 0), "A crisis ends after the observation window.")
  gap_years <- as.numeric(spells$next_trg_date - spells$trm_date) / 365.25
  spells$event <- as.integer(spells$panel_event == 1 & !is.na(gap_years) & gap_years <= censor_years)
  spells$time <- censor_years
  spells$time[spells$event == 1] <- gap_years[spells$event == 1]
  spells$event_recensored <- spells$panel_event == 1 & spells$event == 0
  spells$cox_eligible <- spells$has_intervener & (spells$time > 0 | spells$event == 1)
  # Same-day events retain time=0 in right-censored Surv(time, event).
  # They are not dropped or moved to year 1. No log(time) is used below.
  d$spell_order_group <- spells$spell_order_group[match(d$spell_id, spells$spell_id)]
  dt <- d[d$spell_id %in% spells$spell_id[spells$has_intervener], ]
  cx <- spells[spells$cox_eligible, ]
  .dm_check(nrow(dt) > 0 && nrow(cx) > 0, "No intervention-only observations available.")
  list(dt = dt, cox = cx, audit = spells)
}

.dm_formula <- function(family, kind, x, stratify_cox = FALSE) {
  interaction <- switch(kind,
    main = c(x, "log(milex_int)"),
    milex = paste0(x, " * log(milex_int)"),
    ties = c(paste0(x, " * ties_to_both"), "log(milex_int)"),
    time = if (family == "dt") c(paste0(x, " * time_at_risk"), "log(milex_int)")
           else c(x, paste0("tt(", x, ")"), "log(milex_int)")
  )
  rhs <- c(interaction, .dm_controls)
  if (family == "dt") rhs <- c(rhs, "time_at_risk", "I(time_at_risk^2)", "I(time_at_risk^3)")
  if (family == "cox" && stratify_cox) rhs <- c(rhs, "strata(spell_order_group)")
  lhs <- if (family == "dt") "onset" else "Surv(time, event)"
  f <- stats::as.formula(paste(lhs, "~", paste(rhs, collapse = " + ")))
  environment(f) <- asNamespace("survival")
  f
}

.dm_fit <- function(data, family, kind, x, link, stratify_cox) {
  f <- .dm_formula(family, kind, x, stratify_cox)
  vars <- all.vars(f)
  # The natural logarithm requires positive military expenditure.
  eligible <- stats::complete.cases(data[vars]) & data$milex_int > 0
  dd <- droplevels(data[eligible, ])
  .dm_check(nrow(dd) > 0, "No complete cases.")
  event_name <- if (family == "dt") "onset" else "event"
  .dm_check(sum(dd[[event_name]]) > 0 && sum(dd[[event_name]] == 0) > 0,
            "The complete-case sample needs both events and nonevents/censored spells.")
  .dm_check(dplyr::n_distinct(dd$dyadnum) > 1, "At least two dyad clusters are needed.")
  .dm_check(dplyr::n_distinct(dd[[x]]) > 1, "The focal trait has no variation.")
  if (family == "dt") {
    fit <- stats::glm(f, data = dd, family = stats::binomial(link),
                      na.action = stats::na.fail, control = stats::glm.control(maxit = 100))
    .dm_check(fit$converged, "GLM did not converge.")
    v <- sandwich::vcovCL(fit, cluster = dd$dyadnum, type = "HC1", cadjust = TRUE)
  } else {
    fit <- survival::coxph(f, data = dd, ties = "efron", cluster = dyadnum,
                           robust = TRUE, x = TRUE, y = TRUE, model = kind != "time",
                           tt = if (kind == "time") function(x, t, ...) x * t else NULL,
                           na.action = stats::na.fail, singular.ok = FALSE)
    v <- stats::vcov(fit)
  }
  .dm_check(all(is.finite(stats::coef(fit))) && all(is.finite(v)),
            "Non-estimable coefficients or covariance. Do not interpret this model.")
  list(fit = fit, vcov = v, sample = dd, family = family, kind = kind, x = x,
       formula = paste(deparse(f), collapse = " "))
}

.dm_coefficients <- function(m, id) {
  b <- stats::coef(m$fit)
  se <- sqrt(diag(m$vcov))
  z <- b / se
  p <- 2 * stats::pnorm(abs(z), lower.tail = FALSE)
  data.frame(model = id, term = names(b), estimate = unname(b), std.error = se,
             statistic = z, p.value = p, conf.low = b - 1.96 * se,
             conf.high = b + 1.96 * se,
             significance = ifelse(p < .001, "***", ifelse(p < .01, "**",
                                     ifelse(p < .05, "*", ifelse(p < .1, "+", "")))),
             row.names = NULL)
}

.dm_reference <- function(m) {
  s <- m$sample[!duplicated(m$sample$spell_id), ]
  r <- s[1, , drop = FALSE]
  vars <- intersect(all.vars(stats::delete.response(stats::terms(m$fit))), names(s))
  binary <- c("regime_intervener", "coldwar", "ties_to_both", "contiguous_intervener",
              "contiguous_actors", "gravcr", "protrac")
  for (v in vars) {
    a <- s[[v]][!is.na(s[[v]])]
    if (!length(a)) next
    if (is.factor(a) || v %in% binary) {
      tab <- table(a)
      value <- names(tab)[which.max(tab)]
      r[[v]] <- if (is.factor(a)) factor(value, levels = levels(s[[v]])) else as.numeric(value)
    } else r[[v]] <- stats::median(a)
  }
  r
}

.dm_grid <- function(m, kind, horizon, trim_milex) {
  s <- m$sample[!duplicated(m$sample$spell_id), ]
  x <- m$x
  vals <- if (x == "regime_intervener") c(0, 1) else range(s[[x]])
  lev <- if (x == "regime_intervener") {
    c("Non-Democracy", "Democracy")
  } else {
    paste0(c("Low ", "High "), .dm_traits[[x]], " (", c("min ", "max "),
           format(signif(vals, 3), trim = TRUE), ")")
  }
  axis_values <- switch(kind,
    milex = {
      bounds <- stats::quantile(s$milex_int, trim_milex, names = FALSE)
      grid <- exp(seq(log(bounds[1]), log(bounds[2]), length.out = 80))
      grid[c(1, length(grid))] <- bounds
      grid
    },
    ties = c(0, 1), time = seq(0, horizon, by = .1))
  axis_name <- switch(kind, milex = "milex_int", ties = "ties_to_both", time = "time_at_risk")
  idx <- expand.grid(axis = axis_values, trait = seq_along(vals))
  nd <- .dm_reference(m)[rep(1, nrow(idx)), , drop = FALSE]
  nd[[axis_name]] <- idx$axis
  nd[[x]] <- vals[idx$trait]
  if (kind != "time") nd$time_at_risk <- horizon
  nd$scenario <- factor(lev[idx$trait], levels = lev)
  nd$plot_x <- idx$axis
  rownames(nd) <- NULL
  nd
}

.dm_dt_prediction <- function(m, nd) {
  X <- stats::model.matrix(stats::delete.response(stats::terms(m$fit)), nd,
                           contrasts.arg = m$fit$contrasts, xlev = m$fit$xlevels)
  X <- X[, names(stats::coef(m$fit)), drop = FALSE]
  eta <- drop(X %*% stats::coef(m$fit))
  variance <- rowSums((X %*% m$vcov) * X)
  .dm_check(all(variance >= -1e-8), "Prediction variance is negative.")
  se <- sqrt(pmax(variance, 0))
  inv <- m$fit$family$linkinv
  data.frame(estimate = inv(eta), conf.low = inv(eta - 1.96 * se),
             conf.high = inv(eta + 1.96 * se))
}

.dm_cox_prediction <- function(m, nd, horizon) {
  # survfit propagates baseline-hazard AND coefficient uncertainty, inheriting clustering.
  # Coefficient-only simulation with a fixed baseline would understate uncertainty.
  if ("strata(spell_order_group)" %in% attr(stats::terms(m$fit), "term.labels")) {
    ss <- m$sample[m$sample$spell_order_group == nd$spell_order_group[1], ]
  } else ss <- m$sample
  .dm_check(max(ss$time) >= horizon, "No follow-up support at 10 years in this sample/stratum.")
  sf <- survival::survfit(m$fit, newdata = nd, conf.type = "log-log", conf.int = .95)
  z <- summary(sf, times = horizon, extend = FALSE)
  .dm_check(length(z$surv) == nrow(nd), "Cox prediction/grid alignment failed.")
  data.frame(estimate = 1 - as.numeric(z$surv), conf.low = 1 - as.numeric(z$upper),
             conf.high = 1 - as.numeric(z$lower))
}

.dm_plot <- function(pred, m, horizon) {
  colors <- c("#F8766D", "#00BFC4")
  legend_title <- .dm_traits[[m$x]]
  if (m$kind == "ties") {
    pred$plot_x <- factor(pred$plot_x, levels = c(0, 1),
                          labels = c("No Ties", "Ties to Both Sides"))
    dodge <- ggplot2::position_dodge(width = .2)
    p <- ggplot2::ggplot(pred, ggplot2::aes(x = plot_x, y = estimate, color = scenario)) +
      ggplot2::geom_point(position = dodge, size = 3) +
      ggplot2::geom_errorbar(ggplot2::aes(ymin = conf.low, ymax = conf.high),
                             position = dodge, width = .1)
  } else {
    if (m$kind == "milex") {
      # Plot one tick per estimated spell, within the displayed prediction range.
      s <- m$sample[!duplicated(m$sample$spell_id), ]
      x <- s$milex_int
      limits <- range(pred$plot_x)
      rug <- data.frame(plot_x = x[x >= limits[1] & x <= limits[2]])
    } else {
      # Use observed annual risk intervals, not the prediction grid.
      rug <- data.frame(plot_x = m$sample$time_at_risk)
    }
    p <- ggplot2::ggplot(pred, ggplot2::aes(x = plot_x, y = estimate,
                                            color = scenario, fill = scenario)) +
      ggplot2::geom_ribbon(ggplot2::aes(ymin = conf.low, ymax = conf.high),
                           alpha = .15, color = NA) +
      ggplot2::geom_line(linewidth = 1) +
      ggplot2::geom_rug(data = rug, ggplot2::aes(x = plot_x), inherit.aes = FALSE,
                        sides = "b", color = "black", alpha = .2)
    if (m$kind == "milex") {
      p <- p + ggplot2::scale_x_log10(labels = scales::label_number(big.mark = ","))
    } else {
      p <- p + ggplot2::scale_x_continuous(breaks = seq(0, horizon, 2))
    }
  }
  ylab <- if (m$family == "cox") "Predicted recurrence probability within 10 elapsed years"
          else if (m$kind == "time") "Conditional probability of crisis recurrence"
          else "Conditional recurrence probability at duration = 10"
  xlab <- switch(m$kind, ties = "Ties to Both Sides",
                 milex = "Mean intervener military expenditure (log scale)",
                 time = "Years since crisis termination (0 = termination year)")
  p + ggplot2::scale_color_manual(name = legend_title, values = colors) +
    ggplot2::scale_fill_manual(name = legend_title, values = colors) +
    ggplot2::scale_y_continuous(labels = scales::percent_format()) +
    ggplot2::coord_cartesian(ylim = c(0, min(1, max(pred$conf.high, na.rm = TRUE) * 1.05))) +
    ggplot2::labs(x = xlab, y = ylab) +
    ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(legend.position = "bottom")
}

.dm_support <- function(m, id) {
  s <- m$sample[!duplicated(m$sample$spell_id), ]
  event <- if (m$family == "cox") s$event else vapply(s$spell_id, function(k)
    max(m$sample$onset[m$sample$spell_id == k]), numeric(1))
  high_trait <- if (m$x == "regime_intervener") s[[m$x]] == 1 else
    s[[m$x]] >= stats::quantile(s[[m$x]], .75)
  high_milex <- s$milex_int >= stats::quantile(s$milex_int, .90)
  grouping <- if (m$kind == "ties") paste0("ties=", s$ties_to_both, "; high_trait=", high_trait)
              else if (m$kind == "milex") paste0("high_milex=", high_milex, "; high_trait=", high_trait)
              else rep("all", nrow(s))
  bins <- split(seq_len(nrow(s)), grouping)
  dplyr::bind_rows(lapply(names(bins), function(nm) {
    ii <- bins[[nm]]
    data.frame(model = id, group = nm, spells = length(ii), events = sum(event[ii]),
               proportion_with_us_intervener = if (all(is.na(s$us_intervener[ii]))) NA_real_
                                                else mean(s$us_intervener[ii], na.rm = TRUE),
               trait_min = min(s[[m$x]][ii]), trait_max = max(s[[m$x]][ii]),
               milex_min = min(s$milex_int[ii]), milex_median = stats::median(s$milex_int[ii]),
               milex_max = max(s$milex_int[ii]))
  }))
}

run_duration_models <- function(crisis_dyad_duration,
                                output_dir = here::here("Output"),
                                main_link = "logit", time_link = "probit",
                                trim_milex = c(.05, .95),
                                stratify_cox = FALSE, fit_cox_time = TRUE,
                                make_figures = TRUE, study_end = as.Date("2020-12-31")) {
  packages <- c("dplyr", "survival", "sandwich", "ggplot2", "scales", "here")
  absent <- packages[!vapply(packages, requireNamespace, quietly = TRUE, FUN.VALUE = logical(1))]
  .dm_check(!length(absent), paste("Install required packages:", paste(absent, collapse = ", ")))
  .dm_check(main_link %in% c("logit", "probit", "cloglog") &&
              time_link %in% c("logit", "probit", "cloglog"), "Unsupported binary link.")
  .dm_check(length(trim_milex) == 2 && all(is.finite(trim_milex)) &&
              0 <= trim_milex[1] && trim_milex[1] < trim_milex[2] && trim_milex[2] <= 1,
            "trim_milex must contain two increasing probabilities.")
  horizon <- 10
  # Keep each run separate, so a failed model cannot leave an old figure looking current.
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  run_dir <- tempfile(paste0("duration_models_", format(Sys.time(), "%Y%m%d_%H%M%S"), "_"),
                       tmpdir = normalizePath(output_dir))
  dir.create(run_dir)
  for (sub in c("figures", "tables", "models")) dir.create(file.path(run_dir, sub))
  save_csv <- function(x, name) utils::write.csv(x, file.path(run_dir, "tables", paste0(name, ".csv")),
                                               row.names = FALSE, na = "")
  data <- .dm_prepare(crisis_dyad_duration, horizon, study_end)
  save_csv(data$audit, "spell_audit")
  save_csv(data$dt, "discrete_time_analysis_data")
  save_csv(data$cox, "cox_analysis_data")
  risk_support <- data$dt |>
    dplyr::group_by(duration) |>
    dplyr::summarise(rows_at_risk = dplyr::n(), events = sum(onset), .groups = "drop")
  save_csv(risk_support, "duration_risk_support_before_complete_case_selection")
  audit_summary <- data.frame(
    measure = c("Input rows", "Input spells", "Spells with interveners", "DT rows", "DT events",
                "Cox spells", "Cox events", "Panel events censored at exact Cox cutoff",
                "Same-day Cox events", "Nonintervened/unknown-count spells excluded"),
    value = c(nrow(crisis_dyad_duration), nrow(data$audit), sum(data$audit$has_intervener),
              nrow(data$dt), sum(data$dt$onset), nrow(data$cox), sum(data$cox$event),
              sum(data$cox$event_recensored), sum(data$cox$event == 1 & data$cox$time == 0),
              sum(!data$audit$has_intervener)))
  save_csv(audit_summary, "sample_summary")
  models <- list(); coefficients <- list(); statuses <- list(); predictions <- list()
  ph_tests <- list(); supports <- list(); manifests <- list(); messages <- list(); samples <- list()
  refs <- list()
  for (family in c("dt", "cox")) {
    kinds <- if (family == "dt" || fit_cox_time) c("main", "milex", "ties", "time")
             else c("main", "milex", "ties")
    for (kind in kinds) for (x in names(.dm_traits)) {
      id <- paste(family, kind, x, sep = "_")
      message("Fitting ", id)
      warnings_seen <- character()
      dd <- if (family == "dt") data$dt else data$cox
      link <- if (kind == "time") time_link else main_link
      m <- tryCatch(withCallingHandlers(
        .dm_fit(dd, family, kind, x, link, stratify_cox),
        warning = function(w) { warnings_seen <<- c(warnings_seen, conditionMessage(w));
                                invokeRestart("muffleWarning") }), error = function(e) e)
      if (inherits(m, "error")) {
        statuses[[id]] <- data.frame(model = id, status = "FAILED", rows = NA, spells = NA,
                                     dyads = NA, events = NA, parameters = NA, formula = NA,
                                     detail = conditionMessage(m))
        messages[[id]] <- data.frame(model = id, stage = "fit", message = conditionMessage(m))
        next
      }
      severe <- any(grepl("infinite|did not converge|failed to converge|singular", warnings_seen,
                           ignore.case = TRUE))
      status <- if (severe) "UNSTABLE" else if (length(warnings_seen)) "WARNING" else "OK"
      models[[id]] <- m
      coefficients[[id]] <- .dm_coefficients(m, id)
      statuses[[id]] <- data.frame(model = id, status = status, rows = nrow(m$sample),
        spells = dplyr::n_distinct(m$sample$spell_id), dyads = dplyr::n_distinct(m$sample$dyadnum),
        events = sum(m$sample[[if (family == "dt") "onset" else "event"]]),
        parameters = length(stats::coef(m$fit)), formula = m$formula,
        detail = paste(unique(warnings_seen), collapse = " | "))
      samples[[id]] <- data.frame(model = id, spell_id = unique(m$sample$spell_id))
      supports[[id]] <- .dm_support(m, id)
      ref <- .dm_reference(m)
      ref_vars <- intersect(.dm_covariates, all.vars(stats::delete.response(stats::terms(m$fit))))
      refs[[id]] <- data.frame(model = id, variable = ref_vars,
                               value = vapply(ref[ref_vars], as.character, character(1)))
      if (length(warnings_seen)) messages[[id]] <- data.frame(model = id, stage = "fit",
                                                             message = unique(warnings_seen))
      if (family == "cox" && kind != "time" && !severe) {
        ph <- tryCatch(survival::cox.zph(m$fit, transform = "km"), error = function(e) e)
        if (!inherits(ph, "error")) {
          ph_tests[[id]] <- data.frame(model = id, term = rownames(ph$table), ph$table, row.names = NULL)
          saveRDS(ph, file.path(run_dir, "models", paste0(id, "_zph.rds")))
        } else messages[[paste0(id, "_ph")]] <- data.frame(model = id, stage = "PH diagnostic",
                                                            message = conditionMessage(ph))
      }
      # Time-varying Cox coefficients are supplementary tests, not PH-model predictions.
      if (kind == "main" || (family == "cox" && kind == "time") || severe) next
      pred_result <- tryCatch({
        nd <- .dm_grid(m, kind, horizon, trim_milex)
        pred <- if (family == "dt") .dm_dt_prediction(m, nd) else .dm_cox_prediction(m, nd, horizon)
        pred <- cbind(nd[c("plot_x", "scenario", x)], pred)
        .dm_check(all(is.finite(as.matrix(pred[c("estimate", "conf.low", "conf.high")]))),
                  "Nonfinite predictions; no figure produced.")
        predictions[[id]] <- pred
        save_csv(pred, paste0(id, "_predictions"))
        number <- match(x, names(.dm_traits)) + switch(kind, milex = 20, ties = 25, time = 30)
        title <- paste0(if (family == "dt") "Figure " else "Cox Figure ", number,
                         ". ", .dm_traits[[x]])
        filename <- paste0(if (family == "dt") "Figure_" else "Cox_Figure_", number, "_", id, ".png")
        if (make_figures) {
          p <- .dm_plot(pred, m, horizon)
          ggplot2::ggsave(file.path(run_dir, "figures", filename), p, width = 8, height = 6,
                          units = "in", dpi = 300, bg = "white")
        }
        manifests[[id]] <- data.frame(model = id, title = title,
          file = if (make_figures) paste0("figures/", filename) else "",
          estimand = if (family == "cox") "1 - S(10 elapsed years)" else "Conditional interval recurrence probability")
        TRUE
      }, error = function(e) e)
      if (inherits(pred_result, "error")) messages[[paste0(id, "_pred")]] <-
        data.frame(model = id, stage = "prediction", message = conditionMessage(pred_result))
    }
  }
  status_table <- dplyr::bind_rows(statuses)
  coefficient_table <- dplyr::bind_rows(coefficients)
  message_table <- if (length(messages)) dplyr::bind_rows(messages) else
    data.frame(model = character(), stage = character(), message = character())
  manifest <- dplyr::bind_rows(manifests)
  save_csv(status_table, "model_status")
  save_csv(coefficient_table, "coefficients_cluster_robust")
  save_csv(dplyr::bind_rows(ph_tests), "cox_PH_tests")
  save_csv(message_table, "warnings_and_failures")
  save_csv(dplyr::bind_rows(supports), "prediction_support")
  save_csv(dplyr::bind_rows(samples), "model_sample_membership")
  save_csv(dplyr::bind_rows(refs), "prediction_reference_values")
  save_csv(manifest, "figure_manifest")
  saveRDS(models, file.path(run_dir, "models", "fitted_models.rds"))
  settings <- list(main_link = main_link, time_link = time_link, milex_transform = "log",
                   trim_milex = trim_milex, stratify_cox = stratify_cox,
                   study_end = study_end, horizon = horizon, fit_cox_time = fit_cox_time)
  saveRDS(settings, file.path(run_dir, "models", "settings.rds"))
  writeLines(capture.output(utils::sessionInfo()), file.path(run_dir, "sessionInfo.txt"))
  .dm_report(run_dir, audit_summary, status_table, coefficient_table, message_table, manifest,
             dplyr::bind_rows(ph_tests))
  message("Results saved to: ", run_dir)
  message("Model status: ", paste(names(table(status_table$status)), table(status_table$status), collapse = "; "))
  if (any(status_table$status != "OK") || nrow(message_table))
    warning("Review model_status.csv and warnings_and_failures.csv before interpreting results.", call. = FALSE)
  invisible(list(output_dir = run_dir, models = models, coefficients = coefficient_table,
                 model_status = status_table, predictions = predictions, figures = manifest,
                 sample_summary = audit_summary, audit = data$audit, messages = message_table))
}

.dm_report <- function(path, summary_table, status, coefficients, messages, manifest, ph) {
  escape <- function(x) {
    x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub(">", "&gt;", x, fixed = TRUE)
  }
  table_html <- function(d) {
    if (!nrow(d)) return("<p>None.</p>")
    d[] <- lapply(d, function(x) if (is.numeric(x)) format(signif(x, 4), trim = TRUE) else x)
    paste0("<div class='scroll'><table><tr>", paste0("<th>", escape(names(d)), "</th>", collapse = ""),
           "</tr>", paste(apply(d, 1, function(z) paste0("<tr>",
             paste0("<td>", escape(z), "</td>", collapse = ""), "</tr>")), collapse = ""), "</table></div>")
  }
  doc <- c("<!doctype html><html><head><meta charset='utf-8'><title>Duration models</title>",
    "<style>body{font:16px Georgia,serif;max-width:1160px;margin:40px auto;padding:0 22px;color:#20333d}h1,h2{color:#236487}table{border-collapse:collapse;font:13px sans-serif}th,td{padding:7px 10px;border-bottom:1px solid #ddd;text-align:left}th{background:#edf3f5}.scroll{overflow:auto}img{max-width:100%}details{margin:20px 0}p{line-height:1.6}</style></head><body>",
    "<h1>Crisis recurrence: updated duration models</h1>",
    "<p>The source panel is unchanged. Models use intervened spells only. Covariates remain fixed at their supplied, aggregated values; this is not a causal identification strategy.</p>",
    "<p>Discrete time: calendar-year duration 0-10; 0 is the termination-year risk interval. Figures 21-30 show the conditional probability at duration=10, NOT a cumulative ten-year probability. Figures 31-35 show the conditional interval hazard, NOT an instantaneous continuous-time rate.</p>",
    "<p>Cox: elapsed gap in days/365.25, right-censored at 10 elapsed years or observation end. Figure y-values are 1-S(10). Calendar-year and exact elapsed-year estimands differ. Same-day events remain at time=0; inspect spell_audit.csv.</p>",
    "<p>Cluster-robust uncertainty uses dyadnum, not list-valued crdynum. Figures have pointwise two-sided 95% intervals. Reference covariates use spell-level medians/modes from each model's complete-case sample. Min/max traits and military grids also use that sample. These are profiles, not sample-average causal effects.</p>",
    "<p>No unavailable milint, ties_to_one or v2x_regime_amb control is fabricated. Human Rights uses v2x_civlib and Transparency uses v2x_freexp_altinf. Only alliance interaction models require ties_to_both. Missing covariates in each formula exclude entire spells because within-spell constancy is checked first.</p>",
    "<p>Default Cox models pool gap-time risk sets and cluster by dyad; this is not an exact replication of Beardsley's conditional gap-time stratification. Optional stratify_cox=TRUE stratifies by observed retained-spell order (capped at 5), not recovered full historical event order.</p>",
    "<p>PH diagnostics below are standard Schoenfeld-residual diagnostics, not cluster-robust hypothesis tests. A time interaction relaxes PH for the focal trait only. Extended Cox time models use tt(x)=x*t at risk-set time, never x multiplied by each spell's final observed duration.</p>",
    "<p>Models use the natural log of mean intervener military expenditure and require positive expenditure. Military expenditure figures show original NMC values on a logarithmic axis.</p>",
    "<h2>Sample</h2>", table_html(summary_table), "<h2>Model status</h2>", table_html(status),
    "<h2>Warnings / failures</h2>", table_html(messages),
    "<h2>Figures</h2>")
  if (nrow(manifest)) for (i in seq_len(nrow(manifest))) if (nzchar(manifest$file[i]))
    doc <- c(doc, paste0("<h3>", escape(manifest$title[i]), "</h3><img src='",
                         manifest$file[i], "' alt='", escape(manifest$model[i]), "'>"))
  doc <- c(doc, "<h2>Coefficient tables (cluster-robust SEs)</h2>")
  if (nrow(coefficients)) for (id in unique(coefficients$model)) doc <- c(doc,
    paste0("<details><summary>", escape(id), "</summary>"),
    table_html(coefficients[coefficients$model == id, setdiff(names(coefficients), "model")]), "</details>")
  doc <- c(doc, "<h2>Cox PH diagnostics</h2>", table_html(ph),
    "<h2>Sources</h2><p>Beardsley (2008), Agreement without Peace?, pp. 730, 733, Figure 3. Box-Steffensmeier and Jones (2004), Event History Modeling, chapters 5, 7, 8 and 10.</p>",
    "<p><a href='https://stat.ethz.ch/R-manual/R-devel/library/survival/html/coxph.html'>survival: coxph</a>; <a href='https://stat.ethz.ch/R-manual/R-devel/library/survival/html/survfit.coxph.html'>survival: survfit.coxph</a>; <a href='https://sandwich.r-forge.r-project.org/reference/vcovCL.html'>sandwich: vcovCL</a>.</p></body></html>")
  writeLines(doc, file.path(path, "report.html"))
}

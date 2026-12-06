# =============================================================================
# 00_functions.R  -- helper functions used by 02_analysis.R
# =============================================================================
suppressPackageStartupMessages({
  library(data.table)
  library(splines)
})

# Confounders X (all measured before the timeout decision; see DAG).
# Z (defense timeouts left) is deliberately NOT included: it affects icing
# but not the kick, so it only worsens overlap and adds variance.
X_TERMS <- c("ns(kick_distance, 4)",            # distance (non-linear)
             "ns(log_secs, 3) * second_half",   # time left in the half
             "late_half", "overtime",
             "ns(margin, 3)", "tie_or_trail3", "late_half:tie_or_trail3",
             "clock_stopped", "def_leading",     # how the clock-free situation arose
             "home", "playoff",
             "roof4", "grass", "temp_c", "temp_miss", "wind_c", "mile_high",
             "kicker_skill", "log_prior_att", "missed_earlier",
             "season")

ps_formula  <- function(terms = X_TERMS) reformulate(terms, response = "iced")
out_formula <- function(terms = X_TERMS) reformulate(terms, response = "made")

# Fit propensity score e(X) = P(iced = 1 | X)
fit_ps <- function(d, terms = X_TERMS) {
  m <- glm(ps_formula(terms), family = binomial, data = d)
  pmin(pmax(fitted(m), 1e-6), 1 - 1e-6)
}

# ATT estimators.  p1 = observed make rate of iced kicks;
# p0 = estimated make rate the iced kicks would have had without icing.
# Fit both models once, then summarise for the whole sample and any subgroups.
# subs: named list of NULL (= everyone) or quoted logical expressions.
att_table <- function(d, terms = X_TERMS, subs = list(all = NULL)) {
  e  <- fit_ps(d, terms)
  om <- glm(out_formula(terms), family = binomial, data = d[iced == 0])
  mu0 <- predict(om, newdata = d, type = "response")  # predicted make prob. if NOT iced
  rbindlist(lapply(names(subs), function(s) {
    idx <- if (is.null(subs[[s]])) rep(TRUE, nrow(d)) else eval(subs[[s]], d)
    as.data.table(as.list(att_from_fits(d, e, mu0, idx)))[, group := s]
  }))
}

att_estimates <- function(d, terms = X_TERMS) {
  unlist(att_table(d, terms)[, !"group"])
}

att_from_fits <- function(d, e, mu0, idx) {
  w  <- e / (1 - e)                                   # odds weights for controls (ATT)
  A <- d$iced; Y <- d$made
  t1 <- A == 1 & idx; c0 <- A == 0 & idx
  p1 <- mean(Y[t1])
  p0_ipw <- sum(w[c0] * Y[c0]) / sum(w[c0])
  p0_or  <- mean(mu0[t1])
  p0_dr  <- mean(mu0[t1]) + sum(w[c0] * (Y[c0] - mu0[c0])) / sum(w[c0])
  c(p1 = p1, naive_p0 = mean(Y[c0]),
    ipw_p0 = p0_ipw, or_p0 = p0_or, dr_p0 = p0_dr,
    naive = p1 - mean(Y[c0]), ipw = p1 - p0_ipw, or = p1 - p0_or, dr = p1 - p0_dr,
    n1 = sum(t1), n0 = sum(c0))
}

# Cluster bootstrap: resample KICKERS (all of a kicker's kicks together),
# refitting the propensity score and outcome models in every replicate.
cluster_boot <- function(d, B = 500, terms = X_TERMS, subs = list(all = NULL), seed = 681) {
  set.seed(seed)
  ids <- unique(d$kicker_player_id)
  by_k <- split(seq_len(nrow(d)), d$kicker_player_id)
  res <- vector("list", B)
  for (b in seq_len(B)) {
    pick <- sample(ids, length(ids), replace = TRUE)
    db <- d[unlist(by_k[pick], use.names = FALSE)]
    res[[b]] <- tryCatch(att_table(db, terms, subs), error = function(e) NULL)
  }
  rbindlist(res, idcol = "rep")
}

# Standardized mean difference, standardized by the treated-group SD (ATT)
smd <- function(x, a, w = rep(1, length(x))) {
  m1 <- weighted.mean(x[a == 1], w[a == 1]); m0 <- weighted.mean(x[a == 0], w[a == 0])
  s1 <- sd(x[a == 1]); if (s1 == 0) s1 <- sd(x)
  (m1 - m0) / s1
}

# E-value for a risk ratio (VanderWeele & Ding, 2017)
evalue_rr <- function(rr) {
  if (is.na(rr)) return(NA_real_)
  if (rr < 1) rr <- 1 / rr
  rr + sqrt(rr * (rr - 1))
}

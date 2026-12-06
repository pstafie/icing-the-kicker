# =============================================================================
# 02_analysis.R
# Propensity score, overlap, balance, ATT estimates, sensitivity analyses
# Run after 01_build_data.R.  Results go to output/.
# =============================================================================
source("R/00_functions.R")
suppressPackageStartupMessages({
  library(MatchIt); library(sandwich); library(lmtest); library(ggplot2)
})
dir.create("output", showWarnings = FALSE)
B_MAIN <- as.integer(Sys.getenv("B_MAIN", 500))
B_SENS <- as.integer(Sys.getenv("B_SENS", 300))

all_fg <- readRDS("data/fg_analysis.rds")
d <- all_fg[pop_main == TRUE]          # timeout available & clock-free situation
d[, kicker_player_id := as.character(kicker_player_id)]

pal <- c("Not iced" = "#2F6DB5", "Iced" = "#D9772B")

# ---- 1. Sample description ---------------------------------------------------
flow <- data.table(
  step = c("All field-goal attempts, 2010-2025",
           "Defense had >= 1 timeout before the kick",
           "Main population: timeout has no clock value (clock-free)"),
  n = c(nrow(all_fg), sum(all_fg$can_ice), nrow(d)),
  iced = c(sum(all_fg$iced), sum(all_fg$iced[all_fg$can_ice]), sum(d$iced)))
fwrite(flow, "output/sample_flow.csv")

# Report Table 1 (percentages, except mean distance in yards)
desc <- d[, .(n = .N, made_pct = 100 * mean(made), mean_distance_yd = mean(kick_distance),
              last2min_pct = 100 * mean(late_half), within8_pct = 100 * mean(close_game),
              ties_or_leads_pct = 100 * mean(tie_or_trail3), def_leading_pct = 100 * mean(def_leading),
              indoor_pct = 100 * mean(indoor), missed_earlier_pct = 100 * mean(missed_earlier),
              playoff_pct = 100 * mean(playoff)), by = iced][order(iced)]
fwrite(desc[, lapply(.SD, round, 1)], "output/descriptives.csv")

# Kickers in the main sample (report Section 3 / Appendix A)
kn <- d[, .N, by = kicker_player_id]
cat("Kickers in main sample:", nrow(kn), "| with more than 20 kicks:", sum(kn$N > 20), "\n")

# ---- 2. Propensity score and overlap ----------------------------------------
ps_mod <- glm(ps_formula(), family = binomial, data = d)
d[, e := fitted(ps_mod)]
d[, w_att := fifelse(iced == 1, 1, e / (1 - e))]

g_overlap <- ggplot(d, aes(x = qlogis(e), fill = factor(iced, 0:1, c("Not iced", "Iced")))) +
  geom_density(alpha = 0.55, colour = NA) +
  scale_fill_manual(values = pal, name = NULL) +
  labs(x = "Propensity score (logit scale)", y = "Density",
       title = "Overlap of propensity scores") +
  theme_minimal(base_size = 14) + theme(legend.position = "top")
ggsave("output/fig_overlap.png", g_overlap, width = 7, height = 4.5, dpi = 200)

ov <- d[, .(min_e = min(e), max_e = max(e)), by = iced]
ess <- sum(d[iced == 0, w_att])^2 / sum(d[iced == 0, w_att^2])
cat("Overlap:\n"); print(ov); cat("Effective sample size of weighted controls:", round(ess), "\n")
cat("Largest control weight:", round(max(d[iced == 0, w_att]), 2), "\n")

# ---- 3. Matching (LN06 style, MatchIt) ---------------------------------------
m_out <- matchit(ps_formula(), data = d, method = "nearest", distance = "glm",
                 link = "linear.logit", ratio = 3, caliper = 0.2, replace = FALSE,
                 estimand = "ATT")
md <- match.data(m_out)
cat("\nMatching:\n"); print(summary(m_out)$nn)

# ---- 4. Balance (SMD; Love plot) ---------------------------------------------
bal_vars <- list(
  "Kick distance" = d$kick_distance, "Log seconds left in half" = d$log_secs,
  "Last 2 min of half" = d$late_half, "Second half" = d$second_half, "Overtime" = d$overtime,
  "Score margin" = d$margin, "Kick ties or takes lead" = d$tie_or_trail3,
  "Clock already stopped" = as.numeric(d$clock_stopped), "Defense leading" = as.numeric(d$def_leading),
  "Home kicker" = d$home, "Playoff" = d$playoff, "Indoor" = d$indoor, "Grass" = d$grass,
  "Temperature" = d$temp_c, "Wind" = d$wind_c, "Denver" = d$mile_high,
  "Kicker skill (prior)" = d$kicker_skill, "Log prior attempts" = d$log_prior_att,
  "Missed earlier in game" = d$missed_earlier, "Season" = d$season)
mw <- rep(0, nrow(d)); mw[match(md$play_id + 1e7 * as.numeric(factor(md$game_id, levels = unique(d$game_id))),
                                 d$play_id + 1e7 * as.numeric(factor(d$game_id, levels = unique(d$game_id))))] <- md$weights
bal <- rbindlist(lapply(names(bal_vars), function(v) {
  x <- bal_vars[[v]]
  data.table(variable = v,
             Unadjusted = smd(x, d$iced),
             `Odds weighting` = smd(x, d$iced, d$w_att),
             Matching = smd(x[mw > 0], d$iced[mw > 0], mw[mw > 0]))
}))
fwrite(bal, "output/balance_smd.csv")
cat("\nMax |SMD|: unadjusted", round(max(abs(bal$Unadjusted)), 3),
    " weighting", round(max(abs(bal$`Odds weighting`)), 3),
    " matching", round(max(abs(bal$Matching)), 3), "\n")

bl <- melt(bal, id.vars = "variable", variable.name = "method", value.name = "smd")
bl[, variable := factor(variable, levels = rev(bal$variable))]
g_love <- ggplot(bl, aes(x = abs(smd), y = variable, colour = method, shape = method)) +
  geom_vline(xintercept = 0.1, linetype = 2, colour = "grey50") +
  geom_point(size = 2.6) +
  scale_colour_manual(values = c("Unadjusted" = "grey55", "Odds weighting" = "#D9772B", "Matching" = "#2F6DB5"), name = NULL) +
  scale_shape_manual(values = c(1, 16, 17), name = NULL) +
  labs(x = "|Standardized mean difference|", y = NULL, title = "Covariate balance") +
  theme_minimal(base_size = 13) + theme(legend.position = "top")
ggsave("output/fig_love.png", g_love, width = 7, height = 6, dpi = 200)

# ---- 5. ATT estimates ---------------------------------------------------------
# 5a. Matching: difference in means in the matched sample, SE clustered on matched set
fit_m <- lm(made ~ iced, data = md, weights = weights)
ct_m  <- coeftest(fit_m, vcov. = vcovCL, cluster = ~subclass)
ci_m  <- coefci(fit_m, vcov. = vcovCL(fit_m, cluster = ~subclass))["iced", ]
# Also cluster by kicker as a check
ci_mk <- coefci(fit_m, vcov. = vcovCL(fit_m, cluster = ~kicker_player_id))["iced", ]
p1_m  <- weighted.mean(md$made[md$iced == 1], md$weights[md$iced == 1])
p0_m  <- weighted.mean(md$made[md$iced == 0], md$weights[md$iced == 0])

# 5b. Weighting, outcome regression, doubly robust, with kicker-cluster bootstrap
subs <- list(all = NULL,
             "Under 40 yd" = quote(kick_distance < 40),
             "40-49 yd" = quote(kick_distance >= 40 & kick_distance < 50),
             "50+ yd" = quote(kick_distance >= 50))
pt <- att_table(d, subs = subs)
bt <- cluster_boot(d, B = B_MAIN, subs = subs)
saveRDS(bt, "output/boot_main.rds")

summ <- function(pt, bt, est, label_pop) {
  rbindlist(lapply(unique(pt$group), function(g) {
    p <- pt[group == g]; b <- bt[group == g][[est]]
    data.table(population = label_pop, group = g, method = est,
               n_iced = p$n1, n_control = p$n0,
               p1 = p$p1, p0 = p[[paste0(est, "_p0")]],
               att = p[[est]], lo = quantile(b, .025, na.rm = TRUE), hi = quantile(b, .975, na.rm = TRUE),
               se = sd(b, na.rm = TRUE))
  }))
}
res <- rbindlist(lapply(c("naive", "ipw", "or", "dr"), function(m) summ(pt, bt, m, "Main")))
res <- rbind(res, data.table(population = "Main", group = "all", method = "matching",
                             n_iced = summary(m_out)$nn["Matched", "Treated"], n_control = summary(m_out)$nn["Matched", "Control"],
                             p1 = p1_m, p0 = p0_m, att = coef(fit_m)["iced"],
                             lo = ci_m[1], hi = ci_m[2], se = ct_m["iced", 2]))

# ---- 6. Sensitivity analyses --------------------------------------------------
# S1: treatment = ANY defensive timeout before the kick (no clock-free restriction)
d1 <- all_fg[can_ice == TRUE]; d1[, kicker_player_id := as.character(kicker_player_id)]
pt1 <- att_table(d1)
bt1 <- cluster_boot(d1, B = B_SENS, seed = 682)
# S2: strict population: last 2 min of a half or OT, one-score game (|margin| <= 8)
d2 <- d[(late_half == 1 | overtime == 1) & close_game == 1]
pt2 <- att_table(d2)
bt2 <- cluster_boot(d2, B = B_SENS, seed = 683)
for (m in c("ipw", "or", "dr")) {
  res <- rbind(res, summ(pt1, bt1, m, "S1: any defensive timeout"))
  res <- rbind(res, summ(pt2, bt2, m, "S2: last 2 min / OT, close game"))
}
# S3: 1:1 matching, tighter caliper
m_out3 <- matchit(ps_formula(), data = d, method = "nearest", distance = "glm", link = "linear.logit",
                  ratio = 1, caliper = 0.1, replace = FALSE, estimand = "ATT")
md3 <- match.data(m_out3); fit3 <- lm(made ~ iced, data = md3, weights = weights)
ci3 <- coefci(fit3, vcov. = vcovCL(fit3, cluster = ~subclass))["iced", ]
res <- rbind(res, data.table(population = "S3: 1:1 matching, caliper 0.1", group = "all", method = "matching",
                             n_iced = summary(m_out3)$nn["Matched", "Treated"], n_control = summary(m_out3)$nn["Matched", "Control"],
                             p1 = weighted.mean(md3$made[md3$iced == 1], md3$weights[md3$iced == 1]),
                             p0 = weighted.mean(md3$made[md3$iced == 0], md3$weights[md3$iced == 0]),
                             att = coef(fit3)["iced"], lo = ci3[1], hi = ci3[2],
                             se = sqrt(vcovCL(fit3, cluster = ~subclass)["iced", "iced"])))

# ---- 7. E-value (on the MISS scale, so the risk ratio is >= 1 if icing hurts) --
main_dr <- res[population == "Main" & group == "all" & method == "dr"]
rr_miss <- (1 - main_dr$p1) / (1 - main_dr$p0)
# CI limit for the miss RR closest to the null, from the bootstrap
b_all <- bt[group == "all"]
rr_b  <- (1 - b_all$p1) / (1 - b_all$dr_p0)
rr_ci <- quantile(rr_b, c(.025, .975), na.rm = TRUE)
ev <- data.table(estimate = "DR, main population (miss outcome)",
                 rr_miss = rr_miss, rr_lo = rr_ci[1], rr_hi = rr_ci[2],
                 evalue_point = evalue_rr(rr_miss),
                 evalue_ci = if (rr_ci[1] <= 1 & rr_ci[2] >= 1) 1 else evalue_rr(rr_ci[which.min(abs(rr_ci - 1))]))
# Also: how strong would U need to be to hide a miss RR of 1.25 (a 'meaningful' effect)?
fwrite(ev, "output/evalue.csv")

res[, `:=`(att_pts = round(100 * att, 1), lo_pts = round(100 * lo, 1), hi_pts = round(100 * hi, 1))]
fwrite(res, "output/att_results.csv")

# ---- 8. Main results figure ---------------------------------------------------
lab <- c(naive = "Unadjusted", matching = "PS matching (1:3)", ipw = "Odds weighting (IPW)",
         or = "Outcome regression", dr = "Doubly robust")
fr <- res[population == "Main" & group == "all"]
fr[, method_l := factor(lab[method], levels = rev(lab))]
g_main <- ggplot(fr, aes(x = 100 * att, y = method_l)) +
  geom_vline(xintercept = 0, colour = "grey40") +
  geom_errorbar(aes(xmin = 100 * lo, xmax = 100 * hi), width = 0.2, orientation = "y", colour = "#2F6DB5") +
  geom_point(size = 3, colour = "#D9772B") +
  labs(x = "Effect of icing on make probability (percentage points)", y = NULL,
       title = "Average effect of icing on iced kicks (ATT)") +
  theme_minimal(base_size = 14)
ggsave("output/fig_att.png", g_main, width = 7.5, height = 4, dpi = 200)

fs <- res[population == "Main" & method == "dr" & group != "all"]
fs[, group := factor(group, levels = c("Under 40 yd", "40-49 yd", "50+ yd"))]
g_sub <- ggplot(fs, aes(x = group, y = 100 * att)) +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_errorbar(aes(ymin = 100 * lo, ymax = 100 * hi), width = 0.15, colour = "#2F6DB5") +
  geom_point(size = 3, colour = "#D9772B") +
  geom_text(aes(label = paste0("n iced = ", n_iced), y = 100 * hi + 1.2), size = 4.2) +
  labs(x = "Kick distance", y = "ATT (percentage points)", title = "Effect of icing by distance (doubly robust)") +
  theme_minimal(base_size = 14)
ggsave("output/fig_by_distance.png", g_sub, width = 7, height = 4.5, dpi = 200)

cat("\n=== RESULTS (percentage points) ===\n")
print(res[, .(population, group, method, n_iced, p1 = round(100 * p1, 1), p0 = round(100 * p0, 1),
              att_pts, lo_pts, hi_pts)])
cat("\nMatching CI clustered by kicker instead:", round(100 * ci_mk, 1), "\n")
print(ev)

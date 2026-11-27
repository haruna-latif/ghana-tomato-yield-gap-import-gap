# Model B: yield trend, structural change, forecast accuracy, and production decomposition
source("R/00_setup.R")
sink("output/B_yield_trend_results.txt", split = TRUE)
gh <- fao %>% filter(country == "Ghana", year >= 2001); bf <- fao %>% filter(country == "Burkina Faso", year >= 2001)
d <- gh %>% select(year, gh_yield = yield_t_ha) %>% left_join(bf %>% select(year, bf_yield = yield_t_ha), by = "year") %>%
  mutate(gap = bf_yield - gh_yield, t = year - 2000)

# 1. Choose the break year that minimises the residual sum of squares of a two-segment linear trend
sse <- sapply(2005:2019, function(b) { D <- as.numeric(d$year >= b); sum(resid(lm(gh_yield ~ t + D + I(D * (t - (b - 2000)))  , d))^2) })
brk <- (2005:2019)[which.min(sse)]; cat("Break year minimising SSE:", brk, "\n")
write.csv(data.frame(break_year = 2005:2019, SSE = sse), "tables/B1_break_search.csv", row.names = FALSE)

# 2. Segmented regression with dummy: y = b0 + b1 t + b2 D + b3 D(t - t_b)
d$D <- as.numeric(d$year >= brk); d$tb <- d$D * (d$year - brk)
m_seg <- lm(gh_yield ~ t + D + tb, d); m_lin <- lm(gh_yield ~ t, d)
cat("\nSegmented model:\n"); print(summary(m_seg))
cat("Linear (no break) R2:", round(summary(m_lin)$r.squared, 3), " Segmented R2:", round(summary(m_seg)$r.squared, 3), "\n")
cat("\nF-test, break terms (D, tb) jointly zero:\n"); print(anova(m_lin, m_seg))
cat("\nDurbin-Watson, segmented model:\n"); print(dwtest(m_seg)); cat("DW linear model:\n"); print(dwtest(m_lin))


# 2b. Break year chosen from the data: Monte Carlo critical value for the largest F over 2005-2019.
# The Chow F statistic is computed for every candidate break year; the maximum is compared with its own null distribution,
# simulated with N(0,1) errors for a no-break linear trend (F is invariant to the intercept, slope and error scale under the null).
Fstat <- function(y, b) {
  D <- as.numeric(d$year >= b); tbk <- D * (d$year - b)
  u <- lm(y ~ d$t + D + tbk); r <- lm(y ~ d$t)
  ((sum(resid(r)^2) - sum(resid(u)^2)) / 2) / (sum(resid(u)^2) / (length(y) - 4))
}
F_obs <- sapply(2005:2019, function(b) Fstat(d$gh_yield, b)); supF_obs <- max(F_obs)
set.seed(2026); nsim <- 10000
supF_sim <- replicate(nsim, { y <- rnorm(nrow(d)); max(sapply(2005:2019, function(b) Fstat(y, b))) })
supF_crit <- quantile(supF_sim, c(0.90, 0.95, 0.99)); supF_p <- mean(supF_sim >= supF_obs)
cat("\nMax F over 2005-2019:", round(supF_obs, 2), "at", (2005:2019)[which.max(F_obs)], "\n")
cat("Monte Carlo critical values (", nsim, "draws) 90/95/99%:", round(supF_crit, 2), " Monte Carlo p-value:", supF_p, "\n")
write.csv(data.frame(max_F = supF_obs, break_year = (2005:2019)[which.max(F_obs)], crit90 = supF_crit[1], crit95 = supF_crit[2], crit99 = supF_crit[3], mc_p = supF_p, draws = nsim),
          "tables/B5_maxF_montecarlo.csv", row.names = FALSE)

# 3. Slope before and after the break, separate regressions
pre  <- lm(gh_yield ~ year, d %>% filter(year < brk)); post <- lm(gh_yield ~ year, d %>% filter(year >= brk))
cat("\nPre-break slope (t/ha per year):\n"); print(round(summary(pre)$coefficients, 4))
cat("\nPost-break slope (t/ha per year):\n"); print(round(summary(post)$coefficients, 4))
# Post-2013 sensitivity (the FAOSTAT values for 2014-2016 are identical)
post14 <- lm(gh_yield ~ year, d %>% filter(year >= 2014)); cat("\nSlope 2014-2024:\n"); print(round(summary(post14)$coefficients, 4))
cat("95% CI for the 2014-2024 slope:", round(confint(post14)["year", ], 4), "\n")
post17 <- lm(gh_yield ~ year, d %>% filter(year >= 2017)); cat("\nSlope 2017-2024 (excludes repeated 2014-2016 values):\n"); print(round(summary(post17)$coefficients, 4))
ts_tab <- bind_rows(
  data.frame(Segment = paste0("2001-", brk - 1), n = nrow(pre$model),  slope = coef(pre)[2],  se = summary(pre)$coefficients[2,2],  p = summary(pre)$coefficients[2,4], r2 = summary(pre)$r.squared),
  data.frame(Segment = paste0(brk, "-2024"), n = nrow(post$model), slope = coef(post)[2], se = summary(post)$coefficients[2,2], p = summary(post)$coefficients[2,4], r2 = summary(post)$r.squared),
  data.frame(Segment = "2014-2024", n = nrow(post14$model), slope = coef(post14)[2], se = summary(post14)$coefficients[2,2], p = summary(post14)$coefficients[2,4], r2 = summary(post14)$r.squared),
  data.frame(Segment = "2017-2024", n = nrow(post17$model), slope = coef(post17)[2], se = summary(post17)$coefficients[2,2], p = summary(post17)$coefficients[2,4], r2 = summary(post17)$r.squared))
write.csv(ts_tab, "tables/B2_segment_slopes.csv", row.names = FALSE, na = "")
print(ts_tab)

# 4. Forecast accuracy: fit 2001-2013 linear trend, forecast 2014-2024; compare with naive (last value)
tr <- d %>% filter(year <= 2013); te <- d %>% filter(year >= 2014)
m_tr <- lm(gh_yield ~ t, tr); te$f_trend <- predict(m_tr, te); te$f_naive <- tail(tr$gh_yield, 1)
acc <- function(a, f) c(ME = mean(a - f), MAE = mean(abs(a - f)), RMSE = sqrt(mean((a - f)^2)), MAPE = 100 * mean(abs((a - f) / a)))
acc_tab <- rbind(`Linear trend 2001-2013` = acc(te$gh_yield, te$f_trend), `Naive (2013 value)` = acc(te$gh_yield, te$f_naive))
write.csv(round(acc_tab, 3), "tables/B3_forecast_accuracy.csv"); print(round(acc_tab, 3))
cat("\nTrend-model year reaching Burkina Faso level (17.1 t/ha):", round((17.1 - coef(m_tr)[1]) / coef(m_tr)[2] + 2000, 1), "\n")

# 5. Burkina Faso - Ghana gap trend
m_gap <- lm(gap ~ year, d); cat("\nGap on year, 2001-2024:\n"); print(round(summary(m_gap)$coefficients, 4))
gap_post <- lm(gap ~ year, d %>% filter(year >= brk)); cat("\nGap on year, post-break:\n"); print(round(summary(gap_post)$coefficients, 4))
cat("\nGap 2001:", round(d$gap[d$year == 2001], 2), " gap 2024:", round(d$gap[d$year == 2024], 2), "\n")

# 6. Production growth decomposition (log): ln(P1/P0) = ln(A1/A0) + ln(y1/y0)
dec <- fao %>% filter(year %in% c(2001, 2024)) %>% group_by(country) %>% arrange(year) %>%
  summarise(P0 = first(production_t), P1 = last(production_t), A0 = first(area_ha), A1 = last(area_ha), y0 = first(yield_t_ha), y1 = last(yield_t_ha),
            dlnP = log(P1/P0), dlnA = log(A1/A0), dlny = log(y1/y0), share_yield = dlny/dlnP, share_area = dlnA/dlnP)
write.csv(dec, "tables/B4_decomposition.csv", row.names = FALSE); print(as.data.frame(dec))
dec_gh <- dec %>% filter(country == "Ghana")
# Sensitivity of the decomposition to the base years: 3-year averages (2001-2003 against 2022-2024)
dec3 <- fao %>% filter(year %in% c(2001:2003, 2022:2024)) %>% mutate(per = ifelse(year <= 2003, "P0", "P1")) %>% group_by(country, per) %>%
  summarise(P = mean(production_t), A = mean(area_ha), y = mean(yield_t_ha), .groups = "drop") %>% pivot_wider(names_from = per, values_from = c(P, A, y)) %>%
  mutate(dlnP = log(P_P1 / P_P0), dlnA = log(A_P1 / A_P0), dlny = dlnP - dlnA, share_yield = dlny / dlnP, share_area = dlnA / dlnP)
write.csv(as.data.frame(dec3), "tables/B6_decomposition_3yr_average.csv", row.names = FALSE); cat("\nDecomposition with 3-year averages:\n"); print(as.data.frame(dec3))

# Figures
p1 <- ggplot(d, aes(year)) + geom_line(aes(y = gh_yield, colour = "Ghana"), linewidth = 1) + geom_point(aes(y = gh_yield, colour = "Ghana")) +
  geom_line(aes(y = bf_yield, colour = "Burkina Faso"), linewidth = 1) + geom_point(aes(y = bf_yield, colour = "Burkina Faso")) +
  geom_vline(xintercept = brk - 0.5, linetype = 2, colour = col_grey) +
  scale_colour_manual(values = c(Ghana = col_gh, `Burkina Faso` = col_bf), name = NULL) +
  labs(title = "National average tomato yield, 2001 to 2024", x = NULL, y = "Tonnes per hectare") + theme_paper
save_fig(p1, "B1_yield_series.png")
pr <- d %>% mutate(fit = fitted(m_seg), lin = fitted(m_lin))
p2 <- ggplot(pr, aes(year)) + geom_point(aes(y = gh_yield)) + geom_line(aes(y = fit, colour = "Segmented trend"), linewidth = 1) +
  geom_line(aes(y = lin, colour = "Single linear trend"), linewidth = 1, linetype = 2) +
  scale_colour_manual(values = c(`Segmented trend` = col_gh, `Single linear trend` = col_bf), name = NULL) +
  labs(title = "Ghana tomato yield: segmented and single linear trend", x = NULL, y = "Tonnes per hectare") + theme_paper
save_fig(p2, "B2_segmented_fit.png")
te2 <- te %>% select(year, Observed = gh_yield, `Trend forecast` = f_trend, `Naive forecast` = f_naive) %>% pivot_longer(-year)
p3 <- ggplot(te2, aes(year, value, colour = name, linetype = name)) + geom_line(linewidth = 1) +
  scale_colour_manual(values = c(Observed = "black", `Trend forecast` = col_bf, `Naive forecast` = col_gh), name = NULL) +
  scale_linetype_manual(values = c(Observed = 1, `Trend forecast` = 2, `Naive forecast` = 3), name = NULL) +
  labs(title = "Hold-out forecasts of Ghana tomato yield, 2014 to 2024", subtitle = "Models fitted to 2001-2013", x = NULL, y = "Tonnes per hectare") + theme_paper
save_fig(p3, "B3_forecast_holdout.png")
p4 <- ggplot(d, aes(year, gap)) + geom_col(fill = col_gh, width = 0.7) + geom_smooth(method = "lm", se = FALSE, colour = col_bf, linewidth = 1) +
  labs(title = "Yield gap: Burkina Faso minus Ghana", x = NULL, y = "Tonnes per hectare") + theme_paper
save_fig(p4, "B4_gap_trend.png")
dl <- dec %>% select(country, `Area effect` = dlnA, `Yield effect` = dlny) %>% pivot_longer(-country)
p5 <- ggplot(dl, aes(country, value, fill = name)) + geom_col(position = "dodge", width = 0.6) +
  scale_fill_manual(values = c(`Area effect` = col_grey, `Yield effect` = col_gh), name = NULL) +
  labs(title = "Sources of tomato production growth, 2001 to 2024", subtitle = "Log change in production = log change in area + log change in yield", x = NULL, y = "Log change") + theme_paper
save_fig(p5, "B5_decomposition.png")
sink()

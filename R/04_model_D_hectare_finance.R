# Model D: per-hectare financial viability of tomato production (Clausen et al. 2024, farm budget inputs)
source("R/00_setup.R")
sink("output/D_hectare_finance_results.txt", split = TRUE)
f <- read.csv("data/tomato_farm_economics_clausen2024.csv")
i_annual <- 0.40         # interest rate quoted in Clausen et al. 2024 (a general rate, not a specific loan product)
s_months <- 4            # assumed length of one production season (authors' assumption, sensitivity shown)
crate_kg <- 120          # crate weight (Clausen et al. 2024)
rnd <- function(d, k = 2) { d[] <- lapply(d, function(v) if (is.numeric(v)) round(v, k) else v); d }

# Formulas: crates = yield*1000/120; R = crates * price * (1 - l); profit = R - C; BCR = R/C;
# per-season return r = R/C - 1;  NPV = R/(1+i)^(s/12) - C
# break-even price p* = C / (crates*(1-l));  break-even yield y* = C*120 / (1000*price*(1-l))
metrics <- function(y, p, C, l, i = i_annual, s = s_months) {
  crates <- y * 1000 / crate_kg; R <- crates * p * (1 - l); prof <- R - C; r <- R / C - 1
  data.frame(revenue = R, profit = prof, BCR = R / C, season_return = r, NPV = R / (1 + i)^(s / 12) - C, breakeven_price = C / (crates * (1 - l)), breakeven_yield = C * crate_kg / (1000 * p * (1 - l)))
}
res <- do.call(rbind, lapply(c(0.09, 0.20, 0.30), function(l) cbind(f[, c("region", "system")], loss = l, do.call(rbind, lapply(seq_len(nrow(f)), function(k) metrics(f$yield_t_ha[k], f$price_ghs_per_120kg_crate[k], f$cost_ghs_per_ha[k], l))))))
write.csv(rnd(res, 3), "tables/D1_hectare_metrics.csv", row.names = FALSE); print(rnd(res[res$loss == 0.20, -c(2,3)], 2))
# Compare recomputed profit with the report's gross profit (before the 20% adjustment)
chk <- cbind(f[, c("region")], recomputed_profit_no_loss = (f$yield_t_ha * 1000 / crate_kg) * f$price_ghs_per_120kg_crate - f$cost_ghs_per_ha, reported_gross_profit = f$reported_gross_profit_ghs_ha)
write.csv(chk, "tables/D2_check_against_report.csv", row.names = FALSE); print(chk)

# Improvement scenario for rainfed Ahafo Berma: +69% marketable yield (total yield +76%), +42% cost (Lamptey and Koomson 2021), price held, then price falls
gain_y <- 1.69; gain_c <- 1.42
b <- f[f$region == "Ahafo Berma", ]
imp <- expand.grid(price_change = c(0, -0.25, -0.50), loss = c(0.09, 0.20))
imp <- cbind(imp, do.call(rbind, lapply(seq_len(nrow(imp)), function(k) metrics(b$yield_t_ha * gain_y, b$price_ghs_per_120kg_crate * (1 + imp$price_change[k]), b$cost_ghs_per_ha * gain_c, imp$loss[k]))))
base <- metrics(b$yield_t_ha, b$price_ghs_per_120kg_crate, b$cost_ghs_per_ha, 0.20)
trad <- do.call(rbind, lapply(c(0.09, 0.20), function(l) cbind(loss = l, metrics(b$yield_t_ha, b$price_ghs_per_120kg_crate, b$cost_ghs_per_ha, l))))
write.csv(rnd(trad, 3), "tables/D5_traditional_by_loss.csv", row.names = FALSE); print(rnd(trad, 2))
# gain is measured against traditional practice at the same loss rate and the original price
imp$profit_gain_vs_base <- imp$profit - trad$profit[match(imp$loss, trad$loss)]
write.csv(rnd(imp, 3), "tables/D3_improvement_scenarios.csv", row.names = FALSE); print(rnd(imp, 2)); cat("Base (traditional, 20% loss) profit:", round(base$profit), "\n")

# Price-fall tolerance of the improved system (Ahafo Berma, 20% loss): price factor f at which improved profit equals the traditional profit
crates_imp <- b$yield_t_ha * gain_y * 1000 / crate_kg; C_imp <- b$cost_ghs_per_ha * gain_c
f_tol <- (base$profit + C_imp) / (crates_imp * b$price_ghs_per_120kg_crate * 0.8)
cat("Improved system keeps its profit advantage until price falls by", round(100 * (1 - f_tol), 1), "%\n")

# Sensitivity to the cost rise attributed to two-stem pruning with a wire trellis. The abstract of Lamptey and Koomson (2021) gives +42%,
# their discussion +53% and their cost table (US$411.2 against 175.4 per ha) +134%; the 76% total (69% marketable) yield effect is held fixed.
cs <- data.frame(source = c("Abstract (+42%)", "Discussion (+53%)", "Cost table (+134%)"), cost_rise = c(0.42, 0.53, 411.2 / 175.4 - 1))
cs <- cbind(cs, do.call(rbind, lapply(cs$cost_rise, function(cr) {
  Ci <- b$cost_ghs_per_ha * (1 + cr); ci <- b$yield_t_ha * gain_y * 1000 / crate_kg
  prof <- ci * b$price_ghs_per_120kg_crate * 0.8 - Ci
  data.frame(improved_profit_20pct_loss = prof, gain_vs_traditional = prof - base$profit,
             price_fall_at_parity_pct = 100 * (1 - (base$profit + Ci) / (ci * b$price_ghs_per_120kg_crate * 0.8)))
})))
write.csv(rnd(cs, 2), "tables/D6_cost_rise_sensitivity.csv", row.names = FALSE); print(rnd(cs, 2))
pf <- seq(0, 0.6, by = 0.01)
pcurve <- data.frame(fall = pf * 100, Improved = crates_imp * b$price_ghs_per_120kg_crate * (1 - pf) * 0.8 - C_imp, Traditional = base$profit)
sens <- expand.grid(region = f$region, months = c(3, 4, 6))
sens$NPV_40 <- mapply(function(rg, m) { k <- which(f$region == rg); metrics(f$yield_t_ha[k], f$price_ghs_per_120kg_crate[k], f$cost_ghs_per_ha[k], 0.20, s = m)$NPV }, sens$region, sens$months)
write.csv(rnd(sens, 1), "tables/D4_season_length_sensitivity.csv", row.names = FALSE); print(round(sens$NPV_40))

pc <- pivot_longer(pcurve, -fall)
p1 <- ggplot(pc, aes(fall, value/1000, colour = name, linetype = name)) + geom_line(linewidth = 1) + geom_vline(xintercept = 100 * (1 - f_tol), linetype = 3, colour = col_grey) +
  scale_colour_manual(values = c(Improved = col_gh, Traditional = col_bf), name = NULL) + scale_linetype_manual(values = c(1, 2), name = NULL) +
  annotate("text", x = 100 * (1 - f_tol) + 1, y = max(pcurve$Improved)/1000 * 0.9, label = paste0("Advantage lost at -", round(100 * (1 - f_tol)), "%"), hjust = 0, family = "serif") +
  labs(title = "Profit per hectare as farm-gate price falls (rainfed Ahafo Berma)", subtitle = "Improved practice: marketable yield +69%, cost +42%; 20% post-harvest loss",
       x = "Fall in farm-gate price (%)", y = "Profit ('000 GHS per ha)") + theme_paper
save_fig(p1, "D1_price_tolerance.png")
be <- res %>% filter(loss == 0.20) %>% left_join(f[, c("region", "price_ghs_per_120kg_crate", "yield_t_ha")], by = "region")
be2 <- be %>% select(region, `Observed` = price_ghs_per_120kg_crate, `Break-even` = breakeven_price) %>% pivot_longer(-region)
p2 <- ggplot(be2, aes(region, value, fill = name)) + geom_col(position = "dodge", width = 0.6) +
  scale_fill_manual(values = c(Observed = col_gh, `Break-even` = col_bf), name = NULL) +
  labs(title = "Observed and break-even price per 120 kg crate", subtitle = "20% post-harvest loss", x = NULL, y = "GHS per crate") + theme_paper
save_fig(p2, "D2_breakeven_price.png")
pl <- res %>% mutate(loss_lab = factor(paste0(loss * 100, "% loss"), levels = c("9% loss","20% loss","30% loss")))
p3 <- ggplot(pl, aes(region, profit/1000, fill = loss_lab)) + geom_col(position = "dodge", width = 0.7) +
  scale_fill_manual(values = c("#9DC3E6", col_gh, "#1B3A57"), name = NULL) +
  labs(title = "Profit per hectare by system and post-harvest loss", x = NULL, y = "Profit ('000 GHS per ha)") + theme_paper
save_fig(p3, "D3_profit_by_loss.png")
sink()

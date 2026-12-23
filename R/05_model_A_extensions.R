# Model A extensions: source reconciliation, referee-style scenario grid, adoption rates, import reconciliation
source("R/00_setup.R")
gh <- subset(fao, country == "Ghana" & year == 2024)
A_fao <- gh$area_ha; y_fao <- gh$yield_t_ha; P_fao <- gh$production_t
supply <- function(A, y, l) A * y * (1 - l)

# 1. National figures from each source, with implied area and yield
src <- data.frame(
  Source = c("FAOSTAT 2024", "Press-reported figures (2026)", "MoFA 2026-2029 plan, 2024 provisional (gross)",
             "MoFA 2026-2029 plan, 2024 provisional (net of losses)", "National Horticulture Seed Roadmap 2026, 2024 output"),
  Production_t = c(round(P_fao), 510000, 684192, 504592, 424000),
  Area_ha = c(round(A_fao), 47000, 71370, 71370, NA),
  stringsAsFactors = FALSE)
src$Yield_t_ha <- round(src$Production_t / src$Area_ha, 2); src$Yield_t_ha[4] <- NA  # net production is not a yield basis
src$Implied_loss_pct <- c(NA, NA, round(100 * (1 - 504592 / 684192), 1), NA, NA)
write.csv(src, "tables/A6_source_reconciliation.csv", row.names = FALSE)
print(src)
imp_area <- 510000 / 8
cat("Area implied by 510,000 t at 8 t/ha:", round(imp_area), "ha\n")

# 2. Scenario grid: yield x area x loss, gross and net, demand 805,000 t
D <- 805000
g <- expand.grid(yield = c(12, 15, 17, 20), area = c(47000, round(A_fao), round(imp_area), 71370), loss = c(0.09, 0.20, 0.30))
g$gross <- g$area * g$yield
g$net <- supply(g$area, g$yield, g$loss)
g$deficit_gross <- D - g$gross
g$deficit_net <- D - g$net
g$self_sufficiency_net <- round(100 * g$net / D, 1)
write.csv(g, "tables/A7_referee_scenario_grid.csv", row.names = FALSE)
cat("Scenarios with net supply >= demand:", sum(g$deficit_net <= 0), "of", nrow(g), "\n")

# 3. Adoption rate: share of area moved to the improved yield, rest stays at FAOSTAT yield
ad <- expand.grid(adoption = c(0.25, 0.5, 0.75, 1), improved_yield = c(17.1, 20), loss = c(0.09, 0.20, 0.30))
ad$production <- A_fao * (ad$adoption * ad$improved_yield + (1 - ad$adoption) * y_fao)
ad$net <- ad$production * (1 - ad$loss)
ad$deficit <- D - ad$net
ad$self_sufficiency_pct <- round(100 * ad$net / D, 1)
write.csv(ad, "tables/A8_adoption_grid.csv", row.names = FALSE)
print(subset(ad, loss == 0.20))

# 4. Import figures as reported, under two readings (annual vs November-April window)
imp <- data.frame(
  Reading = c("Annual imports, trader estimates", "Dry-season (Nov-Apr) imports, market flow mapping",
              "Burkina Faso imports 2022-2023 (MoFA plan, two years)", "UN Comtrade fresh imports, 2010-2016 average (MoFA and IFPRI 2020)"),
  Low_t = c(100000, 300000, 108000, 9400),
  High_t = c(120000, 400000, 108000, 9400),
  stringsAsFactors = FALSE)
imp$Share_of_805000_deficit_pct <- paste0(round(100 * imp$Low_t / D, 1), "-", round(100 * imp$High_t / D, 1))
write.csv(imp, "tables/A9_import_reconciliation.csv", row.names = FALSE)
print(imp)
cat("Dry-season imports exceed annual trader estimate by", 300000/120000, "to", 400000/100000, "times\n")

# Figure: net supply vs demand by area basis (20% loss)
p <- g %>% filter(loss == 0.20) %>% mutate(area_lab = factor(comma(area)), yield_lab = factor(yield)) %>%
  ggplot(aes(yield_lab, net/1000, fill = area_lab)) + geom_col(position = "dodge") +
  geom_hline(yintercept = D/1000, colour = "#C00000", linetype = 2) +
  scale_fill_manual(values = c("#9E9E9E", "#1F4E79", "#5B9BD5", "#C9A227"), name = "Area (ha)") +
  labs(title = "Net tomato supply by yield and area basis", subtitle = "20% post-harvest loss; dashed line = demand of 805,000 t",
       x = "Average yield (t/ha)", y = "Net supply ('000 t)") + theme_paper
save_fig(p, "A4_area_basis_supply.png")

# 5. National balance under each source's own figures
bal <- data.frame(
  Basis = c("Press-reported (NewsGhana 2026), 30% loss", "FAOSTAT 2024, 20% loss, demand 805,000 t",
            "FAOSTAT 2024, 30% loss, demand 805,000 t", "MoFA plan 2024 provisional (net production, own demand)"),
  Production_t = c(510000, round(P_fao), round(P_fao), 684192),
  Net_supply_t = c(510000 * 0.7, P_fao * 0.8, P_fao * 0.7, 504592),
  Demand_t = c(805000, 805000, 805000, 1310721))
bal$Deficit_t <- round(bal$Demand_t - bal$Net_supply_t)
bal$Net_supply_t <- round(bal$Net_supply_t)
bal$Self_sufficiency_pct <- round(100 * bal$Net_supply_t / bal$Demand_t, 1)
write.csv(bal, "tables/A10_national_balance_by_source.csv", row.names = FALSE)
print(bal)

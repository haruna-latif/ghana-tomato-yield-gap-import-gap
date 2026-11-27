# Model A: national tomato supply balance and yield-gap scenarios
source("R/00_setup.R")
gh <- subset(fao, country == "Ghana" & year == 2024)
A0 <- gh$area_ha; y0 <- gh$yield_t_ha; P0 <- gh$production_t
cat("Ghana 2024: production", round(P0), "t; yield", round(y0,2), "t/ha; derived area", round(A0), "ha\n")

# Formulas: S = A*y*(1-l);  deficit = D - S;  required yield y* = D/(A*(1-l))
supply  <- function(A, y, l) A * y * (1 - l)   # tonnes (A in ha, y in t/ha)
deficit <- function(D, A, y, l) D - supply(A, y, l)

# 1. Reconcile the reported 448,000 t deficit
D_rep <- 805000; P_rep <- 510000; l_rep <- 0.30
rep_tab <- data.frame(
  Item = c("Reported production (NewsGhana 2026)", "Reported demand",
           "Raw shortfall (demand - production)", "Post-harvest loss at 30% of production",
           "Reported total deficit", "FAOSTAT production, 2024", "Net supply after 30% loss (FAOSTAT)",
           "Recomputed deficit with FAOSTAT production (demand 805,000 t)",
           "Recomputed deficit with FAOSTAT production (demand 640,000 t)"),
  Tonnes = c(P_rep, D_rep, D_rep - P_rep, l_rep * P_rep, D_rep - P_rep + l_rep * P_rep, round(P0),
             round(P0 * (1 - l_rep)), round(D_rep - P0 * (1 - l_rep)), round(640000 - P0 * (1 - l_rep))))
write.csv(rep_tab, "tables/A1_reconciliation.csv", row.names = FALSE)
print(rep_tab)

# 2. Scenario grid: yield x loss x demand
grid <- expand.grid(yield = c(y0, 10, 15, 17.1, 20), loss = c(0.09, 0.20, 0.30), demand = c(640000, 805000))
grid$supply  <- supply(A0, grid$yield, grid$loss)
grid$deficit <- grid$demand - grid$supply
grid$cover   <- grid$supply / grid$demand
write.csv(grid, "tables/A2_scenario_grid.csv", row.names = FALSE)

# 3. Required yield to close the deficit
req <- expand.grid(loss = c(0.09, 0.20, 0.30), demand = c(640000, 805000))
req$required_yield <- req$demand / (A0 * (1 - req$loss))
write.csv(req, "tables/A3_required_yield.csv", row.names = FALSE)
print(req)

# 4. Paper's gross vs net gain from closing the yield gap
gap_tab <- data.frame(
  Case = c("Gross extra output, 10 t/ha x 47,000 ha (as in the paper)",
           "Gross extra output, (17.1 - 7.87) t/ha x derived area",
           "Net of 20% loss", "Net of 30% loss"),
  Tonnes = c(10 * 47000, (17.1 - y0) * A0, (17.1 - y0) * A0 * 0.8, (17.1 - y0) * A0 * 0.7))
write.csv(gap_tab, "tables/A4_gap_closure.csv", row.names = FALSE)
print(gap_tab)

# Figures
g <- grid %>% filter(demand == 805000) %>% mutate(loss_lab = factor(paste0(loss*100, "% loss"), levels = c("30% loss","20% loss","9% loss")), yield_lab = factor(round(yield, 1)))
p1 <- ggplot(g, aes(yield_lab, loss_lab, fill = deficit/1000)) + geom_tile(colour = "white") +
  geom_text(aes(label = comma(round(deficit/1000))), family = "serif", size = 4) +
  scale_fill_gradient2(low = "#2E7D32", mid = "#FFF2CC", high = "#C00000", midpoint = 0, name = "Deficit ('000 t)", guide = guide_colourbar(barwidth = 12, barheight = 0.6, title.position = "top")) +
  labs(title = "Tomato supply deficit by yield and post-harvest loss",
       subtitle = paste0("Demand 805,000 t, area ", comma(round(A0)), " ha; negative = surplus"),
       x = "Average yield (t/ha)", y = NULL) + theme_paper
save_fig(p1, "A1_deficit_heatmap.png")

# Waterfall comparing reported vs recomputed deficit
wf2 <- data.frame(
  label = factor(c("Demand", "FAOSTAT\nproduction", "Post-harvest\nloss (30%)", "Net supply", "Deficit"),
                 levels = c("Demand", "FAOSTAT\nproduction", "Post-harvest\nloss (30%)", "Net supply", "Deficit")),
  ymin = c(0, 0, P0 * 0.7, 0, P0 * 0.7), ymax = c(805000, P0, P0, P0 * 0.7, 805000),
  type = c("a","b","c","b","d"))
p2 <- ggplot(wf2, aes(xmin = as.numeric(label) - 0.4, xmax = as.numeric(label) + 0.4, ymin = ymin/1000, ymax = ymax/1000, fill = type)) +
  geom_rect() + scale_x_continuous(breaks = 1:5, labels = levels(wf2$label)) +
  scale_fill_manual(values = c(a = col_grey, b = col_gh, c = col_bf, d = "#C00000"), guide = "none") +
  geom_text(aes(x = as.numeric(label), y = ymax/1000 + 25, label = comma(round((ymax - ymin)/1000))), family = "serif", inherit.aes = FALSE) +
  labs(title = "Supply balance recomputed with FAOSTAT 2024 production", x = NULL, y = "'000 tonnes") + theme_paper
save_fig(p2, "A2_supply_waterfall.png")

# Tornado: one-at-a-time changes around base case (yield 7.87, loss 20%, demand 805,000, area A0)
base <- deficit(805000, A0, y0, 0.20)
lo_hi <- list(Demand = c(640000, 805000), `Average yield` = c(y0, 10), `Post-harvest loss` = c(0.30, 0.09), `Area harvested` = c(A0 * 0.9, A0 * 1.1))
tor <- data.frame(
  param = names(lo_hi),
  a = c(deficit(640000, A0, y0, 0.2), deficit(805000, A0, y0, 0.2), deficit(805000, A0, y0, 0.30), deficit(805000, A0 * 0.9, y0, 0.2)),
  b = c(deficit(805000, A0, y0, 0.2), deficit(805000, A0, 10, 0.2), deficit(805000, A0, y0, 0.09), deficit(805000, A0 * 1.1, y0, 0.2)))
tor$low <- pmin(tor$a, tor$b); tor$high <- pmax(tor$a, tor$b)
tor$param <- factor(tor$param, levels = tor$param[order(tor$high - tor$low)])
write.csv(cbind(tor[,c("param","low","high")], base = base), "tables/A5_tornado.csv", row.names = FALSE)
p3 <- ggplot(tor) + geom_segment(aes(x = low/1000, xend = high/1000, y = param, yend = param), linewidth = 8, colour = col_gh) +
  geom_vline(xintercept = base/1000, linetype = 2) +
  labs(title = "Sensitivity of the deficit to each input", subtitle = paste0("Base case ", comma(round(base/1000)), "'000 t (dashed line)"),
       x = "Deficit ('000 t)", y = NULL) + theme_paper
save_fig(p3, "A3_tornado.png")

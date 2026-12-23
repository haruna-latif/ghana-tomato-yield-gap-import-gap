# Model C: post-harvest loss across crops (Ashanti Region study, Table 2 of Kyei et al. 2025: tomato, okra, cabbage, pepper, garden egg)
# The source reports quantities in kilograms only, with no farm-level counts, so the comparison is descriptive.
# A chi-square statistic on kilograms grows with the unit of measurement (it is 1,000 times smaller in tonnes),
# so it is not used for inference; Cramer's V, which does not depend on the unit, is reported as a descriptive measure.
source("R/00_setup.R")
sink("output/C_loss_test_results.txt", split = TRUE)
x <- read.csv("data/post_harvest_loss_table2.csv"); x$retained_kg <- x$harvested_kg - x$loss_kg
x$loss_pct <- 100 * x$loss_kg / x$harvested_kg                      # Equation 9
cat("Loss rates by crop:\n"); print(cbind(x["crop"], round(x[, c("harvested_kg", "loss_kg", "loss_pct")], 2)))
write.csv(cbind(x["crop"], round(x[, c("harvested_kg", "loss_kg", "loss_pct")], 2)), "tables/C1_loss_rates.csv", row.names = FALSE)

# Cramer's V from the chi-square statistic (Equations 10 and 11); the same V is obtained in kg or tonnes
V_of <- function(lost, kept) { tab <- cbind(lost, kept); s <- suppressWarnings(chisq.test(tab, correct = FALSE))$statistic
  sqrt(unname(s) / (sum(tab) * (min(dim(tab)) - 1))) }
V_kg <- V_of(x$loss_kg, x$retained_kg); V_t <- V_of(x$loss_kg / 1000, x$retained_kg / 1000)
cat("\nCramer's V (kg) =", round(V_kg, 3), "; Cramer's V (tonnes) =", round(V_t, 3), "\n")
cat("Chi-square in kg =", round(suppressWarnings(chisq.test(cbind(x$loss_kg, x$retained_kg), correct = FALSE))$statistic, 2),
    "; in tonnes =", round(suppressWarnings(chisq.test(cbind(x$loss_kg, x$retained_kg) / 1000, correct = FALSE))$statistic, 2),
    "(depends on the unit, so not used for inference)\n")

# Pairwise differences in loss rate, percentage points (Equation 12)
pairs <- combn(nrow(x), 2)
pw <- do.call(rbind, apply(pairs, 2, function(ix) data.frame(comparison = paste(x$crop[ix[1]], "vs", x$crop[ix[2]]),
  diff_pct_points = round(x$loss_pct[ix[1]] - x$loss_pct[ix[2]], 2))))
cat("\nPairwise differences (percentage points):\n"); print(pw); write.csv(pw, "tables/C2_pairwise.csv", row.names = FALSE)

# Gap between the tomato loss rate and the 20% (Clausen et al. 2024) and 30% (NewsGhana 2026) benchmarks (Equation 13)
tom <- x$loss_pct[x$crop == "Tomato"]
bench <- data.frame(benchmark_pct = c(20, 30), observed_pct = round(tom, 2), gap_pct_points = round(c(20, 30) - tom, 2),
                    ratio = round(c(20, 30) / tom, 2))
cat("\nTomato loss against benchmarks:\n"); print(bench); write.csv(bench, "tables/C3_benchmarks.csv", row.names = FALSE)
cat("\nOverall loss, five crops pooled:", round(100 * sum(x$loss_kg) / sum(x$harvested_kg), 2), "%\n")

x$crop <- factor(x$crop, levels = x$crop[order(-x$loss_pct)])
p <- ggplot(x, aes(crop, loss_pct)) + geom_col(fill = col_gh, width = 0.6) +
  geom_hline(yintercept = c(20, 30), linetype = c(2, 3), colour = col_bf) +
  annotate("text", x = 5.4, y = c(20, 30) + 1.2, label = c("Clausen et al. (2024): 20%", "NewsGhana (2026): 30%"), hjust = 1, family = "serif", colour = col_bf) +
  geom_text(aes(label = sprintf("%.1f%%", loss_pct)), vjust = -0.6, family = "serif") +
  labs(title = "Post-harvest loss by crop, Ashanti Region study", subtitle = "Bars show loss as % of harvest", x = NULL, y = "Loss (% of harvest)") + ylim(0, 32) + theme_paper
save_fig(p, "C1_loss_by_crop.png")
sink()

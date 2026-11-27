# Model C: post-harvest loss across crops (Ashanti Region study, Table 2 of the paper)
source("R/00_setup.R")
sink("output/C_loss_test_results.txt", split = TRUE)
x <- read.csv("data/post_harvest_loss_table2.csv"); x$retained_kg <- x$harvested_kg - x$loss_kg
x$loss_pct <- 100 * x$loss_kg / x$harvested_kg
wilson <- function(k, n, z = 1.959964) { p <- k/n; den <- 1 + z^2/n; c(lo = (p + z^2/(2*n) - z*sqrt(p*(1-p)/n + z^2/(4*n^2)))/den, hi = (p + z^2/(2*n) + z*sqrt(p*(1-p)/n + z^2/(4*n^2)))/den) }
ci <- t(mapply(wilson, x$loss_kg, x$harvested_kg)); x$ci_lo <- 100 * ci[, "lo"]; x$ci_hi <- 100 * ci[, "hi"]
cat("Loss rates with 95% Wilson intervals:\n"); print(cbind(x["crop"], round(x[, c("harvested_kg","loss_kg","loss_pct","ci_lo","ci_hi")], 2)))
write.csv(cbind(x["crop"], round(x[, c("harvested_kg","loss_kg","loss_pct","ci_lo","ci_hi")], 2)), "tables/C1_loss_rates.csv", row.names = FALSE)

# Chi-square test of independence: crop x (lost, retained); kg treated as units
tab <- as.matrix(round(x[, c("loss_kg", "retained_kg")])); rownames(tab) <- x$crop
ct <- chisq.test(tab); cat("\nChi-square test of independence (kg as units):\n"); print(ct)
cat("Expected counts:\n"); print(round(ct$expected, 1))
V <- sqrt(unname(ct$statistic) / (sum(tab) * (min(dim(tab)) - 1))); cat("Cramer's V =", round(V, 3), "\n")
cat("Critical value, chi-square, df = 2, alpha = 0.05:", round(qchisq(0.95, 2), 3), "\n")

# Pairwise two-proportion z-tests, Holm adjustment
pairs <- combn(nrow(x), 2); pw <- apply(pairs, 2, function(ix) { a <- x[ix[1], ]; b <- x[ix[2], ]
  p1 <- a$loss_kg / a$harvested_kg; p2 <- b$loss_kg / b$harvested_kg; pp <- (a$loss_kg + b$loss_kg) / (a$harvested_kg + b$harvested_kg)
  z <- (p1 - p2) / sqrt(pp * (1 - pp) * (1/a$harvested_kg + 1/b$harvested_kg))
  data.frame(comparison = paste(a$crop, "vs", b$crop), diff_pct_points = 100 * (p1 - p2), z = z, p = 2 * pnorm(-abs(z))) })
pw <- do.call(rbind, pw); pw$p_holm <- p.adjust(pw$p, "holm"); cat("\nPairwise z-tests:\n"); print(pw, digits = 4)
write.csv(pw, "tables/C2_pairwise.csv", row.names = FALSE)

# One-sample z-test of the tomato loss rate against benchmarks of 20% (loss adjustment in the Clausen et al. 2024 farm budgets) and 30% (NewsGhana 2026)
tom <- x[x$crop == "Tomato", ]
bench <- do.call(rbind, lapply(c(0.20, 0.30), function(p0) { ph <- tom$loss_kg / tom$harvested_kg; z <- (ph - p0) / sqrt(p0 * (1 - p0) / tom$harvested_kg)
  data.frame(benchmark = p0, observed = ph, z = z, p = 2 * pnorm(-abs(z))) }))
cat("\nTomato loss against benchmarks:\n"); print(bench, digits = 4); write.csv(bench, "tables/C3_benchmarks.csv", row.names = FALSE)
cat("\nOverall loss, three crops pooled:", round(100 * sum(x$loss_kg) / sum(x$harvested_kg), 2), "%\n")

x$crop <- factor(x$crop, levels = x$crop[order(-x$loss_pct)])
p <- ggplot(x, aes(crop, loss_pct)) + geom_col(fill = col_gh, width = 0.6) + geom_errorbar(aes(ymin = ci_lo, ymax = ci_hi), width = 0.15) +
  geom_hline(yintercept = c(20, 30), linetype = c(2, 3), colour = col_bf) +
  annotate("text", x = 3.4, y = c(20, 30) + 1.2, label = c("Clausen et al. (2024): 20%", "NewsGhana (2026): 30%"), hjust = 1, family = "serif", colour = col_bf) +
  geom_text(aes(label = sprintf("%.1f%%", loss_pct)), vjust = -2.2, family = "serif") +
  labs(title = "Post-harvest loss by crop, Ashanti Region study", subtitle = "Bars show loss as % of harvest with 95% intervals", x = NULL, y = "Loss (% of harvest)") + ylim(0, 32) + theme_paper
save_fig(p, "C1_loss_by_crop.png")
sink()

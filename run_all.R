# Runs every analysis in order; set the working directory to the repository root first.
for (f in c("R/01_model_A_supply_balance.R", "R/05_model_A_extensions.R", "R/06_prisma_scr_flow.R", "R/02_model_B_yield_trend.R", "R/03_model_C_loss_test.R", "R/04_model_D_hectare_finance.R")) { cat("\n== ", f, "==\n"); source(f, echo = FALSE) }

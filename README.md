# From Yield Gap to Import Gap: Vegetable Farming Viability and the Tomato Supply Deficit in Ghana

R code, data, figures and tables for the quantitative models (A to D) in Section 4.5 of the paper.

## Structure

| Folder / file | Contents |
|---|---|
| `R/00_setup.R` | Packages, plotting theme, data loading (area derived as production / yield) |
| `R/01_model_A_supply_balance.R` | Model A: supply balance, scenario grid, required yield, sensitivity |
| `R/02_model_B_yield_trend.R` | Model B: segmented regression, break test with Monte Carlo critical value for the largest F, hold-out forecast, gap trend, decomposition and its base-year check |
| `R/03_model_C_loss_test.R` | Model C: descriptive comparison of loss rates for five crops (tomato, okra, cabbage, pepper, garden egg), Cramer's V, pairwise differences and gaps to the 20% and 30% benchmarks (the source gives kilograms only, so no test is made) |
| `R/04_model_D_hectare_finance.R` | Model D: profit, BCR, NPV, break-even price and yield, improvement scenario (marketable yield +69%, cost +42%, Lamptey and Koomson 2021) and a sensitivity of the result to the cost rise (+42%, +53%, +134%; table D6) |
| `R/05_model_A_extensions.R` | Model A extensions: source reconciliation, scenario grid by yield, harvested area and loss, adoption grid, import reconciliation (including UN Comtrade fresh imports, about 9,400 t a year, MoFA and IFPRI 2020), national balance by source |
| `R/06_prisma_scr_flow.R` | PRISMA-ScR flow diagram drawn from `data/scoping_search_counts.csv` (stops if the counts do not add up) |
| `data/` | Input data (see below) |
| `figures/` | Figures used in the paper (PNG, 300 dpi) |
| `tables/` | Result tables (CSV) |
| `output/` | Printed R results for models B, C and D |
| `run_all.R` | Runs all scripts in order from the repository root |

## Data

- `faostat_tomato_ghana_burkina.csv`: tomato yield (t/ha) and production (t), Ghana and Burkina Faso, 1961 to 2024. FAOSTAT, via Our World in Data.
- `post_harvest_loss_table2.csv`: quantities harvested and lost (kg) for tomato, okra, cabbage, pepper and garden egg, Ashanti Region (Kyei, Addy and Diaka, 2025, Journal of Biology, Agriculture and Healthcare, 15(1), 13-25).
- `tomato_farm_economics_clausen2024.csv`: yield, price per 120 kg crate, cost per hectare and reported gross profit for four tomato systems (Clausen, Niemack and Arnoldus, 2024, Vegetable market flow mapping: Ghana).

- `scoping_search_counts.csv`: records identified, screened, excluded and included in the scoping review, by source and reason.

## Run

```r
# from the repository root, R 4.3.3
# packages (versions used): ggplot2 3.4.4, dplyr 1.1.4, tidyr 1.3.1, scales 1.3.0, lmtest 0.9.40
source("run_all.R")
```

## Assumptions

- Post-harvest loss of 20% is the loss adjustment applied in the Clausen et al. (2024) farm budgets; 30% is the loss behind the reported 448,000 t deficit (NewsGhana, 2026); 9% is the tomato loss in the Ashanti Region study.
- Demand of 805,000 t is the reported figure; 640,000 t is the roughly 320,000 t of production in Clausen et al. (2024) (200,000 t commercial plus 120,000 t household) divided by the 50% share of demand it says local production meets.
- A production season of 4 months (authors' assumption, tested at 3 and 6 months) and an annual interest rate of 40% (quoted in Clausen et al., 2024) for the net present value.
- Harvested area is implied by production divided by yield.
- The break-year Monte Carlo uses `set.seed(2026)` and 10,000 draws, so it reproduces exactly.
- Files in tables/ and figures/ whose names start with From_paper_ are the tables and figures moved out of the article text; the article refers to them as the repository tables folder and figures folder.

The hold-out forecast test and Cramér's V were removed from the article to shorten it; their results are kept in tables/ and figures/

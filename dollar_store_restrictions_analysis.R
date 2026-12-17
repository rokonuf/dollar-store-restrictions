# =============================================================================
# The Impact of Dollar Store Restrictions on Food-at-Home Retail
# Md Roknuzzaman and Conner Mullally
#
# Generalized synthetic control (Xu 2017) estimates of how local dollar store
# restrictions change food-at-home retail, using a city-by-year panel, 2012-2023.
#
# Sections
#   1. Setup
#   2. Settings: data files, treatments, outcomes, covariates, model options
#   3. Helper functions
#   4. Main estimates (all cities)
#   5. Heterogeneity by area type (urban, urban cluster, rural)
#   6. Figures
#   7. Summary statistics
# =============================================================================


# ---- 1. Setup ---------------------------------------------------------------

library(gsynth)
library(dplyr)
library(readr)
library(ggplot2)

# Run this script from the repository's main folder.
# Data files go in data/ (not included; see README). Results are saved in output/.
dir.create("output", showWarnings = FALSE)
dir.create("output/figures", showWarnings = FALSE)


# ---- 2. Settings ------------------------------------------------------------

# One data file per restriction type. Each file is a city-by-year panel with a
# 0/1 treatment indicator that turns on in the year the restriction takes effect.
policies <- list(
  combined          = list(file = "data/city_panel_TD_comb.csv", treat = "TD_comb"),
  moratorium        = list(file = "data/city_panel_TD_Mor.csv",  treat = "TD_Mor"),
  special_exception = list(file = "data/city_panel_TD_SE.csv",   treat = "TD_SE"),
  PU                = list(file = "data/city_panel_TD_PU.csv",   treat = "TD_PU")
)

# Outcomes: number of stores of each type in the city
outcomes <- c(
  dollar_store   = "dollar_store",
  small_grocery  = "small_grocery_store",
  medium_grocery = "medium_grocery_store",
  large_grocery  = "large_grocery_store",
  superstore     = "super_store"
)

covariates <- c("age_18_34", "age_35_64", "age_65_over", "median_income",
                "unemployment_rate", "total_population", "black_population_share",
                "hispanic_population_share", "median_house_value", "poverty_rate",
                "educ_bachelor")

# Area types for heterogeneity analysis (0/1 indicators in the data)
area_types <- c("urban", "urban_cluster", "rural")

# Model options used for all estimates in the paper
gsc_options <- list(
  index    = c("city_id", "year"),
  force    = "two-way",   # city and year fixed effects
  CV       = TRUE,        # choose the number of latent factors by cross-validation
  r        = c(0, 4),     # search over 0 to 4 latent factors
  se       = TRUE,        # bootstrap standard errors
  nboots   = 400,
  min.T0   = 7,           # at least 7 pre-treatment years
  parallel = TRUE,
  seed     = 2139
)


# ---- 3. Helper functions ----------------------------------------------------

load_panel <- function(file) {
  read_csv(file, show_col_types = FALSE) %>%
    mutate(city_id = as.character(city_id),
           year    = as.numeric(year))
}

run_gsc <- function(data, outcome, treat) {
  f <- as.formula(paste(outcome, "~", treat, "+", paste(covariates, collapse = " + ")))
  do.call(gsynth, c(list(formula = f, data = data), gsc_options))
}

# Average treatment effect on the treated, with bootstrap SE, CI, and p-value
att_row <- function(fit, policy, outcome, sample) {
  est <- fit$est.avg
  data.frame(policy  = policy,
             outcome = outcome,
             sample  = sample,
             ATT     = est[1, "Estimate"],
             SE      = est[1, "S.E."],
             CI_low  = est[1, "CI.lower"],
             CI_high = est[1, "CI.upper"],
             p_value = est[1, "p.value"],
             factors = fit$r.cv,
             row.names = NULL)
}


# ---- 4. Main estimates (all cities) -----------------------------------------

main_fits    <- list()
main_results <- list()

for (p in names(policies)) {
  panel <- load_panel(policies[[p]]$file)
  for (o in names(outcomes)) {
    fit <- run_gsc(panel, outcomes[[o]], policies[[p]]$treat)
    main_fits[[paste(p, o, sep = "_")]] <- fit
    main_results[[length(main_results) + 1]] <- att_row(fit, p, o, "all")
  }
}

main_table <- bind_rows(main_results)
write_csv(main_table, "output/main_estimates.csv")
saveRDS(main_fits, "output/main_fits.rds")
print(main_table)


# ---- 5. Heterogeneity by area type ------------------------------------------

het_results <- list()

for (p in names(policies)) {
  panel <- load_panel(policies[[p]]$file)
  for (a in area_types) {
    sub <- panel %>% filter(.data[[a]] == 1)
    for (o in names(outcomes)) {
      fit <- run_gsc(sub, outcomes[[o]], policies[[p]]$treat)
      het_results[[length(het_results) + 1]] <- att_row(fit, p, o, a)
    }
  }
}

het_table <- bind_rows(het_results)
write_csv(het_table, "output/heterogeneity_estimates.csv")
print(het_table)


# ---- 6. Figures -------------------------------------------------------------

# Event-study (gap) and counterfactual plots for each main estimate
for (name in names(main_fits)) {
  fit <- main_fits[[name]]

  gap <- plot(fit, type = "gap", xlab = "Years relative to restriction",
              ylab = "Effect on number of stores", main = "")
  ggsave(file.path("output/figures", paste0(name, "_gap.png")),
         gap, width = 8, height = 5, dpi = 300)

  cf <- plot(fit, type = "counterfactual", xlab = "Year",
             ylab = "Number of stores", main = "")
  ggsave(file.path("output/figures", paste0(name, "_counterfactual.png")),
         cf, width = 8, height = 5, dpi = 300)
}


# ---- 7. Summary statistics --------------------------------------------------

summary_vars <- c("dollar_store", "small_grocery_store", "medium_grocery_store",
                  "large_grocery_store", "super_store", covariates)

panel_all <- load_panel(policies$combined$file)

summary_stats <- data.frame(
  variable = summary_vars,
  mean     = sapply(panel_all[summary_vars], mean,   na.rm = TRUE),
  median   = sapply(panel_all[summary_vars], median, na.rm = TRUE),
  sd       = sapply(panel_all[summary_vars], sd,     na.rm = TRUE),
  min      = sapply(panel_all[summary_vars], min,    na.rm = TRUE),
  max      = sapply(panel_all[summary_vars], max,    na.rm = TRUE),
  row.names = NULL
) %>% mutate(across(where(is.numeric), ~ round(.x, 2)))

write_csv(summary_stats, "output/summary_statistics.csv")
print(summary_stats)

# Record package versions for reproducibility
writeLines(capture.output(sessionInfo()), "output/session_info.txt")

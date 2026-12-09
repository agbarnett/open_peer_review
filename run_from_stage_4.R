# run_from_stage_4.R
# runs the R files from stage 4 onwards. Running from this stage avoids the need for APIs to create the data.
# December 2026

# 4. Models
source("4_fractional_polynomial.R")
source("4_citations.R")
source("4_survival_retractions.R")
source("4_stability_selection.R")

# 5. Checks and plots
source('5_model_checks.R')
source('5_summary_table.R')
source('5_table_stability.R')
source('5_plot_survival_retractions.R')
source('5_plot_stability.R')
source('5_plot_stability_continuous.R')

# 6. stability selection for retraction model; results from separate run on the high performance computer
source('6_stability_selection_retraction.R')

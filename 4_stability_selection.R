# 4_stability_selection.R
# use stability selection to find variables associated with open peer review
# run on HPC instead
# December 2026
library(dplyr)
library(stringr)
library(lars) # for stability selection
library(stabs) # for stability selection
library(broom)
library(sandwich) # for Heteroskedasticity test
library(lmtest)
library(janitor)
TeachingDemos::char2seed("blackpool")

# get the data from 3_combine_experience_data.R on HPC
load('data/3_plus_experience.RData')
# prepare the data
source('4_data_prepare.R')

# bootstrap combined with lasso (takes a while)
stab.lasso <- stabsel(
  x = x,
  y = y, # binary outcome
  B = 5,#00, # bootstrap samples
  fitfun = lars.lasso,
  cutoff = 0.75, # probability cut-off for selecting variables
  PFER = 1
) # per-family error rate; expected number of falsely selected variables

# refit model with selected variables (no shrinkage)
index = colnames(x) %in% attr(stab.lasso$selected, 'names')
x_selected = x[, index]
small_model = glm(y ~ x_selected)
ests = tidy(small_model, conf.int = TRUE)

## check for heteroscedasticity-consistent standard errors, using White's estimate
h_model = coeftest(small_model, vcov = vcovHC(small_model, type = "HC0"))
h_intervals = confint(h_model)
# compare CI widths between heteroscedasticity and standard model
compare_ci = as.data.frame(h_intervals) %>%
  clean_names() %>%
  tibble::rownames_to_column('term') %>%
  left_join(ests, by = 'term') %>%
  mutate(
    h_width = x97_5_percent - x2_5_percent,
    s_width = conf.high - conf.low,
    p_change = 100 * (h_width - s_width) / s_width
  ) %>%
  select(
    term,
    x2_5_percent,
    x97_5_percent,
    conf.low,
    conf.high,
    h_width,
    s_width,
    p_change
  )
# overall small changes, between -7.0% to 2.5%

# re-fit model as logistic as a sensitivity analysis
small_model_logistic = glm(y ~ x_selected, family = binomial())

# selected names
x_selected_names = str_remove(ests$term, '^x_selected')
x_selected_names = x_selected_names[x_selected_names != '(Intercept)']

# add numbers for categorical variables (used in plot)
categorical = x_selected_names[x_selected_names != 'published']
ests = mutate(ests, n = nrow(x)) # start with entire sample (works for continuous variables)
for (this_name in categorical) {
  which_col = which(str_detect(
    colnames(x),
    pattern = paste(this_name, '$', sep = '')
  )) # because of Health_care_...
  if (length(which_col) != 1) {
    (cat('Error finding column for', this_name, '\n', sep = ''))
  }
  this_n = sum(x[, which_col]) # sum entire column
  e_index = which(str_detect(ests$term, pattern = this_name)) # find location in data frame
  ests$n[e_index] = this_n
}

# add heteroscedastic intervals to linear estimates
colnames(h_intervals) = c('conf.low.hetero', 'conf.high.hetero')
ests = bind_cols(ests, h_intervals)

# save estimates
save(
  ests,
  stab.lasso,
  small_model,
  small_model_logistic,
  x_selected_names,
  file = 'results/4_ests_stability.RData'
)

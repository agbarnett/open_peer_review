# 5_combine.R
# combine the lasso results for the stability selection
# this file is run on the HPC
# August 2026
library(dplyr)
library(stringr)

# find all files and read in (run files made by makemany.R)
files = dir('results', pattern = 'lasso_')

lasso = NULL
for (f in files) {
  load(paste('results/', f, sep = ''))
  k = as.numeric(str_extract(f, '(?<=_)[1-9][0-9]?[0-9]?'))
  all_coefs = mutate(all_coefs, boot = paste(k, '.', boot, sep = ''))
  lasso = bind_rows(lasso, all_coefs)
  cat('up to', f, '\r')
}
length(unique(lasso$boot)) # should be 500+

# save
save(lasso, file = 'results/5_combine_stability_lasso.RData')

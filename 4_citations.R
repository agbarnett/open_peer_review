# 4_citations.R
# model of citation counts dependent on open peer review
# March 2026
library(dplyr)
library(stringr)
library(broom)
library(DHARMa) # for residuals
library(ggplot2)

# get the data from 3_combine_experience_data.R on HPC
load('data/3_plus_experience.RData')
# prepare the data
source('4_data_prepare_citations.R')

### part 1: unadjusted model
# follow-up time adjusted for (not an offset), over-dispersion is needed
# follow-up = time since publication
# use fractional polynomials
powers <- c(-2, -1, -0.5, 0, 0.5, 1, 2, 3) # fractional polynomials
AIC = NULL
for (p in powers) {
  this_data = mutate(
    data,
    fu = case_when(
      p == 0 ~ log2(follow_up),
      p != 0 ~ follow_up^p
    )
  )
  model = glm(
    citations ~ review_available + fu,
    data = this_data,
    family = poisson()
  ) # use Poisson for AIC
  this_aic = data.frame(power = p, AIC = AIC(model))
  AIC = bind_rows(AIC, this_aic)
}
arrange(AIC, AIC) # best is log
# refit best model
this_data = mutate(data, fu = log2(follow_up))
model = glm(
  citations ~ review_available + fu,
  data = this_data,
  family = quasipoisson()
) # use Poisson for AIC
tidy(model, conf.int = TRUE, exponentiate = TRUE)

# plot the estimated effect of follow-up, shortest observed time is 0.8 years
newdata = as.data.frame(expand.grid(
  follow_up = seq(0.8, 7.1, 0.1),
  review_available = c(TRUE, FALSE)
)) %>%
  mutate(fu = log2(follow_up)) # best transformation
# pred_manual = model$coefficients[1] + model$coefficients[2] + log(fu) # verifying that pred below includes follow-up
pred = predict(model, newdata = newdata, se.fit = TRUE) # this does include follow-up
newdata = mutate(
  newdata,
  mean = pred$fit,
  z = qnorm(0.975),
  se = pred$se.fit,
  lower = mean - (z * se),
  upper = mean + (z * se),
  mean = exp(mean),
  lower = exp(lower),
  upper = exp(upper)
)
# plot
tplot = ggplot(
  data = newdata,
  aes(x = follow_up, y = mean, colour = review_available)
) +
  geom_line() +
  scale_y_continuous(limits = c(0, NA)) + # start at zero
  theme_bw()
tplot
# check difference in citations between groups at three years
filter(newdata, follow_up == 3)

# residual checks using DHARMa
model_not_dispersed = glm(
  citations ~ review_available + fu,
  data = this_data,
  family = poisson()
) # can`t use over-dispersed for residuals
simulationOutput <- simulateResiduals(
  fittedModel = model_not_dispersed,
  plot = FALSE
)
hist(simulationOutput$scaledResiduals)
# plot of the residuals against the predicted value:
plotResiduals(simulationOutput) # larger residuals for larger predictions


### part 2: adjusted model (takes a while)
# variables decided based on those likely to impact citations
# parameter heavy model
model_adjusted = glm(
  citations ~ review_available +
    published + # date
    time_between + # peer review time
    n_authors + # number of authors
    subject_mat + # subject
    country_mat + # country
    fu, # best transformation of follow-up
  data = this_data,
  family = quasipoisson()
)
summary(model_adjusted)
# took too long:
#ests_adjusted = tidy(model_adjusted, conf.int = TRUE, exponentiate = TRUE) # takes a long while

# store the results
save(
  model,
  model_adjusted,
  #  ests_adjusted,
  file = 'results/4_citation_models.RData'
)

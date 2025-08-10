library(brms)

# Simple Bayesian linear regression
fit <- brm(
  formula = mpg ~ wt + hp,
  data = mtcars,
  family = gaussian(),
  prior = c(
    set_prior("normal(0, 5)", class = "b"),
    set_prior("normal(0, 10)", class = "Intercept")
  ),
  chains = 4,
  cores = 4,
  iter = 2000
)

summary(fit)
plot(fit)

#-------------------------------------------------------------------------------
# 1. Linear Regression
#-------------------------------------------------------------------------------

fit_lm <- brm(
  formula = mpg ~ wt + hp,
  data = mtcars,
  family = gaussian()
)
summary(fit_lm)

#-------------------------------------------------------------------------------
# 2. Generalized Linear Model (GLM) — e.g., logistic regression
#-------------------------------------------------------------------------------

fit_glm <- brm(
  formula = am ~ wt + hp,
  data = mtcars,
  family = bernoulli("logit")
)
summary(fit_glm)

#-------------------------------------------------------------------------------
# 3. Multilevel / Hierarchical Model
#-------------------------------------------------------------------------------

# Assuming 'group' is a grouping variable
fit_multilevel <- brm(
  formula = Reaction ~ Days + (Days | Subject),
  data = lme4::sleepstudy,
  family = gaussian()
)
summary(fit_multilevel)

#-------------------------------------------------------------------------------
# 4. Non-linear Model
#-------------------------------------------------------------------------------

# Non-linear model: y = b0 * exp(-k * x)
nl_formula <- bf(y ~ b0 * exp(-k * x), b0 + k ~ 1, nl = TRUE)

# Simulated data example
dat <- data.frame(x = 1:100)
dat$y <- 10 * exp(-0.1 * dat$x) + rnorm(100, 0, 0.5)

fit_nonlinear <- brm(
  formula = nl_formula,
  data = dat,
  prior = c(
    prior(normal(0, 10), nlpar = "b0"),
    prior(normal(0, 1), nlpar = "k")
  )
)
summary(fit_nonlinear)

#-------------------------------------------------------------------------------
# 5. Zero-Inflated Poisson Model
#-------------------------------------------------------------------------------

# Simulate ZIP data
set.seed(123)
n <- 200
group <- factor(sample(1:10, n, replace = TRUE))
lambda <- 1.5
zero_infl_prob <- 0.4

# Simulate counts: with structural zeros
count <- ifelse(runif(n) < zero_infl_prob, 0, rpois(n, lambda))
dat_zip <- data.frame(count, group)

# Count data with excess zeros
fit_zip <- brm(
  formula = count ~ 1 + (1 | group),
  data = dat_zip,  # your zero-inflated data
  family = zero_inflated_poisson()
)
summary(fit_zip)

#-------------------------------------------------------------------------------
# 6. Hurdle Model
#-------------------------------------------------------------------------------

# Simulate Hurdle data
set.seed(456)
n <- 200
x1 <- rnorm(n)
x2 <- rbinom(n, 1, 0.5)
lambda <- exp(0.5 * x1 - 0.3 * x2)

# Simulate hurdle outcome
prob_zero <- plogis(-0.5 + 0.4 * x1)
is_zero <- rbinom(n, 1, prob_zero)
count <- ifelse(is_zero == 1, 0, rpois(n, lambda))
dat_hurdle <- data.frame(count, x1, x2)

fit_hurdle <- brm(
  formula = count ~ x1 + x2,
  data = dat_hurdle,
  family = hurdle_poisson()
)
summary(fit_hurdle)

#-------------------------------------------------------------------------------
# 7. Multivariate Model
#-------------------------------------------------------------------------------

# Jointly model mpg and hp
fit_multi <- brm(
  bf(mpg ~ wt) +                      # outcome 1
    bf(hp  ~ wt) +                      # outcome 2
    set_rescor(TRUE),                   # estimate residual correlation between mpg & hp
  data   = mtcars,
  family = gaussian(),
  chains = 2, cores = 2, iter = 2000
)
summary(fit_multi)

#-------------------------------------------------------------------------------
# 8. Time Series Model
#-------------------------------------------------------------------------------

# Simulate time series data
set.seed(789)
n_subjects <- 20
n_time <- 10

dat_ts <- expand.grid(
  subject = factor(1:n_subjects),
  time = 1:n_time
)

# AR(1) process
rho <- 0.7
sigma <- 1
dat_ts$y <- unlist(
  tapply(1:nrow(dat_ts), dat_ts$subject, function(i) {
    e <- rnorm(n_time, 0, sigma)
    y <- numeric(n_time)
    y[1] <- e[1]
    for (t in 2:n_time) y[t] <- rho * y[t-1] + e[t]
    y
  })
)

# Autoregressive (AR) model
fit_ts <- brm(
  formula = y ~ 1,
  data = dat_ts,
  autocor = cor_ar(~ time | subject, p = 1),
  family = gaussian()
)
summary(fit_ts)

#-------------------------------------------------------------------------------
# 9. Survival Model
#-------------------------------------------------------------------------------

# Load lung dataset from survival package
library(survival)
data(lung)  # contains: time, status, age, sex, etc.

# Preprocess: status 2 = death, 1 = censored
lung$censored <- ifelse(lung$status == 1, 0, 1)

fit_surv <- brm(
  formula = bf(time | cens(censored) ~ age + sex),
  data = lung,  # from survival package
  family = weibull()
)
summary(fit_surv)

## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6, fig.height = 3.5)
has_ggplot2 <- requireNamespace("ggplot2", quietly = TRUE)

## -----------------------------------------------------------------------------
library(decisionpaths)
set.seed(2026)
n <- 800; Tn <- 10
severe <- rbinom(n, 1, 0.4)
arm    <- sample(c("A", "B"), n, replace = TRUE)

rows <- vector("list", n)
deaths <- data.frame(id = integer(0), period = integer(0))
for (i in seq_len(n)) {
  p_tx  <- plogis(-2.2 + 1.3 * severe[i] + 0.4 * (arm[i] == "B"))
  p_die <- 0.01 + 0.03 * severe[i]
  alive <- rep(TRUE, Tn); died <- NA
  for (t in 2:Tn) if (alive[t - 1] && runif(1) < p_die) { died <- t; alive[t:Tn] <- FALSE; break }
  if (!is.na(died)) deaths <- rbind(deaths, data.frame(id = i, period = died))
  rx_true <- ifelse(alive, rbinom(Tn, 1, p_tx), NA)
  seen    <- runif(Tn) > plogis(-2.4 + 1.6 * severe[i])
  rows[[i]] <- data.frame(id = i, period = 1:Tn, arm = arm[i],
                          rx_true = rx_true,
                          rx = ifelse(alive & seen, rx_true, NA),
                          alive = alive)
}
d <- do.call(rbind, rows)
cov <- data.frame(id = seq_len(n), severe = severe)
nrow(deaths)
mean(is.na(d$rx[d$alive]))

## -----------------------------------------------------------------------------
dp <- dp_build(d, id, period, rx, group = arm, eligible = alive)
truth_prev <- tapply(d$rx_true[d$alive], d$period[d$alive], mean)

## -----------------------------------------------------------------------------
dp0 <- dp_build(d, id, period, rx, eligible = alive)
pr <- dp_audit(dp0)$prevalence
data.frame(period = pr$period, truth = round(truth_prev, 3),
           observed = round(pr$prevalence, 3),
           lower = round(pr$prev_lower, 3), upper = round(pr$prev_upper, 3))

## -----------------------------------------------------------------------------
w <- dp_ipw(dp0, ~ severe, covariates = cov, B = 0)
data.frame(period = w$time, truth = round(truth_prev, 3),
           observed = round(w$observed_share, 3), weighted = round(w$ipw_share, 3))

## ----eval = has_ggplot2-------------------------------------------------------
plot(dp_ipw(dp0, ~ severe, covariates = cov, B = 50))

## -----------------------------------------------------------------------------
s <- dp_sensitivity(dp, measure = "ever", contrast = "group", ref = "A")
s

## ----eval = has_ggplot2-------------------------------------------------------
plot(s)

## -----------------------------------------------------------------------------
dp_full <- dp_build(d, id, period, rx_true, eligible = alive)
km <- dp_initiation(dp_full)
aj <- dp_initiation(dp_full, competing = deaths)

# truth: share of all patients whose first treated period is at or before t
first_tx <- tapply(seq_len(nrow(d)), d$id, function(r) {
  k <- which(d$rx_true[r] == 1); if (length(k)) min(k) else Inf })
true_cif <- sapply(1:Tn, function(t) mean(first_tx <= t))
data.frame(period = 1:Tn, truth = round(true_cif, 3),
           kaplan_meier = round(km$cum_inc, 3),
           aalen_johansen = round(aj$cum_inc, 3))

## -----------------------------------------------------------------------------
sapply(c("stop", "censor", "continue"), function(u) {
  r <- dp_discontinuation(dp0, unknown = u)
  round(r$on_treatment[1:3], 3)
})


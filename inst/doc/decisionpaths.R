## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6, fig.height = 3.5)
has_survival <- requireNamespace("survival", quietly = TRUE)
has_ggplot2  <- requireNamespace("ggplot2", quietly = TRUE)
knitr::opts_chunk$set(eval = has_survival)

## -----------------------------------------------------------------------------
library(decisionpaths)
rh <- survival::rhDNase

followup <- unique(data.frame(
  pid   = rh$id,
  entry = 0,
  exit  = as.numeric(rh$end.dt - rh$entry.dt),
  arm   = ifelse(rh$trt == 1, "rhDNase", "placebo")
))
episodes <- rh[!is.na(rh$ivstart), c("id", "ivstart", "ivstop")]
names(episodes)[1] <- "pid"

pp <- dp_from_episodes(episodes, followup, id = "pid",
                       start = "ivstart", stop = "ivstop",
                       entry = "entry", exit = "exit",
                       period = 14, n_periods = 12)
head(pp)

## -----------------------------------------------------------------------------
dp <- dp_build(pp, pid, period, treated, group = arm, eligible = eligible)
dp

## -----------------------------------------------------------------------------
eq <- dp_equity(dp, ref = "placebo")
eq$summary[, c("arm", "n", "n_assigned", "n_never", "n_unknown",
               "prop_ever_lower", "prop_ever_upper", "prop_ever_known")]

## -----------------------------------------------------------------------------
ini <- dp_initiation(dp)
ini

## ----eval = has_survival && has_ggplot2---------------------------------------
plot(ini)

## -----------------------------------------------------------------------------
dp_discontinuation(dp, grace = 0)
dp_discontinuation(dp, grace = 1)

## -----------------------------------------------------------------------------
s <- dp_sensitivity(dp, measure = "ever", contrast = "group", ref = "placebo")
s

## -----------------------------------------------------------------------------
au <- dp_audit(dp)
au$prevalence


## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6, fig.height = 4.5)
library(ecquad)

## ----design-------------------------------------------------------------------
beta  <- c(3, 0.8, 0.2)           # REPLACE WITH YOUR non-zero coefficients
x     <- seq(-7.5, 7, by = 0.5)    # 30 x values (a grid is easier to plot)
sigma <- 2.05                         # nn are digits of month of birth 05 = May
seed  <- 0504                    # use your birthday [mmdd]
chk <- check_design(beta, x, sigma, ylim = c(0, 22))

## -----------------------------------------------------------------------------
q1 = function(x) 0.2*(x**2) + 0.8*x + 3
y <- q1(x)
y

## ----simulate-----------------------------------------------------------------
dat <- simulate_quad(beta, x, sigma, seed)
knitr::kable(dat[, c("x", "y1")])   # the 30 (x, y) pairs to plot by hand

## ----import-------------------------------------------------------------------
## Option A: typed by hand from your paper
## paper <- read.csv(system.file("extdata", "typed.csv", package = "ecquad"))

## Option B: transcribed by an AI from your photo (record the tool and prompt)
ai <- read.csv(system.file("extdata", "ai.csv", package = "ecquad"))
paper <- data.frame(x = ai$x, y = ai$y)   # placeholder: replace with your import
compare_datasets(data.frame(x = dat$x, y = dat$y1), paper)

## ----fit----------------------------------------------------------------------
res <- fit_quad(transform(paper, y1 = y), "y1", beta)
knitr::kable(res$table, digits = 3)
res$sigma_hat

## -----------------------------------------------------------------------------
comp_table <- res$table
comp_table["4", "term"] = "sigma"
comp_table["4", "estimate"] = 1.984033
comp_table["4", "truth"] = 2.05
colnames(comp_table) <- c("term", "estimate", "se", "lower", "upper", "truth/assigned", "covered")
comp_table


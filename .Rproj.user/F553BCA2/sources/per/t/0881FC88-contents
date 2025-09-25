# setup
suppressPackageStartupMessages({
  library(tidyverse)
  library(janitor)
  library(broom)
  library(car)
  library(lmtest)
  library(sandwich)
})
set.seed(42)
options(digits = 4, scipen = 999, width = 100)

pct_from_logdiff <- function(x) (exp(x) - 1) * 100

# data import / basic prep
stopifnot(file.exists("data_raw/listings.csv"))
raw <- readr::read_csv("data_raw/listings.csv", show_col_types = FALSE) |>
  janitor::clean_names()

df0 <- raw |>
  transmute(
    price = as.numeric(gsub("[^0-9.]", "", as.character(price))),
    superhost = if_else(host_is_superhost %in% c(TRUE,"t","T","True","true","Yes","yes","y","1"), "Yes", "No"),
    accommodates,
    bedrooms,
    review_scores_rating,
    room_type = as.factor(room_type)
  ) |>
  filter(is.finite(price), price > 0) |>
  mutate(
    superhost = factor(superhost, levels = c("No","Yes")),
    log_price = log(price)
  )

qs <- quantile(df0$price, c(.01, .99), na.rm = TRUE)
df  <- df0 |> filter(price >= qs[[1]] & price <= qs[[2]])

cat("rows:", nrow(df), "\n")
print(df |> count(superhost, name = "n"))

# quick descriptives
print(df |>
        summarise(min_price = min(price),
                  q1 = quantile(price, .25),
                  median = median(price),
                  mean = mean(price),
                  q3 = quantile(price, .75),
                  max_price = max(price)))

overview <- df |>
  group_by(superhost) |>
  summarise(n = n(),
            median_price = median(price),
            mean_price = mean(price),
            .groups = "drop")
print(overview)

# plots
p1 <- ggplot(df, aes(log_price)) +
  geom_histogram(bins = 30) +
  labs(title = "Histogram of log(price)", x = "log(price)", y = "Count")
print(p1)

p2 <- ggplot(df, aes(superhost, log_price, fill = superhost)) +
  geom_boxplot(show.legend = FALSE) +
  labs(title = "log(price) by Superhost", x = "Superhost", y = "log(price)")
print(p2)

# assumption checks
p3 <- ggplot(df, aes(sample = log_price, colour = superhost)) +
  stat_qq() + stat_qq_line() +
  facet_wrap(~ superhost) +
  labs(title = "QQ plots of log(price) by Superhost",
       x = "Theoretical quantiles", y = "Sample quantiles")
print(p3)

cat("\nLevene test:\n")
lev <- car::leveneTest(log_price ~ superhost, data = df)
print(lev)

# t-test (Welch)
cat("\nWelch t-test on log(price):\n")
tt <- t.test(log_price ~ superhost, data = df, var.equal = FALSE)
tt_tidy <- broom::tidy(tt)
cat(sprintf("t=%.3f  df=%.1f  p=%g\n", tt_tidy$statistic, tt_tidy$parameter, tt_tidy$p.value))
cat(sprintf("effect ≈ %.1f%%  (95%% CI: %.1f%% to %.1f%%)\n",
            pct_from_logdiff(tt_tidy$estimate),
            pct_from_logdiff(tt_tidy$conf.low),
            pct_from_logdiff(tt_tidy$conf.high)))
cat("\nmean € by group:\n")
print(df |> group_by(superhost) |> summarise(mean_eur = mean(price), .groups = "drop"))

# regression (adjusted difference)
cat("\nlinear model: log(price) ~ superhost + controls\n")
m1 <- lm(log_price ~ superhost + accommodates + bedrooms + review_scores_rating + room_type, data = df)
sm <- summary(m1)
print(sm$call)
cat("\ncoefficients:\n"); print(coef(sm))
cat(sprintf("\nR^2=%.3f  adj.R^2=%.3f\n", sm$r.squared, sm$adj.r.squared))

coef_tbl <- broom::tidy(m1, conf.int = TRUE) |>
  mutate(pct = pct_from_logdiff(estimate),
         pct_lo = pct_from_logdiff(conf.low),
         pct_hi = pct_from_logdiff(conf.high))
sh <- coef_tbl |> filter(term == "superhostYes")
cat(sprintf("superhost (adjusted) ≈ %.1f%%  (%.1f%% to %.1f%%)\n", sh$pct, sh$pct_lo, sh$pct_hi))

bp <- lmtest::bptest(m1)
cat(sprintf("\nBreusch-Pagan p=%g\n", bp$p.value))
rob <- lmtest::coeftest(m1, vcov = sandwich::vcovHC(m1, type = "HC1"))
cat("\nrobust SEs (HC1):\n"); print(rob)

cat("\nVIF:\n")
print(tryCatch(car::vif(m1), error = function(e) "n/a"))

# residual checks
par(mfrow = c(2,2)); plot(m1); par(mfrow = c(1,1))

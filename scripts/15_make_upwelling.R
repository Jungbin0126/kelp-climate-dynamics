library(tidyverse)
library(lubridate)
library(janitor)
library(stringr)


bakun_raw <- read_csv("data_raw/bakun.33119.csv", show_col_types = FALSE) %>%
  clean_names()

value_col <- setdiff(names(bakun_raw), "date")[1]

bakun <- bakun_raw %>%
  transmute(
    date_raw = str_trim(as.character(date)),
    bakun_val_raw = str_trim(as.character(.data[[value_col]]))
  ) %>%
  mutate(
    # robust date parsing
    date = case_when(
      str_detect(date_raw, "^\\d{4}-\\d{2}-\\d{2}$") ~ ymd(date_raw),
      str_detect(date_raw, "^\\d{4}/\\d{2}/\\d{2}$") ~ ymd(str_replace_all(date_raw, "/", "-")),
      str_detect(date_raw, "^\\d{4}-\\d{2}$")        ~ ymd(paste0(date_raw, "-01")),
      str_detect(date_raw, "^\\d{4}/\\d{2}$")        ~ ymd(paste0(str_replace_all(date_raw, "/", "-"), "-01")),
      str_detect(date_raw, "^\\d{6}$")               ~ ymd(paste0(substr(date_raw,1,4), "-", substr(date_raw,5,6), "-01")),
      TRUE ~ NA_Date_
    ),
    bakun_val = suppressWarnings(as.numeric(bakun_val_raw)),
    # remove missing codes robustly
    bakun_val = if_else(bakun_val <= -9000, NA_real_, bakun_val),
    year = year(date),
    month = month(date),
    quarter = quarter(date)
  ) %>%
  filter(!is.na(date))

cat("Parsed rows:", nrow(bakun), "\n")
cat("Date range:", as.character(min(bakun$date)), "to", as.character(max(bakun$date)), "\n")
cat("Non-missing bakun values:", sum(!is.na(bakun$bakun_val)), "\n")


bakun <- bakun %>%
  filter(date >= ymd("1990-01-01"), date <= ymd("2024-12-31"))

cat("Rows in 1990–2024:", nrow(bakun), "\n")
cat("Non-missing bakun in 1990–2024:", sum(!is.na(bakun$bakun_val)), "\n")


bakun_q <- bakun %>%
  group_by(year, quarter) %>%
  summarise(
    bakun = mean(bakun_val, na.rm = TRUE),
    n_months = sum(!is.na(bakun_val)),
    .groups = "drop"
  ) %>%
  filter(n_months >= 2) %>%
  arrange(year, quarter)

cat("Quarterly rows:", nrow(bakun_q), "\n")
cat("Non-missing quarterly bakun:", sum(!is.na(bakun_q$bakun)), "\n")

# Winsorize + z-score standardize
q_lo <- quantile(bakun_q$bakun, 0.01, na.rm = TRUE)
q_hi <- quantile(bakun_q$bakun, 0.99, na.rm = TRUE)

bakun_q <- bakun_q %>%
  mutate(
    bakun_w = pmin(pmax(bakun, q_lo), q_hi),
    bakun_z = as.numeric(scale(bakun_w)),
    t = year + (quarter - 1) / 4
  )


dir.create("data_clean", showWarnings = FALSE)
write_csv(bakun_q, "data_clean/bakun_quarterly_1990_2024.csv")

summary(bakun_q$bakun)
summary(bakun_q$bakun_w)
summary(bakun_q$bakun_z)

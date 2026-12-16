library(tidyverse)

data_dir <- "asheville-lodging-pricing/data"

# ---- Calendar: one row per listing per night, per snapshot ----
# (These files have no price column. Only availability.)
read_cal <- function(f) {
  snap <- as.Date(str_extract(f, "\\d{4}-\\d{2}-\\d{2}"))
  read_csv(f, col_types = cols(.default = "c")) |>
    transmute(
      listing_id,
      date       = as.Date(date),
      snapshot   = snap,
      booked     = available == "f",
      min_nights = as.numeric(minimum_nights)
    )
}

cfiles   <- list.files(data_dir, "^calendar_", full.names = TRUE)
calendar <- map_dfr(cfiles, read_cal)

# ---- Listings: one row per listing per snapshot ----
key_cols <- c("id", "price", "price_quote_checkin_date",
              "availability_30", "availability_90", "availability_365",
              "estimated_occupancy_l365d", "estimated_revenue_l365d",
              "room_type", "bedrooms", "accommodates",
              "neighbourhood_cleansed", "review_scores_rating",
              "host_is_superhost", "instant_bookable",
              "calculated_host_listings_count",
              "number_of_reviews_l30d", "reviews_per_month")

read_list <- function(f) {
  snap <- as.Date(str_extract(f, "\\d{4}-\\d{2}-\\d{2}"))
  read_csv(f, col_types = cols(.default = "c")) |>
    select(any_of(key_cols)) |>
    mutate(snapshot = snap,
           price    = parse_number(price))
}

lfiles   <- list.files(data_dir, "^listings_", full.names = TRUE)
listings <- map_dfr(lfiles, read_list)


# 1. Calendar coverage by snapshot
calendar |>
  group_by(snapshot) |>
  summarise(listings    = n_distinct(listing_id),
            first_date  = min(date),
            last_date   = max(date),
            pct_unavail = mean(booked))

# 2. Listings: price completeness and size by snapshot
listings |>
  group_by(snapshot) |>
  summarise(n_listings   = n(),
            pct_price_na = mean(is.na(price)),
            median_price = median(price, na.rm = TRUE),
            p95_price    = quantile(price, 0.95, na.rm = TRUE))

# 3. How many snapshots does each listing appear in?
listings |>
  count(id) |>
  count(n, name = "n_listings") |>
  rename(snapshots_present = n)

# 4. Which stay dates are the prices quotes for?
listings |>
  filter(!is.na(price_quote_checkin_date)) |>
  count(snapshot, price_quote_checkin_date, sort = TRUE) |>
  group_by(snapshot) |>
  slice_head(n = 3)

# 5. June vs September: how much did listing prices change?
pc <- listings |>
  filter(snapshot %in% as.Date(c("2026-06-25", "2026-09-19"))) |>
  select(id, snapshot, price) |>
  pivot_wider(names_from = snapshot, values_from = price, names_prefix = "p_")

pc |>
  filter(!is.na(`p_2026-06-25`), !is.na(`p_2026-09-19`)) |>
  mutate(log_change = log(`p_2026-09-19`) - log(`p_2026-06-25`)) |>
  summarise(n             = n(),
            pct_unchanged = mean(log_change == 0),
            median_change = median(log_change),
            iqr           = IQR(log_change),
            p10           = quantile(log_change, .1),
            p90           = quantile(log_change, .9))
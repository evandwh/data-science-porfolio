library(tidyverse)

read_cal <- function(f) {
  snap <- as.Date(str_extract(f, "\\d{4}-\\d{2}-\\d{2}"))
  read_csv(f, col_types = cols(.default = "c")) |>
    transmute(
      listing_id,
      date       = as.Date(date),
      snapshot   = snap,
      booked     = available == "f",
      price      = parse_number(price),
      min_nights = as.numeric(minimum_nights)
    )
}

files <- list.files("asheville-lodging-pricing/data", "^calendar_", full.names = TRUE)

lfiles <- list.files("asheville-lodging-pricing/data", "^listings_", full.names = TRUE)

for (f in lfiles) {
  cat("\n", f, "\n")
  print(names(read_csv(f, n_max = 5, col_types = cols(.default = "c"))))
}

key_cols <- c("id", "price", "price_quote_price_per_night", "availability_30",
              "availability_90", "availability_365", "estimated_occupancy_l365d",
              "estimated_revenue_l365d", "room_type", "bedrooms", "accommodates",
              "neighbourhood_cleansed", "review_scores_rating", "host_is_superhost",
              "instant_bookable", "calculated_host_listings_count",
              "number_of_reviews_l30d", "reviews_per_month")

lfiles <- list.files("asheville-lodging-pricing/data", "^listings_", full.names = TRUE)

# Which key columns exist in each file?
map_dfr(lfiles, function(f) {
  nm <- names(read_csv(f, n_max = 1, col_types = cols(.default = "c")))
  tibble(file = basename(f), col = key_cols, present = key_cols %in% nm)
}) |>
  pivot_wider(names_from = file, values_from = present) |>
  print(n = Inf)

read_list <- function(f) {
  snap <- as.Date(str_extract(f, "\\d{4}-\\d{2}-\\d{2}"))
  d <- read_csv(f, col_types = cols(.default = "c"))
  d |>
    select(any_of(key_cols)) |>
    mutate(snapshot = snap,
           price = parse_number(price),
           across(any_of("price_quote_price_per_night"), parse_number))
}

listings <- map_dfr(lfiles, read_list)

listings |>
  group_by(snapshot) |>
  summarise(
    n_listings     = n(),
    pct_price_na   = mean(is.na(price)),
    median_price   = median(price, na.rm = TRUE),
    p95_price      = quantile(price, 0.95, na.rm = TRUE),
    pct_quote_na   = if ("price_quote_price_per_night" %in% names(listings))
      mean(is.na(price_quote_price_per_night)) else NA
  )



# 1. Are price and the quote field the same number in the newer files?
listings |>
  filter(snapshot >= as.Date("2026-06-01")) |>
  summarise(.by = snapshot,
            both_present = sum(!is.na(price) & !is.na(price_quote_price_per_night)),
            identical    = mean(price == price_quote_price_per_night, na.rm = TRUE))

# 2. How many snapshots does each listing appear in?
listings |>
  count(id) |>
  count(n, name = "n_listings") |>
  rename(snapshots_present = n)

# 3. June vs September: same listings? Did prices change?
june <- listings |> filter(snapshot == as.Date("2026-06-25")) |> pull(id)
sept <- listings |> filter(snapshot == as.Date("2026-09-19")) |> pull(id)
mean(june %in% sept)   # share of June listings also in September

pc <- listings |>
  filter(snapshot %in% as.Date(c("2026-06-25", "2026-09-19"))) |>
  select(id, snapshot, price) |>
  pivot_wider(names_from = snapshot, values_from = price, names_prefix = "p_")

pc |>
  summarise(both_priced = sum(!is.na(`p_2026-06-25`) & !is.na(`p_2026-09-19`)),
            unchanged   = mean(`p_2026-06-25` == `p_2026-09-19`, na.rm = TRUE))

# 4. Calendar summary (if you haven't run it yet)
calendar |>
  group_by(snapshot) |>
  summarise(listings    = n_distinct(listing_id),
            first_date  = min(date),
            last_date   = max(date),
            pct_unavail = mean(booked))

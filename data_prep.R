# data_prep.R
library(tidyverse)
library(scales)
library(plotly)
library(waffle)
library(fredr)
library(ipumsr)

if (Sys.getenv("SHINY_PORT") == "") {
  setwd("/Users/calebadhikari/Desktop/Stat 3280/Final Project")
}

# ── Helper: collapse sub-annual data to annual means ──────────────────────────
to_annual <- function(path, date_col, val_col, rename) {
  read_csv(path, show_col_types = FALSE) |>
    mutate(year = year(ymd(.data[[date_col]]))) |>
    drop_na(all_of(val_col)) |>
    group_by(year) |>
    summarise(!!rename := mean(.data[[val_col]], na.rm = TRUE))
}

# ── Pull and Save Raw IPUMS Census Data ──────────────────────────────────────
if (!file.exists("data/raw_ipums_data.rds")) {
  raw_ipums <- define_extract_micro(
    collection  = "usa",
    description = "Rent Burden Data 1980-2022",
    samples     = c("us1980a", "us1990a", "us2000a", "us2010a", "us2022a"),
    variables   = c("YEAR", "SERIAL", "PERNUM", "HHINCOME", "RENTGRS")
  ) |> 
    submit_extract() |> 
    wait_for_extract() |> 
    download_extract(download_dir = "data") |> 
    read_ipums_micro()
  
  saveRDS(raw_ipums, "data/raw_ipums_data.rds")
} else {
  raw_ipums <- readRDS("data/raw_ipums_data.rds")
}

# ── Load all data ────────────────────────────────────────────────────────────
real_inc    <- transmute(read_csv("data/US Real Median Income.csv", show_col_types = FALSE), year = year(ymd(observation_date)), real_median_income = MEHOINUSA672N)
nominal_inc <- transmute(read_csv("data/Nominal US Median Income.csv", show_col_types = FALSE), year = year(ymd(observation_date)), nominal_median_income = MEHOINUSA646N)

cpi_all       <- to_annual("data/CPI for All Items Urban.csv", "observation_date", "CPIAUCSL", "cpi_all")
cpi_med       <- to_annual("data/CPI MED Expenses.csv", "observation_date", "CPIMEDSL", "cpi_medical")
cpi_rent      <- to_annual("data/Rent CPI US.csv", "observation_date", "CUUR0000SEHA", "cpi_rent")
cpi_tuition   <- to_annual("data/CPI_Tuition.csv", "observation_date", "CUSR0000SEEB", "cpi_tuition")
cpi_food      <- to_annual("data/CPI_Food.csv", "observation_date", "CPIUFDSL", "cpi_food")
cpi_transport <- to_annual("data/CPI_Transportation.csv", "observation_date", "CPITRNSL", "cpi_transport")
cpi_energy    <- to_annual("data/CPI_Energy.csv", "observation_date", "CPIENGSL", "cpi_energy")
cpi_apparel   <- to_annual("data/CPI_Apparel.csv", "observation_date", "CPIAPPSL", "cpi_apparel")
home          <- to_annual("data/House Sale Prices.csv", "observation_date", "MSPUS", "median_home_price")
weekly        <- to_annual("data/Median Weekly Earnings.csv", "observation_date", "LES1252881600Q", "real_median_weekly_earnings")

prod <- read_csv("data/Productivity and pay, real dollars per hour - Time Series.csv", show_col_types = FALSE) |>
  transmute(year = year(ymd(date)), productivity_per_hour = `Net productivity output per hour`, compensation_per_hour = `Total compensation per hour`)

wage_pct <- read_csv("data/Hourly real wage percentiles - Time Series.csv", show_col_types = FALSE) |>
  rename_with(~ paste0("p", str_extract(., "^[0-9]+")), contains("percentile")) |> 
  mutate(year = year(ymd(date))) |>
  select(year, p10:p90)

prod_base_productivity <- prod$productivity_per_hour[prod$year == 1979]
prod_base_compensation <- prod$compensation_per_hour[prod$year == 1979]

# ── Merge everything and derive columns ──────────────────────────────────────
master <- list(real_inc, nominal_inc, cpi_all, cpi_med, cpi_rent, cpi_tuition, cpi_food, 
               cpi_transport, cpi_energy, cpi_apparel, home, weekly, prod, wage_pct) |>
  reduce(left_join, by = "year") |>
  filter(year >= 1984, year <= 2024) |>
  mutate(
    productivity_index   = productivity_per_hour / prod_base_productivity * 100,
    compensation_index   = compensation_per_hour / prod_base_compensation * 100,
    home_price_to_income = median_home_price / nominal_median_income,
    across(c(cpi_all, cpi_medical, cpi_rent, real_median_income), ~ . / .[year == 1984] * 100, .names = "{.col}_idx84"),
    decade    = paste0(floor(year / 10) * 10, "s"),
    recession = if_else(year %in% c(1990, 1991, 2001, 2008, 2009, 2020), "Recession", "Expansion"),
    era       = case_when(year < 1993 ~ "Reagan/Bush", year < 2001 ~ "Clinton", year < 2009 ~ "Bush", year < 2017 ~ "Obama", year < 2021 ~ "Trump", TRUE ~ "Biden"),
    party     = if_else(era %in% c("Clinton", "Obama", "Biden"), "Democrat", "Republican")
  ) |> 
  rename(real_income_idx84 = real_median_income_idx84)

if (!file.exists("data/nominal_weekly.rds")) {
  nominal_weekly <- tryCatch(
    fredr(series_id = "LES1252881500Q", observation_start = as.Date("1984-01-01"), observation_end = as.Date("2024-12-31"), frequency = "a"),
    error = function(e) fredr(series_id = "LES1252881500Q", observation_start = as.Date("1984-01-01"), observation_end = as.Date("2024-12-31"), frequency = "m")
  ) |>
    mutate(year = year(date)) |>
    group_by(year) |>
    summarise(nominal_weekly_earnings = mean(value, na.rm = TRUE))
  saveRDS(nominal_weekly, "data/nominal_weekly.rds")
} else {
  nominal_weekly <- readRDS("data/nominal_weekly.rds")
}

master <- master |> left_join(nominal_weekly, by = "year")

# ── Create Long-form datasets for specific plots ────────────────────────────
cpi_long <- master |>
  select(year, `Overall CPI` = cpi_all_idx84, `Medical Care` = cpi_medical_idx84, Rent = cpi_rent_idx84, `Real Median Income` = real_income_idx84) |>
  pivot_longer(-year, names_to = "category", values_to = "index_1984_100")

wage_long <- master |>
  select(year, p10:p90) |>
  pivot_longer(-year, names_to = "percentile", values_to = "real_hourly_wage") |>
  mutate(percentile = paste0(str_remove(str_to_upper(percentile), "P"), "th"))

prod_long_84 <- master |>
  mutate(across(c(productivity_per_hour, compensation_per_hour), ~ . / .[year == 1984] * 100)) |>
  select(year, Productivity = productivity_per_hour, `Compensation (Pay)` = compensation_per_hour) |>
  pivot_longer(-year, names_to = "series", values_to = "index_1984_100")

# ── Pull CPI Subcategory Data from FRED API ──────────────────────────────────
fredr_set_key(Sys.getenv("FRED_API_KEY"))
cpi_series <- tribble(
  ~series_id,        ~category,        ~subcategory,
  "CPIUFDSL",        "Food",           "Food Overall",
  "CUSR0000SAF111",  "Food",           "Food at Home",
  "CUSR0000SEFV",    "Food",           "Food Away from Home",
  "CPIENGSL",        "Energy",         "Energy Overall",
  "CUSR0000SETB01",  "Energy",         "Gasoline",
  "CUSR0000SEHE",    "Energy",         "Electricity",
  "CUSR0000SEHF",    "Energy",         "Utility Gas",
  "CUUR0000SEHA",    "Housing",        "Rent",
  "CUSR0000SEHC",    "Housing",        "Owners Equiv. Rent",
  "CUSR0000SAH2",    "Housing",        "Utilities",
  "CPIMEDSL",        "Healthcare",     "Healthcare Overall",
  "CUSR0000SAM2",    "Healthcare",     "Medical Services",
  "CUSR0000SAM1",    "Healthcare",     "Medical Commodities",
  "CUSR0000SEMD",    "Healthcare",     "Prescription Drugs",
  "CPITRNSL",        "Transportation", "Transportation Overall",
  "CUSR0000SETA01",  "Transportation", "New Vehicles",
  "CUSR0000SETA02",  "Transportation", "Used Vehicles",
  "CUSR0000SETD",    "Transportation", "Auto Insurance",
  "CUSR0000SETB",    "Transportation", "Motor Fuel",
  "CPIAPPSL",        "Apparel",        "Apparel Overall",
  "CUSR0000SAA1",    "Apparel",        "Men's Apparel",
  "CUSR0000SAA2",    "Apparel",        "Women's Apparel",
  "CUSR0000SEEB",    "Education",      "Tuition & Childcare",
  "CPIRECSL",        "Recreation",     "Recreation Overall",
  "CUSR0000SERE01",  "Recreation",     "Sporting Goods",
  "CUSR0000SERA",    "Recreation",     "Video & Audio",
  "CUSR0000SAG2",    "Personal Care",  "Personal Care",
  "CUSR0000SEGA",    "Personal Care",  "Personal Care Products",
  "CUSR0000SEGB",    "Personal Care",  "Personal Care Services"
)

if (!file.exists("data/cpi_subcategories.rds")) {
  cpi_subcategories <- cpi_series$series_id |>
    map_dfr(~ tryCatch(
      fredr(series_id = .x, observation_start = as.Date("1984-01-01"), observation_end = as.Date("2024-12-31"), frequency = "m") |> mutate(series_id = .x),
      error = function(e) { NULL }
    )) |>
    left_join(cpi_series, by = "series_id") |>
    mutate(year = year(date)) |>
    group_by(year, series_id, category, subcategory) |>
    summarise(value = mean(value, na.rm = TRUE), .groups = "drop")
  saveRDS(cpi_subcategories, "data/cpi_subcategories.rds")
} else {
  cpi_subcategories <- readRDS("data/cpi_subcategories.rds")
}

# Force absolute type compatibility across all keys
master <- master |> mutate(year = as.numeric(year))
cpi_long <- cpi_long |> mutate(year = as.numeric(year))
wage_long <- wage_long |> mutate(year = as.numeric(year))
prod_long_84 <- prod_long_84 |> mutate(year = as.numeric(year))
cpi_subcategories <- cpi_subcategories |> mutate(year = as.numeric(year))

# ── Precompute Visualization 6 data (Rent vs Income Overlapping Growth) ──────
# Precomputed here so the deployed app never has to read the 26MB raw
# IPUMS microdata file or re-run this aggregation on every startup.
overlapping_bar_data <- raw_ipums |>
  mutate(
    HHINCOME = as.numeric(unclass(HHINCOME)),
    RENTGRS  = as.numeric(unclass(RENTGRS)),
    YEAR     = as.numeric(unclass(YEAR))
  ) |>
  filter(HHINCOME < 9999999, RENTGRS > 0) |>
  mutate(
    decade = case_when(
      YEAR == 1980 ~ "1980s",
      YEAR == 1990 ~ "1990s",
      YEAR == 2000 ~ "2000s",
      YEAR == 2010 ~ "2010s",
      TRUE ~ "2020s"
    )
  ) |>
  group_by(decade) |>
  summarise(
    median_income = median(HHINCOME, na.rm = TRUE),
    median_rent   = median(RENTGRS * 12, na.rm = TRUE),
    .groups = "drop"
  )

base_inc <- overlapping_bar_data$median_income[overlapping_bar_data$decade == "1980s"]
base_rnt <- overlapping_bar_data$median_rent[overlapping_bar_data$decade == "1980s"]

overlapping_bar_data <- overlapping_bar_data |>
  mutate(
    Income = (median_income - base_inc) / base_inc * 100,
    Rent   = (median_rent - base_rnt) / base_rnt * 100
  ) |>
  filter(decade != "1980s")

# ── EXPORT CONSOLIDATED IMAGE FOR THE SERVER ─────────────────────────────────
save(master, cpi_long, wage_long, prod_long_84, cpi_subcategories, overlapping_bar_data, file = "data/clean_app_data.RData")

# ── Project-wide theme and color palette ─────────────────────────────────────
theme_squeeze <- function() {
  theme_minimal(base_family = "Georgia") +
    theme(
      plot.background    = element_rect(fill = "#ffffff", color = NA),
      panel.grid.major   = element_line(color = "#e5e5e5", linewidth = 0.4),
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_blank(),
      plot.title    = element_text(face = "bold", size = 16, margin = margin(b = 6)),
      plot.subtitle = element_text(color = "#555555", size = 11, margin = margin(b = 16)),
      plot.caption  = element_text(color = "#999999", size = 8, margin = margin(t = 12)),
      axis.line.x   = element_line(color = "#333333", linewidth = 0.4),
      axis.ticks.x  = element_line(color = "#333333"),
      legend.title  = element_blank(),
      legend.key    = element_rect(fill = NA, color = NA),
      plot.margin   = margin(20, 24, 16, 20)
    )
}
pal <- list(income = "#1a6ebd", benchmark = "#c0392b", neutral = "#999999", recession = "#f0f0f0")


# Thu thap gia vang trong nuoc bang R.
# File nay co tinh dung chu khong dau de tranh loi encoding tren Windows.
# Giai doan du lieu: 01/04/2026 - 30/04/2026
# Nguon: https://giavang.tv/gia-vang/<thuong-hieu>/lich-su/<yyyy-mm-dd>

packages <- c("rvest", "dplyr", "tidyr", "purrr", "stringr", "stringi", "readr")

install_if_missing <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org")
  }
}

invisible(lapply(packages, install_if_missing))
invisible(lapply(packages, library, character.only = TRUE))

brands <- tibble::tribble(
  ~brand,              ~slug,
  "SJC",               "sjc",
  "DOJI",              "doji",
  "PNJ",               "pnj",
  "Bao Tin Minh Chau", "btmc",
  "Phu Quy",           "phuquy"
)

product_rules <- tibble::tribble(
  ~brand,              ~gold_type,      ~product_regex,
  "SJC",               "Vang mieng",    "^vang sjc 1l, 10l, 1kg$",
  "SJC",               "Vang nhan",     "^vang nhan sjc 99,99% 1 chi, 2 chi, 5 chi$",
  "DOJI",              "Vang mieng",    "^sjc$",
  "DOJI",              "Vang nhan",     "^nhan tron 9999 hung thinh vuong$",
  "PNJ",               "Vang mieng",    "^vang mieng sjc 999\\.9$",
  "PNJ",               "Vang nhan",     "^nhan tron pnj 999\\.9$",
  "Bao Tin Minh Chau", "Vang mieng",    "^vang mieng sjc 999\\.9$",
  "Bao Tin Minh Chau", "Vang nhan",     "^nhan tron tron 999\\.9$",
  "Phu Quy",           "Vang mieng",    "^vang mieng sjc$",
  "Phu Quy",           "Vang nhan",     "^nhan tron phu quy 999\\.9$"
)

normalize_text <- function(x) {
  x <- str_squish(as.character(x))
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  str_to_lower(x)
}

parse_price <- function(x) {
  x <- as.character(x)
  x <- str_trim(x)
  x[x %in% c("", "-", "NA")] <- NA_character_
  as.numeric(str_replace_all(x, ",", "."))
}

scrape_brand_day <- function(brand, slug, day) {
  url <- sprintf("https://giavang.tv/gia-vang/%s/lich-su/%s", slug, day)

  message("Dang tai: ", brand, " - ", day)

  page <- tryCatch(
    read_html(url),
    error = function(e) {
      warning("Khong doc duoc URL: ", url, " | ", conditionMessage(e))
      return(NULL)
    }
  )

  if (is.null(page)) return(tibble())

  tables <- html_table(page, fill = TRUE)
  if (length(tables) == 0) return(tibble())

  raw <- tables[[1]]
  if (ncol(raw) < 5) return(tibble())

  raw <- raw[, 1:5]
  names(raw) <- c("product", "area", "buy", "sell", "time")

  raw %>%
    mutate(
      date = as.Date(day),
      brand = brand,
      product = str_squish(as.character(product)),
      area = str_squish(as.character(area)),
      buy_million_vnd = parse_price(buy),
      sell_million_vnd = parse_price(sell),
      time = str_squish(as.character(time)),
      source_url = url
    ) %>%
    select(date, brand, product, area, buy_million_vnd, sell_million_vnd, time, source_url)
}

process_daily_average_price <- function(raw_data, rules = product_rules) {
  raw_data %>%
    inner_join(rules, by = "brand", relationship = "many-to-many") %>%
    mutate(
      product_key = normalize_text(product)
    ) %>%
    filter(
      str_detect(product_key, product_regex),
      !is.na(buy_million_vnd),
      !is.na(sell_million_vnd)
    ) %>%
    group_by(date, brand, gold_type, product) %>%
    summarise(
      buy_avg_million_vnd = round(mean(buy_million_vnd), 3),
      sell_avg_million_vnd = round(mean(sell_million_vnd), 3),
      spread_avg_million_vnd = round(sell_avg_million_vnd - buy_avg_million_vnd, 3),
      records_used = n(),
      first_time = min(time, na.rm = TRUE),
      last_time = max(time, na.rm = TRUE),
      source_url = first(source_url),
      .groups = "drop"
    ) %>%
    arrange(date, brand, gold_type) %>%
    select(
      date,
      brand,
      gold_type,
      product,
      buy_avg_million_vnd,
      sell_avg_million_vnd,
      spread_avg_million_vnd,
      records_used,
      first_time,
      last_time,
      source_url
    )
}

count_removed_na <- function(raw_data, rules = product_rules) {
  raw_data %>%
    inner_join(rules, by = "brand", relationship = "many-to-many") %>%
    mutate(
      product_key = normalize_text(product)
    ) %>%
    filter(
      str_detect(product_key, product_regex)
    ) %>%
    summarise(
      rows_before_na_filter = n(),
      rows_removed_by_na = sum(is.na(buy_million_vnd) | is.na(sell_million_vnd)),
      .by = c(brand, gold_type)
    ) %>%
    arrange(brand, gold_type)
}

collect_gold_prices <- function(start_date, end_date) {
  days <- seq(as.Date(start_date), as.Date(end_date), by = "day")

  raw_data <- tidyr::crossing(brands, date = days) %>%
    mutate(day_chr = as.character(date)) %>%
    pmap_dfr(function(brand, slug, date, day_chr) {
      Sys.sleep(0.12)
      scrape_brand_day(brand, slug, day_chr)
    })

  list(
    raw = raw_data,
    processed = process_daily_average_price(raw_data)
  )
}

april <- collect_gold_prices("2026-04-01", "2026-04-30")
gold_april_processed <- april$processed

readr::write_csv(april$raw, "du_lieu_vang_tho_2026_04.csv")
readr::write_csv(gold_april_processed, "du_lieu_vang_da_xu_ly_2026_04.csv")

cat("\n=== KIEM TRA SO DONG THEO THUONG HIEU ===\n")
print(
  gold_april_processed %>%
    count(brand, gold_type, name = "so_dong") %>%
    arrange(brand, gold_type)
)

cat("\n=== KIEM TRA GIA TRI NA DA LOAI BO ===\n")
print(count_removed_na(april$raw))

cat("\nDa xuat cac file:\n")
cat("- du_lieu_vang_tho_2026_04.csv\n")
cat("- du_lieu_vang_da_xu_ly_2026_04.csv\n")

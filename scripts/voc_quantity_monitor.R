library(readxl)
library(dplyr)
library(janitor)
library(readr)
library(stringr)
library(lubridate)
library(ggplot2)
library(purrr)
library(tidyr)
library(forecast)

# =========================
# 0) 路徑設定
# =========================
get_required_env <- function(name) {
  value <- Sys.getenv(name, unset = NA_character_)
  if (is.na(value) || !nzchar(value)) {
    stop(sprintf("Missing required environment variable: %s", name), call. = FALSE)
  }
  value
}

base_dir <- get_required_env("TRANSACTION_DATA_DIR")
ChemList <- get_required_env("CHEMICAL_MASTER_FILE")
inbound_type <- Sys.getenv("INBOUND_TRANSACTION_TYPE", "Approved inbound")
report_label <- Sys.getenv("REPORT_LABEL", "Quarterly")
threshold <- as.numeric(Sys.getenv("VOC_THRESHOLD_KG", "1000"))
lookback_days <- as.integer(Sys.getenv("ETA_LOOKBACK_DAYS", "7"))

if (is.na(threshold) || threshold <= 0) {
  stop("VOC_THRESHOLD_KG must be a positive number", call. = FALSE)
}
if (is.na(lookback_days) || lookback_days <= 0) {
  stop("ETA_LOOKBACK_DAYS must be a positive integer", call. = FALSE)
}

# =========================
# 1) 讀取 PTR007（DATABASE 全是 PTR007）
#    - 自動找表頭列（避免你 skip 3/5 一直改）
#    - 不 clean_names（保留中文欄名，避免拼音）
#    - 只取 4 欄
# =========================
files <- list.files(
  path = base_dir,
  pattern = "\\.(xlsx|xls)$",
  recursive = TRUE,
  full.names = TRUE
)
if (length(files) == 0) stop("DATABASE 找不到任何 xlsx/xls 檔案")

find_header_skip <- function(fp, sheet, keys = c("據點","進出種類","零件號碼","數量")) {
  tmp <- suppressWarnings(read_excel(fp, sheet = sheet, col_names = FALSE))
  hit <- which(apply(tmp, 1, function(r) any(as.character(r) %in% keys, na.rm = TRUE)))[1]
  if (is.na(hit)) 0 else hit - 1
}

read_ptr007_4col <- function(fp, sheet) {
  read_excel(fp, sheet = sheet, skip = 5) %>%
    filter(if_any(everything(), ~ !is.na(.))) %>%
    transmute(
      據點     = str_trim(as.character(據點)),
      發票異動日   = as.Date(as.character(發票異動日)),
      進出種類 = str_trim(as.character(進出種類)),
      零件號碼 = str_trim(as.character(零件號碼)),
      數量     = parse_number(as.character(數量)),
      source_file  = basename(fp),
      source_path  = fp,
      source_sheet = sheet
    )
}

ptr007_4col <- map_dfr(files, function(fp){
  shs <- excel_sheets(fp)
  map_dfr(shs, ~ read_ptr007_4col(fp, .x))
})

ptr007_4col %>% count(進出種類, sort = TRUE) %>% print(n = 30)
ptr007_4col <- ptr007_4col %>%
  mutate(
    ym = floor_date(發票異動日, "month")
  )
glimpse(ptr007_4col)


# =========================
# 2) 讀取 化學品主檔 comp（空汙列管化學用品一覽）
#    - 不 clean_names（直接鎖前 7 欄）
#    - 百分比欄位轉 numeric（100.0% -> 100）
# =========================
pct_to_num <- function(x){
  x <- as.character(x)
  x <- str_trim(x)
  x[x %in% c("", "-", "—", "N/A", "NA")] <- NA_character_
  parse_number(x)
}

comp_raw <- read_excel(ChemList, sheet = "空汙列管化學用品一覽")

comp <- comp_raw %>%
  select(1:7) %>%
  setNames(c("part_no", "volume_cc", "vocs_pct", "toluene_pct", "xylene_pct", "benzene_pct", "ethylbenzene_pct")) %>%
  mutate(
    part_no = str_trim(as.character(part_no)),
    volume_cc = parse_number(as.character(volume_cc)),
    across(ends_with("_pct"), pct_to_num),
    across(c(toluene_pct, xylene_pct, benzene_pct, ethylbenzene_pct), ~replace_na(.x, 0))
  )

glimpse(comp)


# =========================
# 3) （可選）把 PTR007 交易 join 成分表，算每筆用量
# =========================
usage_detail <- ptr007_4col %>%
  filter(進出種類 == inbound_type) %>%
  left_join(comp, by = c("零件號碼" = "part_no")) %>%
  mutate(
    vocs_kg         = 數量 * volume_cc * vocs_pct / 1000,
    toluene_kg      = 數量 * volume_cc * toluene_pct / 1000,
    xylene_kg       = 數量 * volume_cc * xylene_pct / 1000,
    benzene_kg      = 數量 * volume_cc * benzene_pct / 1000,
    ethylbenzene_kg = 數量 * volume_cc * ethylbenzene_pct / 1000
  )

# 檢查 join 有沒有對到（NA 代表 PTR007 裡的零件號碼不在成分表）
usage_detail %>%
  summarise(
    total_rows = n(),
    matched = sum(!is.na(volume_cc)),
    unmatched = sum(is.na(volume_cc))
  ) %>% print()

usage_summary <- usage_detail %>%
  group_by(據點) %>%
  summarise(
    vocs_kg         = sum(vocs_kg, na.rm = TRUE),
    toluene_kg      = sum(toluene_kg, na.rm = TRUE),
    xylene_kg       = sum(xylene_kg, na.rm = TRUE),
    benzene_kg      = sum(benzene_kg, na.rm = TRUE),
    ethylbenzene_kg = sum(ethylbenzene_kg, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(vocs_kg))

usage_summary_total <- usage_summary %>%
  bind_rows(
    usage_summary %>%
      summarise(
        據點 = "Total",
        vocs_kg         = sum(vocs_kg, na.rm = TRUE),
        toluene_kg      = sum(toluene_kg, na.rm = TRUE),
        xylene_kg       = sum(xylene_kg, na.rm = TRUE),
        benzene_kg      = sum(benzene_kg, na.rm = TRUE),
        ethylbenzene_kg = sum(ethylbenzene_kg, na.rm = TRUE)
      )
  )


usage_daily <- usage_detail %>%
  group_by(據點, 發票異動日) %>%
  summarise(
    vocs_kg = sum(vocs_kg, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(據點, 發票異動日)

range(usage_daily$發票異動日)

ggplot(usage_daily,
       aes(x = 發票異動日, y = vocs_kg, color = 據點)) +
  geom_line(linewidth = 1) +
  labs(
    title = "各據點 VOCs 使用量日趨勢（全期間）",
    x = "日期",
    y = "VOCs 使用量 (kg)",
    color = "據點"
  ) +
  theme_minimal(base_size = 13)

usage_cum <- usage_daily %>%
  group_by(據點) %>%
  arrange(發票異動日) %>%
  mutate(
    vocs_kg_cum = cumsum(vocs_kg)
  ) %>%
  ungroup()

today_txt <- format(Sys.Date(), "%Y-%m-%d")

# ① 各據點最後一筆（用來標註數值）
latest_by_branch <- usage_cum %>%
  group_by(據點) %>%
  arrange(發票異動日) %>%
  slice_tail(n = 1) %>%
  ungroup() %>%
  mutate(
    latest_label = sprintf("%.0f", vocs_kg_cum)
  )

# ② 估算到 1000kg 還要幾天：用近 N 天的平均日增量
N <- lookback_days

rate_by_branch <- usage_cum %>%
  group_by(據點) %>%
  arrange(發票異動日) %>%
  mutate(daily_inc = vocs_kg_cum - lag(vocs_kg_cum)) %>%
  slice_tail(n = N) %>%
  summarise(
    last_date = max(發票異動日, na.rm = TRUE),
    last_cum  = dplyr::last(vocs_kg_cum),
    avg_inc   = mean(daily_inc, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    remaining = pmax(threshold - last_cum, 0),
    eta_days = case_when(
      last_cum >= threshold ~ 0,
      is.na(avg_inc) ~ NA_real_,
      avg_inc <= 0 ~ NA_real_,
      TRUE ~ ceiling(remaining / avg_inc)
    )
  )

# ③ 做成一段摘要文字（放在 caption 或 subtitle）
eta_text <- rate_by_branch %>%
  mutate(
    eta_label = case_when(
      is.na(eta_days) ~ "—",
      eta_days == 0 ~ "已達標",
      TRUE ~ paste0(eta_days, "天")
    ),
    line = paste0(據點, "：", eta_label)
  ) %>%
  pull(line) %>%
  paste(collapse = "  |  ")

ggplot(usage_cum, aes(x = 發票異動日, y = vocs_kg_cum)) +
  geom_line(linewidth = 1.1) +
  geom_hline(
    yintercept = threshold,
    linetype = "dashed",
    color = "red",
    linewidth = 1
  ) +
  # 最新點標記
  geom_point(
    data = latest_by_branch,
    aes(x = 發票異動日, y = vocs_kg_cum),
    size = 2
  ) +
  geom_text(
    data = latest_by_branch,
    aes(x = 發票異動日, y = vocs_kg_cum, label = latest_label),
    vjust = -0.6,
    size = 3
  ) +
  facet_wrap(~ 據點, scales = "free_y") +
  scale_y_continuous(
    expand = expansion(mult = c(0.02, 0.15))
  ) +
  labs(
    title = paste0(report_label, "｜各據點 VOCs 累計使用量趨勢"),
    subtitle = paste0("更新日期：", today_txt),
    caption  = paste0("預估達 ", threshold, "kg 剩餘天數（近", N, "天平均日增量）：", eta_text),
    x = "日期",
    y = "VOCs 累計使用量 (kg)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.caption = element_text(size = 9, color = "gray40"),
    plot.subtitle = element_text(size = 10, color = "gray40")
  )

ggplot(usage_cum,
       aes(x = 發票異動日, y = vocs_kg_cum)) +
  geom_line(color = "steelblue", linewidth = 1.1) +
  geom_hline(
    yintercept = threshold,
    linetype = "dashed",
    color = "red",
    linewidth = 1
  ) +
  facet_wrap(~ 據點, scales = "free_y") +
  labs(
    title = "各據點 VOCs 累計使用量趨勢",
    x = "日期",
    y = "VOCs 累計使用量 (kg)"
  ) +
  theme_minimal(base_size = 12)

usage_daily_all <- usage_detail %>%
  group_by(據點, 發票異動日) %>%
  summarise(
    vocs_kg         = sum(vocs_kg, na.rm = TRUE),
    toluene_kg      = sum(toluene_kg, na.rm = TRUE),
    xylene_kg       = sum(xylene_kg, na.rm = TRUE),
    benzene_kg      = sum(benzene_kg, na.rm = TRUE),
    ethylbenzene_kg = sum(ethylbenzene_kg, na.rm = TRUE),
    .groups = "drop"
  )

usage_long <- usage_daily_all %>%
  tidyr::pivot_longer(
    cols = ends_with("_kg"),
    names_to = "chemical",
    values_to = "kg"
  ) %>%
  group_by(據點, chemical) %>%
  arrange(發票異動日) %>%
  mutate(
    kg_cum = cumsum(kg)
  ) %>%
  ungroup()

ggplot(usage_long,
       aes(x = 發票異動日, y = kg_cum, color = 據點)) +
  geom_line(linewidth = 1) +
  facet_wrap(~ chemical, scales = "free_y") +
  labs(
    title = "各據點 化學物質累計使用量趨勢",
    x = "日期",
    y = "累計使用量 (kg)",
    color = "據點"
  ) +
  theme_minimal(base_size = 12)

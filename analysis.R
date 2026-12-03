library(tidyverse)

# 1. 將今天抓到的 8,748 筆原始資料備份存檔到 ~/pet/ 資料夾
write.csv(adopt_data, "adopt_data_20261203.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 2. 計算前端檢疫準備天數 & 後端開放認養滯留天數
adopt_clean <- adopt_data %>%
  mutate(
    create_date = as.Date(animal_createtime),
    open_date = as.Date(animal_opendate),
    today = as.Date("2026-12-03"),
    prep_days = as.numeric(open_date - create_date),
    stay_days = as.numeric(today - open_date)
  )

# 3. 查看各收容所在養數量與平均滯留天數前 10 名
adopt_clean %>%
  group_by(shelter_name) %>%
  summarise(
    count = n(),
    avg_prep_days = round(mean(prep_days, na.rm = TRUE), 1),
    avg_stay_days = round(mean(stay_days, na.rm = TRUE), 1)
  ) %>%
  arrange(desc(count)) %>%
  head(10)

# 直接從原始資料 adopt_data 檢查五股與新店負數日期的真相
adopt_data %>%
  mutate(
    create_date = as.Date(animal_createtime),
    open_date = as.Date(animal_opendate),
    prep_days = as.numeric(open_date - create_date)
  ) %>%
  filter(shelter_name %in% c("新北市五股區公立動物之家", "新北市新店區公立動物之家"),
         prep_days < 0) %>%
  select(animal_id, shelter_name, animal_createtime, animal_opendate, animal_update, prep_days) %>%
  head(10)

# 正式清洗資料：區分「前端未開放（1900-01-01）」與「後端已開放認養」
adopt_clean <- adopt_data %>%
  mutate(
    create_date = as.Date(animal_createtime),
    open_date = as.Date(animal_opendate),
    today = as.Date("2026-12-03"),
    # 判斷是否為 1900-01-01 預設值（尚未開放認養，正處於前端檢疫/醫療階段）
    is_not_open = (is.na(open_date) | open_date <= as.Date("1900-01-01")),
    # 若已開放認養，計算檢疫準備天數與開放後滯留天數；未開放則用入所至今計算待處理天數
    prep_days = if_else(is_not_open, NA_real_, as.numeric(open_date - create_date)),
    stay_days = if_else(is_not_open, as.numeric(today - create_date), as.numeric(today - open_date))
  ) %>%
  filter(stay_days >= 0)

# 查看清洗後前 10 大收容所的真實狀態（包含前端未開放數 vs. 後端開放滯留中位數）
adopt_clean %>%
  group_by(shelter_name) %>%
  summarise(
    total_count = n(),
    in_prep_count = sum(is_not_open),          # 前端檢疫/未開放數量 (WIP)
    open_adopt_count = sum(!is_not_open),      # 後端開放認養數量
    median_stay_days = round(median(stay_days[!is_not_open], na.rm = TRUE), 1)
  ) %>%
  arrange(desc(total_count)) %>%
  head(10)

# 讀取資料集 B：全國公立動物收容所收容處理情形統計表
url_stat <- "https://data.moa.gov.tw/Service/OpenData/TransService.aspx?UnitId=DyplMlk3U1hf"
stat_data <- fromJSON(url_stat)

# 備份存檔到 ~/pet/ 資料夾
write.csv(stat_data, "shelter_stat_20261203.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 檢查資料筆數與欄位名稱
dim(stat_data)
colnames(stat_data)


# 1. 查看 stat_data 這層 List 裡面包了哪些項目名稱
names(stat_data)
str(stat_data, max.level = 1)

# 1. 直接從瀏覽器網址讀取資料集 B
url_b <- "https://data.moa.gov.tw/Service/OpenData/TransService.aspx?UnitId=DyplMIk3U1hf&$top=1000&$skip=0"
stat_data <- fromJSON(url_b)

# 2. 存成乾淨的 CSV 備份到 ~/pet/ 資料夾
write.csv(stat_data, "shelter_stat_20261203.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 3. 篩選「桃園市」最近 12 個月的真實數據查看
stat_data %>%
  filter(rpt_country == "桃園市") %>%
  arrange(desc(as.numeric(rpt_year)), desc(as.numeric(rpt_month))) %>%
  head(12)
library(jsonlite)

taoyuan_all <- adopt_clean %>%
  filter(shelter_name == "桃園市動物保護教育園區") %>%
  mutate(
    expected_days = if_else(animal_kind == "狗", 365, 180),
    ind_ts = round((stay_days - expected_days) / 90, 1),
    # 嚴格統一標準：未開放進第1欄；TS > 4 突破管制進第3欄（紅色預警）；其餘進第2欄（一般認養）
    lane = case_when(is_not_open ~ 1, ind_ts > 4 ~ 3, TRUE ~ 2),
    title_label = paste0(animal_colour, animal_kind, " (", animal_age, ")"),
    note_label = if_else(is.na(animal_remark) | animal_remark == "",
                         if_else(animal_sterilization == "T", "已絕育｜健康觀察正常", "未絕育｜待排程"),
                         str_trunc(animal_remark, 18))
  ) %>%
  select(id = animal_id, subid = animal_subid, kind = animal_kind, title = title_label, days = stay_days, ts = ind_ts, lane, note = note_label, sterilized = animal_sterilization)

write_json(taoyuan_all, "taoyuan_483.json", pretty = TRUE, auto_unbox = TRUE)
table(taoyuan_all$lane)

taoyuan_all <- adopt_clean %>%
  filter(shelter_name == "桃園市動物保護教育園區") %>%
  mutate(
    expected_days = if_else(animal_kind == "狗", 365, 180),
    ind_ts = round((stay_days - expected_days) / 90, 1),
    lane = case_when(is_not_open ~ 1, ind_ts > 4 ~ 3, TRUE ~ 2),
    title_label = paste0(animal_colour, animal_kind, " (", animal_age, ")"),
    # 完整保留原始備註（不作假，無紀錄就留空字串）
    raw_remark = if_else(is.na(animal_remark), "", trimws(animal_remark))
  ) %>%
  select(
    id = animal_id,
    subid = animal_subid,
    kind = animal_kind,
    title = title_label,
    days = stay_days,
    ts = ind_ts,
    lane,
    remark = raw_remark,
    sterilized = animal_sterilization,
    bacterin = animal_bacterin
  )

write_json(taoyuan_all, "taoyuan_483.json", pretty = TRUE, auto_unbox = TRUE)
table(taoyuan_all$lane)

taoyuan_all %>% filter(subid == "20261129001")

taoyuan_all %>% filter(grepl("20261129", subid))

taoyuan_all %>% arrange(desc(subid)) %>% select(id, subid, title, days, lane) %>% head(5)

taoyuan_all %>% filter(lane == 2) %>% arrange(desc(subid)) %>% select(id, subid, title, days)


taoyuan_all %>% arrange(desc(days)) %>% select(id, subid, title, days, ts, lane) %>% head(10)
library(httr)
library(rvest)
library(xml2)
library(dplyr)
library(stringr)
library(jsonlite)

base_url <- "https://taw.tycg.gov.tw/X00_index.aspx"
today <- as.Date(format(Sys.time(), tz = "Asia/Taipei", usetz = TRUE))

# 讀取既有 JSON 快取（已抓過明細的舊毛孩直接沿用，加速後續每小時更新）
cache_map <- list()
if (file.exists("taoyuan_local_748.json")) {
  old_df <- tryCatch(fromJSON("taoyuan_local_748.json"), error = function(e) NULL)
  if (!is.null(old_df) && is.data.frame(old_df) && "detail_fetched" %in% names(old_df)) {
    fetched_rows <- old_df %>% filter(detail_fetched == TRUE, color != "")
    if (nrow(fetched_rows) > 0) {
      for (i in seq_len(nrow(fetched_rows))) {
        cache_map[[as.character(fetched_rows$subid[i])]] <- list(
          color = fetched_rows$color[i],
          age = fetched_rows$age[i],
          breed = fetched_rows$breed[i]
        )
      }
    }
  }
}

get_form_fields <- function(doc) {
  inputs <- doc %>% html_elements("input:not([type='submit']):not([type='button']):not([type='image'])")
  vals <- setNames(as.list(inputs %>% html_attr("value")), inputs %>% html_attr("name"))
  vals <- vals[!is.na(names(vals)) & names(vals) != ""]
  vals <- lapply(vals, function(x) ifelse(is.na(x), "", x))
  
  selects <- doc %>% html_elements("select")
  for (s in selects) {
    sname <- s %>% html_attr("name")
    if (!is.na(sname) && sname != "") {
      sel_opt <- s %>% html_element("option[selected]") %>% html_attr("value")
      vals[[sname]] <- ifelse(is.na(sel_opt), "0", sel_opt)
    }
  }
  return(vals)
}

# 檢查主頁 ShowDetail() 對應的真實網址路徑
detect_detail_base <- function(doc) {
  scripts <- doc %>% html_elements("script") %>% html_text() %>% paste(collapse = "\n")
  m <- str_match(scripts, "function\\s+ShowDetail[\\s\\S]{0,400}?['\"]([^'\"]+\\.aspx[^'\"]*)['\"]")[, 2]
  if (!is.na(m) && m != "") {
    clean_path <- str_remove(m, "\\?.*$")
    return(paste0("https://taw.tycg.gov.tw/", str_remove(clean_path, "^/+")))
  }
  return("https://taw.tycg.gov.tw/X00_ShowData.aspx")
}

fetch_taoyuan_detail <- function(sn, detail_base) {
  if (is.na(sn) || sn == "") return(NULL)
  full_url <- paste0(detail_base, "?sn=", sn)
  res_d <- tryCatch(GET(full_url, timeout(10)), error = function(e) NULL)
  if (is.null(res_d)) return(NULL)
  
  txt <- read_html(content(res_d, "text", encoding = "UTF-8")) %>% html_text()
  color <- str_match(txt, "毛\\s*色[：:]\\s*([^\\r\\n\\t]+)")[, 2]
  age <- str_match(txt, "入園年齡[：:]\\s*([^\\r\\n\\t]+)")[, 2]
  breed <- str_match(txt, "品\\s*種[：:]\\s*([^\\r\\n\\t]+)")[, 2]
  
  c_val <- ifelse(is.na(color), "", str_trim(color))
  a_val <- ifelse(is.na(age), "", str_trim(age))
  b_val <- ifelse(is.na(breed), "", str_trim(breed))
  
  if (c_val == "" && a_val == "" && b_val == "") return(NULL)
  list(color = c_val, age = a_val, breed = b_val)
}

parse_page_animals <- function(doc) {
  nodes <- doc %>% html_elements("div, li, tr")
  page_items <- list()
  
  for (n in nodes) {
    txt <- n %>% html_text(trim = TRUE)
    sub_ids <- str_extract_all(txt, "20\\d{9}")[[1]] %>% unique()
    if (length(sub_ids) != 1) next
    if (!str_detect(txt, "入園日期|目前位置")) next
    
    imgs <- n %>% html_elements("img") %>% html_attr("src")
    onclicks <- n %>% html_elements("[onclick]") %>% html_attr("onclick")
    parent_node <- xml_parent(n)
    if (!is.na(parent_node)) {
      imgs <- c(imgs, parent_node %>% html_elements("img") %>% html_attr("src"))
      onclicks <- c(onclicks, parent_node %>% html_elements("[onclick]") %>% html_attr("onclick"))
    }
    imgs <- unique(imgs[!is.na(imgs)])
    onclicks <- unique(onclicks[!is.na(onclicks)])
    
    as_img <- imgs[str_detect(imgs, "kind=As")]
    if (length(as_img) != 1) next
    
    # 從 onclick="ShowDetail(52182)" 擷取明細序號 sn
    detail_click <- onclicks[str_detect(onclicks, "ShowDetail\\(\\d+\\)")]
    detail_sn <- ifelse(length(detail_click) >= 1, str_match(detail_click[1], "ShowDetail\\((\\d+)\\)")[, 2], "")
    
    is_not_open <- any(str_detect(imgs, "A-N\\.gif"))
    status <- ifelse(is_not_open, "未開放認養", "開放認養")
    
    subid <- sub_ids[1]
    in_date_str <- str_match(txt, "入園日期[：:]\\s*(20\\d{2}[-/]\\d{1,2}[-/]\\d{1,2})")[, 2]
    location <- str_match(txt, "目前位置[：:]\\s*(.+?)(?=動物編號|入園日期|來源|品種|毛色|性別|\\s|$)")[, 2]
    breed_list <- str_match(txt, "品\\s*種[：:]\\s*(.+?)(?=毛色|性\\s*別|體型|年齡|目前位置|狀態|\\s|$)")[, 2]
    sex <- str_match(txt, "性\\s*別[：:]\\s*(公|母)")[, 2]
    
    kind <- ifelse(str_detect(txt, "貓"), "貓", "狗")
    img_src <- paste0("https://taw.tycg.gov.tw/", str_remove(as_img[1], "^/+"))
    
    in_date <- as.Date(str_replace_all(in_date_str, "/", "-"))
    days <- ifelse(is.na(in_date), 0, as.numeric(today - in_date))
    expected_days <- ifelse(kind == "狗", 365, 180)
    ts_val <- round((days - expected_days) / 90, 1)
    lane <- ifelse(status == "未開放認養", 1, ifelse(ts_val > 4, 3, 2))
    
    clean_loc <- ifelse(is.na(location) || location == "", "一般舍區", str_trim(location))
    clean_breed <- ifelse(is.na(breed_list), "", str_trim(breed_list))
    sex_label <- ifelse(is.na(sex), "", paste0(" (", sex, ")"))
    
    page_items[[subid]] <- data.frame(
      id = subid,
      subid = subid,
      kind = kind,
      clean_breed = clean_breed,
      sex_label = sex_label,
      location = clean_loc,
      status = status,
      days = days,
      ts = ts_val,
      lane = lane,
      photo = img_src,
      detail_sn = detail_sn,
      stringsAsFactors = FALSE
    )
  }
  return(page_items)
}

res <- GET(base_url)
doc <- read_html(content(res, "text", encoding = "UTF-8"))
detail_base <- detect_detail_base(doc)
message("偵測到桃園明細頁網址：", detail_base)

page_text <- doc %>% html_text()
total_pages <- as.numeric(str_match(page_text, "共\\s*(\\d+)\\s*頁")[, 2])
if (is.na(total_pages) || total_pages < 1) total_pages <- 65

message("步驟 1/2：擷取桃園官網全量列表（共 ", total_pages, " 頁）...")
all_list <- parse_page_animals(doc)

for (p in 2:total_pages) {
  form_data <- get_form_fields(doc)
  form_data[["__EVENTTARGET"]] <- "ctl00$cph1$lbPagination"
  form_data[["__EVENTARGUMENT"]] <- ""
  form_data[["ctl00$cph1$hfPageNum"]] <- as.character(p)
  
  res_p <- tryCatch(
    POST(base_url, body = form_data, encode = "form"),
    error = function(e) NULL
  )
  if (is.null(res_p)) next
  
  doc <- read_html(content(res_p, "text", encoding = "UTF-8"))
  new_items <- parse_page_animals(doc)
  if (length(new_items) == 0) break
  
  for (k in names(new_items)) {
    all_list[[k]] <- new_items[[k]]
  }
  Sys.sleep(0.15)
}

df <- bind_rows(all_list) %>% distinct(subid, .keep_all = TRUE)
message("步驟 2/2：透過 ShowDetail 序號補齊桃園明細頁「毛色」與「入園年齡」（共 ", nrow(df), " 隻）...")

colors <- character(nrow(df))
ages <- character(nrow(df))
breeds <- df$clean_breed
fetched_flags <- logical(nrow(df))

for (i in seq_len(nrow(df))) {
  sid <- df$subid[i]
  if (!is.null(cache_map[[sid]])) {
    colors[i] <- cache_map[[sid]]$color
    ages[i] <- cache_map[[sid]]$age
    if (cache_map[[sid]]$breed != "") breeds[i] <- cache_map[[sid]]$breed
    fetched_flags[i] <- TRUE
  } else {
    det <- fetch_taoyuan_detail(df$detail_sn[i], detail_base)
    if (!is.null(det)) {
      colors[i] <- det$color
      ages[i] <- det$age
      if (det$breed != "") breeds[i] <- det$breed
      fetched_flags[i] <- TRUE
    } else {
      colors[i] <- ""
      ages[i] <- ""
      fetched_flags[i] <- FALSE
    }
    Sys.sleep(0.08)
  }
  if (i %% 100 == 0 || i == nrow(df)) {
    message("明細補齊進度：", i, " / ", nrow(df), " 隻（已成功取得毛色：", sum(colors != ""), " 隻）")
  }
}

taoyuan_local <- df %>%
  mutate(
    color = colors,
    age = ages,
    breed = breeds,
    detail_fetched = fetched_flags
  ) %>%
  rowwise() %>%
  mutate(
    color_txt = str_remove(str_trim(color), "色$"),
    is_young = str_detect(paste(age, breed, location), "幼|母帶子|奶"),
    species_word = ifelse(is_young, paste0("幼", kind), kind),
    breed_prefix = ifelse(breed == "" || str_detect(breed, "^混種"), "", str_remove(breed, "[貓犬狗]$")),
    base_name = paste0(color_txt, breed_prefix, species_word),
    final_name = ifelse(base_name == "" || base_name == kind, paste0("米克斯", species_word), base_name),
    title = paste0(final_name, sex_label),
    remark = paste0("舍區：", location, "｜毛色：", ifelse(color == "", "未標示", color), "｜年齡：", ifelse(age == "", "未標示", age)),
    sterilized = "T",
    bacterin = "T"
  ) %>%
  ungroup() %>%
  select(id, subid, kind, title, color, age, breed, detail_fetched, location, status, days, ts, lane, photo, remark, sterilized, bacterin)

message("🎉 純桃園官網明細擷取完成！共：", nrow(taoyuan_local), " 隻（成功補齊毛色：", sum(taoyuan_local$color != ""), " 隻）")
write_json(taoyuan_local, "taoyuan_local_748.json", pretty = TRUE, auto_unbox = TRUE)

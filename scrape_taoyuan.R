library(httr)
library(rvest)
library(xml2)
library(dplyr)
library(stringr)
library(jsonlite)

base_url <- "https://taw.tycg.gov.tw/X00_index.aspx"
today <- as.Date(format(Sys.time(), tz = "Asia/Taipei", usetz = TRUE))

# 讀取既有快取（若為無效的 "--全部--" 則自動忽略並重抓）
cache_map <- list()
if (file.exists("taoyuan_local_748.json")) {
  old_df <- tryCatch(fromJSON("taoyuan_local_748.json"), error = function(e) NULL)
  if (!is.null(old_df) && is.data.frame(old_df) && "detail_fetched" %in% names(old_df)) {
    fetched_rows <- old_df %>%
      filter(detail_fetched == TRUE, color != "", !str_detect(color, "全部|--"))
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

# 從明細區塊精準擷取「入園年齡 / 毛色 / 品種」（避開網頁上方搜尋框的 "--全部--"）
fetch_taoyuan_detail_post <- function(sn, current_form_fields) {
  if (is.na(sn) || sn == "" || is.null(current_form_fields)) return(NULL)
  
  post_body <- current_form_fields
  post_body[["__EVENTTARGET"]] <- "ctl00$cph1$lbADetail"
  post_body[["__EVENTARGUMENT"]] <- ""
  post_body[["ctl00$cph1$hfADetail"]] <- as.character(sn)
  
  res_d <- tryCatch(POST(base_url, body = post_body, encode = "form", timeout(12)), error = function(e) NULL)
  if (is.null(res_d)) return(NULL)
  
  det_doc <- read_html(content(res_d, "text", encoding = "UTF-8"))
  
  # 只鎖定包含「晶片號碼」或「收容狀態」的明細資料容器，徹底排除上方搜尋選單
  detail_blocks <- det_doc %>% html_elements("div, table") %>% html_text()
  target_txt <- detail_blocks[str_detect(detail_blocks, "晶片號碼|收容狀態") & str_detect(detail_blocks, "毛\\s*色")]
  txt <- ifelse(length(target_txt) >= 1, target_txt[length(target_txt)], html_text(det_doc))
  
  # 抓出所有符合的毛色與年齡，並過濾掉 "--全部--"
  all_colors <- str_match_all(txt, "毛\\s*色[：:]\\s*([^\\r\\n\\t\\s]+)")[[1]][, 2]
  all_colors <- all_colors[!str_detect(all_colors, "全部|--|性\\s*別")]
  
  all_ages <- str_match_all(txt, "入園年齡[：:]\\s*([^\\r\\n\\t\\s]+)")[[1]][, 2]
  all_ages <- all_ages[!str_detect(all_ages, "全部|--|毛\\s*色")]
  
  all_breeds <- str_match_all(txt, "品\\s*種[：:]\\s*([^\\r\\n\\t\\s]+)")[[1]][, 2]
  all_breeds <- all_breeds[!str_detect(all_breeds, "全部|--|入園年齡")]
  
  c_val <- ifelse(length(all_colors) >= 1, str_trim(all_colors[1]), "")
  a_val <- ifelse(length(all_ages) >= 1, str_trim(all_ages[1]), "")
  b_val <- ifelse(length(all_breeds) >= 1, str_trim(all_breeds[1]), "")
  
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
page_text <- doc %>% html_text()
total_pages <- as.numeric(str_match(page_text, "共\\s*(\\d+)\\s*頁")[, 2])
if (is.na(total_pages) || total_pages < 1) total_pages <- 65

message("開始擷取桃園官網全量列表與真實毛色（共 ", total_pages, " 頁）...")
all_list <- list()

enrich_page_items <- function(items_map, page_doc) {
  page_fields <- get_form_fields(page_doc)
  for (sid in names(items_map)) {
    row <- items_map[[sid]]
    if (!is.null(cache_map[[sid]])) {
      row$color <- cache_map[[sid]]$color
      row$age <- cache_map[[sid]]$age
      if (cache_map[[sid]]$breed != "") row$clean_breed <- cache_map[[sid]]$breed
      row$detail_fetched <- TRUE
    } else {
      det <- fetch_taoyuan_detail_post(row$detail_sn, page_fields)
      if (!is.null(det)) {
        row$color <- det$color
        row$age <- det$age
        if (det$breed != "") row$clean_breed <- det$breed
        row$detail_fetched <- TRUE
      } else {
        row$color <- ""
        row$age <- ""
        row$detail_fetched <- FALSE
      }
      Sys.sleep(0.05)
    }
    all_list[[sid]] <<- row
  }
}

p1_items <- parse_page_animals(doc)
enrich_page_items(p1_items, doc)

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
  
  enrich_page_items(new_items, doc)
  
  if (p %% 15 == 0 || p == total_pages) {
    curr_df <- bind_rows(all_list)
    message("進度：", p, " / ", total_pages, " 頁，累計：", nrow(curr_df), " 隻（已取得真實毛色：", sum(curr_df$color != ""), " 隻）")
  }
  Sys.sleep(0.10)
}

taoyuan_local <- bind_rows(all_list) %>%
  distinct(subid, .keep_all = TRUE) %>%
  mutate(breed = clean_breed) %>%
  rowwise() %>%
  mutate(
    clean_color = str_remove_all(str_trim(color), "全部|--|色$"),
    clean_age = str_remove_all(str_trim(age), "全部|--"),
    clean_breed_final = str_remove_all(str_trim(breed), "全部|--"),
    is_young = str_detect(paste(clean_age, clean_breed_final, location), "幼|母帶子|奶"),
    species_word = ifelse(is_young, paste0("幼", kind), kind),
    breed_prefix = ifelse(clean_breed_final == "" || str_detect(clean_breed_final, "^混種"), "", str_remove(clean_breed_final, "[貓犬狗]$")),
    base_name = paste0(clean_color, breed_prefix, species_word),
    final_name = ifelse(base_name == "" || base_name == kind, paste0("米克斯", species_word), base_name),
    title = paste0(final_name, sex_label),
    remark = paste0("舍區：", location, "｜毛色：", ifelse(clean_color == "", "未標示", clean_color), "｜年齡：", ifelse(clean_age == "", "未標示", clean_age)),
    sterilized = "T",
    bacterin = "T"
  ) %>%
  ungroup() %>%
  select(id, subid, kind, title, color = clean_color, age = clean_age, breed = clean_breed_final, detail_fetched, location, status, days, ts, lane, photo, remark, sterilized, bacterin)

message("🎉 純桃園官網真實毛色擷取完成！共：", nrow(taoyuan_local), " 隻（成功補齊毛色：", sum(taoyuan_local$color != ""), " 隻）")
write_json(taoyuan_local, "taoyuan_local_748.json", pretty = TRUE, auto_unbox = TRUE)

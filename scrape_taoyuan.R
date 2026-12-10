library(httr)
library(rvest)
library(xml2)
library(dplyr)
library(stringr)
library(jsonlite)

base_url <- "https://taw.tycg.gov.tw/X00_index.aspx"
today <- as.Date(format(Sys.time(), tz = "Asia/Taipei", usetz = TRUE))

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

fetch_taoyuan_detail_post <- function(sn, current_form_fields) {
  if (is.na(sn) || sn == "" || is.null(current_form_fields)) return(NULL)
  
  post_body <- current_form_fields
  post_body[["__EVENTTARGET"]] <- "ctl00$cph1$lbADetail"
  post_body[["__EVENTARGUMENT"]] <- ""
  post_body[["ctl00$cph1$hfADetail"]] <- as.character(sn)
  
  res_d <- tryCatch(POST(base_url, body = post_body, encode = "form", timeout(12)), error = function(e) NULL)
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

message("開始擷取桃園官網全量列表與明細（共 ", total_pages, " 頁）...")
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
      Sys.sleep(0.06)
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
  
  if (p %% 10 == 0 || p == total_pages) {
    curr_df <- bind_rows(all_list)
    message("進度：", p, " / ", total_pages, " 頁，累計：", nrow(curr_df), " 隻（已取得毛色：", sum(curr_df$color != ""), " 隻）")
  }
  Sys.sleep(0.12)
}

taoyuan_local <- bind_rows(all_list) %>%
  distinct(subid, .keep_all = TRUE) %>%
  mutate(breed = clean_breed) %>%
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

message("🎉 純桃園官網 PostBack 明細擷取完成！共：", nrow(taoyuan_local), " 隻（成功補齊毛色：", sum(taoyuan_local$color != ""), " 隻）")
write_json(taoyuan_local, "taoyuan_local_748.json", pretty = TRUE, auto_unbox = TRUE)

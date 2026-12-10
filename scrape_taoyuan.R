library(httr)
library(rvest)
library(xml2)
library(dplyr)
library(stringr)
library(jsonlite)

base_url <- "https://taw.tycg.gov.tw/X00_index.aspx"
today <- as.Date(format(Sys.time(), tz = "Asia/Taipei", usetz = TRUE))

# 1. 向農業部 Open Data 取得桃園園區毛色與幼齡(CHILD/ADULT)對照表
moa_lookup <- tryCatch({
  moa_url <- "https://data.moa.gov.tw/Service/OpenData/TransService.aspx?UnitId=QcbUEzN6E6DL&$top=2000&animal_area_pkid=6"
  moa_df <- fromJSON(moa_url)
  moa_df %>%
    select(subid = animal_subid, moa_color = animal_colour, moa_age = animal_age, moa_variety = animal_Variety) %>%
    mutate(subid = str_trim(as.character(subid))) %>%
    distinct(subid, .keep_all = TRUE)
}, error = function(e) {
  data.frame(subid = character(), moa_color = character(), moa_age = character(), moa_variety = character(), stringsAsFactors = FALSE)
})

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

parse_page_animals <- function(doc) {
  nodes <- doc %>% html_elements("div, li, tr")
  page_items <- list()
  
  for (n in nodes) {
    txt <- n %>% html_text(trim = TRUE)
    sub_ids <- str_extract_all(txt, "20\\d{9}")[[1]] %>% unique()
    if (length(sub_ids) != 1) next
    if (!str_detect(txt, "入園日期|目前位置")) next
    
    imgs <- n %>% html_elements("img") %>% html_attr("src")
    parent_node <- xml_parent(n)
    if (!is.na(parent_node)) {
      imgs <- c(imgs, parent_node %>% html_elements("img") %>% html_attr("src"))
    }
    imgs <- unique(imgs[!is.na(imgs)])
    
    as_img <- imgs[str_detect(imgs, "kind=As")]
    if (length(as_img) != 1) next
    
    is_not_open <- any(str_detect(imgs, "A-N\\.gif"))
    status <- ifelse(is_not_open, "未開放認養", "開放認養")
    
    subid <- sub_ids[1]
    in_date_str <- str_match(txt, "入園日期[：:]\\s*(20\\d{2}[-/]\\d{1,2}[-/]\\d{1,2})")[, 2]
    location <- str_match(txt, "目前位置[：:]\\s*(.+?)(?=動物編號|入園日期|來源|品種|毛色|性別|\\s|$)")[, 2]
    breed <- str_match(txt, "品\\s*種[：:]\\s*(.+?)(?=毛色|性\\s*別|體型|年齡|目前位置|狀態|\\s|$)")[, 2]
    sex <- str_match(txt, "性\\s*別[：:]\\s*(公|母)")[, 2]
    
    kind <- ifelse(str_detect(txt, "貓"), "貓", "狗")
    img_src <- paste0("https://taw.tycg.gov.tw/", str_remove(as_img[1], "^/+"))
    
    in_date <- as.Date(str_replace_all(in_date_str, "/", "-"))
    days <- ifelse(is.na(in_date), 0, as.numeric(today - in_date))
    expected_days <- ifelse(kind == "狗", 365, 180)
    ts_val <- round((days - expected_days) / 90, 1)
    lane <- ifelse(status == "未開放認養", 1, ifelse(ts_val > 4, 3, 2))
    
    clean_loc <- ifelse(is.na(location) || location == "", "一般舍區", str_trim(location))
    clean_breed <- ifelse(is.na(breed), "", str_trim(breed))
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
      remark = paste0("舍區：", clean_loc, "｜狀態：", status),
      sterilized = "T",
      bacterin = "T",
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

message("開始擷取桃園官網全量名錄（共 ", total_pages, " 頁）...")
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
  if (p %% 15 == 0 || p == total_pages) {
    message("進度：", p, " / ", total_pages, " 頁，累計：", length(all_list), " 隻")
  }
  Sys.sleep(0.15)
}

# 2. 融合農業部毛色與幼齡欄位，組合成「黑虎斑幼貓 (母)」、「黃白犬 (公)」
taoyuan_local <- bind_rows(all_list) %>%
  distinct(subid, .keep_all = TRUE) %>%
  left_join(moa_lookup, by = "subid") %>%
  rowwise() %>%
  mutate(
    color_txt = ifelse(!is.na(moa_color) && moa_color != "", str_remove(str_trim(moa_color), "色$"), ""),
    is_young = (!is.na(moa_age) && moa_age == "CHILD") || str_detect(paste(clean_breed, location), "幼|母帶子|奶"),
    species_word = ifelse(is_young, paste0("幼", kind), kind),
    breed_prefix = ifelse(clean_breed == "" || str_detect(clean_breed, "^混種"), "", str_remove(clean_breed, "[貓犬狗]$")),
    base_name = paste0(color_txt, breed_prefix, species_word),
    final_name = ifelse(base_name == "" || base_name == kind, paste0("米克斯", species_word), base_name),
    title = paste0(final_name, sex_label)
  ) %>%
  ungroup() %>%
  select(id, subid, kind, title, location, status, days, ts, lane, photo, remark, sterilized, bacterin)

message("🎉 雙源融合擷取完成！共：", nrow(taoyuan_local), " 隻")
write_json(taoyuan_local, "taoyuan_local_748.json", pretty = TRUE, auto_unbox = TRUE)

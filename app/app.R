# --- ไฟล์: app/app.R ---
library(shiny)
library(bslib)
library(readxl)
library(dplyr)
library(tidyr)
library(DT)

excel_path <- "data_summary.xlsx"
df_raw <- read_excel(excel_path, sheet = "Sheet1")
districts_order <- c("กระบี่", "ตรัง", "พังงา", "ภูเก็ต", "ระนอง")

format_thai_publish_time <- function(ts = Sys.time()) {
  ts_bkk <- as.POSIXct(ts, tz = "Asia/Bangkok")
  thai_months <- c(
    "ม.ค.", "ก.พ.", "มี.ค.", "เม.ย.", "พ.ค.", "มิ.ย.",
    "ก.ค.", "ส.ค.", "ก.ย.", "ต.ค.", "พ.ย.", "ธ.ค."
  )
  day_num <- as.integer(format(ts_bkk, "%d"))
  mon_txt <- thai_months[as.integer(format(ts_bkk, "%m"))]
  year_be <- as.integer(format(ts_bkk, "%Y")) + 543L
  hm_txt  <- format(ts_bkk, "%H:%M")
  sprintf("%d %s %d เวลา %s น.", day_num, mon_txt, year_be, hm_txt)
}

get_excel_mtime_thai <- function(path) {
  ts <- if (file.exists(path)) file.info(path)$mtime else as.POSIXct(NA)
  if (is.na(ts)) ts <- Sys.time()
  format_thai_publish_time(ts)
}

published_label <- get_excel_mtime_thai(excel_path)

dashboard_themes <- list(
  teal_slate = list(
    label          = "ฟ้าอมเขียวราชการ (ต้นฉบับ)",
    primary        = "#0F766E",
    body_bg        = "radial-gradient(circle at top left, #E0F2FE 0%, #F1F5F9 48%, #ECFDF5 100%)",
    banner_grad    = "linear-gradient(95deg, #0F172A 0%, #155E75 55%, #0F766E 100%)",
    sidebar_grad   = "linear-gradient(90deg, #0F766E, #0284C7)",
    header_grad    = "linear-gradient(90deg, #F8FAFC 0%, #E0F2FE 100%)",
    block_border   = "#0F766E",
    accent_color   = "#0284C7",
    head           = "#0F5C6E",
    total          = "#CCFBF1",
    soft           = "#F0FDFA",
    reset_bg       = "#E0F2FE",
    bar_grad_end   = "#0F766E"
  ),
  highway_amber = list(
    label          = "ส้มอำพัน–ทองนุ่ม",
    primary        = "#B47B2B",
    body_bg        = "radial-gradient(circle at top left, #FEF3C7 0%, #FFFDF7 52%, #FFEDD5 100%)",
    banner_grad    = "linear-gradient(95deg, #A35C24 0%, #C47A2C 52%, #D4A437 100%)",
    sidebar_grad   = "linear-gradient(90deg, #B46A28, #D19B35)",
    header_grad    = "linear-gradient(90deg, #FFFDF7 0%, #FAF4E8 100%)",
    block_border   = "#C47A2C",
    accent_color   = "#B47B2B",
    head           = "#B47B2B",
    total          = "#FAF4E8",
    soft           = "#FCF9F2",
    reset_bg       = "#FAF4E8",
    bar_grad_end   = "#D4A437"
  ),
  royal_blue = list(
    label          = "ฟ้า–น้ำเงินราชการ",
    primary        = "#1D4ED8",
    body_bg        = "radial-gradient(circle at top left, #DBEAFE 0%, #F8FAFC 52%, #E0F2FE 100%)",
    banner_grad    = "linear-gradient(95deg, #1E3A8A 0%, #1D4ED8 55%, #0284C7 100%)",
    sidebar_grad   = "linear-gradient(90deg, #1E40AF, #0284C7)",
    header_grad    = "linear-gradient(90deg, #F8FAFC 0%, #EFF6FF 100%)",
    block_border   = "#1D4ED8",
    accent_color   = "#1D4ED8",
    head           = "#1E40AF",
    total          = "#DBEAFE",
    soft           = "#F8FAFC",
    reset_bg       = "#EFF6FF",
    bar_grad_end   = "#0284C7"
  ),
  emerald_jade = list(
    label          = "เขียวหยก–มรกต",
    primary        = "#0F766E",
    body_bg        = "radial-gradient(circle at top left, #D1FAE5 0%, #F8FAFC 52%, #CCFBF1 100%)",
    banner_grad    = "linear-gradient(95deg, #065F46 0%, #0F766E 55%, #0D9488 100%)",
    sidebar_grad   = "linear-gradient(90deg, #047857, #0F766E)",
    header_grad    = "linear-gradient(90deg, #F7FEFC 0%, #ECFDF5 100%)",
    block_border   = "#0F766E",
    accent_color   = "#0F766E",
    head           = "#065F46",
    total          = "#D1FAE5",
    soft           = "#F7FEFC",
    reset_bg       = "#ECFDF5",
    bar_grad_end   = "#14B8A6"
  ),
  royal_plum = list(
    label          = "ม่วงพลัม–ลาเวนเดอร์",
    primary        = "#6D28D9",
    body_bg        = "radial-gradient(circle at top left, #EDE9FE 0%, #FAF8FF 52%, #FCE7F3 100%)",
    banner_grad    = "linear-gradient(95deg, #4C1D95 0%, #6D28D9 55%, #9333EA 100%)",
    sidebar_grad   = "linear-gradient(90deg, #5B21B6, #7E22CE)",
    header_grad    = "linear-gradient(90deg, #FAF8FF 0%, #F5F3FF 100%)",
    block_border   = "#6D28D9",
    accent_color   = "#6D28D9",
    head           = "#5B21B6",
    total          = "#EDE9FE",
    soft           = "#FAF8FF",
    reset_bg       = "#F5F3FF",
    bar_grad_end   = "#A855F7"
  ),
  slate_minimal = list(
    label          = "เทา–กรมท่ามินิมอล",
    primary        = "#334155",
    body_bg        = "radial-gradient(circle at top left, #E2E8F0 0%, #F8FAFC 55%, #F1F5F9 100%)",
    banner_grad    = "linear-gradient(95deg, #1E293B 0%, #334155 55%, #475569 100%)",
    sidebar_grad   = "linear-gradient(90deg, #1E293B, #475569)",
    header_grad    = "linear-gradient(90deg, #F8FAFC 0%, #F1F5F9 100%)",
    block_border   = "#334155",
    accent_color   = "#334155",
    head           = "#1E293B",
    total          = "#E2E8F0",
    soft           = "#F8FAFC",
    reset_bg       = "#F1F5F9",
    bar_grad_end   = "#64748B"
  )
)
theme_choices <- setNames(names(dashboard_themes), vapply(dashboard_themes, `[[`, character(1), "label"))

office_palette <- list(
  "สำนักแผนงาน"                 = list(head = "#B47B2B", total = "#FAF4E8", bar = "#334155", accent = "#C88A2E", soft = "#FFFFFF"),
  "สำนักบริหารบำรุงทาง (งานทาง)" = list(head = "#A86228", total = "#F9EFE5", bar = "#334155", accent = "#C0712F", soft = "#FFFFFF"),
  "สำนักอำนวยความปลอดภัย"      = list(head = "#9C7228", total = "#F8F3E8", bar = "#334155", accent = "#B8862D", soft = "#FFFFFF"),
  "สำนักสำรวจและออกแบบ"         = list(head = "#9E5324", total = "#F7ECE6", bar = "#334155", accent = "#B86029", soft = "#FFFFFF"),
  "อื่น ๆ / บก.ทล."             = list(head = "#8F6F28", total = "#F6F2E7", bar = "#334155", accent = "#AD8730", soft = "#FFFFFF")
)
office_levels <- names(office_palette)

stage_cols <- list(
  "เห็นชอบแผน"     = "date_agree",
  "เผยแพร่ TOR"    = "date_tor",
  "ออกประกาศฯ"     = "date_announcement",
  "เสนอราคา"       = "date_offer",
  "ประกาศผลผู้ชนะ" = "date_winner",
  "ครบอุทธรณ์"     = "date_appeal",
  "ลงนามสัญญา"     = "date_contract_sign"
)
stage_names <- names(stage_cols)

to_num <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  chr <- trimws(as.character(x))
  is_neg_paren <- grepl("^\\(.*\\)$", chr)
  num <- suppressWarnings(as.numeric(gsub("[^0-9.-]", "", chr)))
  ifelse(is_neg_paren, -abs(num), num)
}

map_office <- function(x) {
  x_chr <- trimws(as.character(x))
  case_when(
    grepl("^สผ\\.", x_chr) ~ "สำนักแผนงาน",
    grepl("^สร\\.", x_chr) ~ "สำนักบริหารบำรุงทาง (งานทาง)",
    grepl("^สป\\.", x_chr) ~ "สำนักอำนวยความปลอดภัย",
    grepl("^สบ\\.", x_chr) ~ "สำนักสำรวจและออกแบบ",
    TRUE ~ "อื่น ๆ / บก.ทล."
  )
}

df_clean <- df_raw %>%
  mutate(
    n                  = to_num(n),
    money_limit        = to_num(money_limit),
    money_agree        = to_num(money_agree),
    money_median       = to_num(money_median),
    date_agree         = to_num(date_agree),
    date_tor           = to_num(date_tor),
    date_announcement  = to_num(date_announcement),
    date_offer         = to_num(date_offer),
    date_winner        = to_num(date_winner),
    date_appeal        = to_num(date_appeal),
    date_contract_sign = to_num(date_contract_sign),
    office_group       = map_office(account),
    supervisor_grp     = trimws(as.character(power)),
    province           = factor(trimws(as.character(province)), levels = districts_order)
  )

make_summary <- function(df) {
  tbl_en <- df %>%
    group_by(province, .drop = FALSE) %>%
    summarise(
      total_plan   = sum(n, na.rm = TRUE),
      agree        = sum(date_agree, na.rm = TRUE),
      tor          = sum(date_tor, na.rm = TRUE),
      announcement = sum(date_announcement, na.rm = TRUE),
      offer        = sum(date_offer, na.rm = TRUE),
      winner       = sum(date_winner, na.rm = TRUE),
      appeal       = sum(date_appeal, na.rm = TRUE),
      contract     = sum(date_contract_sign, na.rm = TRUE),
      .groups = "drop"
    )
  
  tot_en <- tbl_en %>%
    summarise(across(-province, ~ sum(.x, na.rm = TRUE))) %>%
    mutate(province = factor("รวม", levels = c(districts_order, "รวม")))
  
  disp_en <- bind_rows(
    tbl_en %>% mutate(province = factor(as.character(province), levels = c(districts_order, "รวม"))),
    tot_en
  )
  
  rename_thai <- function(d) {
    names(d) <- c(
      "แขวงทางหลวง",
      "จำนวนแผนทั้งหมด",
      "เห็นชอบแผน",
      "เผยแพร่ TOR",
      "ออกประกาศฯ",
      "เสนอราคา",
      "ประกาศผลผู้ชนะ",
      "ครบอุทธรณ์",
      "ลงนามสัญญา"
    )
    d
  }
  
  list(raw = rename_thai(tbl_en), display = rename_thai(disp_en))
}

escape_xml <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x
}

make_all_stages_svg_ui <- function(raw_tbl, selected_stages) {
  series_cols <- c("จำนวนแผนทั้งหมด", selected_stages)
  
  palette_vals <- c(
    "จำนวนแผนทั้งหมด" = "#334155",
    "เห็นชอบแผน"     = "#0EA5E9",
    "เผยแพร่ TOR"    = "#1D4ED8",
    "ออกประกาศฯ"     = "#4F46E5",
    "เสนอราคา"       = "#7C3AED",
    "ประกาศผลผู้ชนะ" = "#D97706",
    "ครบอุทธรณ์"     = "#DB2777",
    "ลงนามสัญญา"     = "#15803D"
  )
  
  sub_df <- raw_tbl %>%
    select(all_of(c("แขวงทางหลวง", series_cols))) %>%
    mutate(แขวงทางหลวง = factor(as.character(แขวงทางหลวง), levels = districts_order)) %>%
    arrange(แขวงทางหลวง)
  
  vals_mat <- as.matrix(sub_df[, series_cols, drop = FALSE])
  storage.mode(vals_mat) <- "numeric"
  max_val <- max(vals_mat, na.rm = TRUE)
  if (!is.finite(max_val) || max_val <= 0) max_val <- 10
  
  y_ticks <- pretty(c(0, max_val * 1.15), n = 4)
  y_top <- max(y_ticks)
  if (y_top <= 0) y_top <- 10
  
  legend_items <- lapply(series_cols, function(col_name) {
    col_hex <- palette_vals[[col_name]] %||% "#334155"
    div(
      style = "display:inline-flex;align-items:center;gap:6px;font-size:0.88rem;font-weight:700;color:#111827;",
      span(style = sprintf("width:14px;height:14px;border-radius:3px;background:%s;border:1px solid #111827;display:inline-block;", col_hex)),
      span(col_name)
    )
  })
  legend_html <- div(
    style = "display:flex;flex-wrap:wrap;justify-content:center;gap:10px 18px;margin-bottom:8px;padding:2px 4px;width:100%;",
    legend_items
  )
  
  svg_w <- 1280
  svg_h <- 400
  pad_l <- 52
  pad_r <- 12
  pad_t <- 24
  pad_b <- 42
  plot_w <- svg_w - pad_l - pad_r
  plot_h <- svg_h - pad_t - pad_b
  
  n_grp <- length(districts_order)
  grp_w <- plot_w / n_grp
  n_series <- length(series_cols)
  
  grid_svg <- vapply(y_ticks, function(tk) {
    y_pos <- pad_t + plot_h - (tk / y_top) * plot_h
    dash_attr <- if (tk == 0) "" else "stroke-dasharray='5,5'"
    sprintf(
      "<line x1='%d' y1='%.1f' x2='%d' y2='%.1f' stroke='#CBD5E1' stroke-width='1.2' %s/>
       <text x='%d' y='%.1f' text-anchor='end' dominant-baseline='middle' fill='#374151' font-size='13.5' font-weight='600'>%s</text>",
      pad_l, y_pos, svg_w - pad_r, y_pos, dash_attr,
      pad_l - 8, y_pos, format(round(tk), big.mark = ",")
    )
  }, character(1))
  
  bars_svg_list <- list()
  for (g in seq_len(n_grp)) {
    grp_x0 <- pad_l + (g - 1) * grp_w
    grp_center <- grp_x0 + grp_w / 2
    inner_w <- grp_w * 0.90
    bar_w <- inner_w / max(n_series, 1)
    bar_start_x <- grp_center - inner_w / 2
    
    bars_svg_list[[length(bars_svg_list) + 1]] <- sprintf(
      "<text x='%.1f' y='%d' text-anchor='middle' fill='#111827' font-size='16' font-weight='700'>%s</text>",
      grp_center, svg_h - 12, escape_xml(districts_order[g])
    )
    
    for (s in seq_len(n_series)) {
      col_name <- series_cols[s]
      col_hex <- palette_vals[[col_name]] %||% "#334155"
      v <- vals_mat[g, s]
      if (is.na(v)) v <- 0
      h_px <- (v / y_top) * plot_h
      x_pos <- bar_start_x + (s - 1) * bar_w + bar_w * 0.08
      w_pos <- max(bar_w * 0.84, 4)
      y_pos <- pad_t + plot_h - h_px
      
      lbl_txt <- if (v > 0) format(round(v), big.mark = ",") else ""
      lbl_size <- if (n_series >= 7) 11.5 else if (n_series >= 5) 12.5 else 14
      
      bars_svg_list[[length(bars_svg_list) + 1]] <- sprintf(
        "<g>
           <title>%s — %s: %s</title>
           <rect x='%.1f' y='%.1f' width='%.1f' height='%.1f' fill='%s' stroke='#111827' stroke-width='0.9' rx='2'/>
           %s
         </g>",
        escape_xml(districts_order[g]),
        escape_xml(col_name),
        format(round(v), big.mark = ","),
        x_pos, y_pos, w_pos, max(h_px, 0), col_hex,
        if (nzchar(lbl_txt)) sprintf(
          "<text x='%.1f' y='%.1f' text-anchor='middle' fill='#111827' font-size='%s' font-weight='700'>%s</text>",
          x_pos + w_pos / 2, max(y_pos - 6, pad_t - 6), lbl_size, lbl_txt
        ) else ""
      )
    }
  }
  
  svg_markup <- sprintf(
    "<div style='width:100%%;overflow-x:auto;'>
       <svg viewBox='0 0 %d %d' preserveAspectRatio='none' style='width:100%%;height:410px;display:block;font-family:\"Sarabun\",\"Noto Sans Thai\",\"Tahoma\",sans-serif;'>
         %s
         <line x1='%d' y1='%d' x2='%d' y2='%d' stroke='#111827' stroke-width='1.3'/>
         %s
         <text x='16' y='%.1f' text-anchor='middle' transform='rotate(-90 16 %.1f)' fill='#111827' font-size='14.5' font-weight='700'>จำนวนแผน</text>
       </svg>
     </div>",
    svg_w, svg_h,
    paste(grid_svg, collapse = "\n"),
    pad_l, pad_t + plot_h, svg_w - pad_r, pad_t + plot_h,
    paste(unlist(bars_svg_list), collapse = "\n"),
    pad_t + plot_h / 2, pad_t + plot_h / 2
  )
  
  tagList(legend_html, HTML(svg_markup))
}

ui <- page_fluid(
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#0F766E",
    base_font = font_collection("Sarabun", "Noto Sans Thai", "Tahoma", "sans-serif")
  ),
  tags$head(
    tags$link(
      rel = "stylesheet",
      href = "https://fonts.googleapis.com/css2?family=Sarabun:wght@400;600;700;800&display=swap"
    )
  ),
  uiOutput("dynamic_styles_ui"),
  tags$style(HTML("
    *, *::before, *::after { box-sizing: border-box; }
    body {
      font-family: 'Sarabun', 'Noto Sans Thai', 'Tahoma', sans-serif;
      background: radial-gradient(circle at top left, #E0F2FE 0%, #F1F5F9 48%, #ECFDF5 100%);
      color: #111827;
      font-size: 14.5px;
      padding: 12px 16px 24px 16px;
      margin: 0;
      overflow-x: hidden;
      min-height: 100vh;
    }

    .report-banner {
      border: 1.5px solid #111827;
      border-bottom: 4px solid #111827;
      border-radius: 16px;
      padding: 14px 22px;
      margin-bottom: 14px;
      display: flex;
      align-items: center;
      justify-content: space-between;
      gap: 16px;
      box-shadow: 0 4px 12px rgba(17, 24, 39, 0.12);
    }
    .banner-left { display: flex; align-items: center; gap: 16px; min-width: 0; }
    .banner-logo {
      width: 84px; height: 84px; border-radius: 0;
      background: transparent; border: none; box-shadow: none;
      display: flex; align-items: center; justify-content: center; flex-shrink: 0;
      padding: 0; overflow: visible;
    }
    .report-banner-org { font-size: 1.6rem; font-weight: 800; color: #FFFFFF; text-shadow: 0 1px 2px rgba(17, 24, 39, 0.45); line-height: 1.2; }
    .report-banner-title { font-size: 1.08rem; font-weight: 600; color: #F0FDFA; margin-top: 3px; }
    .report-banner-date {
      display: inline-flex; align-items: center; gap: 7px; font-size: 0.9rem; font-weight: 700;
      color: #111827; background: rgba(255, 255, 255, 0.94); border: 1.5px solid #111827;
      padding: 8px 15px; border-radius: 999px; white-space: nowrap; flex-shrink: 0;
    }
    @media (max-width: 900px) {
      .report-banner { flex-direction: column; align-items: flex-start; gap: 10px; }
      .banner-logo { width: 68px; height: 68px; }
      .report-banner-org { font-size: 1.25rem; }
    }

    .main-layout {
      display: grid;
      grid-template-columns: 268px minmax(0, 1fr);
      gap: 14px;
      align-items: stretch;
      width: 100%;
      transition: grid-template-columns 0.2s ease;
    }
    .main-layout.is-collapsed {
      grid-template-columns: 60px minmax(0, 1fr);
    }
    @media (max-width: 960px) {
      .main-layout, .main-layout.is-collapsed { grid-template-columns: 1fr; }
    }

    .sidebar-panel {
      background: rgba(255, 255, 255, 0.94);
      border: 1.5px solid #111827;
      border-radius: 15px;
      padding: 14px;
      box-shadow: 0 3px 10px rgba(17, 24, 39, 0.08);
      display: flex;
      flex-direction: column;
      gap: 12px;
      height: 100%;
    }
    .main-layout.is-collapsed .sidebar-panel {
      padding: 10px 8px;
      align-items: center;
    }
    .sidebar-head {
      display: flex; align-items: center; justify-content: space-between; gap: 8px;
      font-size: 0.92rem; font-weight: 700; color: #FFFFFF;
      border: 1px solid #111827;
      padding: 9px 12px; border-radius: 11px; width: 100%;
    }
    .sidebar-head-left { display: inline-flex; align-items: center; gap: 7px; min-width: 0; }
    .main-layout.is-collapsed .sidebar-head {
      flex-direction: column;
      padding: 8px 4px;
      gap: 6px;
    }
    .main-layout.is-collapsed .sidebar-head-text,
    .main-layout.is-collapsed .sidebar-body {
      display: none;
    }
    .toggle-btn {
      background: #FFFFFF !important;
      color: #111827 !important;
      border: 1px solid #111827 !important;
      border-radius: 8px !important;
      padding: 2px 8px !important;
      font-size: 0.78rem !important;
      font-weight: 700 !important;
      line-height: 1.3 !important;
      box-shadow: none !important;
    }
    .toggle-btn:hover { background: #F8FAFC !important; }

    .sidebar-body {
      display: flex;
      flex-direction: column;
      gap: 12px;
    }
    .filter-block {
      background: #FFFFFF;
      border: 1px solid #111827;
      border-left: 5px solid #111827;
      border-radius: 12px;
      padding: 12px;
    }
    .filter-head {
      display: flex; justify-content: space-between; align-items: center;
      margin-bottom: 10px; gap: 6px;
    }
    .filter-title { font-size: 0.9rem; font-weight: 700; color: #111827; }
    .filter-actions { display: inline-flex; align-items: center; gap: 4px; font-size: 0.76rem; white-space: nowrap; }
    .filter-actions .action-link { text-decoration: none; font-weight: 700; padding: 1px 5px; border-radius: 5px; }

    .sidebar .form-group { margin-bottom: 0; }
    .sidebar .shiny-options-group { display: flex; flex-direction: column; gap: 8px; }
    .sidebar .checkbox, .sidebar .radio { margin: 0 !important; padding: 0 !important; }
    .sidebar .checkbox label, .sidebar .radio label {
      display: flex; align-items: center; gap: 8px;
      font-size: 0.88rem; color: #1F2937; cursor: pointer; margin: 0;
    }
    .sidebar .checkbox input[type='checkbox'],
    .sidebar .radio input[type='radio'] { margin: 0; flex-shrink: 0; }
    .sidebar .control-label { font-size: 0.9rem; font-weight: 700; color: #111827; margin-bottom: 10px; display: block; }

    .sidebar-reset-wrap {
      display: grid;
      grid-template-columns: 1fr auto;
      gap: 8px;
      margin-top: 12px;
      padding-top: 2px;
      align-items: center;
    }
    .theme-popover-btn {
      color: #111827 !important;
      background: #FFFFFF !important;
      border: 1.5px solid #111827 !important;
      font-weight: 700 !important;
      white-space: nowrap;
    }
    .popover {
      border: 1.5px solid #111827 !important;
      border-radius: 12px !important;
      background: #FFFFFF !important;
      box-shadow: 0 8px 20px rgba(17, 24, 39, 0.16) !important;
      max-width: 260px;
    }
    .popover .popover-header {
      background: #F8FAFC !important;
      color: #111827 !important;
      font-weight: 700 !important;
      border-bottom: 1px solid #111827 !important;
    }
    .popover .radio { margin: 0 !important; }
    .popover .shiny-options-group { display: flex; flex-direction: column; gap: 7px; }
    .popover label { display: flex; align-items: center; gap: 8px; font-size: 0.88rem; color: #111827; cursor: pointer; }

    .kpi-grid {
      display: grid; grid-template-columns: repeat(6, minmax(0, 1fr)); gap: 9px; margin-bottom: 12px;
    }
    @media (max-width: 1220px) { .kpi-grid { grid-template-columns: repeat(3, minmax(0, 1fr)); } }
    @media (max-width: 640px)  { .kpi-grid { grid-template-columns: repeat(2, minmax(0, 1fr)); } }
    .kpi-card {
      background: rgba(255, 255, 255, 0.95);
      border: 1.5px solid #111827; border-left: 5px solid var(--accent, #111827);
      border-radius: 13px; padding: 10px 11px; min-width: 0;
      box-shadow: 0 2px 8px rgba(17, 24, 39, 0.08);
      display: flex; align-items: center; justify-content: space-between; gap: 6px;
    }
    .kpi-text { min-width: 0; flex: 1 1 auto; }
    .kpi-top { font-size: 0.78rem; color: #374151; font-weight: 700; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
    .kpi-num { font-size: 0.98rem; font-weight: 800; color: #111827; margin-top: 2px; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
    .kpi-badge {
      width: 34px; height: 34px; border-radius: 10px; background: var(--badge-bg, #F1F5F9);
      color: var(--accent, #111827); border: 1px solid #111827;
      display: flex; align-items: center; justify-content: center; flex-shrink: 0;
    }

    .stage-panel {
      background: rgba(255, 255, 255, 0.95); border: 1.5px solid #111827; border-radius: 14px;
      padding: 12px 16px; margin-bottom: 12px; box-shadow: 0 2px 8px rgba(17, 24, 39, 0.08);
    }
    .stage-row { display: grid; grid-template-columns: 136px 1fr 122px; align-items: center; gap: 12px; padding: 3.5px 0; }
    .stage-label { font-size: 0.88rem; color: #111827; font-weight: 600; }
    .stage-track { height: 8px; border-radius: 999px; background: #E5E7EB; border: 1px solid #9CA3AF; overflow: hidden; }
    .stage-fill { height: 100%; border-radius: 999px; transition: width 0.35s ease; }
    .stage-val { font-size: 0.86rem; color: #111827; font-weight: 700; text-align: right; white-space: nowrap; }

    .viz-row { margin-bottom: 13px; }
    .viz-row:last-child { margin-bottom: 0; }
    .card {
      background: rgba(255, 255, 255, 0.96) !important; border: 1.5px solid #111827 !important; border-radius: 14px !important;
      box-shadow: 0 3px 10px rgba(17, 24, 39, 0.08) !important; overflow: hidden;
    }
    .card-header {
      border-bottom: 1.5px solid #111827 !important; padding: 10px 15px !important;
    }
    .card-body { padding: 13px 15px 15px 15px !important; background: #FFFFFF !important; }
    .chart-card .card-body { padding: 10px 8px 14px 8px !important; }

    .stage-checks .shiny-options-group { display: flex; flex-wrap: wrap; gap: 10px; align-items: center; }
    .stage-checks .checkbox-inline { margin: 0 !important; font-size: 0.85rem; font-weight: 600; color: #111827; }

    .dataTables_wrapper { width: 100%; overflow-x: auto; }
    table.dataTable {
      width: 100% !important; table-layout: fixed !important; border-collapse: collapse !important;
    }
    table.dataTable thead th, table.dataTable thead td {
      visibility: visible !important; opacity: 1 !important; white-space: normal !important; word-break: break-word !important;
      line-height: 1.25 !important; vertical-align: middle !important; border-bottom: 1.5px solid #111827 !important; padding: 9px 6px !important; font-size: 0.84rem !important;
    }
    table.dataTable tbody td {
      padding: 10px 6px !important; border-bottom: 1px solid #CBD5E1 !important; font-size: 0.92rem !important; white-space: nowrap !important; color: #111827 !important;
    }
    table.dataTable tbody tr:last-child td { border-top: 2px solid #111827 !important; border-bottom: none !important; }
  ")),
  
  div(
    class = "report-banner",
    div(
      class = "banner-left",
      div(
        class = "banner-logo",
        tags$img(
          src = "logo.png",
          alt = "โลโก้หน่วยงาน",
          style = "width:100%;height:100%;object-fit:contain;filter:drop-shadow(0 2px 6px rgba(17,24,39,0.35));"
        )
      ),
      div(
        div(class = "report-banner-org", "สำนักงานทางหลวงที่ 17 (กระบี่)"),
        div(class = "report-banner-title", "รายงานการจัดซื้อจัดจ้าง ประจำปีงบประมาณ 2570")
      )
    ),
    uiOutput("published_label_ui")
  ),
  
  uiOutput("main_layout_ui")
)

server <- function(input, output, session) {
  sidebar_open <- reactiveVal(TRUE)
  
  excel_mtime_label <- reactivePoll(
    intervalMillis = 5000,
    session = session,
    checkFunc = function() {
      if (file.exists(excel_path)) file.info(excel_path)$mtime else as.POSIXct(NA)
    },
    valueFunc = function() {
      get_excel_mtime_thai(excel_path)
    }
  )
  
  output$published_label_ui <- renderUI({
    div(
      class = "report-banner-date",
      icon("clock"),
      paste0("ข้อมูล ณ วันที่ ", excel_mtime_label())
    )
  })
  
  observeEvent(input$toggle_sidebar, {
    sidebar_open(!sidebar_open())
  }, ignoreInit = TRUE)
  
  observeEvent(input$off_all,   { updateCheckboxGroupInput(session, "offices", selected = office_levels) }, ignoreInit = TRUE)
  observeEvent(input$off_none,  { updateCheckboxGroupInput(session, "offices", selected = character(0)) }, ignoreInit = TRUE)
  observeEvent(input$dist_all,  { updateCheckboxGroupInput(session, "districts", selected = districts_order) }, ignoreInit = TRUE)
  observeEvent(input$dist_none, { updateCheckboxGroupInput(session, "districts", selected = character(0)) }, ignoreInit = TRUE)
  
  observeEvent(input$btn_reset, {
    updateCheckboxGroupInput(session, "offices", selected = office_levels)
    updateCheckboxGroupInput(session, "districts", selected = districts_order)
    updateRadioButtons(session, "supervisor", selected = "ทั้งหมด")
    updateCheckboxGroupInput(session, "plot_stages", selected = stage_names)
    updateRadioButtons(session, "theme_preset", selected = "teal_slate")
  }, ignoreInit = TRUE)
  
  active_theme <- reactive({
    sel <- input$theme_preset %||% "teal_slate"
    if (sel %in% names(dashboard_themes)) dashboard_themes[[sel]] else dashboard_themes[["teal_slate"]]
  })
  
  output$main_layout_ui <- renderUI({
    layout_cls <- if (isTRUE(sidebar_open())) "main-layout" else "main-layout is-collapsed"
    toggle_lbl <- if (isTRUE(sidebar_open())) "ซ่อน" else "แสดง"
    toggle_ico <- if (isTRUE(sidebar_open())) icon("chevron-left") else icon("chevron-right")
    th <- active_theme()
    
    div(
      class = layout_cls,
      div(
        class = "sidebar-panel sidebar",
        div(
          class = "sidebar-head",
          div(class = "sidebar-head-left", icon("sliders"), span(class = "sidebar-head-text", "ตัวกรองรายงาน")),
          actionButton("toggle_sidebar", label = if (isTRUE(sidebar_open())) toggle_lbl else NULL, icon = toggle_ico, class = "toggle-btn")
        ),
        div(
          class = "sidebar-body",
          div(
            class = "filter-block teal",
            div(
              class = "filter-head",
              span(class = "filter-title", "สำนักงาน"),
              div(
                class = "filter-actions",
                actionLink("off_all", "เลือกทั้งหมด", style = sprintf("color:%s;", th$accent_color)),
                span("|", style = "color:#9CA3AF;"),
                actionLink("off_none", "ล้าง", style = "color:#374151;")
              )
            ),
            checkboxGroupInput("offices", label = NULL, choices = office_levels, selected = isolate(input$offices %||% office_levels))
          ),
          div(
            class = "filter-block",
            div(
              class = "filter-head",
              span(class = "filter-title", "แขวงทางหลวง"),
              div(
                class = "filter-actions",
                actionLink("dist_all", "เลือกทั้งหมด", style = sprintf("color:%s;", th$accent_color)),
                span("|", style = "color:#9CA3AF;"),
                actionLink("dist_none", "ล้าง", style = "color:#374151;")
              )
            ),
            checkboxGroupInput("districts", label = NULL, choices = districts_order, selected = isolate(input$districts %||% districts_order))
          ),
          div(
            class = "filter-block amber",
            radioButtons("supervisor", "ผู้รับผิดชอบ (เขต / แขวง)", choices = c("ทั้งหมด", "เขต", "แขวง"), selected = isolate(input$supervisor %||% "ทั้งหมด"), inline = FALSE)
          ),
          div(
            class = "sidebar-reset-wrap",
            actionButton(
              "btn_reset", "รีเซ็ต", icon = icon("rotate-left"),
              class = "btn-sm w-100",
              style = sprintf("color:#111827;background:%s;border:1.5px solid #111827;font-weight:700;", th$reset_bg)
            ),
            popover(
              actionButton("btn_theme", label = NULL, icon = icon("palette"), class = "btn-sm theme-popover-btn", title = "เลือกธีมสี"),
              title = "เลือกธีมสี Dashboard",
              placement = "top",
              radioButtons(
                "theme_preset",
                label = NULL,
                choices = theme_choices,
                selected = isolate(input$theme_preset %||% "teal_slate")
              )
            )
          )
        )
      ),
      
      div(
        uiOutput("filter_notice_ui"),
        
        div(
          class = "kpi-grid",
          div(class = "kpi-card", style = "--accent:#334155;--badge-bg:#F1F5F9;", div(class = "kpi-text", div(class = "kpi-top", "แผนทั้งหมด"), div(class = "kpi-num", textOutput("k_total", inline = TRUE))), div(class = "kpi-badge", icon("folder-open"))),
          div(class = "kpi-card", style = "--accent:#0EA5E9;--badge-bg:#E0F2FE;", div(class = "kpi-text", div(class = "kpi-top", "เห็นชอบแล้ว"), div(class = "kpi-num", textOutput("k_app", inline = TRUE))), div(class = "kpi-badge", icon("circle-check"))),
          div(class = "kpi-card", style = "--accent:#1D4ED8;--badge-bg:#DBEAFE;", div(class = "kpi-text", div(class = "kpi-top", "เผยแพร่ TOR"), div(class = "kpi-num", textOutput("k_tor", inline = TRUE))), div(class = "kpi-badge", icon("file-lines"))),
          div(class = "kpi-card", style = "--accent:#7C3AED;--badge-bg:#EDE9FE;", div(class = "kpi-text", div(class = "kpi-top", "งบประมาณ (บาท)"), div(class = "kpi-num", textOutput("k_budget", inline = TRUE))), div(class = "kpi-badge", icon("coins"))),
          div(class = "kpi-card", style = "--accent:#D97706;--badge-bg:#FEF3C7;", div(class = "kpi-text", div(class = "kpi-top", "วงเงินเห็นชอบ (บาท)"), div(class = "kpi-num", textOutput("k_app_bgt", inline = TRUE))), div(class = "kpi-badge", icon("stamp"))),
          div(class = "kpi-card", style = "--accent:#15803D;--badge-bg:#DCFCE7;", div(class = "kpi-text", div(class = "kpi-top", "ราคากลาง (บาท)"), div(class = "kpi-num", textOutput("k_median", inline = TRUE))), div(class = "kpi-badge", icon("scale-balanced")))
        ),
        
        uiOutput("stage_panel_ui"),
        
        div(
          class = "viz-row",
          card(
            card_header(uiOutput("tbl_header_ui")),
            div(class = "card-body", DTOutput("tbl_summary"))
          )
        ),
        
        div(
          class = "viz-row",
          card(
            class = "chart-card",
            card_header(
              div(
                style = "display:flex;flex-wrap:wrap;align-items:center;justify-content:space-between;gap:10px;",
                uiOutput("plt_overview_hdr"),
                div(
                  class = "stage-checks",
                  checkboxGroupInput(
                    "plot_stages",
                    label = NULL,
                    choices = stage_names,
                    selected = isolate(input$plot_stages %||% stage_names),
                    inline = TRUE
                  )
                )
              )
            ),
            div(class = "card-body", uiOutput("plt_stages_overview"))
          )
        )
      )
    )
  })
  
  pal <- reactive({
    th <- active_theme()
    sel <- input$offices %||% character(0)
    if (length(sel) == 1 && sel %in% names(office_palette)) {
      office_palette[[sel]]
    } else {
      list(head = th$head, total = th$total, bar = "#334155", accent = th$accent_color, soft = "#FFFFFF")
    }
  })
  
  output$dynamic_styles_ui <- renderUI({
    th <- active_theme()
    p <- pal()
    tags$style(HTML(sprintf("
      body { background: %s !important; }
      .report-banner { background: %s !important; }
      .sidebar-head { background: %s !important; }
      .card-header { background: %s !important; }
      .filter-block { border-left-color: %s !important; }
      .sidebar .checkbox input[type='checkbox'],
      .sidebar .radio input[type='radio'],
      .stage-checks input[type='checkbox'],
      .popover input[type='radio'] { accent-color: %s !important; }
      .dataTables_wrapper table.dataTable thead th,
      .dataTables_wrapper table.dataTable thead td {
        background-color: %s !important; color: #FFFFFF !important; font-weight: 700 !important;
      }
      .dataTables_wrapper table.dataTable tbody tr:nth-child(odd) td {
        background-color: #FFFFFF !important;
      }
      .dataTables_wrapper table.dataTable tbody tr:nth-child(even) td {
        background-color: %s !important;
      }
      .dataTables_wrapper table.dataTable tbody tr:last-child td {
        background-color: %s !important; color: #111827 !important; font-weight: 800 !important;
      }
    ", th$body_bg, th$banner_grad, th$sidebar_grad, th$header_grad, th$block_border, th$accent_color, p$head, th$soft, p$total)))
  })
  
  output$filter_notice_ui <- renderUI({
    th <- active_theme()
    offs <- input$offices %||% character(0)
    dists <- input$districts %||% character(0)
    if (length(offs) == 0 || length(dists) == 0) {
      div(
        class = "alert alert-warning py-2 px-3 mb-2",
        style = sprintf("border-radius:12px;font-size:0.9rem;font-weight:600;background:%s;border:1.5px solid #111827;color:#111827;", th$reset_bg),
        icon("circle-info"),
        " ยังไม่ได้เลือกสำนักงานหรือแขวงทางหลวง — กด \"เลือกทั้งหมด\" หรือ \"รีเซ็ต\" เพื่อแสดงข้อมูล"
      )
    }
  })
  
  filtered_df <- reactive({
    df <- df_clean
    offs <- input$offices %||% character(0)
    dists <- input$districts %||% character(0)
    
    if (length(offs) > 0) df <- df %>% filter(office_group %in% offs) else df <- df[0, ]
    if (!is.null(input$supervisor) && input$supervisor != "ทั้งหมด") {
      df <- df %>% filter(!is.na(supervisor_grp), supervisor_grp == input$supervisor)
    }
    if (length(dists) > 0) df <- df %>% filter(as.character(province) %in% dists) else df <- df[0, ]
    df
  })
  
  kpi_vals <- reactive({
    df <- filtered_df()
    list(
      total   = sum(df$n, na.rm = TRUE),
      app     = sum(df$date_agree, na.rm = TRUE),
      tor     = sum(df$date_tor, na.rm = TRUE),
      budget  = sum(df$money_limit, na.rm = TRUE),
      app_bgt = sum(df$money_agree, na.rm = TRUE),
      median  = sum(df$money_median, na.rm = TRUE)
    )
  })
  
  sum_obj <- reactive(make_summary(filtered_df()))
  
  output$stage_panel_ui <- renderUI({
    th <- active_theme()
    p <- pal()
    kv <- kpi_vals()
    df <- filtered_df()
    tot <- kv$total
    
    rows <- lapply(stage_names, function(st) {
      col <- stage_cols[[st]]
      done <- if (nrow(df) > 0 && col %in% names(df)) sum(df[[col]], na.rm = TRUE) else 0
      pct <- if (tot > 0) round(done / tot * 100, 1) else 0
      pct_bar <- min(max(pct, 0), 100)
      
      div(
        class = "stage-row",
        div(class = "stage-label", st),
        div(
          class = "stage-track",
          div(class = "stage-fill", style = sprintf("width:%s%%;background:linear-gradient(90deg,%s,%s);", pct_bar, p$accent, th$bar_grad_end))
        ),
        div(class = "stage-val", sprintf("%s/%s (%s%%)", format(done, big.mark = ","), format(tot, big.mark = ","), pct))
      )
    })
    
    div(
      class = "stage-panel",
      div(
        style = "display:flex;justify-content:space-between;align-items:center;margin-bottom:6px;",
        span(style = "font-size:0.94rem;font-weight:700;color:#111827;", icon("list-check", style = sprintf("color:%s;", th$accent_color)), " ความคืบหน้าแต่ละขั้นตอน")
      ),
      do.call(tagList, rows)
    )
  })
  
  output$tbl_header_ui <- renderUI({
    th <- active_theme()
    p <- pal()
    offs <- input$offices %||% character(0)
    lbl <- if (length(offs) == 0) {
      "ไม่ได้เลือกสำนักงาน"
    } else if (length(offs) == length(office_levels)) {
      "รวมทั้งสิ้น"
    } else {
      paste(offs, collapse = ", ")
    }
    div(
      style = "display:flex;align-items:center;justify-content:space-between;gap:8px;",
      div(
        style = "display:flex;align-items:center;gap:8px;font-weight:700;color:#111827;font-size:0.98rem;",
        icon("table", style = sprintf("color:%s;", th$accent_color)),
        paste("ตาราง —", lbl)
      ),
      span(
        style = sprintf("font-size:0.8rem;padding:2px 10px;border-radius:999px;background:%s;color:#111827;border:1px solid #111827;font-weight:700;white-space:nowrap;", p$total),
        paste0(format(kpi_vals()$total, big.mark = ","), " แผน")
      )
    )
  })
  
  output$plt_overview_hdr <- renderUI({
    th <- active_theme()
    div(
      style = "display:flex;align-items:center;gap:8px;font-weight:700;color:#111827;font-size:0.98rem;",
      icon("chart-column", style = sprintf("color:%s;", th$accent_color)),
      "เปรียบเทียบจำนวนแผนรายแขวง (แผนทั้งหมด vs รายขั้นตอน)"
    )
  })
  
  output$k_total   <- renderText(format(kpi_vals()$total, big.mark = ","))
  output$k_app     <- renderText(format(kpi_vals()$app, big.mark = ","))
  output$k_tor     <- renderText(format(kpi_vals()$tor, big.mark = ","))
  output$k_budget  <- renderText(formatC(kpi_vals()$budget, format = "f", digits = 2, big.mark = ","))
  output$k_app_bgt <- renderText(formatC(kpi_vals()$app_bgt, format = "f", digits = 2, big.mark = ","))
  output$k_median  <- renderText(formatC(kpi_vals()$median, format = "f", digits = 2, big.mark = ","))
  
  output$tbl_summary <- renderDT({
    disp_df <- sum_obj()$display
    cnt_cols <- setdiff(names(disp_df), "แขวงทางหลวง")
    disp <- disp_df %>%
      mutate(across(all_of(cnt_cols), ~ ifelse(.x == 0, "-", format(.x, big.mark = ","))))
    
    datatable(
      disp,
      rownames = FALSE,
      class = "compact",
      selection = "none",
      options = list(
        dom = "t",
        ordering = FALSE,
        autoWidth = FALSE,
        pageLength = 10,
        columnDefs = list(
          list(width = "16%", targets = 0),
          list(width = "10.5%", targets = 1:8),
          list(className = "dt-center", targets = 0:(ncol(disp) - 1))
        )
      )
    )
  })
  
  output$plt_stages_overview <- renderUI({
    req(sum_obj()$raw)
    sel_stages <- input$plot_stages
    if (is.null(sel_stages) || length(sel_stages) == 0) {
      sel_stages <- stage_names
    }
    make_all_stages_svg_ui(sum_obj()$raw, sel_stages)
  })
}

shinyApp(ui, server)
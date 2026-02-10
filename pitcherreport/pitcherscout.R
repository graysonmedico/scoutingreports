# --- 1. SETUP & LIBRARIES ----------------------------------------------------
required_packages <- c("tidyverse", "gt", "htmltools", "webshot2")

for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE)) {
    message(paste("Installing missing package:", pkg))
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}

library(tidyverse)
library(gt)
library(htmltools)
library(webshot2)

# --- 2. DATA ENTRY -----------------------------------------------------------

# Player Vitals
info <- list(
  name = "PITCHER NAME",
  team = "TEAM NAME", 
  details = "#20 | RHP | 6'2\" | Year: JR" 
)

# Summary Stats
summary_stats <- tibble(
  IP = 11.0,
  WHIP = 1.00,
  ERA = 1.64,
  PA = 44,
  FIP = 1.95,
  K_Pct = 0.318,    
  BB_Pct = 0.114,   
  K_BB_Pct = 0.205  
)

# Usage Stats
usage_df <- tibble(
  Pitch = c("FB", "SL", "CH", "CB"),
  Usage = c(55.2, 25.4, 10.1, 9.3),
  Velo = c(92.4, 84.1, 85.2, 78.5),
  Strike_Pct = c(64, 58, 62, 55)
)

# Splits
counts_list <- c("0-0", "Ahead", "Behind", "Even", "2 Strike", "Full", "RISP")

generate_split_data <- function() {
  tibble(
    Count = counts_list,
    Num = sample(10:50, 7),           
    FB = sample(30:70, 7),            
    CH = sample(5:25, 7),
    CB = sample(5:25, 7),
    SL = sample(10:40, 7)
  )
}

lhh_df <- generate_split_data()
rhh_df <- generate_split_data()

# --- 3. DEFINING COLORS ------------------------------------------------------
# We define these once so they match everywhere
colors <- list(
  FB = "#e3f2fd", # Light Blue
  CH = "#e8f5e9", # Light Green
  CB = "#f3e5f5", # Light Purple
  SL = "#ffebee", # Light Red
  Gray = "#f5f5f5" # Neutral Gray for Headers/Counts
)

# --- 4. TABLE STYLING --------------------------------------------------------

# Helper to add vertical lines (compatible with older GT versions)
add_vertical_lines <- function(gt_obj) {
  gt_obj %>%
    tab_style(
      style = cell_borders(sides = "right", color = "#e0e0e0", weight = px(1)),
      locations = list(cells_body(), cells_column_labels())
    )
}

make_summary_table <- function(data) {
  data %>%
    gt() %>%
    cols_label(
      K_Pct = "K%",
      BB_Pct = "BB%",
      K_BB_Pct = "K-BB%"
    ) %>%
    fmt_number(columns = c(IP, WHIP, ERA, FIP), decimals = 2) %>%
    fmt_number(columns = c(PA), decimals = 0) %>%
    fmt_percent(columns = c(K_Pct, BB_Pct, K_BB_Pct), decimals = 1) %>%
    tab_options(
      table.width = pct(100),
      table.font.size = "14px",
      column_labels.font.weight = "bold",
      table.border.top.style = "hidden", 
      table.border.bottom.style = "hidden",
      data_row.padding = px(8)
    ) %>%
    cols_align(align = "center", columns = everything()) %>%
    add_vertical_lines()
}

make_usage_table <- function(data) {
  data %>%
    gt() %>%
    cols_label(Strike_Pct = "Strike %") %>%
    fmt_number(columns = c(Usage, Strike_Pct), decimals = 1, pattern = "{x}%") %>%
    fmt_number(columns = Velo, decimals = 1) %>%
    tab_options(
      table.width = pct(100),
      table.font.size = "14px",
      column_labels.font.weight = "bold",
      table.border.top.style = "hidden",
      data_row.padding = px(8)
    ) %>%
    cols_align(align = "center", columns = everything()) %>%
    add_vertical_lines() %>%
    
    # --- CONSISTENT ROW COLORS ---
    tab_style(style = cell_fill(color = colors$FB), locations = cells_body(rows = Pitch == "FB")) %>%
    tab_style(style = cell_fill(color = colors$SL), locations = cells_body(rows = Pitch == "SL")) %>%
    tab_style(style = cell_fill(color = colors$CH), locations = cells_body(rows = Pitch == "CH")) %>%
    tab_style(style = cell_fill(color = colors$CB), locations = cells_body(rows = Pitch == "CB"))
}

make_split_table <- function(data) {
  data %>%
    gt() %>%
    cols_label(Num = "#") %>% 
    fmt_number(columns = c(FB, CH, CB, SL), decimals = 0, pattern = "{x}%") %>%
    tab_options(
      table.width = pct(100),
      table.font.size = "13px",
      column_labels.font.weight = "bold",
      data_row.padding = px(6)
    ) %>%
    cols_align(align = "center", columns = everything()) %>%
    
    # --- CONSISTENT COLUMN COLORS ---
    # Count & # Columns (Gray)
    tab_style(
      style = cell_fill(color = colors$Gray),
      locations = list(cells_body(columns = c(Count, Num)), cells_column_labels(columns = c(Count, Num)))
    ) %>%
    # FB Column (Blue)
    tab_style(
      style = cell_fill(color = colors$FB),
      locations = list(cells_body(columns = FB), cells_column_labels(columns = FB))
    ) %>%
    # CH Column (Green)
    tab_style(
      style = cell_fill(color = colors$CH),
      locations = list(cells_body(columns = CH), cells_column_labels(columns = CH))
    ) %>%
    # CB Column (Purple)
    tab_style(
      style = cell_fill(color = colors$CB),
      locations = list(cells_body(columns = CB), cells_column_labels(columns = CB))
    ) %>%
    # SL Column (Red)
    tab_style(
      style = cell_fill(color = colors$SL),
      locations = list(cells_body(columns = SL), cells_column_labels(columns = SL))
    ) %>%

    # 2 Strike Row Border (Bold)
    tab_style(
      style = list(
        cell_borders(sides = c("top", "bottom"), color = "#333", weight = px(2)),
        cell_text(weight = "bold")
      ), 
      locations = cells_body(rows = Count == "2 Strike")
    )
}

t_summary <- make_summary_table(summary_stats)
t1 <- make_usage_table(usage_df)
t2 <- make_split_table(lhh_df)
t3 <- make_split_table(rhh_df)

# --- 5. LAYOUT CONSTRUCTION --------------------------------------------------

report_ui <- tagList(
  tags$head(
    tags$style(HTML("
      body { background-color: white; margin: 0; padding: 0; font-family: 'Arial', sans-serif; }
      .main-container { width: 900px; padding: 30px; background-color: white; margin: 0 auto; }
      
      .header { display: flex; justify-content: space-between; border-bottom: 4px solid #333; margin-bottom: 25px; padding-bottom: 10px; }
      .header h1 { margin: 0; font-size: 32px; font-weight: 900; letter-spacing: -1px; }
      .header h2 { margin: 0; font-size: 32px; color: #0056b3; font-weight: 900; text-transform: uppercase; }
      .vitals-text { color: #555; font-size: 16px; margin-top: 5px; font-weight: 500; }
      
      .section-container { margin-bottom: 30px; } 
      .section-title { background: #333; color: white; padding: 8px 12px; font-weight: bold; margin-bottom: 10px; font-size: 14px; text-transform: uppercase; }
      
      .split-container { display: flex; gap: 30px; margin-top: 30px; }
      .split-box { flex: 1; }
    "))
  ),
  
  div(class = "main-container",
      # Header
      div(class = "header",
          div(
            h1(info$name),
            div(class = "vitals-text", info$details)
          ),
          div(h2(info$team))
      ),
      
      # Stats
      div(class = "section-container",
          div(class = "section-title", "Stats"),
          as_raw_html(t_summary)
      ),
      
      # Pitch Usage
      div(class = "section-container",
        div(class = "section-title", "Pitch Usage"),
        as_raw_html(t1) 
      ),
      
      # Splits
      div(class = "split-container",
          div(class = "split-box",
              div(class = "section-title", style="background:#d32f2f;", "vs LHH"), 
              as_raw_html(t2)
          ),
          div(class = "split-box",
              div(class = "section-title", style="background:#1976d2;", "vs RHH"), 
              as_raw_html(t3)
          )
      )
  )
)

# --- 6. EXECUTION: SAVE AS PNG -----------------------------------------------

temp_html_file <- "temp_dashboard.html"
final_png_file <- "pitcher_report.png"

save_html(report_ui, file = temp_html_file)

tryCatch({
  message("Capturing dashboard image... (please wait)")
  
  webshot2::webshot(
    url = temp_html_file, 
    file = final_png_file, 
    vwidth = 1000, 
    vheight = 1100, 
    zoom = 2, 
    delay = 0.5
  )
  
  message("SUCCESS: Updated 'pitcher_report.png' created.")
  if(file.exists(temp_html_file)) file.remove(temp_html_file)
  
}, error = function(e) {
  message("ERROR: ", e$message)
})
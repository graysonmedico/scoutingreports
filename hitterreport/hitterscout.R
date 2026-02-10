# ==============================================================================
# NAIA SCOUTING REPORT GENERATOR (MULTI-PAGE SUPPORT)
# ==============================================================================

# 1. SETUP & LIBRARIES --------------------------------------------------------
library(tidyverse)
library(gt)
library(gtExtras)   # For fancy tables
library(patchwork)  # For combining plots
library(ggforce)    # For drawing arcs
library(webshot2)   # Required to save GT tables as images/PDF
library(pdftools)   # Required to combine pages into one PDF

# Set your working directory if needed
# setwd("C:/Your/Path")

# 2. DATA GENERATION (DUMMY DATA - 20 PLAYERS) -------------------------------
# Replace this section with: df <- read.csv("your_synergy_data.csv")
set.seed(42)

# Simulating a larger roster (20 players) to test pagination
players <- paste("Player", LETTERS[1:20]) 
numbers <- sample(1:99, 20, replace = FALSE)
bats <- sample(c("R", "L", "S"), 20, replace = TRUE, prob = c(0.6, 0.3, 0.1))
n <- length(players)

df <- tibble(
  Player = players, Number = numbers, Bats = bats,
  AB = sample(10:150, n, replace = TRUE),
  H = sample(2:50, n, replace = TRUE),
  Doubles = sample(0:12, n, replace = TRUE),
  Triples = sample(0:3, n, replace = TRUE),
  HR = sample(0:10, n, replace = TRUE),
  BB = sample(2:30, n, replace = TRUE),
  HBP = sample(0:5, n, replace = TRUE),
  K = sample(5:40, n, replace = TRUE),
  SB_Att = sample(0:15, n, replace = TRUE),
  Bunt_Att = sample(0:8, n, replace = TRUE),
  
  # Spray Data
  Pull_Pct_Raw = runif(n, 20, 60),
  Center_Pct_Raw = runif(n, 10, 40),
  Oppo_Pct_Raw = runif(n, 10, 40),
  
  # Splits
  AVG_v_RHP = round(runif(n, .100, .450), 3),
  AVG_v_LHP = round(runif(n, .100, .450), 3),
  
  # Pitch Grades
  FB_Swing = runif(n, 40, 70), FB_Whiff = runif(n, 10, 30), FB_Chase = runif(n, 10, 40),
  BB_Swing = runif(n, 30, 60), BB_Whiff = runif(n, 20, 50), BB_Chase = runif(n, 20, 50),
  
  # Approach
  Total_Swing = runif(n, 35, 60), Chase_Pct = runif(n, 15, 45),
  First_Pitch_Swing = runif(n, 5, 50), Take_Strike_One = runif(n, 30, 70),
  GB_Pct = runif(n, 30, 60), LD_Pct = runif(n, 15, 25), FB_Pct = runif(n, 20, 50)
) %>%
  mutate(
    AVG = round(H / AB, 3),
    OBP = round((H + BB + HBP) / (AB + BB + HBP + 2), 3),
    SLG = round((H + Doubles + 2*Triples + 3*HR) / AB, 3),
    OPS = OBP + SLG,
    Total_Spray = Pull_Pct_Raw + Center_Pct_Raw + Oppo_Pct_Raw,
    Pull_Pct = round(Pull_Pct_Raw / Total_Spray * 100, 1),
    Center_Pct = round(Center_Pct_Raw / Total_Spray * 100, 1),
    Oppo_Pct = round(Oppo_Pct_Raw / Total_Spray * 100, 1)
  )

# Initialize a list to keep track of all PDF files generated
files_to_combine <- c()

# 3. GENERATE PAGE 1: ROSTER OVERVIEW (TABLE) ---------------------------------
print("Generating Page 1 (Roster Overview)...")

tab1_data <- df %>%
  select(Number, Player, Bats, AB, AVG, OBP, SLG, OPS, 
         Doubles, Triples, HR, BB, HBP, K, SB_Att, Bunt_Att) %>%
  arrange(desc(OPS))

page1 <- tab1_data %>%
  gt() %>%
  tab_header(
    title = md("**OPPOSING TEAM HITTING STATS**"),
    subtitle = "Standard Production & Small Ball Indicators"
  ) %>%
  tab_spanner(label = "Identity", columns = c(Number, Player, Bats)) %>%
  tab_spanner(label = "Slash Line", columns = c(AB, AVG, OBP, SLG, OPS)) %>%
  tab_spanner(label = "Power", columns = c(Doubles, Triples, HR)) %>%
  tab_spanner(label = "Discipline", columns = c(BB, HBP, K)) %>%
  tab_spanner(label = "Small Ball", columns = c(SB_Att, Bunt_Att)) %>%
  fmt_number(columns = c(AVG, OBP, SLG, OPS), decimals = 3) %>%
  cols_label(Number = "#", Doubles = "2B", Triples = "3B", SB_Att = "SBA", Bunt_Att = "Bunts") %>%
  opt_row_striping() %>%
  tab_options(
    table.font.size = 13,
    heading.title.font.size = 18,
    column_labels.font.weight = "bold"
  ) %>%
  tab_style(
    style = list(cell_fill(color = "#FFD700"), cell_text(weight = "bold")),
    locations = cells_body(columns = OPS, rows = OPS > 1.000)
  ) %>%
  tab_style(
    style = cell_text(color = "red", weight = "bold"),
    locations = cells_body(columns = SB_Att, rows = SB_Att >= 10)
  )

# Save Page 1
gtsave(page1, "page1.pdf", vwidth = 1000)
files_to_combine <- c(files_to_combine, "page1.pdf")

# 4. GENERATE PAGE 2: SPRAY CHARTS (MULTI-PAGE LOOP) --------------------------
print("Generating Page 2 (Spray Charts)...")

# Define formatting function for single field
plot_field <- function(player_name, bats, pull, center, oppo) {
  if(bats == "R") {
    val_L = pull; val_C = center; val_R = oppo; lbl_L = "Pull"; lbl_R = "Oppo"
  } else {
    val_L = oppo; val_C = center; val_R = pull; lbl_L = "Oppo"; lbl_R = "Pull"
  }
  
  col_L <- ifelse(val_L > 45, "red", "black")
  col_C <- ifelse(val_C > 45, "red", "black")
  col_R <- ifelse(val_R > 45, "red", "black")
  
  field <- data.frame(x = c(0, -200, 0, 200, 0), y = c(0, 200, 400, 200, 0))
  
  ggplot() +
    geom_path(data = field, aes(x, y), linewidth = 1, color = "gray20") +
    geom_segment(aes(x=0, y=0, xend=-250, yend=250), linewidth=1) +
    geom_segment(aes(x=0, y=0, xend=250, yend=250), linewidth=1) +
    geom_arc(aes(x0=0, y0=60, r=280, start=-0.75, end=0.75), linewidth=1) +
    annotate("text", x = -150, y = 250, label = paste0(val_L, "%"), size = 6, color = col_L, fontface="bold") +
    annotate("text", x = 0, y = 320, label = paste0(val_C, "%"), size = 6, color = col_C, fontface="bold") +
    annotate("text", x = 150, y = 250, label = paste0(val_R, "%"), size = 6, color = col_R, fontface="bold") +
    annotate("text", x = -150, y = 220, label = lbl_L, size = 3, color = "grey40") +
    annotate("text", x = 150, y = 220, label = lbl_R, size = 3, color = "grey40") +
    labs(title = paste0(player_name, " (", bats, ")")) +
    theme_void() +
    theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 12)) +
    coord_fixed()
}

# --- PAGINATION LOGIC STARTS HERE ---
players_per_page <- 9
total_players <- nrow(df)
num_pages_needed <- ceiling(total_players / players_per_page)

for(i in 1:num_pages_needed) {
  
  # Calculate start and end indices for this chunk
  start_index <- ((i - 1) * players_per_page) + 1
  end_index <- min(i * players_per_page, total_players)
  
  # Slice the data for this page
  current_batch <- df[start_index:end_index, ]
  
  # Generate plots for this batch
  plot_list <- list()
  for(j in 1:nrow(current_batch)) {
    plot_list[[j]] <- plot_field(
      current_batch$Player[j], 
      current_batch$Bats[j], 
      current_batch$Pull_Pct[j], 
      current_batch$Center_Pct[j], 
      current_batch$Oppo_Pct[j]
    )
  }
  
  # Arrange grid (Fill empty spots if it's the last page to maintain size)
  # wrap_plots handles empty lists gracefully usually, but let's just grid it
  page_plot <- wrap_plots(plot_list, ncol = 3, nrow = 3)
  
  # Save this specific page
  filename <- paste0("page2_part", i, ".pdf")
  ggsave(filename, page_plot, width = 14, height = 10, units = "in")
  
  # Add to our combine list
  files_to_combine <- c(files_to_combine, filename)
}

# 5. GENERATE PAGE 3: MATCHUPS (TABLE) ----------------------------------------
print("Generating Page 3 (Splits)...")

# Note: Removed 'head(12)' so it includes EVERYONE
page3 <- df %>%
  select(Player, Bats, AVG_v_RHP, AVG_v_LHP, FB_Swing, FB_Whiff, FB_Chase, BB_Swing, BB_Whiff, BB_Chase) %>%
  gt() %>%
  tab_header(title = md("**PLATOON SPLITS & PITCH GRADES**"), subtitle = "Vs RHP/LHP and Performance by Pitch Type") %>%
  tab_spanner(label = "Platoon AVG", columns = c(AVG_v_RHP, AVG_v_LHP)) %>%
  tab_spanner(label = "Vs FASTBALL", columns = c(FB_Swing, FB_Whiff, FB_Chase)) %>%
  tab_spanner(label = "Vs BREAKING BALL", columns = c(BB_Swing, BB_Whiff, BB_Chase)) %>%
  fmt_number(columns = contains("AVG"), decimals = 3) %>%
  fmt_percent(columns = contains(c("Swing", "Whiff", "Chase")), scale_values = FALSE, decimals = 0) %>%
  cols_label(AVG_v_RHP = "vs RHP", AVG_v_LHP = "vs LHP", FB_Swing = "Swing%", FB_Whiff = "Whiff%", FB_Chase = "Chase%", BB_Swing = "Swing%", BB_Whiff = "Whiff%", BB_Chase = "Chase%") %>%
  data_color(columns = c(FB_Whiff, BB_Whiff), method = "numeric", palette = c("white", "red"), domain = c(0, 50)) %>%
  tab_options(column_labels.font.size = 10, table.font.size = 11)

gtsave(page3, "page3.pdf", vwidth = 1000)
files_to_combine <- c(files_to_combine, "page3.pdf")

# 6. GENERATE PAGE 4: APPROACH (TABLE) ----------------------------------------
print("Generating Page 4 (Approach)...")

# Note: Removed 'head()' constraints
page4 <- df %>%
  select(Player, Total_Swing, Chase_Pct, First_Pitch_Swing, Take_Strike_One, GB_Pct, LD_Pct, FB_Pct) %>%
  arrange(desc(Total_Swing)) %>%
  gt() %>%
  tab_header(title = md("**APPROACH & BATTED BALL PROFILE**"), subtitle = "Aggression Metrics & Contact Type") %>%
  tab_spanner(label = "Aggression / Discipline", columns = c(Total_Swing, Chase_Pct, First_Pitch_Swing, Take_Strike_One)) %>%
  tab_spanner(label = "Contact Profile", columns = c(GB_Pct, LD_Pct, FB_Pct)) %>%
  fmt_percent(columns = where(is.numeric), scale_values = FALSE, decimals = 1) %>%
  cols_label(Total_Swing = "Swing %", Chase_Pct = "Chase %", First_Pitch_Swing = "0-0 Swing %", Take_Strike_One = "Take K1 %", GB_Pct = "Ground %", LD_Pct = "Line %", FB_Pct = "Fly %") %>%
  data_color(columns = Chase_Pct, method = "bin", bins = c(0, 20, 30, 100), palette = c("#ffcccc", "white", "#ccffcc")) %>%
  data_color(columns = First_Pitch_Swing, method = "numeric", palette = c("white", "orange"), domain = c(0, 50)) %>%
  data_color(columns = GB_Pct, method = "numeric", palette = c("white", "lightblue"), domain = c(20, 70)) %>%
  tab_options(table.font.size = 12, column_labels.font.weight = "bold")

gtsave(page4, "page4.pdf", vwidth = 1000)
files_to_combine <- c(files_to_combine, "page4.pdf")

# 7. EXPORT TO PDF ------------------------------------------------------------
print("Combining files...")

# Combine all generated pages dynamically
pdf_combine(input = files_to_combine, output = "Scouting_Report_Final_FullRoster.pdf")

# Cleanup
file.remove(files_to_combine)

print("Done! Check 'Scouting_Report_Final_FullRoster.pdf'.")
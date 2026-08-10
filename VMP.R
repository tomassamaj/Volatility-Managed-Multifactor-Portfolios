# Packages

all_packages <- c(
  "dplyr", "tidyr", "lubridate", "stringr",
  "rstudioapi",
  "frenchdata",
  "ggplot2", "scales", "corrplot", "RColorBrewer",
  "tidyquant", "readr",
  "broom",
  "patchwork",
  "lmtest",
  "sandwich",
  "gt",
  "PerformanceAnalytics",
  "xts",
  "zoo",
  "readxl",
  "knitr"
)

# Set the CRAN mirror
options(repos = "https://cloud.r-project.org")

# Install any packages that are missing
installed <- rownames(installed.packages())
for(pkg in all_packages) {
  if(! pkg %in% installed) install.packages(pkg)
}

# Load all packages
invisible(lapply(all_packages, library, character.only = TRUE))

# Set Working Directory
current_path <- getActiveDocumentContext()$path
setwd(dirname(current_path))
print(getwd())

# Specify a consistent colour palette for the thesis figures
THESIS_BLUE   <- "#1565C0"   # FVMP / primary / "Managed" / Long leg / Gross
THESIS_RED    <- "#C62828"   # CMV / Short leg / "unnetted" (without trading diversification)
THESIS_GREEN  <- "#2E7D32"   # UMV benchmark / "netted" / Long-only
THESIS_ORANGE <- "#E65100"   # JKP-reconstructed / Index-short / secondary highlight
THESIS_GRAY   <- "#757575"   # Original / Unmanaged / reference line
THESIS_PURPLE <- "#6A1B9A"   # CMV-ownvol  (decomposition intermediate)
THESIS_TEAL   <- "#00838F"   # CMV in-sample (decomposition intermediate)
THESIS_GOLD   <- "#F9A825"   # FVMP-mktvol  (decomposition intermediate)

# Named colour maps
COL_ORIG_MGD <- c("Original" = THESIS_GRAY, "Managed" = THESIS_BLUE)   # MM2017 Part 1/1b

# Shared ggplot theme
theme_thesis <- function(base_size = 12) {
  base_size <- base_size * 1.3   # readability: enlarge all in-figure text
  theme_minimal(base_size = base_size) +
    theme(
      plot.title          = element_text(face = "bold", size = rel(1.15)),
      plot.subtitle       = element_text(colour = THESIS_GRAY, size = rel(0.95),
                                         margin = margin(b = 8)),
      plot.title.position = "plot",
      plot.caption        = element_text(colour = THESIS_GRAY, size = rel(0.85)),
      legend.position     = "bottom",
      legend.title        = element_text(face = "bold"),
      legend.text         = element_text(size = rel(0.95)),
      strip.text          = element_text(face = "bold", size = rel(1.0)),
      axis.title          = element_text(size = rel(1.0)),
      axis.text           = element_text(size = rel(0.9)),
      panel.grid.minor    = element_blank()
    )
}

# Title/subtitle styling for patchwork figures
annot_thesis <- function() {
  theme(plot.title    = element_text(face = "bold", size = rel(1.6)),
        plot.subtitle = element_text(colour = THESIS_GRAY, size = rel(1.2),
                                     margin = margin(b = 8)))
}

# Shared gt() table styling
gt_thesis <- function(tbl) {
  tbl |>
    tab_options(
      table.border.top.color            = "black", table.border.top.width    = px(2),
      table.border.bottom.color         = "black", table.border.bottom.width = px(2),
      heading.align                     = "center",
      column_labels.border.bottom.color = "black", column_labels.border.bottom.width = px(1),
      table.font.size                   = 12,
      row_group.font.weight             = "bold",
      row_group.background.color        = "#f0f0f0"
    )
}

dir.create("outputs", showWarnings = FALSE)

# Helper function: save ggplot to outputs/ as PNG
save_plot <- function(plot, filename, width = 10, height = 6, dpi = 150) {
  path <- file.path("outputs", paste0(filename, ".png"))
  ggsave(path, plot = plot, width = width, height = height, dpi = dpi)
  message("  Saved: ", path)
}

# Helper function: save GT table to outputs/ as HTML + LaTeX .tex
save_gt_table <- function(tbl, filename) {
  html_path <- file.path("outputs", paste0(filename, ".html"))
  gtsave(tbl, html_path)
  tex_path <- file.path("outputs", paste0(filename, ".tex"))
  tryCatch(
    writeLines(as.character(gt::as_latex(tbl)), con = tex_path),
    error = function(e) message("  LaTeX export skipped for ", filename)
  )
  message("  Saved: ", html_path, "  +  ", tex_path)
}

# Helper function: print LaTeX table and write .tex
to_latex <- function(df, caption = "", digits = 3, filename = NULL) {
  # booktabs, centred numeric cols
  latex_code <- knitr::kable(df, format = "latex", booktabs = TRUE, linesep = "",
                              caption = caption, digits = digits)
  cat("\n% ── LaTeX table (copy into thesis) ──────────────────────\n")
  cat(latex_code)
  cat("\n% ─────────────────────────────────────────────────────────\n\n")
  if (!is.null(filename)) {
    tex_path <- file.path("outputs", paste0(filename, ".tex"))
    writeLines(c(paste0("% Auto-generated from VMP.R — ", Sys.time()), "", latex_code),
               con = tex_path)
    message("  Saved: ", tex_path)
  }
}

############################ PART 1.  ##########################################

download_global_q <- function(frequency = "monthly") {
  # Note: The authors update these filenames annually. 
  # If this breaks, visit http://global-q.org/factors.html and copy the new link.
  if (frequency == "monthly") {
    url <- "https://global-q.org/uploads/1/2/2/6/122679606/q5_factors_monthly_2024.csv"
  } else if (frequency == "daily") {
    url <- "https://global-q.org/uploads/1/2/2/6/122679606/q5_factors_daily_2024.csv"
  } else {
    stop("Frequency must be 'monthly' or 'daily'")
  }
  # Read from URL
  message(paste("Downloading", frequency, "data from Global-q.org..."))
  data <- read_csv(url, col_types = cols()) |>
    rename_with(tolower)
  # Clean dates
  if (frequency == "monthly") {
    data <- data |>
      rename(date = year, month_num = month) |> # Global-q uses 'year' and 'month' cols
      mutate(
        date = make_date(date, month_num, 1),
        date = ceiling_date(date, "month") - days(1) # End of month
      ) |>
      select(-month_num) 
  } else {
    # Daily comes in a different format
    data <- data |>
      mutate(date = ymd(date)) # Assuming YYYYMMDD format for daily
  }
  data <- data |>
    select(date, everything())
  return(data)
}

download_aqr_bab <- function(frequency = "monthly") {
  
  # URLs
  base_url <- "https://www.aqr.com/-/media/AQR/Documents/Insights/Data-Sets/Betting-Against-Beta-Equity-Factors"
  
  if (frequency == "monthly") {
    url <- paste0(base_url, "-Monthly.xlsx")
  } else if (frequency == "daily") {
    url <- paste0(base_url, "-Daily.xlsx")
  } else {
    stop("Frequency must be 'monthly' or 'daily'")
  }
  
  # Download
  message(paste("Downloading", frequency, "BAB data from AQR..."))
  temp_file <- tempfile(fileext = ".xlsx")
  
  tryCatch({
    # mode = "wb" needed for Excel on Windows
    download.file(url, temp_file, mode = "wb", quiet = TRUE)
  }, error = function(e) {
    stop("Download failed. AQR link may have changed.")
  })
  
  # Find the header row (.name_repair = "minimal" + suppressMessages avoids errors/spam)
  raw_preview <- suppressMessages(
    read_excel(temp_file, sheet = 1, col_names = FALSE, n_max = 50, .name_repair = "minimal")
  )
  
  # Row where the first column starts with "Date" (as character, case-insensitive)
  header_row <- which(str_detect(toupper(as.character(raw_preview[[1]])), "^DATE"))[1]
  
  if (is.na(header_row)) {
    unlink(temp_file)
    stop("Could not find 'DATE' header in the AQR file. Check the file structure.")
  }
  
  # Read from the detected header row
  data <- suppressMessages(
    read_excel(temp_file, sheet = 1, skip = header_row - 1, .name_repair = "unique")
  ) |>
    rename_with(tolower) |>
    rename(date = 1) |> # Force 1st column to be 'date'
    filter(!is.na(date)) # Remove copyright footer rows
  
  # Parse dates
  data <- data |>
    mutate(
      date = case_when(
        # If Excel read it as a proper date/time object
        is.POSIXct(date) ~ as.Date(date),
        # If Excel read it as text ("01/31/1926"), parse it
        is.character(date) ~ as.Date(parse_date_time(date, orders = c("mdy", "dmy", "ymd"))),
        # Fallback
        TRUE ~ as.Date(date)
      )
    )

  # Monthly dates to end-of-month
  if (frequency == "monthly") {
    data <- data |>
      mutate(date = ceiling_date(date, "month") - days(1))
  }
  
  unlink(temp_file)
  return(data)
}

# Load and Prepare Fama-French & Q-Factor Data
start_date <- ymd("1926-01-01")
end_date <- ymd("2015-04-30") #MM2017 sample end date

RAW_CACHE <- "data/cache/raw_factor_data.RData"

if (file.exists(RAW_CACHE)) {
  message("Loading cached raw factor data (delete ", RAW_CACHE, " to force re-download)")
  load(RAW_CACHE)
} else {
  factors_ff3_daily_raw <- download_french_data("Fama/French 3 Factors [Daily]")
  factors_ff5_daily_raw <- download_french_data("Fama/French 5 Factors (2x3) [Daily]")
  mom_data_daily_raw    <- download_french_data("Momentum Factor (Mom) [Daily]")
  q_factors_daily       <- download_global_q("daily")
  bab_data_daily        <- download_aqr_bab("daily")
  dir.create(dirname(RAW_CACHE), recursive = TRUE, showWarnings = FALSE)
  save(factors_ff3_daily_raw, factors_ff5_daily_raw, mom_data_daily_raw,
       q_factors_daily, bab_data_daily, file = RAW_CACHE)
  message("Raw factor data saved to ", RAW_CACHE)
}
head(q_factors_daily)
head(bab_data_daily)

# Pull the data frames out of the list objects; fix dates
ff3_clean <- factors_ff3_daily_raw$subsets$data[[1]] |>
  mutate(date = ymd(date))

ff5_clean <- factors_ff5_daily_raw$subsets$data[[1]] |>
  select(date, RMW, CMA) |>
  mutate(date = ymd(date))

mom_clean <- mom_data_daily_raw$subsets$data[[1]] |>
  mutate(date = ymd(date)) |>
  filter(date > ymd("1926-11-30")) # Drop 1st month (not a full month)

q_factors_clean <- q_factors_daily |>
  filter(date > ymd("1967-04-30")) # Drop pre-April-1967 to match MM2017

bab_clean <- bab_data_daily |>
  mutate(date = ymd(date)) |>
  mutate(across(-date, ~ . * 100))

# Merge and clean
factors_daily <- ff3_clean |>
  # Only the new FF5 factors (RMW, CMA), to avoid duplicating RF/Mkt/SMB/HML
  left_join(ff5_clean, by = "date") |>
  # Join Momentum
  left_join(mom_clean, by = "date") |>
  # Join q-Factors
  left_join(q_factors_clean |> select(date, ROE = r_roe, IA = r_ia), by = "date") |>
  # Join BAB
  left_join(bab_clean |> select(date, BAB = usa), by = "date") |>
  mutate(
    date = ymd(date),
    # To numeric, scaled by 1/100
    across(c(RF, `Mkt-RF`, SMB, HML, RMW, CMA, Mom, ROE, IA, BAB), ~as.numeric(.) / 100)
  ) |>
  # Final column order
  select(date, RF, `Mkt-RF`, SMB, HML, RMW, CMA, Mom, ROE, IA, BAB) |>
  rename_with(str_to_lower) |>
  rename(mkt_excess = `mkt-rf`)


# Filter the date range
factors_daily <- factors_daily |>
  filter(date >= start_date & date <= end_date)


### Calculate Monthly Returns and Variance ###
# Monthly variance + compounded monthly returns from daily data
data_monthly <- factors_daily |>
  mutate(
    year_month = floor_date(date, "month"), # Grouping key
  ) |>
  group_by(year_month) |>
  summarize(
    date = max(date), # End-of-month date as id
    
    mkt_excess_var = var(mkt_excess, na.rm = TRUE),
    smb_var = var(smb, na.rm = TRUE),
    hml_var = var(hml, na.rm = TRUE),
    rmw_var = var(rmw, na.rm = TRUE),
    cma_var = var(cma, na.rm = TRUE),
    mom_var = var(mom, na.rm = TRUE),
    roe_var = var(roe, na.rm = TRUE),
    ia_var = var(ia, na.rm = TRUE),
    bab_var = var(bab, na.rm = TRUE),
    

    n_days = n(), # Trading days in the month
    
    # Compound daily returns to monthly
    rf_comp = prod(1 + rf) - 1,
    mkt_return_comp = prod(1 + mkt_excess + rf) - 1 - rf_comp,
    smb_return_comp = prod(1 + smb) - 1,
    hml_return_comp = prod(1 + hml) - 1,
    rmw_return_comp = prod(1 + rmw) - 1,
    cma_return_comp = prod(1 + cma) - 1,
    mom_return_comp = prod(1 + mom) - 1,
    roe_return_comp = prod(1 + roe) - 1,
    ia_return_comp = prod(1 + ia) - 1,
    bab_return_comp = prod(1 + bab) - 1,

    .groups = "drop"
  ) |>
  select(-year_month)




### Construct the Volatility-Managed Portfolio ###

# Lag the variance.
data_unscaled <- data_monthly |>
  mutate(
    mkt_excess_var_lag = lag(mkt_excess_var),
    smb_var_lag = lag(smb_var),
    hml_var_lag = lag(hml_var),
    rmw_var_lag = lag(rmw_var),
    cma_var_lag = lag(cma_var),
    mom_var_lag = lag(mom_var),
    roe_var_lag = lag(roe_var),
    ia_var_lag = lag(ia_var),
    bab_var_lag = lag(bab_var)

  ) |>
  filter(!is.na(mkt_excess_var_lag)) |> # Drop the first month
  mutate(
    mkt_excess_unscaled = mkt_return_comp / mkt_excess_var_lag,
    smb_unscaled = smb_return_comp / smb_var_lag,
    hml_unscaled = hml_return_comp / hml_var_lag,
    rmw_unscaled = rmw_return_comp / rmw_var_lag,
    cma_unscaled = cma_return_comp / cma_var_lag,
    mom_unscaled = mom_return_comp / mom_var_lag,
    roe_unscaled = roe_return_comp / roe_var_lag,
    ia_unscaled = ia_return_comp / ia_var_lag,
    bab_unscaled = bab_return_comp / bab_var_lag
  )

# Scaling constant c = vol(original) / vol(unscaled)
c_mkt_excess <- sd(data_unscaled$mkt_return_comp, na.rm = TRUE) / sd(data_unscaled$mkt_excess_unscaled, na.rm = TRUE)
c_smb <- sd(data_unscaled$smb_return_comp, na.rm = TRUE) / sd(data_unscaled$smb_unscaled, na.rm = TRUE)
c_hml <- sd(data_unscaled$hml_return_comp, na.rm = TRUE) / sd(data_unscaled$hml_unscaled, na.rm = TRUE)
c_rmw <- sd(data_unscaled$rmw_return_comp, na.rm = TRUE) / sd(data_unscaled$rmw_unscaled, na.rm = TRUE)
c_cma <- sd(data_unscaled$cma_return_comp, na.rm = TRUE) / sd(data_unscaled$cma_unscaled, na.rm = TRUE)
c_mom <- sd(data_unscaled$mom_return_comp, na.rm = TRUE) / sd(data_unscaled$mom_unscaled, na.rm = TRUE)
c_roe <- sd(data_unscaled$roe_return_comp, na.rm = TRUE) / sd(data_unscaled$roe_unscaled, na.rm = TRUE)
c_ia <- sd(data_unscaled$ia_return_comp, na.rm = TRUE) / sd(data_unscaled$ia_unscaled, na.rm = TRUE)
c_bab <- sd(data_unscaled$bab_return_comp, na.rm = TRUE) / sd(data_unscaled$bab_unscaled, na.rm = TRUE)

# Apply scaling -> managed returns
factors_vol_managed <- data_unscaled |>
  mutate(
    mkt_excess_managed = c_mkt_excess * mkt_excess_unscaled,
    smb_managed = c_smb * smb_unscaled,
    hml_managed = c_hml * hml_unscaled,
    rmw_managed = c_rmw * rmw_unscaled,
    cma_managed = c_cma * cma_unscaled,
    mom_managed = c_mom * mom_unscaled,
    roe_managed = c_roe * roe_unscaled,
    ia_managed = c_ia * ia_unscaled,
    bab_managed = c_bab * bab_unscaled
  )

print(paste("Scaling constant (Market exc.) 'c':", round(c_mkt_excess, 6)))
print(paste("Original Portfolio SD (Market exc.):", round(sd(factors_vol_managed$mkt_return_comp), 6)))
print(paste("Managed Portfolio SD (Market exc.): ", round(sd(factors_vol_managed$mkt_excess_managed), 6)))

print(paste("Original Portfolio SD (Mom exc.):", round(sd(factors_vol_managed$mom_return_comp, na.rm=TRUE), 6)))
print(paste("Managed Portfolio SD (Mom exc.): ", round(sd(factors_vol_managed$mom_managed, na.rm=TRUE), 6)))




### Sort Months into Variance Quintiles ###
# 5 buckets by lagged variance
factors_vol_managed <- factors_vol_managed |>
  mutate(
    var_quintile = ntile(mkt_excess_var_lag, 5),
    # Labels for the plots
    var_quintile_labeled = factor(
      var_quintile,
      levels = 1:5,
      labels = c("Low Vol", "2", "3", "4", "High Vol"),
      ordered = TRUE
    )
  )

print("Count of months in each variance quintile:")
print(table(factors_vol_managed$var_quintile_labeled))


### Reproduce Figures and Tables ###

# NBER recession data
load("nber_data_raw.RData")

nber_data <- nber_data_raw |>
  mutate(
    date = ymd(observation_date), 
    date_join = floor_date(date, "month"), # Join key (1st of month)
    us_recession = as.numeric(USREC) 
  ) |>
  # Deduplicate to one row per month
  group_by(date_join) |>
  summarize(us_recession = max(us_recession, na.rm = TRUE), .groups = "drop")

# Add recession flag to the main data
factors_vol_managed <- factors_vol_managed %>%
  mutate(
    date_join = floor_date(date, "month") # Matching key
  ) %>%
  left_join(nber_data, by = "date_join") %>%
  select(-date_join) 


# Stats for the Figure 1 plots
quintile_summary <- factors_vol_managed |>
  group_by(var_quintile_labeled) |>
  summarize(
    mean_ret_orig_ann = mean(mkt_return_comp) * 12,
    mean_ret_man_ann = mean(mkt_excess_managed) * 12,
    sd_ret_orig_ann = sd(mkt_return_comp) * sqrt(12),
    sd_ret_man_ann = sd(mkt_excess_managed) * sqrt(12),
    mean_var_orig = mean(mkt_return_comp) / var(mkt_return_comp),
    mean_var_man = mean(mkt_excess_managed) / var(mkt_excess_managed),
    prob_recession = mean(us_recession, na.rm = TRUE),
    .groups = "drop"
  )

print("--- Summary Statistics for Figure 1 ---")
print(quintile_summary)


# Create Bar Charts (Replication of Figure 1) ---
# Original-portfolio stats only

# Plot 1: Average Return (Original Portfolio)
p1_orig <- ggplot(quintile_summary, aes(x = var_quintile_labeled, y = mean_ret_orig_ann * 100)) +
  geom_bar(stat = "identity", fill = THESIS_BLUE) +
  # Match the paper (0-12)
  scale_y_continuous(limits = c(0, 12), breaks = seq(0, 12, 2)) +
  labs(
    title = "Average Return",
    x = NULL, y = NULL
  ) +
  theme_thesis(10) +
  theme(panel.grid.major.x = element_blank())

# Plot 2: Standard Deviation (Original Portfolio)
p2_orig <- ggplot(quintile_summary, aes(x = var_quintile_labeled, y = sd_ret_orig_ann * 100)) +
  geom_bar(stat = "identity", fill = THESIS_BLUE) +
  # Match the paper (0-40)
  scale_y_continuous(limits = c(0, 40), breaks = seq(0, 40, 10)) +
  labs(
    title = "Standard Deviation",
    x = NULL, y = NULL
  ) +
  theme_thesis(10) +
  theme(panel.grid.major.x = element_blank())

# Plot 3: Ratio E[R]/Var(R) (Original Portfolio)
p3_orig <- ggplot(quintile_summary, aes(x = var_quintile_labeled, y = mean_var_orig)) +
  geom_bar(stat = "identity", fill = THESIS_BLUE) +
  # Match the paper (0-8)
  scale_y_continuous(limits = c(0, 8), breaks = seq(0, 8, 2)) +
  labs(
    title = "E[R]/Var(R)",
    x = NULL, y = NULL
  ) +
  theme_thesis(10) +
  theme(panel.grid.major.x = element_blank())

# Plot 4: Probability of Recession
p4_orig <- ggplot(quintile_summary, aes(x = var_quintile_labeled, y = prob_recession)) +
  geom_bar(stat = "identity", fill = THESIS_BLUE) +
  # Match the paper (0-0.5)
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), 
                     limits = c(0, 0.5), breaks = seq(0, 0.5, 0.1)) +
  labs(
    title = "Probability of Recession",
    x = NULL, y = NULL
  ) +
  theme_thesis(10) +
  theme(panel.grid.major.x = element_blank())

# Combine all 4 plots using patchwork
figure_1_replication <- (p1_orig + p2_orig) / (p3_orig + p4_orig)


# Print the replicated Figure 1
print(figure_1_replication)
save_plot(figure_1_replication, "fig1_replication", width = 9, height = 7)


# Create Bar Charts (Comparison)
# Original vs. Managed

# Original vs. Managed colours (see palette at top)
my_colors <- COL_ORIG_MGD

# Plot 1: Average Monthly Return (Annualized)
p1_data <- quintile_summary |>
  select(var_quintile_labeled, mean_ret_orig_ann, mean_ret_man_ann) |>
  pivot_longer(
    cols = -var_quintile_labeled,
    names_to = "portfolio",
    values_to = "return",
    names_prefix = "mean_ret_"
  ) |>
  mutate(portfolio = if_else(portfolio == "orig_ann", "Original", "Managed"))

p1 <- ggplot(p1_data, aes(x = var_quintile_labeled, y = return, fill = portfolio)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_fill_manual(values = my_colors) +
  labs(
    title = "Average Return",
    x = "Variance Quintile",
    y = "Annualized Return",
    fill = "Portfolio"
  ) +
  theme_thesis() +
  theme(panel.grid.major.x = element_blank())

# Plot 2: Standard Deviation of Returns (Annualized)
p2_data <- quintile_summary |>
  select(var_quintile_labeled, sd_ret_orig_ann, sd_ret_man_ann) |>
  pivot_longer(
    cols = -var_quintile_labeled,
    names_to = "portfolio",
    values_to = "std_dev",
    names_prefix = "sd_ret_"
  ) |>
  mutate(portfolio = if_else(portfolio == "orig_ann", "Original", "Managed"))

p2 <- ggplot(p2_data, aes(x = var_quintile_labeled, y = std_dev, fill = portfolio)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_fill_manual(values = my_colors) + 
  labs(
    title = "Standard Deviation",
    x = "Variance Quintile",
    y = "Annualized Std. Dev.",
    fill = "Portfolio"
  ) +
  theme_thesis() +
  theme(panel.grid.major.x = element_blank())

# Plot 3: Ratio E[R]/Var(R)
p3_data <- quintile_summary |>
  select(var_quintile_labeled, mean_var_orig, mean_var_man) |>
  pivot_longer(
    cols = -var_quintile_labeled,
    names_to = "portfolio",
    values_to = "ratio",
    names_prefix = "mean_var_"
  ) |>
  mutate(portfolio = if_else(portfolio == "orig", "Original", "Managed"))

p3 <- ggplot(p3_data, aes(x = var_quintile_labeled, y = ratio, fill = portfolio)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_y_continuous(labels = scales::number_format(accuracy = 0.01)) +
  scale_fill_manual(values = my_colors) +
  labs(
    title = "E[R] / Var(R)",
    x = "Variance Quintile",
    y = "Ratio (Monthly)",
    fill = "Portfolio"
  ) +
  theme_thesis() +
  theme(panel.grid.major.x = element_blank())

# Plot 4: Probability of being in a Recession
p4 <- ggplot(quintile_summary, aes(x = var_quintile_labeled, y = prob_recession)) +
  geom_bar(stat = "identity", fill = THESIS_BLUE) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    title = "Probability of Recession",
    x = "Variance Quintile",
    y = "Probability"
  ) +
  theme_thesis() +
  theme(panel.grid.major.x = element_blank())

# Combine all 4 plots using patchwork
combined_plot <- (p1 + p2) / (p3 + p4) + 
  plot_layout(guides = "collect") & 
  theme(legend.position = "bottom") 

# Print the combined plot
print(combined_plot)
save_plot(combined_plot, "fig1_comparison", width = 10, height = 8)



colnames(factors_vol_managed)

# Count non-NA managed returns
sum(!is.na(factors_vol_managed$bab_managed))



# Construct Table 1 (Panel A) with Diagonal Structure

# Map each factor to its (managed, original) columns; row labels from the paper
factor_map <- list(
  "MktRF" = c("mkt_excess_managed", "mkt_return_comp"),
  "SMB"   = c("smb_managed", "smb_return_comp"),
  "HML"   = c("hml_managed", "hml_return_comp"),
  "Mom"   = c("mom_managed", "mom_return_comp"),
  "RMW"   = c("rmw_managed", "rmw_return_comp"),
  "CMA"   = c("cma_managed", "cma_return_comp"),
  "ROE"   = c("roe_managed", "roe_return_comp"),
  "IA"    = c("ia_managed", "ia_return_comp"),
  "BAB"   = c("bab_managed", "bab_return_comp")
)

# Extract formatted cell values for one column
get_column_data <- function(df, managed_col, orig_col, target_factor_name) {
  
  fmla <- as.formula(paste(managed_col, "~", orig_col))
  model <- lm(fmla, data = df)
  
  fmla_ff3 <- as.formula(paste(managed_col, "~ mkt_return_comp + smb_return_comp + hml_return_comp"))
  model_ff3 <- lm(fmla_ff3, data = df)

  # Robust SEs
  coeffs <- coeftest(model, vcov = vcovHAC(model))
  coeffs_ff3 <- coeftest(model_ff3, vcov = vcovHAC(model_ff3))
  stats  <- broom::glance(model)
  stats_ff3  <- broom::glance(model_ff3)
  
  # Beta (slope = 2nd coefficient) 
  beta_val <- coeffs[2, "Estimate"]
  beta_se  <- coeffs[2, "Std. Error"]
  
  beta_str <- paste0(
    sprintf("%.2f", beta_val), "<br>(", sprintf("%.2f", beta_se), ")"
  )
  
  # Alpha (1st coefficient), x1200 for annual %
  alpha_val <- coeffs[1, "Estimate"] * 1200
  alpha_se  <- coeffs[1, "Std. Error"] * 1200
  alpha_str <- paste0(
    sprintf("%.2f", alpha_val), "<br>(", sprintf("%.2f", alpha_se), ")"
  )

  alpha_val_ff3 <- coeffs_ff3[1, "Estimate"] * 1200
  alpha_se_ff3  <- coeffs_ff3[1, "Std. Error"] * 1200
  alpha_str_ff3 <- paste0(
    sprintf("%.2f", alpha_val_ff3), "<br>(", sprintf("%.2f", alpha_se_ff3), ")"
  )
  
  # Format Summary Stats
  n_str    <- sprintf("%d", stats$nobs)
  r2_str   <- sprintf("%.2f", stats$r.squared)
  rmse_str <- sprintf("%.2f", stats$sigma * 1200) # Annualized RMSE
  
  # Return this column as a named list (factor rows start empty)
  col_data <- list(
    "MktRF" = "", "SMB" = "", "HML" = "", 
    "Mom" = "", "RMW" = "", "CMA" = "",  
    "ROE" = "", "IA" = "", "BAB" = "",
    "Alpha" = alpha_str,
    "N" = n_str,
    "R2" = r2_str,
    "RMSE" = rmse_str,
    "Alpha_FF3" = alpha_str_ff3
  )
  
  # Fill only the diagonal row
  col_data[[target_factor_name]] <- beta_str
  
  return(col_data)
}

# Build the data frame column by column
results_list <- list()

# Column labels
col_headers <- c("Mkt", "SMB", "HML", "Mom", "RMW", "CMA", "ROE", "IA", "BAB")
names(col_headers) <- names(factor_map)

for (f_name in names(factor_map)) {
  cols <- factor_map[[f_name]]
  col_res <- get_column_data(factors_vol_managed, cols[1], cols[2], f_name)
  results_list[[f_name]] <- col_res
}

# Build data frame, inject FX, define groups

# Convert list to Data Frame
table_data <- bind_rows(results_list, .id = "column_factor") |>
  pivot_longer(cols = -column_factor) |>
  pivot_wider(names_from = column_factor, values_from = value) |>
  
  # Empty FX column and row
  mutate(FX = NA_character_) |>       
  add_row(name = "FX") |>             
  relocate(FX, .after = CMA) |>       
  
  # "NA" on the diagonal and bottom rows
  mutate(
    FX = case_when(
      name == "FX" ~ "NA",                              
      name %in% c("Alpha", "N", "R2", "RMSE", "Alpha_FF3") ~ "NA",   
      TRUE ~ FX                                         
    )
  ) |>

  # Reorder rows
  mutate(name = factor(name, levels = c(
    "MktRF", "SMB", "HML", "Mom", "RMW", "CMA", "FX", "ROE", "IA", "BAB",
    "Alpha", "N", "R2", "RMSE", "Alpha_FF3"
  ))) |>
  
  # Panel groups
  mutate(
    panel_group = ifelse(name == "Alpha_FF3", 
                         "Panel B: Alphas controlling for FF3", 
                         "Panel A: Univariate Regressions")
  ) |>
  # Ensure Panel A comes before Panel B
  mutate(panel_group = factor(panel_group, levels = c("Panel A: Univariate Regressions", "Panel B: Alphas controlling for FF3"))) |>
  
  # Sort by group, then row order
  arrange(panel_group, name)

# Build the gt table

final_table_replica <- table_data |>
  gt(groupname_col = "panel_group") |>
  tab_header(
    title = "Replication of Table I in Moreira & Muir (2017)"
  ) |>
  
  # Column labels
  cols_label(
    name = "", 
    MktRF = html("(1)<br>Mkt<sup>&sigma;</sup>"),
    SMB   = html("(2)<br>SMB<sup>&sigma;</sup>"),
    HML   = html("(3)<br>HML<sup>&sigma;</sup>"),
    Mom   = html("(4)<br>Mom<sup>&sigma;</sup>"),
    RMW   = html("(5)<br>RMW<sup>&sigma;</sup>"),
    CMA   = html("(6)<br>CMA<sup>&sigma;</sup>"),
    FX    = html("(7)<br>FX<sup>&sigma;</sup>"),
    ROE   = html("(8)<br>ROE<sup>&sigma;</sup>"),
    IA    = html("(9)<br>IA<sup>&sigma;</sup>"),
    BAB   = html("(10)<br>BAB<sup>&sigma;</sup>")
  ) |>
  
  # Row labels
  text_transform(
    locations = cells_body(columns = name),
    fn = function(x) {
      dplyr::case_when(
        x == "Alpha" ~ "Alpha (&alpha;)",
        x == "R2"    ~ "R<sup>2</sup>",
        TRUE         ~ x 
      )
    }
  ) |>
  
  # Render markdown
  fmt_markdown(columns = everything()) |>
  
  # Styling
  cols_align(align = "center", columns = -name) |>
  cols_align(align = "left", columns = name) |>
  
  # Hide off-diagonal NAs
  sub_missing(columns = everything(), missing_text = "") |>

  # Thesis table styling
  gt_thesis()

# Print
print(final_table_replica)
save_gt_table(final_table_replica, "table1_spanning_regression")

# Scatter plot for Part 1
cat("\nGenerating scatter plot for Part 1...\n")

scatter_p1 <- ggplot(factors_vol_managed, aes(x = mkt_return_comp, y = mkt_excess_managed)) +
  geom_point(alpha = 0.2, color = THESIS_BLUE) +
  # 45-degree reference line
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = THESIS_RED) +
  labs(
    title    = "Managed vs. Original Market Returns",
    subtitle = "Market factor, 1926–2015. Dashed line = 45°.",
    x = "Original market excess return",
    y = "Managed market return"
  ) +
  scale_x_continuous(labels = scales::percent_format()) +
  scale_y_continuous(labels = scales::percent_format()) +
  theme_thesis()

print(scatter_p1)
save_plot(scatter_p1, "fig1_scatter", width = 6, height = 5)


############################ PART 2: Extended Sample (1926–2025) ##########################################
# Do the MM2017 results hold post-publication? Reuses Part 1 data.
# q5 (ROE, IA) ends 2024; FF and BAB run to 2025.

end_date_full <- ymd("2025-12-31")

# Rebuild factors_daily for the full sample (same steps as Part 1)
factors_daily_full <- ff3_clean |>
  left_join(ff5_clean, by = "date") |>
  left_join(mom_clean, by = "date") |>
  left_join(q_factors_clean |> select(date, ROE = r_roe, IA = r_ia), by = "date") |>
  left_join(bab_clean |> select(date, BAB = usa), by = "date") |>
  mutate(
    date = ymd(date),
    across(c(RF, `Mkt-RF`, SMB, HML, RMW, CMA, Mom, ROE, IA, BAB), ~as.numeric(.) / 100)
  ) |>
  select(date, RF, `Mkt-RF`, SMB, HML, RMW, CMA, Mom, ROE, IA, BAB) |>
  rename_with(str_to_lower) |>
  rename(mkt_excess = `mkt-rf`) |>
  filter(date >= start_date & date <= end_date_full)

cat("Part 1b — full-sample data range:",
    format(min(factors_daily_full$date)), "to",
    format(max(factors_daily_full$date)), "\n")

# Monthly returns and variances
data_monthly_full <- factors_daily_full |>
  mutate(year_month = floor_date(date, "month")) |>
  group_by(year_month) |>
  summarize(
    date            = max(date),
    mkt_excess_var  = var(mkt_excess, na.rm = TRUE),
    smb_var         = var(smb,        na.rm = TRUE),
    hml_var         = var(hml,        na.rm = TRUE),
    rmw_var         = var(rmw,        na.rm = TRUE),
    cma_var         = var(cma,        na.rm = TRUE),
    mom_var         = var(mom,        na.rm = TRUE),
    roe_var         = var(roe,        na.rm = TRUE),
    ia_var          = var(ia,         na.rm = TRUE),
    bab_var         = var(bab,        na.rm = TRUE),
    n_days          = n(),
    rf_comp             = prod(1 + rf) - 1,
    mkt_return_comp     = prod(1 + mkt_excess + rf) - 1 - (prod(1 + rf) - 1),
    smb_return_comp     = prod(1 + smb) - 1,
    hml_return_comp     = prod(1 + hml) - 1,
    rmw_return_comp     = prod(1 + rmw) - 1,
    cma_return_comp     = prod(1 + cma) - 1,
    mom_return_comp     = prod(1 + mom) - 1,
    roe_return_comp     = prod(1 + roe) - 1,
    ia_return_comp      = prod(1 + ia)  - 1,
    bab_return_comp     = prod(1 + bab) - 1,
    .groups = "drop"
  ) |>
  select(-year_month)

# Lag variances and compute unscaled portfolios
data_unscaled_full <- data_monthly_full |>
  mutate(
    mkt_excess_var_lag = lag(mkt_excess_var),
    smb_var_lag        = lag(smb_var),
    hml_var_lag        = lag(hml_var),
    rmw_var_lag        = lag(rmw_var),
    cma_var_lag        = lag(cma_var),
    mom_var_lag        = lag(mom_var),
    roe_var_lag        = lag(roe_var),
    ia_var_lag         = lag(ia_var),
    bab_var_lag        = lag(bab_var)
  ) |>
  filter(!is.na(mkt_excess_var_lag)) |>
  mutate(
    mkt_excess_unscaled = mkt_return_comp / mkt_excess_var_lag,
    smb_unscaled        = smb_return_comp  / smb_var_lag,
    hml_unscaled        = hml_return_comp  / hml_var_lag,
    rmw_unscaled        = rmw_return_comp  / rmw_var_lag,
    cma_unscaled        = cma_return_comp  / cma_var_lag,
    mom_unscaled        = mom_return_comp  / mom_var_lag,
    roe_unscaled        = roe_return_comp  / roe_var_lag,
    ia_unscaled         = ia_return_comp   / ia_var_lag,
    bab_unscaled        = bab_return_comp  / bab_var_lag
  )

# Scaling constants (full sample)
c_mkt_full <- sd(data_unscaled_full$mkt_return_comp, na.rm = TRUE) / sd(data_unscaled_full$mkt_excess_unscaled, na.rm = TRUE)
c_smb_full <- sd(data_unscaled_full$smb_return_comp, na.rm = TRUE) / sd(data_unscaled_full$smb_unscaled,        na.rm = TRUE)
c_hml_full <- sd(data_unscaled_full$hml_return_comp, na.rm = TRUE) / sd(data_unscaled_full$hml_unscaled,        na.rm = TRUE)
c_rmw_full <- sd(data_unscaled_full$rmw_return_comp, na.rm = TRUE) / sd(data_unscaled_full$rmw_unscaled,        na.rm = TRUE)
c_cma_full <- sd(data_unscaled_full$cma_return_comp, na.rm = TRUE) / sd(data_unscaled_full$cma_unscaled,        na.rm = TRUE)
c_mom_full <- sd(data_unscaled_full$mom_return_comp, na.rm = TRUE) / sd(data_unscaled_full$mom_unscaled,        na.rm = TRUE)
c_roe_full <- sd(data_unscaled_full$roe_return_comp, na.rm = TRUE) / sd(data_unscaled_full$roe_unscaled,        na.rm = TRUE)
c_ia_full  <- sd(data_unscaled_full$ia_return_comp,  na.rm = TRUE) / sd(data_unscaled_full$ia_unscaled,         na.rm = TRUE)
c_bab_full <- sd(data_unscaled_full$bab_return_comp, na.rm = TRUE) / sd(data_unscaled_full$bab_unscaled,        na.rm = TRUE)

# Apply scaling -> full-sample managed portfolios
factors_vol_managed_full <- data_unscaled_full |>
  mutate(
    mkt_excess_managed = c_mkt_full * mkt_excess_unscaled,
    smb_managed        = c_smb_full * smb_unscaled,
    hml_managed        = c_hml_full * hml_unscaled,
    rmw_managed        = c_rmw_full * rmw_unscaled,
    cma_managed        = c_cma_full * cma_unscaled,
    mom_managed        = c_mom_full * mom_unscaled,
    roe_managed        = c_roe_full * roe_unscaled,
    ia_managed         = c_ia_full  * ia_unscaled,
    bab_managed        = c_bab_full * bab_unscaled,
    var_quintile = ntile(mkt_excess_var_lag, 5),
    var_quintile_labeled = factor(var_quintile, levels = 1:5,
                                  labels = c("Low Vol", "2", "3", "4", "High Vol"),
                                  ordered = TRUE)
  ) |>
  mutate(date_join = floor_date(date, "month")) |>
  left_join(nber_data, by = "date_join") |>
  select(-date_join)

# Figure 1b: Market factor, extended sample
quintile_summary_full <- factors_vol_managed_full |>
  group_by(var_quintile_labeled) |>
  summarize(
    mean_ret_orig_ann = mean(mkt_return_comp, na.rm = TRUE) * 12,
    sd_ret_orig_ann   = sd(mkt_return_comp,   na.rm = TRUE) * sqrt(12),
    mean_var_orig     = mean(mkt_return_comp, na.rm = TRUE) / var(mkt_return_comp, na.rm = TRUE),
    prob_recession    = mean(us_recession,    na.rm = TRUE),
    .groups = "drop"
  )

p1b_ret <- ggplot(quintile_summary_full, aes(x = var_quintile_labeled, y = mean_ret_orig_ann * 100)) +
  geom_bar(stat = "identity", fill = THESIS_BLUE) +
  scale_y_continuous(limits = c(0, 12), breaks = seq(0, 12, 2)) +
  labs(title = "Average Return", x = NULL, y = NULL) +
  theme_thesis(10) + theme(panel.grid.major.x = element_blank())

p1b_sd <- ggplot(quintile_summary_full, aes(x = var_quintile_labeled, y = sd_ret_orig_ann * 100)) +
  geom_bar(stat = "identity", fill = THESIS_BLUE) +
  scale_y_continuous(limits = c(0, 40), breaks = seq(0, 40, 10)) +
  labs(title = "Standard Deviation", x = NULL, y = NULL) +
  theme_thesis(10) + theme(panel.grid.major.x = element_blank())

p1b_ratio <- ggplot(quintile_summary_full, aes(x = var_quintile_labeled, y = mean_var_orig)) +
  geom_bar(stat = "identity", fill = THESIS_BLUE) +
  scale_y_continuous(limits = c(0, 8), breaks = seq(0, 8, 2)) +
  labs(title = "E[R]/Var(R)", x = NULL, y = NULL) +
  theme_thesis(10) + theme(panel.grid.major.x = element_blank())

p1b_rec <- ggplot(quintile_summary_full, aes(x = var_quintile_labeled, y = prob_recession)) +
  geom_bar(stat = "identity", fill = THESIS_BLUE) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     limits = c(0, 0.5), breaks = seq(0, 0.5, 0.1)) +
  labs(title = "Probability of Recession", x = NULL, y = NULL) +
  theme_thesis(10) + theme(panel.grid.major.x = element_blank())

figure_1b <- (p1b_ret + p1b_sd) / (p1b_ratio + p1b_rec) +
  plot_annotation(
    title    = "Market Factor by Variance Quintile — Extended Sample (1926–2025)",
    subtitle = "Replicates MM2017 Figure 1 on the full available sample",
    theme    = annot_thesis()
  )
print(figure_1b)
save_plot(figure_1b, "fig1b_quintile_bars", width = 9, height = 7)

# Figure 1b (comparison): Original vs Managed, extended sample
quintile_summary_full_comp <- factors_vol_managed_full |>
  group_by(var_quintile_labeled) |>
  summarize(
    mean_ret_orig_ann = mean(mkt_return_comp,   na.rm = TRUE) * 12,
    mean_ret_man_ann  = mean(mkt_excess_managed, na.rm = TRUE) * 12,
    sd_ret_orig_ann   = sd(mkt_return_comp,      na.rm = TRUE) * sqrt(12),
    sd_ret_man_ann    = sd(mkt_excess_managed,   na.rm = TRUE) * sqrt(12),
    mean_var_orig     = mean(mkt_return_comp,    na.rm = TRUE) / var(mkt_return_comp,    na.rm = TRUE),
    mean_var_man      = mean(mkt_excess_managed, na.rm = TRUE) / var(mkt_excess_managed, na.rm = TRUE),
    prob_recession    = mean(us_recession,        na.rm = TRUE),
    .groups = "drop"
  )

p1b_comp_ret <- quintile_summary_full_comp |>
  select(var_quintile_labeled, mean_ret_orig_ann, mean_ret_man_ann) |>
  pivot_longer(cols = -var_quintile_labeled, names_to = "portfolio", values_to = "return",
               names_prefix = "mean_ret_") |>
  mutate(portfolio = if_else(portfolio == "orig_ann", "Original", "Managed")) |>
  ggplot(aes(x = var_quintile_labeled, y = return, fill = portfolio)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_fill_manual(values = my_colors) +
  labs(title = "Average Return", x = "Variance Quintile", y = "Annualized Return", fill = "Portfolio") +
  theme_thesis() + theme(panel.grid.major.x = element_blank())

p1b_comp_sd <- quintile_summary_full_comp |>
  select(var_quintile_labeled, sd_ret_orig_ann, sd_ret_man_ann) |>
  pivot_longer(cols = -var_quintile_labeled, names_to = "portfolio", values_to = "std_dev",
               names_prefix = "sd_ret_") |>
  mutate(portfolio = if_else(portfolio == "orig_ann", "Original", "Managed")) |>
  ggplot(aes(x = var_quintile_labeled, y = std_dev, fill = portfolio)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_fill_manual(values = my_colors) +
  labs(title = "Standard Deviation", x = "Variance Quintile", y = "Annualized Std. Dev.", fill = "Portfolio") +
  theme_thesis() + theme(panel.grid.major.x = element_blank())

p1b_comp_ratio <- quintile_summary_full_comp |>
  select(var_quintile_labeled, mean_var_orig, mean_var_man) |>
  pivot_longer(cols = -var_quintile_labeled, names_to = "portfolio", values_to = "ratio",
               names_prefix = "mean_var_") |>
  mutate(portfolio = if_else(portfolio == "orig", "Original", "Managed")) |>
  ggplot(aes(x = var_quintile_labeled, y = ratio, fill = portfolio)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_y_continuous(labels = scales::number_format(accuracy = 0.01)) +
  scale_fill_manual(values = my_colors) +
  labs(title = "E[R] / Var(R)", x = "Variance Quintile", y = "Ratio (Monthly)", fill = "Portfolio") +
  theme_thesis() + theme(panel.grid.major.x = element_blank())

p1b_comp_rec <- ggplot(quintile_summary_full_comp, aes(x = var_quintile_labeled, y = prob_recession)) +
  geom_bar(stat = "identity", fill = THESIS_BLUE) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(title = "Probability of Recession", x = "Variance Quintile", y = "Probability") +
  theme_thesis() + theme(panel.grid.major.x = element_blank())

combined_plot_full <- (p1b_comp_ret + p1b_comp_sd) / (p1b_comp_ratio + p1b_comp_rec) +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")
combined_plot_full <- combined_plot_full +
  plot_annotation(
    title    = "Original vs. Managed Market — Extended Sample (1926–2025)",
    subtitle = "Variance quintiles based on lagged realized daily variance",
    theme    = annot_thesis()
  )
print(combined_plot_full)
save_plot(combined_plot_full, "fig1b_comparison", width = 10, height = 8)

# Table 1b: Spanning regressions, all 9 factors, extended sample
# Reuses get_column_data() and factor_map defined in Part 1.
results_list_full <- list()
for (f_name in names(factor_map)) {
  cols <- factor_map[[f_name]]
  results_list_full[[f_name]] <- get_column_data(factors_vol_managed_full, cols[1], cols[2], f_name)
}

table_data_full <- bind_rows(results_list_full, .id = "column_factor") |>
  pivot_longer(cols = -column_factor) |>
  pivot_wider(names_from = column_factor, values_from = value) |>
  mutate(FX = NA_character_) |>
  add_row(name = "FX") |>
  relocate(FX, .after = CMA) |>
  mutate(
    FX = case_when(
      name == "FX" ~ "NA",
      name %in% c("Alpha", "N", "R2", "RMSE", "Alpha_FF3") ~ "NA",
      TRUE ~ FX
    )
  ) |>
  mutate(name = factor(name, levels = c(
    "MktRF", "SMB", "HML", "Mom", "RMW", "CMA", "FX", "ROE", "IA", "BAB",
    "Alpha", "N", "R2", "RMSE", "Alpha_FF3"
  ))) |>
  mutate(
    panel_group = ifelse(name == "Alpha_FF3",
                         "Panel B: Alphas controlling for FF3",
                         "Panel A: Univariate Regressions"),
    panel_group = factor(panel_group, levels = c("Panel A: Univariate Regressions",
                                                  "Panel B: Alphas controlling for FF3"))
  ) |>
  arrange(panel_group, name)

table_1b <- table_data_full |>
  gt(groupname_col = "panel_group") |>
  tab_header(title = "Table 1b: Extended Sample (1926–2025) — Replication of MM2017 Table I") |>
  cols_label(
    name  = "",
    MktRF = html("(1)<br>Mkt<sup>&sigma;</sup>"),
    SMB   = html("(2)<br>SMB<sup>&sigma;</sup>"),
    HML   = html("(3)<br>HML<sup>&sigma;</sup>"),
    Mom   = html("(4)<br>Mom<sup>&sigma;</sup>"),
    RMW   = html("(5)<br>RMW<sup>&sigma;</sup>"),
    CMA   = html("(6)<br>CMA<sup>&sigma;</sup>"),
    FX    = html("(7)<br>FX<sup>&sigma;</sup>"),
    ROE   = html("(8)<br>ROE<sup>&sigma;</sup>"),
    IA    = html("(9)<br>IA<sup>&sigma;</sup>"),
    BAB   = html("(10)<br>BAB<sup>&sigma;</sup>")
  ) |>
  text_transform(
    locations = cells_body(columns = name),
    fn = function(x) dplyr::case_when(x == "Alpha" ~ "Alpha (&alpha;)", x == "R2" ~ "R<sup>2</sup>", TRUE ~ x)
  ) |>
  fmt_markdown(columns = everything()) |>
  cols_align(align = "center", columns = -name) |>
  cols_align(align = "left",   columns = name) |>
  sub_missing(columns = everything(), missing_text = "") |>
  gt_thesis()
print(table_1b)
save_gt_table(table_1b, "table1b_spanning_regression")

# Table 1b-Perf: annualised performance, original vs. managed
factor_pairs_full <- list(
  MktRF = c("mkt_return_comp",  "mkt_excess_managed"),
  SMB   = c("smb_return_comp",  "smb_managed"),
  HML   = c("hml_return_comp",  "hml_managed"),
  Mom   = c("mom_return_comp",  "mom_managed"),
  RMW   = c("rmw_return_comp",  "rmw_managed"),
  CMA   = c("cma_return_comp",  "cma_managed"),
  ROE   = c("roe_return_comp",  "roe_managed"),
  IA    = c("ia_return_comp",   "ia_managed"),
  BAB   = c("bab_return_comp",  "bab_managed")
)

perf_summary_1b <- do.call(rbind, lapply(names(factor_pairs_full), function(f) {
  cols <- factor_pairs_full[[f]]
  ro <- na.omit(factors_vol_managed_full[[cols[1]]])
  rm <- na.omit(factors_vol_managed_full[[cols[2]]])
  data.frame(
    Factor      = f,
    Orig_Mean   = round(mean(ro) * 12 * 100, 2),
    Orig_SD     = round(sd(ro)   * sqrt(12) * 100, 2),
    Orig_SR     = round(mean(ro) / sd(ro) * sqrt(12), 3),
    Mgd_Mean    = round(mean(rm) * 12 * 100, 2),
    Mgd_SD      = round(sd(rm)   * sqrt(12) * 100, 2),
    Mgd_SR      = round(mean(rm) / sd(rm) * sqrt(12), 3),
    stringsAsFactors = FALSE
  )
}))

names(perf_summary_1b) <- c("Factor",
  "Mean (%) Orig", "SD (%) Orig", "SR Orig",
  "Mean (%) Mgd",  "SD (%) Mgd",  "SR Mgd")

cat("\n=== Part 1b: Annualized Performance — Original vs. VMP-Managed (1926–2025) ===\n")
print(perf_summary_1b)
to_latex(perf_summary_1b,
         caption = paste0("Annualised Performance of Original and Volatility-Managed Factor Portfolios ",
                          "(MM2017). Full sample 1926--2025. Mean and SD in \\%, Sharpe Ratio (SR) ",
                          "annualised. MktRF, SMB, HML, Mom, RMW, CMA from Fama-French/AQR; ",
                          "ROE, IA from Global Q (from 1967)."),
         filename = "table1b_performance")

# Table 1b-Subperiod: Sharpe ratio robustness across sub-periods
subperiods <- list(
  "1926–1963" = c(ymd("1926-01-01"), ymd("1963-12-31")),
  "1964–2015" = c(ymd("1964-01-01"), ymd("2015-04-30")),
  "2016–2025" = c(ymd("2016-01-01"), ymd("2025-12-31"))
)

subperiod_sharpe <- do.call(rbind, lapply(names(factor_pairs_full), function(f) {
  cols <- factor_pairs_full[[f]]
  row <- data.frame(Factor = f, stringsAsFactors = FALSE)
  for (sp_name in names(subperiods)) {
    sp <- subperiods[[sp_name]]
    df_sp <- factors_vol_managed_full |>
      filter(date >= sp[1] & date <= sp[2])
    ro <- na.omit(df_sp[[cols[1]]])
    rm <- na.omit(df_sp[[cols[2]]])
    sr_orig <- if (length(ro) > 2) round(mean(ro) / sd(ro) * sqrt(12), 3) else NA_real_
    sr_mgd  <- if (length(rm) > 2) round(mean(rm) / sd(rm) * sqrt(12), 3) else NA_real_
    row[[paste0("SR Orig ", sp_name)]] <- sr_orig
    row[[paste0("SR Mgd ",  sp_name)]] <- sr_mgd
  }
  row
}))

cat("\n=== Part 1b: Sub-period Sharpe Ratio Robustness ===\n")
print(subperiod_sharpe)
to_latex(subperiod_sharpe,
         caption = paste0("Sub-period Sharpe Ratio Robustness: Original vs. VMP-Managed Factors. ",
                          "1926--1963 = pre-CRSP era; 1964--2015 = MM2017 replication sample; ",
                          "2016--2025 = post-publication extension. SR = annualised Sharpe ratio."),
         filename = "table1b_subperiod")

# Part 1b: Multifactor VMP (naive 1/K equal-weight of the 9 managed factors)
# Factor-level analogue of the single-stock FVMP, not MM2017's MVE multifactor.
vmp_multifactor_rets <- factors_vol_managed_full |>
  mutate(apply_ym = floor_date(date, "month")) |>
  transmute(
    apply_ym,
    ret_vmp_mf   = (mkt_excess_managed + smb_managed + hml_managed + mom_managed +
                    rmw_managed + cma_managed + roe_managed + ia_managed + bab_managed) / 9,
    ret_unmgd_mf = (mkt_return_comp + smb_return_comp + hml_return_comp + mom_return_comp +
                    rmw_return_comp + cma_return_comp + roe_return_comp + ia_return_comp +
                    bab_return_comp) / 9
  ) |>
  filter(!is.na(ret_vmp_mf) & !is.na(ret_unmgd_mf)) |>
  arrange(apply_ym)

replication_end <- floor_date(end_date, "month")

p1b_vmp_portfolio <- vmp_multifactor_rets |>
  mutate(
    cum_vmp   = cumprod(1 + ret_vmp_mf),
    cum_unmgd = cumprod(1 + ret_unmgd_mf),
    period    = if_else(apply_ym <= replication_end,
                        "Replication (–Apr 2015)",
                        "Extension (May 2015–)")
  ) |>
  pivot_longer(c(cum_vmp, cum_unmgd),
               names_to = "strategy", values_to = "cum_ret") |>
  mutate(strategy = if_else(strategy == "cum_vmp",
                             "VMP — managed (1/K equal-weight)",
                             "Unmanaged (1/K equal-weight)")) |>
  ggplot(aes(x = apply_ym, y = cum_ret,
             color = strategy, linetype = period)) +
  geom_line(linewidth = 0.9) +
  geom_vline(xintercept = as.numeric(replication_end),
             linetype = "dotted", color = "gray50", linewidth = 0.8) +
  annotate("text", x = replication_end, y = Inf,
           label = "MM2017 end\n(Apr 2015)",
           hjust = 1.07, vjust = 8.0, size = 3, color = "gray50") +
  scale_y_log10(labels = scales::number_format(accuracy = 0.1, suffix = "x")) +
  scale_color_manual(values = c(
    "VMP — managed (1/K equal-weight)" = THESIS_BLUE,
    "Unmanaged (1/K equal-weight)"     = THESIS_GRAY
  )) +
  scale_linetype_manual(values = c(
    "Replication (–Apr 2015)"  = "solid",
    "Extension (May 2015–)"    = "dashed"
  )) +
  labs(
    title    = "Multifactor VMP: Cumulative Returns",
    subtitle = "Equal-weight (1/K) of 9 VMP-scaled factors. Solid = MM2017 sample, dashed = extension.",
    x = NULL, y = "Cumulative return (log)", color = NULL, linetype = NULL
  ) +
  theme_thesis(12) +
  guides(linetype = "none")
print(p1b_vmp_portfolio)
save_plot(p1b_vmp_portfolio, "fig1b_multifactor_vmp", width = 10, height = 5)

 
############################ PART 3: JKP Replication Quality Check ##########################################

# Install arrow if needed (reads parquet)
if (!"arrow" %in% rownames(installed.packages())) install.packages("arrow")
library(arrow)

# Load JKP parquet files
thesis_weights <- read_parquet("data/processed/thesis_factor_weights.parquet") |>
  mutate(
    id  = as.numeric(id),
    eom = as.Date(eom)
  )

monthly_ret <- read_parquet("data/processed/return_data/return_data/world_ret_monthly.parquet") |>
  filter(excntry == "USA") |>
  mutate(
    id  = as.numeric(id),
    eom = as.Date(eom)
  ) |>
  select(eom, id, ret_exc)

# Compute JKP factor returns: sum(weight_i * ret_exc_i) per month
# Weights at eom=t earn returns in t+1; align on a month key (floor_date)
jkp_factors <- thesis_weights |>
  mutate(ym = floor_date(eom %m+% months(1), "month")) |>
  inner_join(monthly_ret |> mutate(ym = floor_date(eom, "month")) |> select(ym, id, ret_exc),
             by = c("ym", "id")) |>
  group_by(ym) |>
  summarize(
    jkp_mktrf = sum(w_MktRF * ret_exc, na.rm = TRUE),
    jkp_smb   = sum(w_SMB   * ret_exc, na.rm = TRUE),
    jkp_hml   = sum(w_HML   * ret_exc, na.rm = TRUE),
    jkp_mom   = sum(w_MOM   * ret_exc, na.rm = TRUE),
    jkp_rmw   = sum(w_RMW   * ret_exc, na.rm = TRUE),
    jkp_cma   = sum(w_CMA   * ret_exc, na.rm = TRUE),
    jkp_roe   = sum(w_ROE   * ret_exc, na.rm = TRUE),
    jkp_ia    = sum(w_IA    * ret_exc, na.rm = TRUE),
    jkp_bab   = sum(w_BAB   * ret_exc, na.rm = TRUE),
    .groups = "drop"
  ) |>
  rename(date = ym)

# Original monthly factor returns (extended sample from Part 2)
original_factors <- factors_vol_managed_full |>
  mutate(date = floor_date(date, "month")) |>
  select(
    date,
    orig_mktrf = mkt_return_comp,
    orig_smb   = smb_return_comp,
    orig_hml   = hml_return_comp,
    orig_mom   = mom_return_comp,
    orig_rmw   = rmw_return_comp,
    orig_cma   = cma_return_comp,
    orig_roe   = roe_return_comp,
    orig_ia    = ia_return_comp,
    orig_bab   = bab_return_comp
  )

# Merge on common sample, from 1964 (no end-date cap)
comparison <- original_factors |>
  inner_join(jkp_factors, by = "date") |>
  filter(date >= ymd("1964-01-01"))

# Build one plot per factor
factor_specs <- list(
  list(label = "MktRF", orig = "orig_mktrf", jkp = "jkp_mktrf"),
  list(label = "SMB",   orig = "orig_smb",   jkp = "jkp_smb"),
  list(label = "HML",   orig = "orig_hml",   jkp = "jkp_hml"),
  list(label = "Mom",   orig = "orig_mom",   jkp = "jkp_mom"),
  list(label = "RMW",   orig = "orig_rmw",   jkp = "jkp_rmw"),
  list(label = "CMA",   orig = "orig_cma",   jkp = "jkp_cma"),
  list(label = "ROE",   orig = "orig_roe",   jkp = "jkp_roe"),
  list(label = "IA",    orig = "orig_ia",    jkp = "jkp_ia"),
  list(label = "BAB",   orig = "orig_bab",   jkp = "jkp_bab")
)

replication_plots <- lapply(factor_specs, function(fs) {
  corr <- cor(comparison[[fs$orig]], comparison[[fs$jkp]], use = "complete.obs")

  comparison |>
    select(date, Original = !!fs$orig, `JKP Replicated` = !!fs$jkp) |>
    filter(!is.na(Original) & !is.na(`JKP Replicated`)) |>
    arrange(date) |>
    mutate(
      Original        = cumprod(1 + Original),
      `JKP Replicated` = cumprod(1 + `JKP Replicated`)
    ) |>
    mutate(
      Original        = Original / first(Original),
      `JKP Replicated` = `JKP Replicated` / first(`JKP Replicated`)
    ) |>
    pivot_longer(cols = -date, names_to = "source", values_to = "cumret") |>
    ggplot(aes(x = date, y = cumret, color = source)) +
    geom_line(alpha = 0.80, linewidth = 0.65) +
    scale_color_manual(values = c("Original" = THESIS_GRAY, "JKP Replicated" = THESIS_ORANGE)) +
    scale_y_log10(labels = scales::number_format(accuracy = 0.1, suffix = "x")) +
    labs(
      title    = fs$label,
      subtitle = sprintf("Correlation: %.3f", corr),
      x = NULL, y = "Cum. Return (log)", color = NULL
    ) +
    theme_thesis(13) +
    theme(legend.position = "bottom", panel.grid.minor = element_blank(),
          legend.text = element_text(size = 12),
          strip.text  = element_text(size = 12, face = "bold"))
})

# Combine into 3x3 grid
replication_grid <- wrap_plots(replication_plots, ncol = 3) +
  plot_annotation(
    title    = "JKP-Reconstructed vs. Original Factor Returns",
    subtitle = "Cumulative monthly returns, common sample. Orange = JKP, gray = original.",
    theme    = annot_thesis()
  ) +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

print(replication_grid)

save_plot(replication_grid, "fig3_jkp_replication", width = 14, height = 11, dpi = 180)

# JKP replication quality: per-factor correlation, tracking error, ann. returns
jkp_quality <- lapply(factor_specs, function(fs) {
  df <- comparison |>
    select(date, orig = !!fs$orig, jkp = !!fs$jkp) |>
    filter(!is.na(orig) & !is.na(jkp))
  tibble(
    Factor       = fs$label,
    Correlation  = round(cor(df$orig, df$jkp), 4),
    Track_Err_Ann = round(sd(df$orig - df$jkp) * sqrt(12) * 100, 4),
    # Annualised mean, SD and Sharpe of both series (published and JKP)
    FF_Ann_Ret   = round(mean(df$orig) * 12 * 100, 2),
    FF_Ann_SD    = round(sd(df$orig)   * sqrt(12) * 100, 2),
    FF_SR        = round(mean(df$orig) / sd(df$orig) * sqrt(12), 2),
    JKP_Ann_Ret  = round(mean(df$jkp) * 12 * 100, 2),
    JKP_Ann_SD   = round(sd(df$jkp)   * sqrt(12) * 100, 2),
    JKP_SR       = round(mean(df$jkp) / sd(df$jkp) * sqrt(12), 2)
  )
}) |> bind_rows()

jkp_quality_fmt <- jkp_quality |>
  rename(
    "Correlation"           = Correlation,
    "Track. Error (Ann. %)" = Track_Err_Ann,
    "Bench Ann. Return (%)" = FF_Ann_Ret,
    "Bench Ann. SD (%)"     = FF_Ann_SD,
    "Bench SR"              = FF_SR,
    "JKP Ann. Return (%)"   = JKP_Ann_Ret,
    "JKP Ann. SD (%)"       = JKP_Ann_SD,
    "JKP SR"                = JKP_SR
  )

print(jkp_quality_fmt)
to_latex(jkp_quality_fmt,
         caption = paste0("JKP Replication Quality: per-factor correlation, tracking error, and the ",
                          "annualised mean return, standard deviation and Sharpe ratio of the ",
                          "published (benchmark) and JKP-reconstructed series."),
         filename = "table3_jkp_quality")


############################ PART 4: Single-Stock VMP ##########################################
#
# FVMP: naive 1/K equal-weight of the 9 MM2017 single-factor VMPs.
#   factor weight w_f(t) = c_f / sigma_f^2(t-1)
#   stock weight  = (1/K) sum_f w_f(t) * cw_{i,f}(t-1)
# CMV (DeMiguel 2024): factor weight lambda_{k,t} = a_k + b_k / sigma_MKT,t,
#   a_k, b_k >= 0 from expanding-window QP (gamma=5, 120-month burn-in).
# UMV: unconditional-MV benchmark (b_k = 0).

cat("==========================================================\n")
cat("  PART 4: Single-Stock VMP\n")
cat("==========================================================\n\n")

if (!requireNamespace("data.table", quietly = TRUE)) install.packages("data.table")
library(data.table)

# Factor meta-table 
factor_meta <- tibble(
  factor      = c("MktRF",              "SMB",         "HML",         "MOM",
                  "RMW",               "CMA",         "ROE",         "IA",        "BAB"),
  var_lag_col = c("mkt_excess_var_lag", "smb_var_lag", "hml_var_lag", "mom_var_lag",
                  "rmw_var_lag",        "cma_var_lag", "roe_var_lag", "ia_var_lag", "bab_var_lag"),
  ret_col     = c("mkt_return_comp",    "smb_return_comp", "hml_return_comp", "mom_return_comp",
                  "rmw_return_comp",    "cma_return_comp", "roe_return_comp", "ia_return_comp",  "bab_return_comp"),
  c_const     = c(c_mkt_full,           c_smb_full,    c_hml_full,    c_mom_full,
                  c_rmw_full,           c_cma_full,    c_roe_full,    c_ia_full,   c_bab_full)
)

K_FACTORS       <- nrow(factor_meta)  # 9
ROLL_VAR_MONTHS <- 24L                # rolling window for per-stock variance (CMV)

# Verify thesis_weights has the expected factor columns
expected_cols <- paste0("w_", factor_meta$factor)
missing_cols  <- setdiff(expected_cols, names(thesis_weights))
if (length(missing_cols) > 0) {
  warning("thesis_weights missing columns: ", paste(missing_cols, collapse = ", "))
}

# JKP-reconstructed factor returns as the strategy/estimation inputs 
# Strategies earn JKP-reconstructed returns, so the CMV/UMV QP and the FVMP c_k use those,
# not the published French/AQR/q5 series. Daily vol signals stay published (no daily JKP).
jkp_ret_long <- jkp_factors |>
  mutate(ym = floor_date(date, "month")) |>
  pivot_longer(starts_with("jkp_"), names_to = "jkpc", values_to = "ret_jkp") |>
  inner_join(tibble(factor = factor_meta$factor,
                    jkpc   = paste0("jkp_", tolower(factor_meta$factor))),
             by = "jkpc") |>
  select(ym, factor, ret_jkp)

# Lagged daily factor RV (published signal), long form
varlag_long <- factors_vol_managed_full |>
  select(date, all_of(factor_meta$var_lag_col)) |>
  mutate(ym = floor_date(date, "month")) |>
  pivot_longer(all_of(factor_meta$var_lag_col),
               names_to = "var_lag_col", values_to = "var_lag") |>
  inner_join(factor_meta |> select(factor, var_lag_col), by = "var_lag_col") |>
  select(ym, factor, var_lag)

# Lagged realized market vol (CMV conditioning variable), by month
sigma_mkt_by_ym <- factors_vol_managed_full |>
  filter(!is.na(mkt_excess_var_lag)) |>
  transmute(ym = floor_date(date, "month"), sigma_mkt = sqrt(mkt_excess_var_lag))

# Common-sample gate: months where the daily factor-RV signal exists for all 9 factors.
# ROE/IA daily data start ~1967, so this is the window where every strategy is estimable
daily_all9_yms <- varlag_long |> filter(!is.na(var_lag)) |>
  count(ym) |> filter(n == K_FACTORS) |> pull(ym)

# c_k normaliser re-estimated on the JKP returns the FVMP actually earns:
# c_k = sd(r^JKP_k) / sd(r^JKP_k / sigma^2_{k,t-1})   (var_lag stays published).
c_const_jkp <- jkp_ret_long |>
  inner_join(varlag_long, by = c("ym", "factor")) |>
  filter(!is.na(ret_jkp), !is.na(var_lag), var_lag > 0) |>
  group_by(factor) |>
  summarize(c_const = sd(ret_jkp) / sd(ret_jkp / var_lag), .groups = "drop")
factor_meta <- factor_meta |> select(-c_const) |> left_join(c_const_jkp, by = "factor")
cat("  c_k re-estimated on JKP-reconstructed factor returns:\n")
print(factor_meta |> select(factor, c_const))

# Precision helper
precision_audit <- function(w, label = "") {
  nz <- w[!is.na(w) & w != 0]
  if (length(nz) == 0) {
    cat("  [", label, "] no non-zero weights\n")
    return(invisible(NULL))
  }
  cat(sprintf("  [%s]  |w| range: [%.3e, %.3e]   n = %d\n",
              label, min(abs(nz)), max(abs(nz)), length(nz)))
  cat(sprintf("    |w| < 1e-10: %d   |w| < 1e-14: %d   (all kept, not dropped)\n",
              sum(abs(nz) < 1e-10), sum(abs(nz) < 1e-14)))
  tbl <- tibble(w = nz) |>
    mutate(bucket = sprintf("1e%+03d", as.integer(floor(log10(abs(w)))))) |>
    count(bucket, name = "n_positions") |>
    arrange(bucket) |>
    mutate(pct = scales::percent(n_positions / sum(n_positions), accuracy = 0.1))
  print(tbl, n = 30)
  invisible(tbl)
}


# ══════════════════════════════════════════════════════════════════════════════
# FACTOR-LEVEL VMP -- FACTOR WEIGHTS -> STOCK POSITIONS
# ══════════════════════════════════════════════════════════════════════════════

cat("--- Factor-Level VMP -> Stock Positions ---\n")

# 1a. Monthly factor-level VMP scaling weights: one row per (ym, factor)
fvmp_scaling <- factors_vol_managed_full |>
  select(date, all_of(factor_meta$var_lag_col)) |>
  mutate(ym = floor_date(date, "month")) |>
  pivot_longer(
    cols      = all_of(factor_meta$var_lag_col),
    names_to  = "var_lag_col",
    values_to = "var_lag"
  ) |>
  inner_join(factor_meta |> select(factor, var_lag_col, c_const), by = "var_lag_col") |>
  mutate(vmp_weight = c_const / var_lag) |>
  filter(!is.na(vmp_weight)) |>
  select(ym, factor, vmp_weight)

# 1b. Long-format thesis weights + year-month key
# eom(t) -> apply_ym = ym(t+1): weights formed at end of t are applied in month t+1
tw_long <- thesis_weights |>
  pivot_longer(
    cols         = starts_with("w_"),
    names_to     = "factor",
    names_prefix = "w_",
    values_to    = "tw_weight"
  ) |>
  mutate(apply_ym = floor_date(eom %m+% months(1), "month"))

# 1c. Join VMP factor weight (month t) x constituent weight (month t) per stock
fvmp_raw <- tw_long |>
  inner_join(fvmp_scaling, by = c("apply_ym" = "ym", "factor")) |>
  mutate(w_contrib = tw_weight * vmp_weight)

# 1d. Net across all factors -> one weight per (apply_ym, stock)
# na.rm = TRUE: factors where a stock is absent contribute 0, not NA
fvmp_net <- fvmp_raw |>
  group_by(apply_ym, id) |>
  summarize(
    w_fvmp       = sum(w_contrib, na.rm = TRUE),
    n_factors_nna = sum(!is.na(w_contrib)),
    .groups = "drop"
  ) |>
  filter(!is.na(w_fvmp)) 

# 1e. Natural (vol-timed) leverage, no gross normalisation. FVMP is the 1/K average of the
#     K own-RV-managed factors: w_i = (1/K) sum_k (c_k/sigma^2_{k,t-1}) w_{i,k}^JKP. The 1/K
#     average preserves the aggregate vol-timing; figures scale to a common vol, tables natural.
fvmp_net <- fvmp_net |>
  mutate(w_fvmp = w_fvmp / K_FACTORS)

cat(sprintf("  Stocks: %d unique  |  Months: %d\n",
            n_distinct(fvmp_net$id), n_distinct(fvmp_net$apply_ym)))
precision_audit(fvmp_net$w_fvmp, "Factor-Level VMP")


# ══════════════════════════════════════════════════════════════════════════════
# COST MODELLING
# ══════════════════════════════════════════════════════════════════════════════
ret_ym_join <- monthly_ret |>
  mutate(ret_ym = floor_date(eom, "month")) |>
  select(ret_ym, id, ret_exc)

# Market cap per stock at the month the weight is held (eom -> eom+1, as in tw_long)
me_lkp <- read_parquet("data/processed/return_data/return_data/world_ret_monthly.parquet") |>
  filter(excntry == "USA") |>
  transmute(apply_ym = floor_date(as.Date(eom) %m+% months(1), "month"),
            id = as.numeric(id), me) |>
  filter(!is.na(me), me > 0)

TC_BASE_BPS  <- 5;  TC_SLOPE_BPS <- 1;  TC_ALPHA <- 0.25; TC_MAX_BPS <- 100
SC_BASE_BPS  <- 25; SC_SLOPE_BPS <- 10; SC_ALPHA <- 0.5;  SC_MAX_BPS <- 500
ref_mcap_tbl <- me_lkp |>
  group_by(apply_ym) |>
  slice_max(me, n = 500, with_ties = FALSE) |>
  summarize(ref_mcap = median(me, na.rm = TRUE), .groups = "drop")
cost_rates <- me_lkp |>
  inner_join(ref_mcap_tbl, by = "apply_ym") |>
  mutate(
    tc_bps        = pmin(TC_MAX_BPS, TC_BASE_BPS + TC_SLOPE_BPS * (ref_mcap / pmax(me, 1))^TC_ALPHA),
    sc_annual_bps = pmin(SC_MAX_BPS, SC_BASE_BPS + SC_SLOPE_BPS * (ref_mcap / pmax(me, 1))^SC_ALPHA)
  ) |>
  select(apply_ym, id, tc_bps, sc_annual_bps)

# Monthly TC (turnover) + SC (borrow) drag for a stock-weight book. Turnover is measured
# against the drifted prior weights w_{t-1}(1 + ret_exc) (DeMiguel eq. 9), not the prior
# target weights, so drift-induced trades are not charged.
compute_frictions <- function(w_tbl) {                 
  cur  <- w_tbl |> transmute(apply_ym, id, w_t = w)
  prev <- w_tbl |>
    left_join(ret_ym_join, by = c("apply_ym" = "ret_ym", "id")) |>  
    transmute(apply_ym = floor_date(apply_ym %m+% months(1), "month"),
              id, w_prev = w * (1 + coalesce(ret_exc, 0)))           # drift
  full_join(cur, prev, by = c("apply_ym", "id")) |>
    mutate(w_t = coalesce(w_t, 0), w_prev = coalesce(w_prev, 0)) |>
    left_join(cost_rates, by = c("apply_ym", "id")) |>
    group_by(apply_ym) |>
    mutate(
      tc_bps        = ifelse(is.na(tc_bps),        mean(tc_bps,        na.rm = TRUE), tc_bps),
      sc_annual_bps = ifelse(is.na(sc_annual_bps), mean(sc_annual_bps, na.rm = TRUE), sc_annual_bps)
    ) |>
    summarize(
      drag_tc = sum(abs(w_t - w_prev) * tc_bps / 10000, na.rm = TRUE),
      drag_sc = sum(ifelse(w_t < 0, abs(w_t) * sc_annual_bps / 10000 / 12, 0), na.rm = TRUE),
      .groups = "drop"
    )
}

# Costs enter via the full stock-level net-of-TC optimisation (DeMiguel eq. 6/10) in the
# CMV/UMV section below. The decomposition and robustness grids stay gross; the headline
# CMV & UMV are net-of-TC.


# ══════════════════════════════════════════════════════════════════════════════
# CMV -- DeMiguel et al. (2024) CONDITIONAL MEAN-VARIANCE PORTFOLIO
# ══════════════════════════════════════════════════════════════════════════════
#
# Each factor k gets weight lambda_{k,t} = a_k + b_k / sigma_MKT,t, one shared conditioning
# variable sigma_MKT (DeMiguel eq. 3). Extended 2K return vector (eq. 5) stacks the unmanaged
# factors (a weights) and the market-vol-managed factors r_k/sigma_MKT (b weights).
# QP (eq. 6, net of TC): max_{theta>=0} theta'mu - TC(theta) - (gamma/2) theta'Sigma theta,
# with stock-level netted L1 turnover TC (eq. 10); expanding window, L-BFGS-B, applied OOS.
# sqrt(mkt_excess_var_lag) in row t = sigma_MKT,t-1.

cat("\n--- CMV (DeMiguel 2024) ---\n")

if (!requireNamespace("quadprog", quietly = TRUE)) install.packages("quadprog")
library(quadprog)

GAMMA      <- 5L    # risk aversion (DeMiguel eq. 6)
MIN_WINDOW <- 120L  # 10-year expanding-window burn-in

# 2a. Extended factor return matrix
#     sigma_MKT,t-1 = sqrt(mkt_excess_var_lag); unmanaged_k = r_{k,t};
#     managed_k = r_{k,t} / sigma_MKT,t-1 (same denom for all k)
unmanaged_cols <- factor_meta$ret_col
managed_cols   <- paste0(factor_meta$ret_col, "_m")
N_EXT          <- 2L * K_FACTORS   # 18

# Extended matrix built from JKP returns
ext_mat_df <- jkp_ret_long |>
  inner_join(factor_meta |> select(factor, ret_col), by = "factor") |>
  select(ym, ret_col, ret_jkp) |>
  pivot_wider(names_from = ret_col, values_from = ret_jkp) |>
  inner_join(sigma_mkt_by_ym, by = "ym") |>
  filter(ym %in% daily_all9_yms) |>          
  mutate(across(all_of(unmanaged_cols),
                list(m = ~ . / sigma_mkt),
                .names = "{.col}_m")) |>
  select(ym, all_of(unmanaged_cols), all_of(managed_cols)) |>
  filter(complete.cases(across(everything())))

ym_all <- sort(unique(ext_mat_df$ym))
cat(sprintf("  Extended return matrix: %d months x %d series\n",
            nrow(ext_mat_df), N_EXT))

# 2b. Stock-level turnover map for the net-of-TC objective (DeMiguel eq. 6 / 10)
cat("  Building stock-level turnover map for the net-of-TC objective (DeMiguel eq. 6/10)...\n")
.twb   <- as.data.table(tw_long)[, .(apply_ym, factor, id, w = tw_weight)]
.sigdt <- as.data.table(sigma_mkt_by_ym)[, .(apply_ym = ym, sig = sigma_mkt)]
.retdt <- as.data.table(ret_ym_join)[, .(apply_ym = ret_ym, id, r = ret_exc)]
.twr   <- merge(.twb, .retdt, by = c("apply_ym", "id"), all.x = TRUE); .twr[is.na(r), r := 0]
.cur   <- .twb[, .(apply_ym, factor, id, w_cur = w)]
.prev  <- .twr[, .(apply_ym = floor_date(apply_ym %m+% months(1), "month"),
                   factor, id, w_prev = w, drift = 1 + r)]
.M <- merge(.cur, .prev, by = c("apply_ym", "factor", "id"), all = TRUE)
.M[is.na(w_cur), w_cur := 0]; .M[is.na(w_prev), w_prev := 0]; .M[is.na(drift), drift := 1]
.M <- .M[apply_ym %in% ym_all]
.M <- merge(.M, .sigdt[, .(apply_ym, sig_m = sig)], by = "apply_ym", all.x = TRUE)
.M <- merge(.M, .sigdt[, .(apply_ym = floor_date(apply_ym %m+% months(1), "month"), sig_prev = sig)],
            by = "apply_ym", all.x = TRUE)
.M[, P := w_cur - drift * w_prev]
.M[, Q := w_cur / sig_m - drift * w_prev / sig_prev]
.PW <- dcast(.M, apply_ym + id ~ factor, value.var = c("P", "Q"), fill = 0)
.PW <- merge(.PW, as.data.table(cost_rates)[, .(apply_ym, id, tc_bps)],
             by = c("apply_ym", "id"), all.x = TRUE)
.PW[, tc_bps := fifelse(is.na(tc_bps), mean(tc_bps, na.rm = TRUE), tc_bps), by = apply_ym]
.PW[is.na(tc_bps), tc_bps := mean(.PW$tc_bps, na.rm = TRUE)]
setorder(.PW, apply_ym)
.Pcols <- paste0("P_", factor_meta$factor); .Qcols <- paste0("Q_", factor_meta$factor)
Bmat   <- as.matrix(.PW[, c(.Pcols, .Qcols), with = FALSE]); Bmat[is.na(Bmat)] <- 0  # rows x 18 [a|b]
cvec   <- .PW$tc_bps / 10000                                   # cost rate (fraction of |trade|)
Bmonth <- .PW$apply_ym
rowend <- findInterval(ym_all, Bmonth)                         # # rows with month <= ym_all[i]
cat(sprintf("    turnover map: %d stock-month trade rows x %d coeffs\n", nrow(Bmat), N_EXT))

# Net-of-TC solver: maximise theta'mu - TC(theta) - (gamma/2) theta'Sigma theta s.t. theta>=0.
# Concave objective; smoothed L1 (|x| ~ sqrt(x^2+eps^2)) + analytic gradient + L-BFGS-B box.
# ncol = length(mu): 18 for CMV (uses all of B), 9 for UMV (a-columns only).
solve_theta_tc <- function(mu, Sig, B, cw, Tm, gamma, theta0, eps = 1e-7) {
  negg <- function(th) {
    y <- as.numeric(B %*% th)
    -(sum(mu * th) - 0.5 * gamma * sum(th * (Sig %*% th)) -
        sum(cw * sqrt(y * y + eps * eps)) / max(Tm - 1, 1))
  }
  neggr <- function(th) {
    y <- as.numeric(B %*% th); s <- y / sqrt(y * y + eps * eps)
    -(mu - gamma * as.numeric(Sig %*% th) - as.numeric(crossprod(B, cw * s)) / max(Tm - 1, 1))
  }
  optim(theta0, negg, neggr, method = "L-BFGS-B",
        lower = rep(0, length(mu)), control = list(maxit = 300, factr = 1e8))$par
}

# 2c. Expanding-window net-of-TC CMV
cat("  Solving expanding-window net-of-TC CMV (heavy step; ~thousands of trade rows/month)...\n")
theta_rows <- vector("list", length(ym_all))
theta_prev <- NULL
for (i in seq_along(ym_all)) {
  t_ym   <- ym_all[i]
  window <- ext_mat_df |> filter(ym <= t_ym) |>
    select(all_of(c(unmanaged_cols, managed_cols))) |> as.matrix()
  if (nrow(window) < MIN_WINDOW) next
  mu_ext  <- colMeans(window)
  sig_ext <- cov(window) + diag(1e-8, N_EXT)
  re   <- rowend[i]
  Bsub <- Bmat[seq_len(re), , drop = FALSE]; csub <- cvec[seq_len(re)]
  if (is.null(theta_prev))                                      
    theta_prev <- pmax(tryCatch(quadprog::solve.QP(GAMMA * sig_ext, mu_ext,
                                                   diag(N_EXT), rep(0, N_EXT))$solution,
                                error = function(e) rep(0, N_EXT)), 0)
  theta_hat <- tryCatch(
    solve_theta_tc(mu_ext, sig_ext, Bsub, csub, Tm = i, gamma = GAMMA, theta0 = theta_prev),
    error = function(e) NULL)
  if (is.null(theta_hat)) next
  theta_prev <- theta_hat
  theta_rows[[i]] <- tibble(
    apply_ym = floor_date(t_ym %m+% months(1L), "month"),      
    factor   = rep(factor_meta$factor, 2L),
    param    = rep(c("a", "b"), each = K_FACTORS),
    value    = theta_hat)
  if (i %% 100 == 0) cat(sprintf("    ... %d / %d months solved\n", i, length(ym_all)))
}

cmv_theta <- bind_rows(Filter(Negate(is.null), theta_rows))
cat(sprintf("  QP solved for %d months  |  OOS starts: %s\n",
            n_distinct(cmv_theta$apply_ym),
            format(min(cmv_theta$apply_ym), "%Y-%m")))

# CMV parameter table: average a_k and b_k over OOS period
cmv_params_tbl <- cmv_theta |>
  group_by(factor, param) |>
  summarize(mean_val = mean(value), .groups = "drop") |>
  pivot_wider(names_from = param, values_from = mean_val) |>
  arrange(factor) |>
  mutate(
    `a (base weight)`   = round(a, 4),
    `b (timing coeff.)` = round(b, 4),
    .keep = "unused"
  ) |>
  rename(Factor = factor)

cat("\n  CMV Parameter Estimates (mean over OOS months):\n")
print(cmv_params_tbl)
to_latex(cmv_params_tbl,
         caption = paste0("DeMiguel (2024) CMV: Estimated Factor Weights ",
                          "(Mean over OOS period, $\\gamma=5$, 120-month burn-in). ",
                          "$a_k$ = base weight; $b_k$ = market-volatility timing coefficient."),
         filename = "table4_cmv_params")

# 2c. Effective factor weights: lambda_k(t) = a_k + b_k / sigma_MKT,t
sigma_mkt_lkp <- factors_vol_managed_full |>
  filter(!is.na(mkt_excess_var_lag)) |>
  transmute(apply_ym = floor_date(date, "month"),
            sigma_mkt = sqrt(mkt_excess_var_lag))

cmv_lambda <- cmv_theta |>
  pivot_wider(names_from = param, values_from = value) |>
  inner_join(sigma_mkt_lkp, by = "apply_ym") |>
  mutate(lambda = a + b / sigma_mkt) |>  
  select(apply_ym, factor, lambda)

# 2d. Map to stock weights via JKP constituent weights 
cmv_raw <- tw_long |>
  inner_join(cmv_lambda, by = c("apply_ym", "factor")) |>
  mutate(w_contrib = tw_weight * lambda) 

# Natural QP leverage, no gross normalisation (DeMiguel eq. 4): w_i = sum_k lambda_{k,t} w_{i,k}^JKP.
# The QP (gamma=5) bounds leverage via the variance penalty; figures use common-vol scaling.
cmv_net <- cmv_raw |>
  group_by(apply_ym, id) |>
  summarize(w_cmv = sum(w_contrib, na.rm = TRUE), .groups = "drop") |>
  filter(!is.na(w_cmv))

cat(sprintf("\n  Stocks: %d unique  |  Months: %d\n",
            n_distinct(cmv_net$id), n_distinct(cmv_net$apply_ym)))
precision_audit(cmv_net$w_cmv, "CMV")


# ══════════════════════════════════════════════════════════════════════════════
# UMV -- UNCONDITIONAL MEAN-VARIANCE MULTIFACTOR PORTFOLIO (DeMiguel benchmark)
# ══════════════════════════════════════════════════════════════════════════════
# Same expanding-window QP as CMV but with b_k = 0 (unmanaged factor returns only, constant
# a_k, no vol timing). Isolates the value of conditioning on volatility (CMV vs UMV).
cat("\n--- UMV (unconditional MV benchmark) ---\n")

# Same net-of-TC optimisation as CMV but b_k = 0 (theta = a), using only the a-coefficient (P)
# columns of Bmat. Net-of-TC so the benchmark is fair (DeMiguel optimises both net of costs).
Bumv <- Bmat[, seq_len(K_FACTORS), drop = FALSE]   # a-coefficient columns
umv_rows <- vector("list", length(ym_all))
a_prev <- NULL
for (i in seq_along(ym_all)) {
  t_ym <- ym_all[i]
  Wu <- ext_mat_df |> filter(ym <= t_ym) |> select(all_of(unmanaged_cols)) |> as.matrix()
  if (nrow(Wu) < MIN_WINDOW) next
  mu_u  <- colMeans(Wu); sig_u <- cov(Wu) + diag(1e-8, K_FACTORS)
  re    <- rowend[i]
  Bsub  <- Bumv[seq_len(re), , drop = FALSE]; csub <- cvec[seq_len(re)]
  if (is.null(a_prev))
    a_prev <- pmax(tryCatch(quadprog::solve.QP(GAMMA * sig_u, mu_u,
                                               diag(K_FACTORS), rep(0, K_FACTORS))$solution,
                            error = function(e) rep(0, K_FACTORS)), 0)
  a_hat <- tryCatch(solve_theta_tc(mu_u, sig_u, Bsub, csub, Tm = i, gamma = GAMMA, theta0 = a_prev),
                    error = function(e) NULL)
  if (is.null(a_hat)) next
  a_prev <- a_hat
  umv_rows[[i]] <- tibble(apply_ym = floor_date(t_ym %m+% months(1L), "month"),
                          factor   = factor_meta$factor, a = a_hat)
}
umv_a <- bind_rows(Filter(Negate(is.null), umv_rows))

umv_net <- tw_long |>
  inner_join(umv_a, by = c("apply_ym", "factor")) |>
  mutate(w_contrib = tw_weight * a) |>
  group_by(apply_ym, id) |>
  summarize(w_umv = sum(w_contrib, na.rm = TRUE), .groups = "drop") |>
  filter(!is.na(w_umv))
cat(sprintf("  Stocks: %d unique  |  Months: %d\n",
            n_distinct(umv_net$id), n_distinct(umv_net$apply_ym)))


# ══════════════════════════════════════════════════════════════════════════════
# NET POSITIONS & COMPARISON
# ══════════════════════════════════════════════════════════════════════════════

cat("\n--- Net Positions & Diagnostics ---\n")

# Common evaluation window: comparisons start at the first month all strategies are live.
# CMV/UMV start after their 120-month QP burn-in (OOS from ~1977), later than FVMP, so that
# sets common_start. All share the same universe, JKP weights, factor set and vol-signal source.
# Leverage is natural (FVMP = 1/K average, CMV/UMV = natural QP); figures scale to a common vol.
common_start <- max(min(fvmp_net$apply_ym), min(cmv_net$apply_ym), min(umv_net$apply_ym))

# 3a. Monthly exposure statistics (gross, net, longs, shorts, tiny positions)
fvmp_monthly_stats <- fvmp_net |>
  group_by(apply_ym) |>
  summarize(
    gross_fvmp   = sum(abs(w_fvmp)),
    net_fvmp     = sum(w_fvmp),
    n_long_fvmp  = sum(w_fvmp >  0),
    n_short_fvmp = sum(w_fvmp <  0),
    n_tiny_fvmp  = sum(abs(w_fvmp) > 0 & abs(w_fvmp) < 1e-10),
    .groups = "drop"
  )

cmv_monthly_stats <- cmv_net |>
  group_by(apply_ym) |>
  summarize(
    gross_cmv   = sum(abs(w_cmv)),
    net_cmv     = sum(w_cmv),
    n_long_cmv  = sum(w_cmv >  0),
    n_short_cmv = sum(w_cmv <  0),
    n_tiny_cmv  = sum(abs(w_cmv) > 0 & abs(w_cmv) < 1e-10),
    .groups = "drop"
  )

fvmp_stats_cmn <- fvmp_monthly_stats |> filter(apply_ym >= common_start)
cmv_stats_cmn  <- cmv_monthly_stats  |> filter(apply_ym >= common_start)

cat(sprintf("\n  Average monthly statistics (common window from %s):\n",
            format(common_start, "%Y-%m")))
cat(sprintf("  %-28s  Gross   Net      Longs  Shorts  Tiny(<1e-10)\n", ""))
cat(sprintf("  %-28s  %.3f  %+.4f  %5.0f  %6.0f  %4.0f\n",
            "Factor-Level VMP",
            mean(fvmp_stats_cmn$gross_fvmp),  mean(fvmp_stats_cmn$net_fvmp),
            mean(fvmp_stats_cmn$n_long_fvmp), mean(fvmp_stats_cmn$n_short_fvmp),
            mean(fvmp_stats_cmn$n_tiny_fvmp)))
cat(sprintf("  %-28s  %.3f  %+.4f  %5.0f  %6.0f  %4.0f\n",
            "CMV (DeMiguel 2024)",
            mean(cmv_stats_cmn$gross_cmv),  mean(cmv_stats_cmn$net_cmv),
            mean(cmv_stats_cmn$n_long_cmv), mean(cmv_stats_cmn$n_short_cmv),
            mean(cmv_stats_cmn$n_tiny_cmv)))

# 3b. Weight magnitude density plot
set.seed(42)
p4_wdist <- bind_rows(
  fvmp_net |> filter(apply_ym >= common_start, w_fvmp != 0) |>
    transmute(w = w_fvmp, step = "Factor-Level VMP"),
  cmv_net |> filter(apply_ym >= common_start, w_cmv != 0) |>
    transmute(w = w_cmv, step = "CMV (DeMiguel 2024)")
) |>
  mutate(log10_abs_w = log10(abs(w))) |>
  group_by(step) |>
  slice_sample(n = 200000) |>         
  ungroup() |>
  ggplot(aes(x = log10_abs_w, fill = step, color = step)) +
  geom_density(alpha = 0.35, linewidth = 0.9) +
  geom_vline(xintercept = -10, linetype = "dashed",
             color = "gray40", linewidth = 0.7) +
  annotate("text", x = -10.3, y = Inf,
           label = "1e-10\n(naive drop\nthreshold)",
           hjust = 1, vjust = 1.4, size = 3, color = "gray40") +
  scale_fill_manual(values  = c("Factor-Level VMP" = THESIS_BLUE,
                                "CMV (DeMiguel 2024)"  = THESIS_RED)) +
  scale_color_manual(values = c("Factor-Level VMP" = THESIS_BLUE,
                                "CMV (DeMiguel 2024)"  = THESIS_RED)) +
  labs(
    title    = "Single-Stock Weight Magnitude Distribution",
    subtitle = "Positions left of the dashed line (|w| < 1e-10) are tiny but valid and are kept throughout.",
    x = "log10( |weight| )", y = "Density", fill = NULL, color = NULL
  ) +
  theme_thesis(12) +
  theme(legend.position = "bottom")
print(p4_wdist)
save_plot(p4_wdist, "fig4_weight_dist", width = 9, height = 5)

# 3c. Tiny positions over time (common sample only)
p4_tiny <- inner_join(
  fvmp_monthly_stats |> select(apply_ym, n_tiny_fvmp),
  cmv_monthly_stats |> select(apply_ym, n_tiny_cmv),
  by = "apply_ym"
) |>
  filter(apply_ym >= common_start) |>
  pivot_longer(-apply_ym, names_to = "step", values_to = "n_tiny") |>
  mutate(step = case_when(
    step == "n_tiny_fvmp" ~ "Factor-Level VMP",
    step == "n_tiny_cmv" ~ "CMV (DeMiguel 2024)"
  )) |>
  ggplot(aes(x = apply_ym, y = n_tiny, color = step)) +
  geom_line(linewidth = 0.8) +
  scale_color_manual(values = c("Factor-Level VMP" = THESIS_BLUE,
                                "CMV (DeMiguel 2024)"  = THESIS_RED)) +
  labs(
    title    = "Tiny Positions (|w| < 1e-10) Over Time",
    subtitle = "Kept intact each month -- dropping these corrupts gross / net exposure",
    x = NULL, y = "Count per month", color = NULL
  ) +
  theme_thesis(12) +
  theme(legend.position = "bottom")
print(p4_tiny)
save_plot(p4_tiny, "fig4_tiny_positions", width = 10, height = 4)

# 3d. Long / short position counts over time (mirrored area chart)
pos_counts_long <- bind_rows(
  fvmp_monthly_stats |>
    filter(apply_ym >= common_start) |>
    transmute(apply_ym,
              Longs  = n_long_fvmp,
              Shorts = n_short_fvmp,
              step   = "Factor-Level VMP"),
  cmv_monthly_stats |>
    filter(apply_ym >= common_start) |>
    transmute(apply_ym,
              Longs  = n_long_cmv,
              Shorts = n_short_cmv,
              step   = "CMV (DeMiguel 2024)")
) |>
  pivot_longer(c(Longs, Shorts), names_to = "Leg", values_to = "Count")

p4_pos_counts <- ggplot(pos_counts_long,
                        aes(x = apply_ym, y = Count, fill = Leg)) +
  geom_area(position = "identity", alpha = 0.6) +
  facet_wrap(~step, ncol = 1, scales = "free_y") +
  scale_fill_manual(values = c("Longs" = THESIS_BLUE, "Shorts" = THESIS_RED)) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title    = "Long / Short Position Counts Over Time",
    subtitle = "Breadth of each single-stock strategy. Longs (blue) and Shorts (red) shown as positive counts.",
    x = NULL, y = "Number of stocks", fill = NULL
  ) +
  theme_thesis(12) +
  theme(legend.position = "bottom",
        strip.text = element_text(face = "bold"))
print(p4_pos_counts)
save_plot(p4_pos_counts, "fig4_position_counts", width = 10, height = 7)

# 3f. Monthly portfolio returns on the common sample

fvmp_rets <- fvmp_net |>
  inner_join(ret_ym_join, by = c("apply_ym" = "ret_ym", "id")) |>
  group_by(apply_ym) |>
  summarize(ret_fvmp = sum(w_fvmp * ret_exc, na.rm = TRUE), .groups = "drop")

cmv_rets <- cmv_net |>
  inner_join(ret_ym_join, by = c("apply_ym" = "ret_ym", "id")) |>
  group_by(apply_ym) |>
  summarize(ret_cmv = sum(w_cmv * ret_exc, na.rm = TRUE), .groups = "drop")

umv_rets <- umv_net |>
  inner_join(ret_ym_join, by = c("apply_ym" = "ret_ym", "id")) |>
  group_by(apply_ym) |>
  summarize(ret_umv = sum(w_umv * ret_exc, na.rm = TRUE), .groups = "drop")

# Benchmark = UMV (DeMiguel unconditional MV multifactor portfolio)
# The QP with b_k = 0. Shares CMV's sample, giving a fuller OOS window than the earlier
# JKP 1/K benchmark. Natural leverage.
benchmark_rets <- umv_rets |> rename(ret_benchmark = ret_umv)

perf_both <- fvmp_rets |>
  inner_join(cmv_rets,    by = "apply_ym") |>
  inner_join(benchmark_rets, by = "apply_ym") |>
  filter(apply_ym >= common_start) |>
  arrange(apply_ym)

# Figure-only common-volatility scaling (DeMiguel Fig.3/4). Natural vols differ hugely
# (FVMP ~4%, CMV/UMV ~50%+), so every wealth figure is shown at FVMP's ~4%/yr vol to keep
# curves on an investable scale. Constant rescale, SR-invariant; tables report natural.
target_sd <- sd(perf_both$ret_fvmp)
volmatch  <- function(r) r * (target_sd / sd(r))  

# Annualised arithmetic mean & Sharpe (leverage-invariant).
ann_perf_arith <- function(x, scale = 12) {
  X <- as.matrix(x)
  m <- colMeans(X, na.rm = TRUE) * scale
  s <- apply(X, 2, sd, na.rm = TRUE) * sqrt(scale)
  out <- as.data.frame(rbind(m, s, m / s))
  rownames(out) <- c("Annualized Return", "Annualized Std Dev", "Annualized Sharpe (Rf=0%)")
  out
}

# Scalar annualised helpers (leverage-invariant), shared across steps.
sr_a <- function(r) mean(r) / sd(r) * sqrt(12)   # arithmetic annualised Sharpe (leverage-invariant)
am_a <- function(r) mean(r) * 12                 # arithmetic annualised mean
sd_a <- function(r) sd(r) * sqrt(12)             # annualised SD

xts_both <- xts(
  perf_both |> select(ret_fvmp, ret_cmv, ret_benchmark) |> as.matrix(),
  order.by = perf_both$apply_ym
)
colnames(xts_both) <- c("Factor-Level VMP",
                         "CMV DeMiguel 2024",
                         "UMV (unconditional MV benchmark)")

cat(sprintf("\n  Common sample: %s — %s  (%d months)\n",
            format(common_start, "%Y-%m"),
            format(max(perf_both$apply_ym), "%Y-%m"),
            nrow(perf_both)))

cat("\n=== Factor-Level VMP vs CMV vs UMV: Annualized Performance (natural leverage, arithmetic) ===\n")
perf_ann <- ann_perf_arith(xts_both)

# Add alpha vs UMV (Newey-West 1-lag t) and max drawdown on vol-matched returns. perf_ann
# columns are FVMP / CMV / UMV; UMV alpha vs itself = 0.
mdd_fn <- function(r) { w <- cumprod(1 + r); -min(w / cummax(w) - 1) }    
nw_alpha <- function(r, bench) {                                          
  m  <- lm(r ~ bench)
  ct <- lmtest::coeftest(m, vcov. = sandwich::NeweyWest(m, lag = 1, prewhite = FALSE))
  c(coef(m)[["(Intercept)"]] * 12, ct["(Intercept)", "t value"])
}
.a_fvmp <- nw_alpha(perf_both$ret_fvmp, perf_both$ret_benchmark)
.a_cmv  <- nw_alpha(perf_both$ret_cmv,  perf_both$ret_benchmark)
perf_ann["Alpha vs UMV (ann.)", ]        <- c(.a_fvmp[1], .a_cmv[1], 0)
perf_ann["Alpha t-stat (NW)", ]          <- c(.a_fvmp[2], .a_cmv[2], NA_real_)
perf_ann["Max Drawdown (vol-matched)", ] <- c(mdd_fn(volmatch(perf_both$ret_fvmp)),
                                              mdd_fn(volmatch(perf_both$ret_cmv)),
                                              mdd_fn(volmatch(perf_both$ret_benchmark)))
# Information ratio (alpha / residual vol) vs UMV
ir_vs <- function(r, bench) { m <- lm(r ~ bench); (coef(m)[["(Intercept)"]] * 12) / (sd(resid(m)) * sqrt(12)) }
perf_ann["Information Ratio vs UMV", ] <- c(ir_vs(perf_both$ret_fvmp, perf_both$ret_benchmark),
                                            ir_vs(perf_both$ret_cmv,  perf_both$ret_benchmark), 0)
# Average gross leverag
.umv_gross <- umv_net |> filter(apply_ym >= common_start) |>
  group_by(apply_ym) |> summarize(g = sum(abs(w_umv)), .groups = "drop") |> pull(g) |> mean()
perf_ann["Avg gross leverage", ] <- c(mean(fvmp_stats_cmn$gross_fvmp),
                                      mean(cmv_stats_cmn$gross_cmv), .umv_gross)
print(perf_ann)
to_latex(perf_ann,
         caption = paste0("Annualised Performance (natural leverage): Single-Stock VMP ",
                          "Strategies vs. the UMV Benchmark. Common sample ",
                          format(common_start, "%Y--%m"), " to ",
                          format(max(perf_both$apply_ym), "%Y--%m"), ". ",
                          "FVMP, CMV and UMV share an identical stock universe, JKP ",
                          "constituent weights, factor set and evaluation window; only the ",
                          "timing/allocation rule differs. Leverage is natural; mean/SD/Sharpe ",
                          "and alpha are ARITHMETIC (DeMiguel convention), so Sharpe and the alpha ",
                          "t-stat (Newey-West, 1 lag) are leverage-invariant; the alpha magnitude ",
                          "is at each strategy's own volatility. Max drawdown is on vol-matched ",
                          "returns (comparable across the leverage gap); UMV alpha vs itself = 0."),
         filename = "table4_performance")

# Sharpe-ratio difference tests (stationary block bootstrap)
# One-sided p-values for SR(A) > SR(B) via the Politis-Romano (1994) stationary bootstrap on
# paired monthly returns. Tests whether the FVMP/CMV/UMV ordering is statistically distinguishable.
set.seed(42)
.sb_idx <- function(n, avg_block) {                     
  idx <- integer(0); p <- 1 / avg_block
  while (length(idx) < n) {
    start <- sample.int(n, 1); len <- rgeom(1, p) + 1
    idx <- c(idx, ((start - 1 + (seq_len(len) - 1)) %% n) + 1)
  }
  idx[seq_len(n)]
}
sr_diff_test <- function(rA, rB, B = 5000, avg_block = 6) {
  n <- length(rA)
  # Paired resample (same index for A and B keeps their cross-correlation); one-sided p for
  # H0: SR(A) <= SR(B) = fraction of resampled SR differences at/below 0.
  boot <- replicate(B, { ix <- .sb_idx(n, avg_block); sr_a(rA[ix]) - sr_a(rB[ix]) })
  mean(boot <= 0)
}
e1_tbl <- tibble(
  Comparison = c("FVMP vs UMV", "CMV vs UMV", "FVMP vs CMV"),
  `SR (A)`   = round(c(sr_a(perf_both$ret_fvmp), sr_a(perf_both$ret_cmv), sr_a(perf_both$ret_fvmp)), 3),
  `SR (B)`   = round(c(sr_a(perf_both$ret_benchmark), sr_a(perf_both$ret_benchmark), sr_a(perf_both$ret_cmv)), 3),
  `p (A>B)`  = c(round(sr_diff_test(perf_both$ret_fvmp, perf_both$ret_benchmark), 4),
                 round(sr_diff_test(perf_both$ret_cmv,  perf_both$ret_benchmark), 4),
                 round(sr_diff_test(perf_both$ret_fvmp, perf_both$ret_cmv), 4)))
cat("\n=== Sharpe-ratio difference tests (stationary block bootstrap, one-sided) ===\n")
print(as.data.frame(e1_tbl))
to_latex(e1_tbl,
         caption = paste0("Sharpe-Ratio Difference Tests (stationary block bootstrap, ",
                          "Politis--Romano 1994; one-sided $p$-value for $SR_A > SR_B$, 5{,}000 ",
                          "resamples, mean block 6 months). Tests whether the head-to-head Sharpe ",
                          "gaps among FVMP, CMV and the UMV benchmark are statistically ",
                          "distinguishable on the common evaluation window."),
         filename = "table4b_sr_tests")

# 3g. Cumulative return comparison (three strategies, common sample)
STRAT_LABELS <- c(
  ret_fvmp      = "Factor-Level VMP (stocks)",
  ret_cmv       = "CMV DeMiguel 2024 (stocks)",
  ret_benchmark = "UMV (unconditional MV benchmark)"
)
STRAT_COLORS <- c(
  "Factor-Level VMP (stocks)"        = THESIS_BLUE,
  "CMV DeMiguel 2024 (stocks)"       = THESIS_RED,
  "UMV (unconditional MV benchmark)" = THESIS_GREEN
)
STRAT_LINES <- c(
  "Factor-Level VMP (stocks)"        = "solid",
  "CMV DeMiguel 2024 (stocks)"       = "solid",
  "UMV (unconditional MV benchmark)" = "dashed"
)

p4_cumret <- perf_both |>
  mutate(ret_fvmp = volmatch(ret_fvmp), ret_cmv = volmatch(ret_cmv),
         ret_benchmark = volmatch(ret_benchmark)) |>  
  pivot_longer(-apply_ym, names_to = "step", values_to = "ret") |>
  mutate(step = STRAT_LABELS[step]) |>
  group_by(step) |>
  arrange(apply_ym) |>
  mutate(cum_ret = cumprod(1 + ret)) |>
  ungroup() |>
  ggplot(aes(x = apply_ym, y = cum_ret, color = step, linetype = step)) +
  geom_line(linewidth = 0.95) +
  scale_y_log10(labels = scales::number_format(accuracy = 0.1, suffix = "x")) +
  scale_color_manual(values = STRAT_COLORS) +
  scale_linetype_manual(values = STRAT_LINES) +
  labs(
    title    = "Single-Stock VMP vs. UMV Benchmark: Cumulative Returns",
    subtitle = "Natural leverage, all series scaled to FVMP vol (~4%/yr) for comparability (SR-invariant).",
    x = NULL, y = "Cumulative return (log)", color = NULL, linetype = NULL
  ) +
  theme_thesis(12)
print(p4_cumret)
save_plot(p4_cumret, "fig4_cumret", width = 11, height = 6)


# ══════════════════════════════════════════════════════════════════════════════
# DECOMPOSITION GRID: WHAT DRIVES THE FVMP vs CMV DIFFERENCE?
# ══════════════════════════════════════════════════════════════════════════════
# 2x2 grid (timing signal x cross-factor allocation), all on identical data, universe,
# JKP weights and natural leverage:
#
#                      |  Own-factor signal       |  Market-vol signal
#   Fixed allocation   |  FVMP        (baseline)   |  FVMP-mktvol   (new)
#   QP allocation      |  CMV-ownvol  (new)        |  CMV           (baseline)
#
#   Row contrast (own -> market signal) = signal channel; col contrast (fixed -> QP) =
#   allocation channel. In-sample CMV (full-sample a_k,b_k) vs expanding = estimation noise.
# Fixed cells use the 1/K average (scale = K); QP cells use the natural sum (scale = 1).
cat("\n--- Decomposition Grid (signal x allocation) ---\n")

# Helper: factor-weight table g(apply_ym, factor) -> NATURAL stock weights.
weights_from_g <- function(g_tbl, scale = 1) {
  tw_long |>
    inner_join(g_tbl, by = c("apply_ym", "factor")) |>
    mutate(w_contrib = tw_weight * g) |>                 
    group_by(apply_ym, id) |>
    summarize(w = sum(w_contrib, na.rm = TRUE) / scale, .groups = "drop") |>
    filter(!is.na(w))
}
# Helper: stock weights -> monthly portfolio excess return
rets_from_w <- function(w_tbl) {
  w_tbl |>
    inner_join(ret_ym_join, by = c("apply_ym" = "ret_ym", "id")) |>
    group_by(apply_ym) |>
    summarize(ret = sum(w * ret_exc, na.rm = TRUE), .groups = "drop")
}
# Helper: one CMV QP solve (DeMiguel eq. 6).
solve_qp_once <- function(W, n, gamma = GAMMA, tc_vec = NULL) {
  mu <- colMeans(W); S <- cov(W)
  if (!is.null(tc_vec)) mu <- mu - tc_vec               
  tryCatch(quadprog::solve.QP(gamma * S + diag(1e-8, n), mu, diag(n), rep(0, n))$solution,
           error = function(e) NULL)
}
# Helper: expanding-window or full-sample (in-sample) CMV QP on an extended matrix.
run_cmv_qp <- function(ext_df, umc, mc, expanding = TRUE,
                       gamma = GAMMA, min_window = MIN_WINDOW, tc_vec = NULL) {
  yms <- sort(unique(ext_df$ym)); n <- length(umc) + length(mc)
  mk_row <- function(t_ym, th) tibble(
    apply_ym = floor_date(t_ym %m+% months(1L), "month"),
    factor   = rep(factor_meta$factor, 2L),
    param    = rep(c("a", "b"), each = K_FACTORS),
    value    = th)
  if (!expanding) {                                       
    th <- solve_qp_once(as.matrix(ext_df[c(umc, mc)]), n, gamma = gamma, tc_vec = tc_vec)
    if (is.null(th)) return(tibble())
    return(bind_rows(lapply(yms, mk_row, th = th)))
  }
  out <- vector("list", length(yms))
  for (i in seq_along(yms)) {
    W <- ext_df |> filter(ym <= yms[i]) |> select(all_of(c(umc, mc))) |> as.matrix()
    if (nrow(W) < min_window) next
    th <- solve_qp_once(W, n, gamma = gamma, tc_vec = tc_vec); if (is.null(th)) next
    out[[i]] <- mk_row(yms[i], th)
  }
  bind_rows(Filter(Negate(is.null), out))
}

# FVMP-mktvol: fixed 1/K allocation, market-variance signal
mkt_var_lkp <- factors_vol_managed_full |>
  filter(!is.na(mkt_excess_var_lag)) |>
  transmute(apply_ym = floor_date(date, "month"), mkt_var = mkt_excess_var_lag)
g_fvmp_mkt <- factor_meta |>
  select(factor, c_const) |>
  tidyr::crossing(mkt_var_lkp) |>
  mutate(g = c_const / mkt_var) |>
  select(apply_ym, factor, g)
ret_fvmp_mkt <- weights_from_g(g_fvmp_mkt, scale = K_FACTORS) |> rets_from_w() |>
  rename(ret_fvmp_mkt = ret)

# CMV-ownvol: QP allocation, own-factor volatility signal
managed_own_cols <- paste0(factor_meta$ret_col, "_mo")
ext_own_unm <- jkp_ret_long |>
  inner_join(factor_meta |> select(factor, ret_col), by = "factor") |>
  select(ym, ret_col, ret_jkp) |>
  pivot_wider(names_from = ret_col, values_from = ret_jkp)
ext_own_mo <- jkp_ret_long |>
  inner_join(varlag_long, by = c("ym", "factor")) |>
  filter(!is.na(var_lag), var_lag > 0) |>
  inner_join(factor_meta |> select(factor, ret_col), by = "factor") |>
  transmute(ym, mo_col = paste0(ret_col, "_mo"), val = ret_jkp / sqrt(var_lag)) |>
  pivot_wider(names_from = mo_col, values_from = val)
ext_own_df <- ext_own_unm |>
  inner_join(ext_own_mo, by = "ym") |>
  select(ym, all_of(unmanaged_cols), all_of(managed_own_cols)) |>
  filter(complete.cases(across(everything())))

# own-factor vol sigma_{k,t} for the applied weight
sigma_own_lkp <- factors_vol_managed_full |>
  mutate(apply_ym = floor_date(date, "month")) |>
  select(apply_ym, all_of(factor_meta$var_lag_col)) |>
  pivot_longer(all_of(factor_meta$var_lag_col),
               names_to = "var_lag_col", values_to = "var_lag") |>
  inner_join(factor_meta |> select(factor, var_lag_col), by = "var_lag_col") |>
  filter(!is.na(var_lag), var_lag > 0) |>
  transmute(apply_ym, factor, sigma_k = sqrt(var_lag))

g_cmv_own <- run_cmv_qp(ext_own_df, unmanaged_cols, managed_own_cols, expanding = TRUE) |>
  pivot_wider(names_from = param, values_from = value) |>
  inner_join(sigma_own_lkp, by = c("apply_ym", "factor")) |>
  transmute(apply_ym, factor, g = a + b / sigma_k)         # PRECISION: no rounding
ret_cmv_own <- weights_from_g(g_cmv_own) |> rets_from_w() |> rename(ret_cmv_own = ret)

# CMV in-sample: full-sample (look-ahead) a_k,b_k, market-vol signal
g_cmv_is <- run_cmv_qp(ext_mat_df, unmanaged_cols, managed_cols, expanding = FALSE) |>
  pivot_wider(names_from = param, values_from = value) |>
  inner_join(sigma_mkt_lkp, by = "apply_ym") |>
  transmute(apply_ym, factor, g = a + b / sigma_mkt)
ret_cmv_is <- weights_from_g(g_cmv_is) |> rets_from_w() |> rename(ret_cmv_is = ret)

# CMV (market vol, QP)
g_cmv_gross <- run_cmv_qp(ext_mat_df, unmanaged_cols, managed_cols, expanding = TRUE) |>
  pivot_wider(names_from = param, values_from = value) |>
  inner_join(sigma_mkt_lkp, by = "apply_ym") |>
  transmute(apply_ym, factor, g = a + b / sigma_mkt)
ret_cmv_gross <- weights_from_g(g_cmv_gross) |> rets_from_w() |> rename(ret_cmv = ret)

grid_rets <- fvmp_rets |>                        # ret_fvmp  (own RV  + fixed)
  inner_join(ret_cmv_gross, by = "apply_ym") |>   # ret_cmv   (mkt vol + QP, GROSS)
  inner_join(ret_fvmp_mkt, by = "apply_ym") |>
  inner_join(ret_cmv_own,  by = "apply_ym") |>
  inner_join(ret_cmv_is,   by = "apply_ym") |>
  filter(apply_ym %in% perf_both$apply_ym) |>     
  arrange(apply_ym)

# Annualised stats
grid_mat <- grid_rets |>
  select(ret_fvmp, ret_fvmp_mkt, ret_cmv_own, ret_cmv, ret_cmv_is) |>
  as.matrix()
colnames(grid_mat) <- c("FVMP (own RV, fixed)", "FVMP-mktvol (mkt vol, fixed)",
                        "CMV-ownvol (own vol, QP)", "CMV (mkt vol, QP)",
                        "CMV in-sample (full-sample a,b)")
grid_ann <- ann_perf_arith(xts(grid_mat, order.by = grid_rets$apply_ym))

grid_tbl <- tibble(
  Strategy   = colnames(grid_mat),
  Signal     = c("Own-factor RV", "Market vol", "Own-factor vol", "Market vol", "Market vol"),
  Allocation = c("Fixed", "Fixed", "QP", "QP", "QP (in-sample)"),
  `Ann. Return (%)` = round(as.numeric(grid_ann["Annualized Return", ]) * 100, 2),
  `Ann. SD (%)`     = round(as.numeric(grid_ann["Annualized Std Dev", ]) * 100, 2),
  `Ann. SR`         = round(as.numeric(grid_ann["Annualized Sharpe (Rf=0%)", ]), 3)
)

cat(sprintf("\n  Decomposition grid (Step-1 sample %s — %s, %d months):\n",
            format(min(grid_rets$apply_ym), "%Y-%m"),
            format(max(grid_rets$apply_ym), "%Y-%m"), nrow(grid_rets)))
print(grid_tbl)
to_latex(grid_tbl,
         caption = paste0("Decomposition Grid: Annualised Performance of the Four ",
                          "Signal $\\times$ Allocation Strategies (plus in-sample CMV), at ",
                          "natural leverage. All on identical universe, JKP weights, factor ",
                          "set and common evaluation window; only the timing signal and ",
                          "cross-factor allocation differ. Fixed-allocation cells use the 1/K ",
                          "managed-factor average; QP cells use natural QP leverage. Mean/SD/SR ",
                          "are ARITHMETIC (leverage-invariant), so SRs compare fairly across ",
                          "cells with very different volatilities."),
         filename = "table5_decomposition_grid")

# Compact 2x2 SR matrix
sr <- grid_tbl$`Ann. SR`
grid_2x2 <- tibble(
  `Allocation / Signal` = c("Fixed weights", "QP-estimated"),
  `Own-factor`          = c(sr[1], sr[3]),    # FVMP        , CMV-ownvol
  `Market-vol`          = c(sr[2], sr[4])     # FVMP-mktvol , CMV
)
cat("\n  2x2 Sharpe-ratio grid (signal across, allocation down):\n")
print(grid_2x2)
to_latex(grid_2x2,
         caption = paste0("Decomposition: Annualised Sharpe Ratios by Timing Signal ",
                          "(columns) and Cross-Factor Allocation (rows). Off-diagonal ",
                          "cells are the new intermediate strategies isolating each channel."),
         filename = "table5b_decomposition_2x2")

cat(sprintf("\n  Estimation noise (CMV): expanding-window SR = %.3f vs in-sample SR = %.3f\n",
            sr[4], sr[5]))

# Channel attribution: decompose the FVMP -> CMV Sharpe gap
.signal_fixed <- sr[2] - sr[1]      # own -> market signal, holding FIXED allocation
.signal_qp    <- sr[4] - sr[3]      # own -> market signal, holding QP allocation
.alloc_own    <- sr[3] - sr[1]      # fixed -> QP allocation, holding OWN signal
.alloc_mkt    <- sr[4] - sr[2]      # fixed -> QP allocation, holding MARKET signal
channel_tbl <- tibble(
  Channel = c("Timing signal (own RV -> market vol)",
              "Cross-factor allocation (fixed 1/K -> QP)",
              "Estimation noise (expanding -> in-sample QP)",
              "Total (FVMP -> CMV)"),
  `SR impact` = round(c(mean(c(.signal_fixed, .signal_qp)),
                        mean(c(.alloc_own, .alloc_mkt)),
                        sr[5] - sr[4],
                        sr[4] - sr[1]), 3)
)
cat("\n  Channel attribution of the FVMP -> CMV Sharpe gap (SR points):\n")
print(as.data.frame(channel_tbl))
to_latex(channel_tbl,
         caption = paste0("Channel Attribution of the FVMP$\\to$CMV Sharpe Gap. The timing-signal ",
                          "and allocation channels are each averaged over the two grid paths ",
                          "(holding the other dimension fixed); the estimation-noise channel is the ",
                          "expanding$\\to$in-sample CMV difference. Positive = raises Sharpe. The ",
                          "channels need not sum exactly to the total because the 2$\\times$2 grid ",
                          "is non-additive; 'Total' is the direct FVMP$\\to$CMV Sharpe difference."),
         filename = "table5c_channels")

# Decomposition exhibit: the FVMP vs CMV gap and its drivers
DECOMP_COL <- c(
  "FVMP"                     = THESIS_BLUE,   # anchor (= comparison plot)
  "CMV"                      = THESIS_RED,   # anchor (= comparison plot)
  "UMV benchmark"            = THESIS_GREEN,   # reference (= comparison plot)
  "FVMP-mktvol"              = THESIS_GOLD,   # intermediate
  "CMV-ownvol"               = THESIS_PURPLE,   # intermediate
  "CMV in-sample"            = THESIS_TEAL    # intermediate
)
DECOMP_LTY <- c(
  "FVMP"          = "solid",  "CMV"         = "solid",
  "UMV benchmark" = "dashed", "FVMP-mktvol" = "dashed",
  "CMV-ownvol"    = "dashed", "CMV in-sample" = "dotted"
)
cum_long <- function(df, lab) {
  df |>
    pivot_longer(-apply_ym, names_to = "key", values_to = "ret") |>
    mutate(strat = factor(lab[key], levels = names(DECOMP_COL))) |>
    group_by(strat) |>
    arrange(apply_ym) |>
    mutate(cum_ret = cumprod(1 + ret * (target_sd / sd(ret)))) |>   # figure-only vol-match
    ungroup()
}

# UMV benchmark carried over as the common reference.
p5_grid <- grid_rets |>
  inner_join(perf_both |> select(apply_ym, ret_benchmark), by = "apply_ym") |>
  select(apply_ym, ret_fvmp, ret_cmv, ret_benchmark,
         ret_fvmp_mkt, ret_cmv_own, ret_cmv_is) |>
  cum_long(c(ret_fvmp = "FVMP", ret_cmv = "CMV",
             ret_benchmark = "UMV benchmark",
             ret_fvmp_mkt = "FVMP-mktvol",
             ret_cmv_own  = "CMV-ownvol", ret_cmv_is = "CMV in-sample")) |>
  ggplot(aes(apply_ym, cum_ret, color = strat, linetype = strat)) +
  geom_line(linewidth = 0.9) +
  scale_y_log10(labels = scales::number_format(accuracy = 0.1, suffix = "x")) +
  scale_color_manual(values = DECOMP_COL) +
  scale_linetype_manual(values = DECOMP_LTY) +
  labs(title = "What Drives the FVMP–CMV Gap",
       subtitle = "Intermediates isolate signal, allocation & estimation channels. Scaled to FVMP vol (~4%/yr).",
       x = NULL, y = "Cumulative return (log)", color = NULL, linetype = NULL) +
  theme_thesis(12) +
  theme(legend.position = "right")
print(p5_grid)
save_plot(p5_grid, "fig5_decomposition_grid", width = 11, height = 6)


# ══════════════════════════════════════════════════════════════════════════════
# STEP 3 — FRICTIONS: TRANSACTION COSTS + SHORTING COSTS
# ══════════════════════════════════════════════════════════════════════════════
# Size-scaled cost model, fixed parameters. Applied to FVMP and CMV; UMV shown gross. Wealth curves scaled to FVMP vol.
#
#   ref_mcap_t   = median market cap of the 500 largest stocks in month t
#   tc_bps_i     = min(TC_MAX, TC_BASE + TC_SLOPE * (ref_mcap / me_i)^TC_ALPHA)
#   sc_annual_i  = min(SC_MAX, SC_BASE + SC_SLOPE * (ref_mcap / me_i)^SC_ALPHA)
#   drag_tc_t    = sum_i |w_{i,t} - w_{i,t-1}| * tc_bps_i / 10000     (turnover)
#   drag_sc_t    = sum_{i: w_i<0} |w_{i,t}| * sc_annual_i / 10000 / 12 (borrow)
cat("\n--- Step 3: Frictions (transaction + shorting costs) ---\n")

# TC/SC parameters, me_lkp, cost_rates and compute_frictions() are defined earlier and reused
# here unchanged; compute_frictions() measures turnover against drifted weights.
fvmp_fr <- compute_frictions(fvmp_net |> transmute(apply_ym, id, w = w_fvmp))
cmv_fr  <- compute_frictions(cmv_net  |> transmute(apply_ym, id, w = w_cmv))

# Gross -> net returns + wealth indices on the common window. Returns/drags are natural
# (tables); wealth columns are vol-matched (figure-only), the same scalar on gross & net.
mk_net <- function(gross_tbl, fr_tbl, label) {         # gross_tbl: apply_ym, ret_gross
  gross_tbl |>
    left_join(fr_tbl, by = "apply_ym") |>
    mutate(drag_tc = coalesce(drag_tc, 0), drag_sc = coalesce(drag_sc, 0),
           ret_net_tc = ret_gross - drag_tc,
           ret_net_sc = ret_gross - drag_tc - drag_sc,
           strategy   = label) |>
    filter(apply_ym %in% perf_both$apply_ym) |>
    arrange(apply_ym) |>
    mutate(k_s = target_sd / sd(ret_gross),            # figure-only vol-match scalar
           wealth_gross  = cumprod(1 + ret_gross  * k_s),
           wealth_net_tc = cumprod(1 + ret_net_tc * k_s),
           wealth_net_sc = cumprod(1 + ret_net_sc * k_s))
}
fvmp_netr <- mk_net(fvmp_rets |> rename(ret_gross = ret_fvmp), fvmp_fr, "FVMP (own RV, fixed)")
cmv_netr  <- mk_net(cmv_rets  |> rename(ret_gross = ret_cmv),  cmv_fr,  "CMV (mkt vol, QP)")

# UMV benchmark wealth (gross), vol-matched like the strategies
bench_w <- perf_both |> arrange(apply_ym) |>
  mutate(wealth_bench = cumprod(1 + volmatch(ret_benchmark))) |>
  select(apply_ym, wealth_bench)

fr_plot <- bind_rows(fvmp_netr, cmv_netr) |>
  left_join(bench_w, by = "apply_ym") |>
  mutate(strategy = factor(strategy, levels = c("FVMP (own RV, fixed)", "CMV (mkt vol, QP)")))

# Friction decomposition table (avg annual drag)
drag_tbl <- bind_rows(fvmp_netr, cmv_netr) |>
  group_by(Strategy = strategy) |>
  summarize(`TC drag (%/yr)`    = round(mean(drag_tc) * 12 * 100, 2),
            `SC drag (%/yr)`    = round(mean(drag_sc) * 12 * 100, 2),
            `Total drag (%/yr)` = round(mean(drag_tc + drag_sc) * 12 * 100, 2),
            .groups = "drop")
cat("\n  Average annual friction drag:\n"); print(drag_tbl)
to_latex(drag_tbl,
         caption = paste0("Average annual friction drag (size-scaled",
                          "parameters): transaction costs on turnover and shorting costs on ",
                          "the short leg. Common sample ",
                          format(min(fr_plot$apply_ym), "%Y--%m"), " to ",
                          format(max(fr_plot$apply_ym), "%Y--%m"), "."),
         filename = "table6b_friction_drag")

# Net performance table (gross vs net SR), same estimator as table4/table5
fr_xts_tbl <- fvmp_netr |> select(apply_ym, `FVMP gross` = ret_gross, `FVMP net` = ret_net_sc) |>
  inner_join(cmv_netr |> select(apply_ym, `CMV gross` = ret_gross, `CMV net` = ret_net_sc),
             by = "apply_ym") |>
  inner_join(perf_both |> select(apply_ym, `UMV gross` = ret_benchmark), by = "apply_ym") |>
  arrange(apply_ym)
fr_xts  <- xts(fr_xts_tbl |> select(-apply_ym) |> as.matrix(), order.by = fr_xts_tbl$apply_ym)
fr_perf <- ann_perf_arith(fr_xts)
# Net-of-cost alpha vs UMV (NW t). Benchmark = the UMV-gross column already in fr_xts_tbl.
.fr_bench <- fr_xts_tbl$`UMV gross`
.an_fg <- nw_alpha(fr_xts_tbl$`FVMP gross`, .fr_bench); .an_fn <- nw_alpha(fr_xts_tbl$`FVMP net`, .fr_bench)
.an_cg <- nw_alpha(fr_xts_tbl$`CMV gross`,  .fr_bench); .an_cn <- nw_alpha(fr_xts_tbl$`CMV net`,  .fr_bench)
fr_perf["Alpha vs UMV (ann.)", ] <- c(.an_fg[1], .an_fn[1], .an_cg[1], .an_cn[1], 0)
fr_perf["Alpha t-stat (NW)", ]   <- c(.an_fg[2], .an_fn[2], .an_cg[2], .an_cn[2], NA_real_)
cat("\n  Gross vs net annualized performance:\n"); print(fr_perf)
to_latex(fr_perf,
         caption = paste0("Net-of-Cost Performance (natural leverage): FVMP and CMV gross vs ",
                          "net of transaction and shorting costs (size-scaled",
                          "parameters; no dividend tax). UMV shown gross. Arithmetic mean/SD/Sharpe ",
                          "(leverage-invariant); alpha vs UMV (annualised) with Newey-West (1-lag) ",
                          "t-stat measures the gain that survives costs. Common sample ",
                          format(min(fr_plot$apply_ym), "%Y--%m"), " to ",
                          format(max(fr_plot$apply_ym), "%Y--%m"), "."),
         filename = "table6_frictions")

# Net-of-cost SR-difference tests (stationary block bootstrap; companion to table4b)
umv_fr   <- compute_frictions(umv_net |> transmute(apply_ym, id, w = w_umv))
umv_netr <- umv_rets |> rename(ret_gross = ret_umv) |>
  left_join(umv_fr, by = "apply_ym") |>
  mutate(across(c(drag_tc, drag_sc), ~ coalesce(., 0)),
         ret_net = ret_gross - drag_tc - drag_sc)
net3 <- fvmp_netr |> transmute(apply_ym, FVMP = ret_net_sc) |>
  inner_join(cmv_netr |> transmute(apply_ym, CMV = ret_net_sc), by = "apply_ym") |>
  inner_join(umv_netr |> transmute(apply_ym, UMV = ret_net),    by = "apply_ym") |>
  filter(apply_ym %in% perf_both$apply_ym) |> arrange(apply_ym)
set.seed(42)
net_sr_tbl <- tibble(
  Comparison   = c("FVMP vs UMV", "CMV vs UMV", "FVMP vs CMV"),
  `Net SR (A)` = round(c(sr_a(net3$FVMP), sr_a(net3$CMV), sr_a(net3$FVMP)), 3),
  `Net SR (B)` = round(c(sr_a(net3$UMV), sr_a(net3$UMV), sr_a(net3$CMV)), 3),
  `p (A>B)`    = c(round(sr_diff_test(net3$FVMP, net3$UMV), 4),
                   round(sr_diff_test(net3$CMV,  net3$UMV), 4),
                   round(sr_diff_test(net3$FVMP, net3$CMV), 4)))
cat("\n=== Net-of-cost Sharpe-ratio difference tests (stationary block bootstrap, one-sided) ===\n")
print(as.data.frame(net_sr_tbl))
to_latex(net_sr_tbl,
         caption = paste0("Net-of-Cost Sharpe-Ratio Difference Tests (stationary block bootstrap, ",
                          "Politis--Romano 1994; one-sided $p$-value for $SR_A>SR_B$, 5{,}000 ",
                          "resamples, mean block 6 months). All strategies are NET of transaction ",
                          "and shorting costs (UMV net of its own trading costs). Companion to the ",
                          "gross-Sharpe tests in table4b. Common sample ",
                          format(min(net3$apply_ym), "%Y--%m"), " to ",
                          format(max(net3$apply_ym), "%Y--%m"), "."),
         filename = "table6c_net_sr_tests")

# Friction plot: FVMP & CMV gross vs net in a single panel
fr_band  <- fr_plot |> select(apply_ym, strategy, wealth_gross, wealth_net_sc)
fr_lines <- fr_plot |>
  select(apply_ym, strategy, Gross = wealth_gross, `Net (TC+SC)` = wealth_net_sc) |>
  pivot_longer(c(Gross, `Net (TC+SC)`), names_to = "leg", values_to = "wealth")

STRAT_COL <- c("FVMP (own RV, fixed)" = THESIS_BLUE, "CMV (mkt vol, QP)" = THESIS_RED)

p6_frictions <- ggplot() +
  geom_ribbon(data = fr_band,
              aes(apply_ym, ymin = wealth_net_sc, ymax = wealth_gross, fill = strategy),
              alpha = 0.15) +
  geom_line(data = bench_w,
            aes(apply_ym, wealth_bench, linetype = "UMV (gross)"),
            color = THESIS_GREEN, linewidth = 0.7) +
  geom_line(data = fr_lines,
            aes(apply_ym, wealth, color = strategy, linetype = leg), linewidth = 0.9) +
  scale_color_manual(name = "Strategy", values = STRAT_COL) +
  scale_fill_manual(values = STRAT_COL, guide = "none") +
  scale_linetype_manual(name = NULL,
    values = c("Gross" = "solid", "Net (TC+SC)" = "dashed", "UMV (gross)" = "dotted")) +
  scale_y_log10(labels = scales::number_format(accuracy = 0.1, suffix = "x")) +
  labs(title = "Frictions: Gross vs Net of Transaction + Shorting Costs",
       subtitle = "Size-scaled costs. Shaded band = total cost drag; TC vs SC split in Table 6b.",
       x = NULL, y = "Cumulative return (log)", color = NULL, linetype = NULL) +
  theme_thesis(12) +
  theme(legend.position = "right")
print(p6_frictions)
save_plot(p6_frictions, "fig6_frictions_waterfall", width = 11, height = 6)

# Friction waterfall (TC vs SC stacked ribbons, faceted by strategy)
p6b_frictions <- ggplot(fr_plot, aes(x = apply_ym)) +
  geom_ribbon(aes(ymin = wealth_net_tc, ymax = wealth_gross,
                  fill = "1. Transaction costs"), alpha = 0.45) +
  geom_ribbon(aes(ymin = wealth_net_sc, ymax = wealth_net_tc,
                  fill = "2. Shorting costs"), alpha = 0.45) +
  geom_line(aes(y = wealth_bench, linetype = "UMV (gross)"),
            color = THESIS_GREEN, linewidth = 0.7) +
  geom_line(aes(y = wealth_gross,  color = "Gross"),               linewidth = 0.9) +
  geom_line(aes(y = wealth_net_sc, color = "Net (after TC + SC)"), linewidth = 0.9) +
  facet_wrap(~strategy) +
  scale_fill_manual(name = "Friction layers",
    values = c("1. Transaction costs" = "#FDBF6F", "2. Shorting costs" = "#FB9A99")) +
  scale_color_manual(name = "Performance",
    values = c("Gross" = THESIS_GRAY, "Net (after TC + SC)" = "black")) +
  scale_linetype_manual(name = "Reference",
    values = c("UMV (gross)" = "dashed")) +
  scale_y_log10(labels = scales::number_format(accuracy = 0.1, suffix = "x")) +
  labs(title = "Frictions: Gross-to-Net Decomposition by Strategy",
       subtitle = "Size-scaled costs. Ribbons split TC vs SC; UMV gross reference; vol-matched to ~4%/yr.",
       x = NULL, y = "Cumulative return (log)",
       color = NULL, fill = NULL, linetype = NULL) +
  theme_thesis(12) +
  theme(legend.position = "right")
print(p6b_frictions)
save_plot(p6b_frictions, "fig6b_frictions_by_strategy", width = 12, height = 6)


# ══════════════════════════════════════════════════════════════════════════════
# STEP 3b — NETTING ("trading diversification", DeMiguel 2024)
# ══════════════════════════════════════════════════════════════════════════════
# DeMiguel's rebuttal to Barroso-Detzel (2021): the multifactor portfolio is held as one net
# stock vector w_i = sum_k s_{i,k} (eq. 8), so offsetting trades across factors cancel before
# costs are paid. FVMP and CMV are already netted, so the Step-3 net-of-cost figures are the
# netted case (eq. 10). Here we add the unnetted counterfactual (eq. 11): cost each sleeve
# separately and sum. The gap = the netting benefit.
#
#   sleeve weight  s_{i,k,t} = contrib_{i,k,t} / scale  (scale = K for FVMP, 1 for CMV),
#                  contrib_{i,k,t} = g_{k,t} * w_{i,k,t}^JKP,   sum_k s_{i,k}=w_i
#   netted   TC = sum_i      |w_{i,t}-w_{i,t-1}|       * tc_i/1e4   (eq.10; = Step 3)
#   unnetted TC = sum_k sum_i |s_{i,k,t}-s_{i,k,t-1}| * tc_i/1e4   (eq.11)
# Gross returns are identical netted vs unnetted; only costs differ. Natural leverage.
cat("\n--- Step 3b: Netting (trading diversification) ---\n")

# Unnetted-cost engine on a sleeve-contribution table (data.table for the big joins).
# scale = K_FACTORS for FVMP (1/K average) or 1 for CMV, so sum_k s = the natural net weight.
compute_unnetted <- function(contrib_dt, scale = 1) {  # contrib_dt: apply_ym, factor, id, contrib
  setDT(contrib_dt)
  contrib_dt <- contrib_dt[!is.na(contrib) & contrib != 0]
  contrib_dt[, s := contrib / scale]              
  # per-stock cost rates
  contrib_dt <- merge(contrib_dt, cost_rates, by = c("apply_ym", "id"), all.x = TRUE)
  contrib_dt[, tc_bps        := fifelse(is.na(tc_bps),        mean(tc_bps,        na.rm = TRUE), tc_bps),        by = apply_ym]
  contrib_dt[, sc_annual_bps := fifelse(is.na(sc_annual_bps), mean(sc_annual_bps, na.rm = TRUE), sc_annual_bps), by = apply_ym]
  # drift: stock return earned while the sleeve weight is held (DeMiguel eq. 9)
  contrib_dt <- merge(contrib_dt,
                      as.data.table(ret_ym_join)[, .(apply_ym = ret_ym, id, ret_exc)],
                      by = c("apply_ym", "id"), all.x = TRUE)
  contrib_dt[is.na(ret_exc), ret_exc := 0]

  net_w <- contrib_dt[, .(w = sum(s), ret_exc = ret_exc[1]), by = .(apply_ym, id)]  # net stock weight (+ ret for drift)
  glev  <- contrib_dt[, .(gross_lev_un = sum(abs(s))), by = apply_ym]        # unnetted gross leverage

  # unnetted SC: borrow on every sleeve short
  sc_un <- contrib_dt[s < 0, .(drag_sc_un = sum(abs(s) * sc_annual_bps / 10000 / 12)), by = apply_ym]

  # unnetted TC: per-sleeve turnover vs the drifted prior sleeve weight: s_prev*(1+ret)
  prev_s <- contrib_dt[, .(apply_ym = floor_date(apply_ym %m+% months(1), "month"),
                           factor, id, s_prev = s * (1 + ret_exc), tc_prev = tc_bps)]
  ms <- merge(contrib_dt[, .(apply_ym, factor, id, s, tc_bps)], prev_s,
              by = c("apply_ym", "factor", "id"), all = TRUE)
  ms[is.na(s), s := 0]; ms[is.na(s_prev), s_prev := 0]
  ms[, tc_use := fcoalesce(tc_bps, tc_prev)]
  ms[, tc_use := fifelse(is.na(tc_use), mean(tc_use, na.rm = TRUE), tc_use), by = apply_ym]
  tc_un <- ms[, .(drag_tc_un = sum(abs(s - s_prev) * tc_use / 10000),
                  turn_un    = sum(abs(s - s_prev))), by = apply_ym]

  # netted turnover: per-stock net trade vs drifted prior net weight; diagnostic bar
  prev_w <- net_w[, .(apply_ym = floor_date(apply_ym %m+% months(1), "month"), id, w_prev = w * (1 + ret_exc))]
  mw <- merge(net_w[, .(apply_ym, id, w)], prev_w, by = c("apply_ym", "id"), all = TRUE)
  mw[is.na(w), w := 0]; mw[is.na(w_prev), w_prev := 0]
  tc_net <- mw[, .(turn_net = sum(abs(w - w_prev))), by = apply_ym]

  out <- Reduce(function(a, b) merge(a, b, by = "apply_ym", all = TRUE),
                list(tc_un, sc_un, tc_net, glev))
  for (col in c("drag_tc_un", "drag_sc_un", "turn_un", "turn_net", "gross_lev_un"))
    out[is.na(get(col)), (col) := 0]
  out[]
}

# Sleeve contributions (un-normalised) per strategy: contrib = factor weight x JKP weight
fvmp_contrib <- as.data.table(
  tw_long |> inner_join(fvmp_scaling, by = c("apply_ym" = "ym", "factor")) |>
    transmute(apply_ym, factor, id, contrib = tw_weight * vmp_weight))
cmv_contrib <- as.data.table(
  tw_long |> inner_join(cmv_lambda, by = c("apply_ym", "factor")) |>
    transmute(apply_ym, factor, id, contrib = tw_weight * lambda))
# UMV sleeve contribution = JKP weight x unconditional factor weight a_k (b_k = 0).
umv_contrib <- as.data.table(
  tw_long |> inner_join(umv_a, by = c("apply_ym", "factor")) |>
    transmute(apply_ym, factor, id, contrib = tw_weight * a))

fvmp_un <- compute_unnetted(fvmp_contrib, scale = K_FACTORS)  # FVMP = 1/K average
cmv_un  <- compute_unnetted(cmv_contrib,  scale = 1)          # CMV = natural QP sum
umv_un  <- compute_unnetted(umv_contrib,  scale = 1)          # UMV = natural QP sum (benchmark)

# Gross -> net (netted vs unnetted) on the common window; netted drags reused from Step 3
mk_netting <- function(gross_tbl, fr_netted, un_tbl, label) {   # gross_tbl: apply_ym, ret_gross
  gross_tbl |>
    left_join(fr_netted |> select(apply_ym, drag_tc_net = drag_tc, drag_sc_net = drag_sc), by = "apply_ym") |>
    left_join(un_tbl    |> select(apply_ym, drag_tc_un, drag_sc_un),                        by = "apply_ym") |>
    mutate(across(c(drag_tc_net, drag_sc_net, drag_tc_un, drag_sc_un), ~ coalesce(., 0)),
           ret_net_netted   = ret_gross - drag_tc_net - drag_sc_net,
           ret_net_unnetted = ret_gross - drag_tc_un  - drag_sc_un,
           strategy = label) |>
    filter(apply_ym %in% perf_both$apply_ym) |>
    arrange(apply_ym) |>
    mutate(k_s = target_sd / sd(ret_gross),            # figure-only vol-match scalar (to UMV)
           wealth_gross    = cumprod(1 + ret_gross        * k_s),
           wealth_netted   = cumprod(1 + ret_net_netted   * k_s),
           wealth_unnetted = cumprod(1 + ret_net_unnetted * k_s))
}
fvmp_nt <- mk_netting(fvmp_rets |> rename(ret_gross = ret_fvmp), fvmp_fr, fvmp_un, "FVMP (own RV, fixed)")
cmv_nt  <- mk_netting(cmv_rets  |> rename(ret_gross = ret_cmv),  cmv_fr,  cmv_un,  "CMV (mkt vol, QP)")

# Netting benefit summary (turnover, gross leverage, cost drag, %/yr)
netting_summary <- function(un_tbl, fr_netted, label) {
  un_tbl |>
    left_join(fr_netted |> select(apply_ym, drag_tc_net = drag_tc, drag_sc_net = drag_sc), by = "apply_ym") |>
    filter(apply_ym %in% perf_both$apply_ym) |>
    mutate(across(c(drag_tc_net, drag_sc_net), ~ coalesce(., 0))) |>
    summarize(
      Strategy                   = label,
      `Turnover netted (x/yr)`   = round(mean(turn_net) * 12, 2),
      `Turnover unnetted (x/yr)` = round(mean(turn_un)  * 12, 2),
      `Gross lev. unnetted`      = round(mean(gross_lev_un), 2),
      `TC netted (%/yr)`         = round(mean(drag_tc_net) * 12 * 100, 2),
      `TC unnetted (%/yr)`       = round(mean(drag_tc_un)  * 12 * 100, 2),
      `SC netted (%/yr)`         = round(mean(drag_sc_net) * 12 * 100, 2),
      `SC unnetted (%/yr)`       = round(mean(drag_sc_un)  * 12 * 100, 2),
      `Netting benefit (%/yr)`   = round(mean((drag_tc_un + drag_sc_un) -
                                              (drag_tc_net + drag_sc_net)) * 12 * 100, 2),
      # Relative (leverage-invariant) reduction: the fair cross-strategy comparison; the
      # absolute %/yr above scales with leverage, so it is not comparable directly.
      `Cost reduction (%)`       = round((mean(drag_tc_un + drag_sc_un) -
                                          mean(drag_tc_net + drag_sc_net)) /
                                          mean(drag_tc_un + drag_sc_un) * 100, 1),
      .groups = "drop")
}
netting_tbl <- bind_rows(netting_summary(fvmp_un, fvmp_fr, "FVMP (own RV, fixed)"),
                         netting_summary(cmv_un,  cmv_fr,  "CMV (mkt vol, QP)"),
                         netting_summary(umv_un,  umv_fr,  "UMV (unconditional MV)"))
cat("\n  Netting benefit (trading diversification):\n"); print(as.data.frame(netting_tbl))
to_latex(netting_tbl,
         caption = paste0("Netting (Trading Diversification, DeMiguel 2024): turnover, gross ",
                          "leverage and annual cost drag of the netted single-stock book (eq.~10, ",
                          "our baseline) vs.\\ trading the nine factor sleeves separately (eq.~11). ",
                          "The netting benefit is the cost saved by aggregating offsetting trades ",
                          "across factors before paying. Absolute \\%/yr scales with leverage; the ",
                          "leverage-invariant 'Cost reduction (\\%)' is the fair cross-strategy figure. ",
                          "Common sample ",
                          format(min(fvmp_nt$apply_ym), "%Y--%m"), " to ",
                          format(max(fvmp_nt$apply_ym), "%Y--%m"), "."),
         filename = "table7b_netting_benefit")

# Net-of-cost performance: gross vs netted vs unnetted (same estimator as table4-6)
nt_xts_tbl <- fvmp_nt |>
  transmute(apply_ym, `FVMP gross` = ret_gross,
            `FVMP net (netted)` = ret_net_netted, `FVMP net (unnetted)` = ret_net_unnetted) |>
  inner_join(cmv_nt |>
    transmute(apply_ym, `CMV gross` = ret_gross,
              `CMV net (netted)` = ret_net_netted, `CMV net (unnetted)` = ret_net_unnetted),
    by = "apply_ym") |>
  arrange(apply_ym)
nt_xts  <- xts(nt_xts_tbl |> select(-apply_ym) |> as.matrix(), order.by = nt_xts_tbl$apply_ym)
nt_perf <- ann_perf_arith(nt_xts)
cat("\n  Gross vs net-cost (netted vs unnetted) performance:\n"); print(nt_perf)
to_latex(nt_perf,
         caption = paste0("Net-of-Cost Performance With vs Without Netting (trading ",
                          "diversification). 'Netted' aggregates trades across the nine factors ",
                          "before costing (DeMiguel eq.~10); 'unnetted' costs each factor sleeve ",
                          "separately (eq.~11, the Barroso--Detzel view). Gross returns are ",
                          "identical across the two; only costs differ. Arithmetic mean/SD/Sharpe ",
                          "(leverage-invariant). Common sample ",
                          format(min(fvmp_nt$apply_ym), "%Y--%m"), " to ",
                          format(max(fvmp_nt$apply_ym), "%Y--%m"), "."),
         filename = "table7_netting")

cat(sprintf("\n  Avg gross leverage  netted vs unnetted:  FVMP %.2fx -> %.2fx,  CMV %.2fx -> %.2fx\n",
            mean(fvmp_stats_cmn$gross_fvmp),
            mean(filter(fvmp_un, apply_ym %in% perf_both$apply_ym)$gross_lev_un),
            mean(cmv_stats_cmn$gross_cmv),
            mean(filter(cmv_un,  apply_ym %in% perf_both$apply_ym)$gross_lev_un)))

# Figure 1: wealth curves, gross vs netted vs unnetted (DeMiguel Fig.3 style)
nt_plot <- bind_rows(fvmp_nt, cmv_nt) |>
  select(apply_ym, strategy, Gross = wealth_gross,
         `Net (netted)` = wealth_netted, `Net (unnetted)` = wealth_unnetted) |>
  pivot_longer(c(Gross, `Net (netted)`, `Net (unnetted)`),
               names_to = "series", values_to = "wealth") |>
  mutate(series = factor(series, levels = c("Gross", "Net (netted)", "Net (unnetted)")))
p7_netting <- ggplot(nt_plot, aes(apply_ym, wealth, color = series)) +
  geom_line(linewidth = 0.9) +
  facet_wrap(~strategy) +
  scale_y_log10(labels = scales::number_format(accuracy = 0.1, suffix = "x")) +
  scale_color_manual(values = c("Gross" = THESIS_GRAY, "Net (netted)" = THESIS_GREEN,
                                "Net (unnetted)" = THESIS_RED)) +
  labs(title = "Netting (Trading Diversification): Gross vs Net",
       subtitle = "Netted = trades summed across factors before costs (DeMiguel eq. 10); unnetted = per-sleeve (eq. 11). Gap = netting benefit.",
       x = NULL, y = "Cumulative return (log)", color = NULL) +
  theme_thesis(12)
print(p7_netting)
save_plot(p7_netting, "fig7_netting_wealth", width = 12, height = 6)

# Figure 2: cost-drag bars, netted vs unnetted, split by cost type
bar_df <- netting_tbl |>
  select(Strategy, `TC netted (%/yr)`, `TC unnetted (%/yr)`,
         `SC netted (%/yr)`, `SC unnetted (%/yr)`) |>
  pivot_longer(-Strategy, names_to = "metric", values_to = "pct") |>
  mutate(Cost    = ifelse(grepl("TC", metric), "Transaction cost", "Shorting cost"),
         Netting = ifelse(grepl("unnetted", metric), "Unnetted (per-sleeve)", "Netted (DeMiguel)"))
p7b_netting_bars <- ggplot(bar_df, aes(x = Strategy, y = pct, fill = Netting)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.65) +
  facet_wrap(~Cost) +
  scale_fill_manual(values = c("Netted (DeMiguel)" = THESIS_GOLD,
                               "Unnetted (per-sleeve)" = THESIS_GRAY)) +
  labs(title = "Netting Benefit: Cost Drag With vs Without Trading Diversification",
       subtitle = "Annualised cost drag (%/yr). The gap between the bars is the netting benefit.",
       x = NULL, y = "Cost drag (%/yr)", fill = NULL) +
  theme_thesis(12) +
  theme(legend.position = "bottom")
print(p7b_netting_bars)
save_plot(p7b_netting_bars, "fig7b_netting_bars", width = 11, height = 5)


# ══════════════════════════════════════════════════════════════════════════════
# STEP 4 — IMPLEMENTABILITY VARIANTS
# ══════════════════════════════════════════════════════════════════════════════
# "Can a real investor run it?" Applied to FVMP and CMV. Variants reuse the Step-3 cost engine
# and the return helper; arithmetic SR, figures vol-matched to ~4%/yr.
#   4a Minimum-weight threshold: drop |w| < tau, renormalise; net SR & tracking error.
#   4b Long-only & Index-short overlay vs the long-short baseline.
#   4c Leg decomposition: long vs short vs full (gross), incl. crisis years.
cat("\n--- Step 4: Implementability variants ---\n")

# strategy weight books (natural leverage)
fvmp_w <- fvmp_net |> transmute(apply_ym, id, w = w_fvmp)
cmv_w  <- cmv_net  |> transmute(apply_ym, id, w = w_cmv)

# market excess return (the index-short overlay shorts this in place of single names)
mkt_ret_lkp <- factors_vol_managed_full |>
  transmute(apply_ym = floor_date(date, "month"), mkt_ret = mkt_return_comp) |>
  filter(!is.na(mkt_ret))

# net-of-cost monthly return for an arbitrary stock-weight book (reuses Step-3 helpers)
net_ret_of <- function(w_tbl) {
  rets_from_w(w_tbl) |>
    left_join(compute_frictions(w_tbl), by = "apply_ym") |>
    mutate(drag_tc = coalesce(drag_tc, 0), drag_sc = coalesce(drag_sc, 0),
           ret_net = ret - drag_tc - drag_sc)
}
# sr_a / am_a / sd_a defined earlier (after ann_perf_arith)

# 4a. Minimum-weight threshold
# Drop positions with |w| below tau and renormalise to preserve gross leverage. Tracking
# error = annualised SD of the gross-return deviation from the tau = 0 book.
THRESHOLDS_BP <- c(0, 1, 5, 10)
truncate_w <- function(w_tbl, tau) {
  if (tau <= 0) return(w_tbl)
  w_tbl |>
    group_by(apply_ym) |>
    mutate(g0 = sum(abs(w)),
           w  = if_else(abs(w) < tau, 0, w),
           g1 = sum(abs(w)),
           w  = if_else(g1 > 0, w * g0 / g1, w)) |>
    ungroup() |>
    filter(w != 0) |>
    select(apply_ym, id, w)
}
minweight_grid <- function(w_tbl, label) {
  res <- vector("list", length(THRESHOLDS_BP)); base_gross <- NULL
  for (i in seq_along(THRESHOLDS_BP)) {
    tau <- THRESHOLDS_BP[i] / 10000
    tw  <- if (tau <= 0) w_tbl else truncate_w(w_tbl, tau)
    nr  <- net_ret_of(tw) |> filter(apply_ym %in% perf_both$apply_ym) |> arrange(apply_ym)
    if (i == 1) base_gross <- nr |> transmute(apply_ym, gross0 = ret)
    npos <- tw |> filter(apply_ym %in% perf_both$apply_ym) |>
      count(apply_ym) |> summarize(m = mean(n), .groups = "drop") |> pull(m)
    te <- nr |> inner_join(base_gross, by = "apply_ym") |> mutate(d = ret - gross0) |> pull(d)
    res[[i]] <- tibble(Strategy = label, `Min |w| (bp)` = THRESHOLDS_BP[i],
                       `Avg positions` = round(npos),
                       `Net SR` = round(sr_a(nr$ret_net), 3),
                       `Tracking err (%/yr)` = round(sd_a(te) * 100, 2))
  }
  bind_rows(res)
}
minweight_tbl <- bind_rows(minweight_grid(fvmp_w, "FVMP"), minweight_grid(cmv_w, "CMV"))
cat("\n  Minimum-weight threshold grid:\n"); print(as.data.frame(minweight_tbl))
to_latex(minweight_tbl,
         caption = paste0("Minimum-Weight Threshold: average position count, net-of-cost ",
                          "arithmetic Sharpe and tracking error (vs.\\ the no-threshold book) ",
                          "as economically tiny positions are dropped and weights renormalised ",
                          "to preserve gross leverage. Common sample ",
                          format(min(perf_both$apply_ym), "%Y--%m"), " to ",
                          format(max(perf_both$apply_ym), "%Y--%m"), "."),
         filename = "table8_minweight")

p8_minweight <- minweight_tbl |>
  pivot_longer(c(`Net SR`, `Tracking err (%/yr)`), names_to = "metric", values_to = "value") |>
  ggplot(aes(`Min |w| (bp)`, value, color = Strategy)) +
  geom_line(linewidth = 0.9) + geom_point(size = 2) +
  facet_wrap(~metric, scales = "free_y") +
  scale_color_manual(values = c("FVMP" = THESIS_BLUE, "CMV" = THESIS_RED)) +
  labs(title = "Minimum-Weight Threshold: net Sharpe & tracking error",
       subtitle = paste0("Dropping |w| < threshold and renormalising to preserve gross leverage."),
       x = "Minimum |weight| (bp)", y = NULL, color = NULL) +
  theme_thesis(12) + theme(legend.position = "bottom")
print(p8_minweight)
save_plot(p8_minweight, "fig8_minweight_threshold", width = 11, height = 5)

# 4b. Long-only & Index-short overlay vs Long-short
# Long-only = long leg only (no shorting cost). Index-short = long leg + short the market
# index matched to the short-leg notional, at a cheap index TC (~2 bps) and ~0 borrow.
INDEX_TC_BPS <- 2     # index/futures transaction cost (bps per trade)
INDEX_SC_BPS <- 0     # index short borrow (~0 for futures)
variant_series <- function(w_tbl, label) {
  ls <- net_ret_of(w_tbl)              |> transmute(apply_ym, Variant = "Long-short",  ret_net)
  lo <- net_ret_of(w_tbl |> filter(w > 0)) |> transmute(apply_ym, Variant = "Long-only", ret_net)
  long_book <- w_tbl |> filter(w > 0)
  sn <- w_tbl |> group_by(apply_ym) |> summarize(sn = sum(abs(w[w < 0])), .groups = "drop")
  idx <- rets_from_w(long_book) |> rename(long_ret = ret) |>
    left_join(compute_frictions(long_book) |> select(apply_ym, drag_tc), by = "apply_ym") |>
    left_join(sn,          by = "apply_ym") |>
    left_join(mkt_ret_lkp, by = "apply_ym") |>
    mutate(across(c(drag_tc, sn, mkt_ret), ~ coalesce(., 0))) |>
    arrange(apply_ym) |>
    mutate(sn_prev = lag(sn, default = 0),
           ret_net = (long_ret - sn * mkt_ret) - drag_tc -
                     abs(sn - sn_prev) * INDEX_TC_BPS / 10000 -
                     sn * INDEX_SC_BPS / 10000 / 12) |>
    transmute(apply_ym, Variant = "Index-short", ret_net)
  bind_rows(ls, lo, idx) |> mutate(Strategy = label)
}
impl_long <- bind_rows(variant_series(fvmp_w, "FVMP"), variant_series(cmv_w, "CMV")) |>
  filter(apply_ym %in% perf_both$apply_ym) |>
  mutate(Variant = factor(Variant, levels = c("Long-short", "Long-only", "Index-short")))

impl_tbl <- impl_long |>
  group_by(Strategy, Variant) |>
  summarize(`Net Ann. Ret (%)` = round(am_a(ret_net) * 100, 2),
            `Ann. SD (%)`      = round(sd_a(ret_net) * 100, 2),
            `Net SR`           = round(sr_a(ret_net), 3), .groups = "drop") |>
  arrange(Strategy, Variant)
cat("\n  Implementability variants (net of costs):\n"); print(as.data.frame(impl_tbl))
to_latex(impl_tbl,
         caption = paste0("Implementability Variants (net of costs, arithmetic): long-short ",
                          "baseline vs.\\ long-only (shorts dropped) vs.\\ index-short overlay ",
                          "(single-stock longs + a market-index short matched to the short-leg ",
                          "notional at ", INDEX_TC_BPS, " bps). Common sample ",
                          format(min(perf_both$apply_ym), "%Y--%m"), " to ",
                          format(max(perf_both$apply_ym), "%Y--%m"), "."),
         filename = "table9_implementability")

p9_impl <- impl_long |>
  group_by(Strategy, Variant) |> arrange(apply_ym) |>
  mutate(cum = cumprod(1 + ret_net * (target_sd / sd(ret_net)))) |> ungroup() |>
  ggplot(aes(apply_ym, cum, color = Variant)) +
  geom_line(linewidth = 0.9) +
  facet_wrap(~Strategy) +
  scale_y_log10(labels = scales::number_format(accuracy = 0.1, suffix = "x")) +
  scale_color_manual(values = c("Long-short" = THESIS_BLUE, "Long-only" = THESIS_GREEN,
                                "Index-short" = THESIS_ORANGE)) +
  labs(title = "Implementability: Long-Short vs Long-Only vs Index-Short (net of costs)",
       subtitle = paste0("Net-of-cost wealth, each scaled to ~4%/yr vol (figure-only). ",
                          "Index-short replaces single-name shorts with a cheap market-index short."),
       x = NULL, y = "Cumulative return (log)", color = NULL) +
  theme_thesis(12) + theme(legend.position = "bottom")
print(p9_impl)
save_plot(p9_impl, "fig9_implementability_variants", width = 12, height = 6)

# 4c. Leg decomposition (gross): long vs short vs full
CRISES <- c(2008, 2020, 2022)
leg_series <- function(w_tbl, label) {
  longr  <- rets_from_w(w_tbl |> filter(w > 0)) |> rename(Long  = ret)
  shortr <- rets_from_w(w_tbl |> filter(w < 0)) |> rename(Short = ret)
  fullr  <- rets_from_w(w_tbl)                  |> rename(Full  = ret)
  fullr |> left_join(longr, by = "apply_ym") |> left_join(shortr, by = "apply_ym") |>
    mutate(across(c(Long, Short, Full), ~ coalesce(., 0))) |>
    filter(apply_ym %in% perf_both$apply_ym) |>
    mutate(Strategy = label)
}
leg_all <- bind_rows(leg_series(fvmp_w, "FVMP"), leg_series(cmv_w, "CMV")) |>
  pivot_longer(c(Long, Short, Full), names_to = "Leg", values_to = "ret") |>
  mutate(Leg = factor(Leg, levels = c("Long", "Short", "Full")))

leg_tbl <- leg_all |>
  group_by(Strategy, Leg) |>
  summarize(`Ann. Mean (%)` = round(am_a(ret) * 100, 2),
            `Ann. SD (%)`   = round(sd_a(ret) * 100, 2),
            `Ann. SR`       = round(sr_a(ret), 3), .groups = "drop") |>
  arrange(Strategy, Leg)
cat("\n  Leg decomposition (gross, arithmetic):\n"); print(as.data.frame(leg_tbl))
to_latex(leg_tbl,
         caption = paste0("Leg Decomposition (gross, arithmetic): annualised mean, SD and Sharpe ",
                          "of the long leg, short leg (held short) and full book. The long leg ",
                          "carries the mean return; the short leg mainly reduces volatility. ",
                          "Common sample ", format(min(perf_both$apply_ym), "%Y--%m"), " to ",
                          format(max(perf_both$apply_ym), "%Y--%m"), "."),
         filename = "table10_leg_decomp")

crisis_tbl <- leg_all |>
  mutate(yr = year(apply_ym)) |> filter(yr %in% CRISES) |>
  group_by(Strategy, Leg, yr) |>
  summarize(cumret = round((prod(1 + ret) - 1) * 100, 1), .groups = "drop") |>
  pivot_wider(names_from = yr, values_from = cumret, names_prefix = "Y") |>
  arrange(Strategy, Leg)
cat("\n  Leg performance in crisis years (cumulative %):\n"); print(as.data.frame(crisis_tbl))
to_latex(crisis_tbl,
         caption = paste0("Leg Performance in Crisis Years (cumulative \\% per year): long leg, ",
                          "short leg and full book during the GFC (2008), COVID (2020) and the ",
                          "2022 inflation drawdown."),
         filename = "table10b_leg_crisis")

# Scale all legs by the same per-strategy factor (the full book's vol-match scalar), so
# long + short = full is preserved and curves rank by actual return contribution.
leg_full_sd <- leg_all |> filter(Leg == "Full") |>
  group_by(Strategy) |> summarize(s_full = sd(ret), .groups = "drop")
p10_leg <- leg_all |>
  left_join(leg_full_sd, by = "Strategy") |>
  group_by(Strategy, Leg) |> arrange(apply_ym) |>
  mutate(cum = cumprod(1 + ret * (target_sd / s_full))) |> ungroup() |>
  ggplot(aes(apply_ym, cum, color = Leg)) +
  geom_line(linewidth = 0.9) +
  facet_wrap(~Strategy) +
  scale_y_log10(labels = scales::number_format(accuracy = 0.1, suffix = "x")) +
  scale_color_manual(values = c("Long" = THESIS_BLUE, "Short" = THESIS_RED, "Full" = THESIS_GREEN)) +
  labs(title = "Leg Decomposition: Long vs Short vs Full (gross)",
       subtitle = "Legs share the full-book vol-match factor, so long + short = full. The long leg carries the return.",
       x = NULL, y = "Cumulative return (log)", color = NULL) +
  theme_thesis(12)
print(p10_leg)
save_plot(p10_leg, "fig10_leg_decomposition", width = 12, height = 6)


# ══════════════════════════════════════════════════════════════════════════════
# IMPLEMENTABILITY BRIDGE: gross to net-implementable Sharpe
# ══════════════════════════════════════════════════════════════════════════════
# The whole cost story for each strategy: gross SR, then net SR after (i) costs without
# netting, (ii) costs with netting, (iii) the netted min-weight book, (iv) the long-only +
# index-short variant. The UMV gross SR is the hurdle. The companion table reports the % of
# gross Sharpe retained by the implementable book and whether it still beats the UMV hurdle.
cat("\n--- Implementability bridge ---\n")
# Stages: gross -> net costs (unnetted vs netted) -> two execution variants. Only "Netted +
# min-wt" is cumulative on "Net (netted)"; "Long-only + idx-short" is a separate short-handling.
bridge_get <- function(strat) {
  nt <- if (strat == "FVMP") fvmp_nt else cmv_nt          # gross/netted/unnetted net returns (Step 3b)
  g  <- if (strat == "FVMP") perf_both$ret_fvmp else perf_both$ret_cmv
  mw <- minweight_tbl |> filter(Strategy == strat, `Min |w| (bp)` == 1) |> pull(`Net SR`)
  ix <- impl_tbl      |> filter(Strategy == strat, Variant == "Index-short")  |> pull(`Net SR`)
  tibble(Strategy = strat,
         Stage = c("Gross", "Net (unnetted)", "Net (netted)", "Netted + min-wt", "Long-only + idx-short"),
         SR    = c(sr_a(g), sr_a(nt$ret_net_unnetted), sr_a(nt$ret_net_netted), mw, ix))
}
BRIDGE_LEVELS <- c("Gross", "Net (unnetted)", "Net (netted)", "Netted + min-wt", "Long-only + idx-short")
bridge_tbl <- bind_rows(bridge_get("FVMP"), bridge_get("CMV")) |>
  mutate(Stage = factor(Stage, levels = BRIDGE_LEVELS))
umv_sr_ref <- sr_a(perf_both$ret_benchmark)

# Retention summary. "Netted + min-wt" is the realistic implementable long-short book; we
# report the fraction of gross Sharpe it retains and whether it still beats the UMV hurdle net
# of costs. Long-only + index-short is shown as the cheapest-to-short alternative.
bridge_wide <- bridge_tbl |> pivot_wider(names_from = Stage, values_from = SR)
bridge_summary <- bridge_wide |>
  transmute(
    Strategy,
    `Gross SR`                 = round(Gross, 3),
    `Net SR (netted)`          = round(`Net (netted)`, 3),
    `Net SR (netted+min-wt)`   = round(`Netted + min-wt`, 3),
    `Net SR (LO+idx-short)`    = round(`Long-only + idx-short`, 3),
    `% of gross SR retained`   = round(100 * `Netted + min-wt` / Gross, 1),
    `Beats UMV net?`           = ifelse(`Netted + min-wt` > umv_sr_ref, "Yes", "No")
  )
cat("\n  Implementability bridge (net arithmetic Sharpe by stage):\n")
print(as.data.frame(bridge_wide))
cat(sprintf("  UMV gross Sharpe (hurdle): %.3f\n", umv_sr_ref))
cat("\n  Retention summary (% of gross Sharpe kept by the implementable variant):\n")
print(as.data.frame(bridge_summary))
to_latex(bridge_wide |> mutate(across(where(is.numeric), ~ round(., 3))),
         caption = paste0("Implementability Bridge: net-of-cost arithmetic Sharpe by ",
                          "implementation choice, for FVMP and CMV. From gross, to net of costs ",
                          "without vs.\\ with netting (DeMiguel trading diversification), to the ",
                          "netted 1\\,bp minimum-weight book, to the long-only + market-index-short ",
                          "variant. The UMV gross Sharpe (", round(umv_sr_ref, 2), ") is the hurdle. ",
                          "Common sample ", format(min(perf_both$apply_ym), "%Y--%m"), " to ",
                          format(max(perf_both$apply_ym), "%Y--%m"), "."),
         filename = "table16_implementability_bridge")
to_latex(bridge_summary,
         caption = paste0("Retention of the Gross Edge: net-of-cost Sharpe of the realistic ",
                          "implementable long-short book (netted, 1\\,bp minimum weight), the ",
                          "fraction of the GROSS Sharpe it retains, and whether it still beats the ",
                          "UMV hurdle net of costs. The long-only + index-short variant is shown as ",
                          "the cheapest-to-short alternative (it gives up the short-leg premium)."),
         filename = "table16b_pct_retained")
p15_bridge <- bridge_tbl |>
  ggplot(aes(Stage, SR, fill = Strategy)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.62) +
  geom_hline(yintercept = umv_sr_ref, linetype = "dashed", color = THESIS_GREEN) +
  annotate("text", x = 0.6, y = umv_sr_ref, label = "UMV hurdle",
           vjust = -0.5, hjust = -8, size = 5, color = THESIS_GREEN) +
  scale_fill_manual(values = c("FVMP" = THESIS_BLUE, "CMV" = THESIS_RED)) +
  labs(title = "Implementability: Gross vs. Net Sharpe by Variant",
       subtitle = "Net-of-cost arithmetic Sharpe. Dashed line = UMV hurdle the strategy must beat net of costs.",
       x = NULL, y = "Net Sharpe (arithmetic)", fill = NULL) +
  theme_thesis(12) +
  theme(axis.text.x = element_text(angle = 20, hjust = 1))
print(p15_bridge)
save_plot(p15_bridge, "fig15_implementability_bridge", width = 11, height = 6)


# ══════════════════════════════════════════════════════════════════════════════
# STEP 5 — BREAK-EVEN COST MULTIPLE + TC/SC SENSITIVITY
# ══════════════════════════════════════════════════════════════════════════════
# Cost drag is linear in the cost rates, so net return = gross - kappa*(drag_tc + drag_sc)
# without recomputing frictions (netted drags reused from Step 3). The break-even multiple is
# the kappa at which net Sharpe falls to the UMV gross SR, and to zero. Arithmetic SR.
cat("\n--- Step 5: Break-even cost multiple ---\n")

KAPPA_GRID <- c(0, 0.5, 1, 2, 3, 5, 7.5, 10, 15, 20, 30)
breakeven_series <- function(gross_tbl, gcol, fr_tbl, label) {
  base <- gross_tbl |> transmute(apply_ym, g = .data[[gcol]]) |>
    inner_join(fr_tbl |> transmute(apply_ym, drag = drag_tc + drag_sc), by = "apply_ym") |>
    filter(apply_ym %in% perf_both$apply_ym)
  bind_rows(lapply(KAPPA_GRID, function(k)
    tibble(Strategy = label, kappa = k,
           net_sr  = sr_a(base$g - k * base$drag),
           net_ret = am_a(base$g - k * base$drag))))
}
be_curve <- bind_rows(breakeven_series(fvmp_rets, "ret_fvmp", fvmp_fr, "FVMP"),
                      breakeven_series(cmv_rets,  "ret_cmv",  cmv_fr,  "CMV"))
umv_sr <- sr_a(perf_both$ret_benchmark)
cat(sprintf("  UMV benchmark gross Sharpe (break-even reference): %.3f\n", umv_sr))

# break-even multiple: interpolate kappa where the (monotone-decreasing) net SR hits target
xkappa <- function(df, target) {
  df <- df |> arrange(net_sr)
  if (target < min(df$net_sr) || target > max(df$net_sr)) return(NA_real_)
  approx(x = df$net_sr, y = df$kappa, xout = target, ties = "ordered")$y
}
be_kappa <- be_curve |>
  group_by(Strategy) |>
  group_modify(~ tibble(`Break-even x (= UMV SR)` = round(xkappa(.x, umv_sr), 1),
                        `Break-even x (SR=0)`     = round(xkappa(.x, 0), 1))) |>
  ungroup()
be_sens <- be_curve |>
  filter(kappa %in% c(0.5, 1, 2, 5, 10)) |>
  transmute(Strategy, k = paste0("Net SR ", kappa, "x"), net_sr = round(net_sr, 3)) |>
  pivot_wider(names_from = k, values_from = net_sr)
breakeven_tbl <- be_sens |> left_join(be_kappa, by = "Strategy")
cat("\n  Break-even cost multiple & TC/SC sensitivity:\n"); print(as.data.frame(breakeven_tbl))
to_latex(breakeven_tbl,
         caption = paste0("Break-even Cost Multiple \\& TC/SC Sensitivity: net-of-cost ",
                          "arithmetic Sharpe as baseline transaction + shorting costs are scaled ",
                          "by a multiple. Break-even is the multiple at which net SR falls to the ",
                          "UMV gross SR (", round(umv_sr, 2), ", strategy stops beating the ",
                          "unconditional book) and to zero. Common sample ",
                          format(min(perf_both$apply_ym), "%Y--%m"), " to ",
                          format(max(perf_both$apply_ym), "%Y--%m"), "."),
         filename = "table11_breakeven")

p11_be <- be_curve |>
  ggplot(aes(kappa, net_sr, color = Strategy)) +
  geom_hline(yintercept = umv_sr, linetype = "dashed", color = THESIS_GREEN) +
  geom_hline(yintercept = 0, linetype = "dotted", color = "gray50") +
  geom_line(linewidth = 0.9) + geom_point(size = 2) +
  annotate("text", x = max(KAPPA_GRID), y = umv_sr, label = "UMV SR",
           hjust = 1, vjust = -0.5, size = 5, color = THESIS_GREEN) +
  scale_color_manual(values = c("FVMP" = THESIS_BLUE, "CMV" = THESIS_RED)) +
  labs(title = "Break-even Cost Multiple: net Sharpe vs cost level",
       subtitle = paste0("Net SR as baseline TC+SC are scaled by kappa. Strategy beats UMV ",
                          "until its line crosses the green dashed reference."),
       x = "Cost multiple (x baseline)", y = "Net Sharpe (arithmetic)", color = NULL) +
  theme_thesis(12) + theme(legend.position = "bottom")
print(p11_be)
save_plot(p11_be, "fig11_breakeven", width = 11, height = 5)


# ══════════════════════════════════════════════════════════════════════════════
# STEP 6 — ROBUSTNESS: SUB-PERIODS + EXPANDING-c_k
# CMV gamma x burn-in grid + FVMP RV-window grid
# ══════════════════════════════════════════════════════════════════════════════
cat("\n--- Step 6: Robustness (sub-periods + expanding-c_k + parameter grids) ---\n")

# (a) Sub-period arithmetic Sharpe of the strategies + UMV (does FVMP > CMV > UMV hold across
# regimes?). Three ~equal sub-periods within the common 1977-2025 window.
subperiods <- tibble(
  period = c("1977-1992", "1993-2008", "2009-2025"),
  lo = as.Date(c("1977-01-01", "1993-01-01", "2009-01-01")),
  hi = as.Date(c("1992-12-31", "2008-12-31", "2025-12-31")))
sp_sr <- function(gcol, label) {
  d <- perf_both |> transmute(apply_ym, r = .data[[gcol]])
  bind_rows(lapply(seq_len(nrow(subperiods)), function(i) {
    rr <- d |> filter(apply_ym >= subperiods$lo[i], apply_ym <= subperiods$hi[i]) |> pull(r)
    tibble(Strategy = label, Period = subperiods$period[i], sr = round(sr_a(rr), 3))
  }))
}
subperiod_long <- bind_rows(sp_sr("ret_fvmp", "FVMP"), sp_sr("ret_cmv", "CMV"),
                            sp_sr("ret_benchmark", "UMV")) |>
  mutate(Strategy = factor(Strategy, levels = c("FVMP", "CMV", "UMV")))
subperiod_tbl <- subperiod_long |> pivot_wider(names_from = Period, values_from = sr)
cat("\n  Sub-period arithmetic Sharpe (gross):\n"); print(as.data.frame(subperiod_tbl))
to_latex(subperiod_tbl,
         caption = paste0("Sub-period Robustness: gross arithmetic Sharpe of FVMP, CMV and UMV ",
                          "over three sub-periods of the common evaluation window. Tests whether ",
                          "the FVMP $>$ CMV $>$ UMV ordering is stable across regimes."),
         filename = "table12_subperiod_strategies")

p12_sp <- ggplot(subperiod_long, aes(Period, sr, fill = Strategy)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  scale_fill_manual(values = c("FVMP" = THESIS_BLUE, "CMV" = THESIS_RED, "UMV" = THESIS_GREEN)) +
  labs(title = "Sub-period Robustness: arithmetic Sharpe by regime",
       subtitle = "Gross, leverage-invariant SR over three sub-periods of the common window.",
       x = NULL, y = "Annualised Sharpe (arithmetic)", fill = NULL) +
  theme_thesis(12) + theme(legend.position = "bottom")
print(p12_sp)
save_plot(p12_sp, "fig12_subperiod_strategies", width = 10, height = 5)

# (b) Expanding-window c_k for FVMP (no look-ahead): re-estimate the unit-vol scalar from
# data up to t-1, c_k(t) = sd(f_k | <=t) / sd(unscaled_k | <=t). Tests whether FVMP's edge
# survives OOS scaling of c_k.
exp_sd <- function(x) { n <- seq_along(x); m <- cumsum(x) / n; m2 <- cumsum(x^2) / n
                        sqrt(pmax(m2 - m^2, 0) * n / pmax(n - 1, 1)) }
# f = JKP factor return, u = f / sigma^2_{k,t-1} (var_lag published). c_full_vec is the
# JKP-based normaliser, so the expanding/full-sample ratio is consistent.
c_full_vec <- setNames(factor_meta$c_const, factor_meta$factor)
c_exp_ratio <- jkp_ret_long |>
  inner_join(varlag_long, by = c("ym", "factor")) |>
  filter(!is.na(ret_jkp), !is.na(var_lag), var_lag > 0) |>
  inner_join(tibble(factor = names(c_full_vec), c_full = as.numeric(c_full_vec)), by = "factor") |>
  group_by(factor) |> arrange(ym, .by_group = TRUE) |>
  mutate(ratio = lag(exp_sd(ret_jkp) / exp_sd(ret_jkp / var_lag)) / c_full) |>
  ungroup() |>
  filter(!is.na(ratio)) |>
  select(ym, factor, ratio)
fvmp_exp_rets <- fvmp_scaling |>
  inner_join(c_exp_ratio, by = c("ym", "factor")) |>
  transmute(apply_ym = ym, factor, g = vmp_weight * ratio) |>
  weights_from_g(scale = K_FACTORS) |>
  rets_from_w()

ck_tbl <- tibble(
  Strategy = c("FVMP (full-sample c_k)", "FVMP (expanding c_k, OOS)", "CMV", "UMV"),
  `Gross SR` = c(
    round(sr_a(perf_both$ret_fvmp), 3),
    round(sr_a(fvmp_exp_rets |> filter(apply_ym %in% perf_both$apply_ym) |> pull(ret)), 3),
    round(sr_a(perf_both$ret_cmv), 3),
    round(sr_a(perf_both$ret_benchmark), 3)))
cat("\n  Expanding-c_k robustness (gross arithmetic SR):\n"); print(as.data.frame(ck_tbl))
to_latex(ck_tbl,
         caption = paste0("Expanding-$c_k$ Robustness (Cederburg-style): FVMP gross arithmetic ",
                          "Sharpe with the unit-volatility scalar $c_k$ estimated full-sample ",
                          "(baseline, mild look-ahead) vs.\\ on an expanding window (no look-ahead), ",
                          "with CMV and UMV for reference. Tests whether FVMP's edge over CMV ",
                          "survives out-of-sample estimation of $c_k$. Common sample ",
                          format(min(perf_both$apply_ym), "%Y--%m"), " to ",
                          format(max(perf_both$apply_ym), "%Y--%m"), "."),
         filename = "table13_expanding_ck")

# (c) CMV parameter grid: gamma in {2,5,10} x burn-in {60,120,180} months. Re-runs the CMV QP
# for each cell and reports gross arithmetic SR on the baseline common window, so cells differ
# only in the parameters. Gross-optimal QP; the (gamma=5, burn-in=120) cell = the gross CMV.
cmv_param_sr <- function(gamma, burnin) {
  g_tbl <- run_cmv_qp(ext_mat_df, unmanaged_cols, managed_cols,
                      expanding = TRUE, gamma = gamma, min_window = burnin) |>
    pivot_wider(names_from = param, values_from = value) |>
    inner_join(sigma_mkt_lkp, by = "apply_ym") |>
    transmute(apply_ym, factor, g = a + b / sigma_mkt)   
  r <- weights_from_g(g_tbl) |> rets_from_w() |>
    filter(apply_ym %in% perf_both$apply_ym) |> pull(ret)
  c(n = length(r), sr = sr_a(r))
}
cmv_param_grid <- bind_rows(lapply(c(2, 5, 10), function(g)
  bind_rows(lapply(c(60L, 120L, 180L), function(bw) {
    o <- cmv_param_sr(g, bw)
    tibble(Gamma = g, `Burn-in (mo.)` = bw, Months = as.integer(o[["n"]]),
           `Gross SR` = round(o[["sr"]], 3))
  }))))
cat(sprintf(paste0("\n  CMV gamma x burn-in grid (gross arithmetic SR; baseline cell ",
                   "gamma=5, burn-in=120 should match CMV SR = %.3f):\n"),
            round(sr_a(perf_both$ret_cmv), 3)))
print(as.data.frame(cmv_param_grid))
to_latex(cmv_param_grid,
         caption = paste0("CMV Parameter Robustness: gross arithmetic Sharpe of the ",
                          "single-stock CMV across risk aversion $\\gamma \\in \\{2,5,10\\}$ ",
                          "and expanding-window burn-in $\\in \\{60,120,180\\}$ months, on the ",
                          "baseline common evaluation window. The ($\\gamma=5$, 120-month) cell ",
                          "is the baseline CMV; $Months$ varies slightly as longer burn-ins ",
                          "shorten the OOS sample."),
         filename = "table14_cmv_param_grid")
# Compact gamma (across) x burn-in (down) SR matrix.
cmv_param_2d <- cmv_param_grid |>
  transmute(`Burn-in (mo.)`, Gamma = paste0("gamma=", Gamma), `Gross SR`) |>
  pivot_wider(names_from = Gamma, values_from = `Gross SR`)
cat("\n  CMV SR matrix (gamma across, burn-in down):\n"); print(as.data.frame(cmv_param_2d))
to_latex(cmv_param_2d,
         caption = paste0("CMV Parameter Robustness (compact): gross arithmetic Sharpe by ",
                          "risk aversion $\\gamma$ (columns) and burn-in (rows)."),
         filename = "table14b_cmv_param_2d")

# Line plot of gross SR vs gamma
cmv_base_sr <- round(sr_a(perf_both$ret_cmv), 3)
umv_ref     <- sr_a(perf_both$ret_benchmark)
p13_cmv_grid <- cmv_param_grid |>
  mutate(`Burn-in (mo.)` = factor(`Burn-in (mo.)`, levels = c(60, 120, 180))) |>
  ggplot(aes(x = Gamma, y = `Gross SR`, color = `Burn-in (mo.)`, group = `Burn-in (mo.)`)) +
  geom_hline(yintercept = umv_ref,     linetype = "dotted", color = THESIS_GRAY) +
  geom_hline(yintercept = cmv_base_sr, linetype = "dashed", color = THESIS_GRAY) +
  geom_line(linewidth = 0.9, position = position_dodge(width = 0.6)) +
  geom_point(size = 3, position = position_dodge(width = 0.2)) +
  annotate("text", x = 10, y = umv_ref, label = "UMV hurdle",
           vjust = -0.5, hjust = 1, size = 5, color = THESIS_GRAY) +
  scale_x_continuous(breaks = c(2, 5, 10)) +
  scale_color_manual(values = c("60" = THESIS_GOLD, "120" = THESIS_TEAL, "180" = THESIS_PURPLE)) +
  labs(title = "CMV Parameter Robustness: gross Sharpe vs risk aversion & burn-in",
       subtitle = paste0("Gross arithmetic Sharpe (leverage-invariant, so flat in gamma) on the ",
                          "common window."),
       x = "Risk aversion (gamma)", y = "Gross Sharpe (arithmetic)", color = "Burn-in (mo.)") +
  theme_thesis(12)
print(p13_cmv_grid)
save_plot(p13_cmv_grid, "fig13_cmv_param_grid", width = 9, height = 5)

# (d) FVMP RV-window grid: trailing 1 / 3 / 6-month realized-variance timing signal
rv_window_sr <- function(W) {
  g_tbl <- bind_rows(lapply(seq_len(K_FACTORS), function(j) {
    vc <- sub("_lag$", "", factor_meta$var_lag_col[j])     
    fk <- factor_meta$factor[j]
    # ret = JKP factor return; v = published raw factor variance
    rawv <- factors_vol_managed_full |> transmute(ym = floor_date(date, "month"), v = .data[[vc]])
    d <- jkp_ret_long |> filter(factor == fk) |> select(ym, ret = ret_jkp) |>
      inner_join(rawv, by = "ym") |>
      arrange(ym) |>
      mutate(rv_lag = lag(zoo::rollmeanr(v, W, fill = NA))) |> 
      filter(!is.na(rv_lag), !is.na(ret), rv_lag > 0)
    c_w <- sd(d$ret, na.rm = TRUE) / sd(d$ret / d$rv_lag, na.rm = TRUE)  
    d |> transmute(apply_ym = ym, factor = fk, g = c_w / rv_lag)         
  }))
  r <- weights_from_g(g_tbl, scale = K_FACTORS) |> rets_from_w() |>
    filter(apply_ym %in% perf_both$apply_ym) |> pull(ret)
  c(n = length(r), sr = sr_a(r))
}
rv_window_grid <- bind_rows(lapply(c(1L, 3L, 6L), function(W) {
  o <- rv_window_sr(W)
  tibble(`RV window (mo.)` = W, Months = as.integer(o[["n"]]),
         `Gross SR` = round(o[["sr"]], 3))
}))
cat(sprintf("\n  FVMP RV-window grid (gross arithmetic SR; W=1 should match FVMP SR = %.3f):\n",
            round(sr_a(perf_both$ret_fvmp), 3)))
print(as.data.frame(rv_window_grid))
to_latex(rv_window_grid,
         caption = paste0("FVMP RV-Window Robustness: gross arithmetic Sharpe of the ",
                          "single-stock FVMP when the volatility-timing signal is the trailing ",
                          "1 / 3 / 6-month realized factor variance (lagged one month). The ",
                          "normaliser $c_k$ is re-estimated full-sample per window, so $W=1$ ",
                          "reproduces the baseline FVMP. Common evaluation window."),
         filename = "table15_fvmp_rv_window")

# Line plot of gross SR vs RV window, with a dashed baseline (W=1) reference
fvmp_base_sr <- round(sr_a(perf_both$ret_fvmp), 3)
p14_rv <- rv_window_grid |>
  ggplot(aes(x = `RV window (mo.)`, y = `Gross SR`)) +
  geom_hline(yintercept = fvmp_base_sr, linetype = "dashed", color = THESIS_GRAY) +
  annotate("text", x = 6, y = fvmp_base_sr, label = "baseline (W=1)",
           vjust = 1.5, hjust = 1, size = 5, color = THESIS_GRAY) +
  geom_line(color = THESIS_BLUE, linewidth = 0.9) +
  geom_point(color = THESIS_BLUE, size = 3) +
  scale_x_continuous(breaks = c(1, 3, 6)) +
  labs(title = "FVMP RV-Window Robustness: gross Sharpe vs realized-variance window",
       subtitle = paste0("Arithmetic gross Sharpe on the common window; c_k re-estimated per window."),
       x = "RV window (months)", y = "Gross Sharpe (arithmetic)") +
  theme_thesis(12) + theme(legend.position = "bottom")
print(p14_rv)
save_plot(p14_rv, "fig14_fvmp_rv_window", width = 10, height = 5)


# ══════════════════════════════════════════════════════════════════════════════
# STEP 7 — IMPLEMENTABLE UNIVERSE (TOP-500) + SIGNAL LAG
# ══════════════════════════════════════════════════════════════════════════════
# Two robustness checks:
#   (a) restrict the universe to the 500 largest stocks each month (a tradable large-cap set):
#       does the edge survive once micro-caps are excluded?
#   (b) lag the volatility-timing signal one further month (weight uses the t-2 signal):
#       does timing persist when staler?
# Both reuse the baseline factor-weight tables unchanged and only re-map them onto a
# restricted universe (a) or a staler signal (b), so the "all / baseline" column reproduces
# the headline SRs. Gross and net-of-cost SR reported; net reuses the Step-3 cost engine.
cat("\n--- Step 7: Implementable-universe (top-500) + signal-lag robustness ---\n")

# Baseline factor-weight tables g(apply_ym, factor) for the three headline strategies.
# weights_from_tw(g, tw_long, scale) reproduces fvmp_net / cmv_net / umv_net exactly:
#   FVMP  g = c_k/sigma^2_{k,t-1}  (1/K average -> scale = K_FACTORS)
#   CMV   g = a_k + b_k/sigma_MKT  (natural QP leverage -> scale = 1)
#   UMV   g = a_k                  (unconditional, b_k = 0 -> scale = 1)
g_fvmp_base <- fvmp_scaling |> transmute(apply_ym = ym, factor, g = vmp_weight)
g_cmv_base  <- cmv_lambda   |> transmute(apply_ym, factor, g = lambda)
g_umv_base  <- umv_a        |> transmute(apply_ym, factor, g = a)
strat_scale <- c(FVMP = K_FACTORS, CMV = 1, UMV = 1)
strat_g     <- list(FVMP = g_fvmp_base, CMV = g_cmv_base, UMV = g_umv_base)

# Re-map fixed factor weights g onto a constituent-weight table tw.
weights_from_tw <- function(g_tbl, tw, scale = 1) {
  tw |>
    inner_join(g_tbl, by = c("apply_ym", "factor")) |>
    mutate(w_contrib = tw_weight * g) |>                  
    group_by(apply_ym, id) |>
    summarize(w = sum(w_contrib, na.rm = TRUE) / scale, .groups = "drop") |>
    filter(!is.na(w))
}
# Gross & net arithmetic SR of a stock-weight book on the common evaluation window.
# Net reuses the Step-3 cost engine (size-scaled TC on drifted turnover + SC on shorts).
gross_net_sr <- function(w_tbl) {
  gr <- rets_from_w(w_tbl) |> filter(apply_ym %in% perf_both$apply_ym)
  nr <- gr |> left_join(compute_frictions(w_tbl), by = "apply_ym") |>
    mutate(drag_tc = coalesce(drag_tc, 0), drag_sc = coalesce(drag_sc, 0),
           ret_net = ret - drag_tc - drag_sc)
  c(gross = sr_a(gr$ret), net = sr_a(nr$ret_net))
}

# (a) Top-500 universe 
# Each month keep the 500 largest stocks by market cap. Re-normalise each factor leg within
# the surviving set so every (apply_ym, factor) keeps its full-universe long/short gross,
# isolating "does the bet survive in large caps?" from a mechanical loss of exposure.
top500_ids <- me_lkp |>
  group_by(apply_ym) |>
  slice_max(me, n = 500, with_ties = FALSE) |>
  ungroup() |>
  select(apply_ym, id)
leg_full <- tw_long |>                                    
  group_by(apply_ym, factor) |>
  summarize(L_full = sum(pmax(tw_weight, 0)),
            S_full = sum(pmin(tw_weight, 0)), .groups = "drop")
tw_long_top <- tw_long |>
  semi_join(top500_ids, by = c("apply_ym", "id")) |>
  group_by(apply_ym, factor) |>
  mutate(L_sub = sum(pmax(tw_weight, 0)),
         S_sub = sum(pmin(tw_weight, 0))) |>
  ungroup() |>
  inner_join(leg_full, by = c("apply_ym", "factor")) |>
  mutate(tw_weight = ifelse(tw_weight > 0,
                            tw_weight * ifelse(L_sub > 0, L_full / L_sub, 0),
                            tw_weight * ifelse(S_sub < 0, S_full / S_sub, 0))) |>
  select(apply_ym, factor, id, tw_weight)
cat(sprintf("  Top-500 universe: median %.0f stocks/month (vs %.0f full).\n",
            median((top500_ids |> count(apply_ym))$n),
            median((tw_long |> distinct(apply_ym, id) |> count(apply_ym))$n)))

top500_tbl <- bind_rows(lapply(names(strat_g), function(s) {
  bf <- gross_net_sr(weights_from_tw(strat_g[[s]], tw_long,     strat_scale[[s]]))
  bt <- gross_net_sr(weights_from_tw(strat_g[[s]], tw_long_top, strat_scale[[s]]))
  tibble(Strategy = s,
         `Gross SR (all)`     = round(unname(bf["gross"]), 3),
         `Gross SR (top 500)` = round(unname(bt["gross"]), 3),
         `Net SR (all)`       = round(unname(bf["net"]),   3),
         `Net SR (top 500)`   = round(unname(bt["net"]),   3))
})) |> mutate(Strategy = factor(Strategy, levels = c("FVMP", "CMV", "UMV"))) |> arrange(Strategy)
cat("\n  Top-500 universe robustness (arithmetic SR; 'all' columns reproduce table4/table6):\n")
print(as.data.frame(top500_tbl))
to_latex(top500_tbl,
         caption = paste0("Implementable-Universe Robustness (top 500 stocks): gross and ",
                          "net-of-cost arithmetic Sharpe of FVMP, CMV and UMV when the investable ",
                          "universe is restricted each month to the 500 largest stocks by market ",
                          "capitalisation (an SP500-like, tradable large-cap set), with each factor ",
                          "leg re-normalised within the surviving set. The ``all'' columns use the ",
                          "full single-stock universe and reproduce the headline Sharpes (table4 / ",
                          "table6). Tests whether the edge survives once micro-caps are excluded. ",
                          "Common evaluation window ",
                          format(min(perf_both$apply_ym), "%Y--%m"), " to ",
                          format(max(perf_both$apply_ym), "%Y--%m"), "."),
         filename = "table17_top500_universe")

# Figure: net-of-cost SR (the implementable metric), all vs top-500, by strategy.
top500_long <- top500_tbl |>
  transmute(Strategy, `All stocks` = `Net SR (all)`, `Top 500` = `Net SR (top 500)`) |>
  pivot_longer(c(`All stocks`, `Top 500`), names_to = "Universe", values_to = "sr") |>
  mutate(Universe = factor(Universe, levels = c("All stocks", "Top 500")))
p16_top500 <- ggplot(top500_long, aes(Strategy, sr, fill = Universe)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(aes(label = sprintf("%.2f", sr)), position = position_dodge(width = 0.75),
            vjust = -0.4, size = 3.2) +
  scale_fill_manual(values = c("All stocks" = THESIS_GRAY, "Top 500" = THESIS_BLUE)) +
  labs(title = "Implementable-Universe Robustness: net Sharpe, all stocks vs top 500",
       subtitle = "Net-of-cost arithmetic Sharpe; universe restricted to the 500 largest stocks each month.",
       x = NULL, y = "Net-of-cost Sharpe (arithmetic)", fill = NULL) +
  theme_thesis(12) + theme(legend.position = "bottom")
print(p16_top500)
save_plot(p16_top500, "fig16_top500_universe", width = 10, height = 5)

# (b) One-month signal lag 
# Apply the same factor weights one month later (held with the t-2 signal): shift the
# factor-weight table's apply_ym forward one month while constituent weights and returns
# stay at their correct dates. UMV excluded (a_k is unconditional, so a lag is meaningless).
lag1m <- function(g_tbl) g_tbl |>
  mutate(apply_ym = floor_date(apply_ym %m+% months(1), "month"))
lag_g <- list(FVMP = g_fvmp_base, CMV = g_cmv_base)
lag_tbl <- bind_rows(lapply(names(lag_g), function(s) {
  b <- gross_net_sr(weights_from_tw(lag_g[[s]],        tw_long, strat_scale[[s]]))
  l <- gross_net_sr(weights_from_tw(lag1m(lag_g[[s]]), tw_long, strat_scale[[s]]))
  tibble(Strategy = s,
         `Gross SR (baseline)` = round(unname(b["gross"]), 3),
         `Gross SR (+1m lag)`  = round(unname(l["gross"]), 3),
         `Net SR (baseline)`   = round(unname(b["net"]),   3),
         `Net SR (+1m lag)`    = round(unname(l["net"]),   3))
})) |> mutate(Strategy = factor(Strategy, levels = c("FVMP", "CMV"))) |> arrange(Strategy)
cat("\n  One-month signal-lag robustness (arithmetic SR; 'baseline' reproduces table4/table6):\n")
print(as.data.frame(lag_tbl))
to_latex(lag_tbl,
         caption = paste0("Signal-Lag Robustness (one extra month): gross and net-of-cost ",
                          "arithmetic Sharpe of FVMP and CMV when the volatility-timing signal is ",
                          "lagged one further month. The baseline conditions the holding-month-$t$ ",
                          "weight on the month-$t{-}1$ signal; the lagged variant applies the same ",
                          "weight one month later (the month-$t{-}2$ signal, e.g.\\ a June signal ",
                          "driving an August book), holding constituent weights and returns at their ",
                          "correct dates. UMV is omitted (no volatility signal). Tests the ",
                          "persistence of the timing signal. Common window ",
                          format(min(perf_both$apply_ym), "%Y--%m"), " to ",
                          format(max(perf_both$apply_ym), "%Y--%m"), "."),
         filename = "table18_signal_lag")

# Figure: gross SR (isolates signal decay from cost noise), baseline vs +1-month lag, with
# the gross UMV hurdle.
lag_long <- lag_tbl |>
  transmute(Strategy, Baseline = `Gross SR (baseline)`, `+1-month lag` = `Gross SR (+1m lag)`) |>
  pivot_longer(c(Baseline, `+1-month lag`), names_to = "Signal", values_to = "sr") |>
  mutate(Signal = factor(Signal, levels = c("Baseline", "+1-month lag")))
umv_gross_hurdle <- sr_a(perf_both$ret_benchmark)
p17_lag <- ggplot(lag_long, aes(Strategy, sr, fill = Signal)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.62) +
  geom_text(aes(label = sprintf("%.2f", sr)), position = position_dodge(width = 0.7),
            vjust = -0.4, size = 3.2) +
  geom_hline(yintercept = umv_gross_hurdle, linetype = "dotted", color = THESIS_GRAY) +
  annotate("text", x = 0.6, y = umv_gross_hurdle, label = "UMV hurdle (gross)",
           vjust = -0.5, hjust = 0, size = 3.2, color = THESIS_GRAY) +
  scale_fill_manual(values = c("Baseline" = THESIS_BLUE, "+1-month lag" = THESIS_GOLD)) +
  labs(title = "Signal-Lag Robustness: gross Sharpe, baseline vs one-month-lagged signal",
       subtitle = "Gross arithmetic Sharpe (isolates signal persistence); timing signal lagged one extra month.",
       x = NULL, y = "Gross Sharpe (arithmetic)", fill = NULL) +
  theme_thesis(12) + theme(legend.position = "bottom")
print(p17_lag)
save_plot(p17_lag, "fig17_signal_lag", width = 10, height = 5)


cat("\n  Part 4 complete.\n")


# ══════════════════════════════════════════════════════════════════════════════
# CORRELATION MATRIX OF RECONSTRUCTED FACTOR RETURNS (data-section exhibit)
# ══════════════════════════════════════════════════════════════════════════════
# Upper-triangular correlation heatmap of the nine JKP-reconstructed factor returns
# (jkp_ret_long): strict upper triangle, printed coefficients, diverging red/white/blue fill.
# Computed on the sample where all nine factors are present.
cat("\n--- Correlation matrix of reconstructed (JKP) factor returns ---\n")

fac_lev   <- factor_meta$factor                       
corr_wide <- jkp_ret_long |>
  pivot_wider(names_from = factor, values_from = ret_jkp) |>
  arrange(ym) |>
  select(ym, all_of(fac_lev)) |>
  filter(complete.cases(across(all_of(fac_lev)))) |>   
  filter(ym > ymd("1967-04-30"))                       
corr_period <- range(corr_wide$ym)
corr_mat    <- cor(corr_wide |> select(all_of(fac_lev)))   
cat(sprintf("  Sample: %s - %s  (%d months, all 9 factors present)\n",
            format(corr_period[1], "%Y-%m"), format(corr_period[2], "%Y-%m"), nrow(corr_wide)))
print(round(corr_mat, 2))

# Long form, strict upper triangle (j > i)
corr_long <- as.data.frame(as.table(corr_mat), stringsAsFactors = FALSE) |>
  rename(row = Var1, col = Var2, corr = Freq) |>
  filter(match(col, fac_lev) > match(row, fac_lev)) |>                 
  mutate(row = factor(row, levels = rev(fac_lev[-length(fac_lev)])),   
         col = factor(col, levels = fac_lev[-1]))                      

p18_corr <- ggplot(corr_long, aes(col, row, fill = corr)) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.2f", corr)), size = 3, colour = "grey15") +
  scale_fill_gradient2(low = THESIS_BLUE, mid = "white", high = THESIS_RED,
                       midpoint = 0, limits = c(-1, 1),
                       breaks = c(-1, -0.5, 0, 0.5, 1), name = "Corr") +
  scale_x_discrete(position = "top") +
  scale_y_discrete(expand = expansion(add = c(0.6, 0.15))) +
  coord_fixed() +
  labs(title = "Correlation Matrix of Reconstructed Factor Returns",
       subtitle = sprintf("Monthly reconstructed (JKP) factor excess returns, %s -- %s",
                          format(corr_period[1], "%b %Y"), format(corr_period[2], "%b %Y")),
       x = NULL, y = NULL) +
  theme_thesis(12) +
  theme(plot.subtitle = element_text(colour = THESIS_GRAY, size = rel(0.85),
                                     margin = margin(b = 26)),  
        panel.grid    = element_blank(),                        
        axis.text.x   = element_text(angle = 45, hjust = 0),
        axis.ticks    = element_blank(),
        legend.position   = "right",
        legend.key.height = unit(1.1, "cm"),
        plot.margin   = margin(t = 8, r = 10, b = 8, l = 10))
print(p18_corr)
save_plot(p18_corr, "fig18_factor_correlation", width = 9, height = 7.5)

cat("\n  Correlation matrix figure complete.\n")


# ══════════════════════════════════════════════════════════════════════════════
# STEP 8 — ARE FVMP AND CMV THE SAME BET? CORRELATION + 50/50 EQUAL-RISK BLEND
# ══════════════════════════════════════════════════════════════════════════════
# The comparison ends in a statistical tie (table4b / table6c). If the two designs are not
# perfectly correlated, a blend diversifies the design risk itself. This step reports:
#   (a) correlation of FVMP and CMV monthly returns (gross and net) on the common window;
#   (b) a 50/50 equal-risk blend: each strategy scaled to a common vol, then averaged (net
#       returns scaled by the same constant);
#   (c) block-bootstrap tests of blend > FVMP.
# Reuses perf_both (gross), net3 (net, Step 3), sr_a and sr_diff_test.
cat("\n--- Step 8: FVMP-CMV correlation + 50/50 equal-risk blend ---\n")

blend_df <- perf_both |>
  select(apply_ym, f_g = ret_fvmp, c_g = ret_cmv, u_g = ret_benchmark) |>
  inner_join(net3 |> select(apply_ym, f_n = FVMP, c_n = CMV, u_n = UMV), by = "apply_ym") |>
  arrange(apply_ym)

# Equal-risk scalars from each strategy's full-sample gross volatility
k_f <- 1 / sd(blend_df$f_g)
k_c <- 1 / sd(blend_df$c_g)
blend_df <- blend_df |>
  mutate(b_g = 0.5 * (f_g * k_f + c_g * k_c),
         b_n = 0.5 * (f_n * k_f + c_n * k_c))

cor_g <- cor(blend_df$f_g, blend_df$c_g)
cor_n <- cor(blend_df$f_n, blend_df$c_n)
cat(sprintf("  Corr(FVMP, CMV) monthly returns:  gross = %.3f   net = %.3f\n", cor_g, cor_n))

set.seed(42)
blend_tbl <- tibble(
  Strategy   = c("FVMP", "CMV", "50/50 blend (equal risk)"),
  `Gross SR` = round(c(sr_a(blend_df$f_g), sr_a(blend_df$c_g), sr_a(blend_df$b_g)), 3),
  `Net SR`   = round(c(sr_a(blend_df$f_n), sr_a(blend_df$c_n), sr_a(blend_df$b_n)), 3))
cat("\n  50/50 equal-risk blend of FVMP and CMV (arithmetic SR, common window):\n")
print(as.data.frame(blend_tbl))
cat(sprintf("  Bootstrap p (blend > FVMP):  gross = %.4f   net = %.4f\n",
            sr_diff_test(blend_df$b_g, blend_df$f_g),
            sr_diff_test(blend_df$b_n, blend_df$f_n)))
to_latex(blend_tbl,
         caption = paste0("Design Diversification: gross and net-of-cost arithmetic Sharpe of a ",
                          "50/50 equal-risk blend of FVMP and CMV (each scaled to a common ",
                          "volatility before averaging; net returns scaled by the same constant). ",
                          "Correlation of monthly returns: gross ", sprintf("%.2f", cor_g),
                          ", net ", sprintf("%.2f", cor_n), ". Common sample ",
                          format(min(blend_df$apply_ym), "%Y--%m"), " to ",
                          format(max(blend_df$apply_ym), "%Y--%m"), "."),
         filename = "table19_blend")

cat("\n  Step 8 complete.\n")


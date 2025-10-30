#-------------------------------------------------------------------------------
# Importerar och städar data
#-------------------------------------------------------------------------------
# Laddar olika paket.
suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(ggplot2)
  library(ggrepel)
  library(tidyr)
  library(lubridate)
  library(stringr)
  library(lawstat)
  library(zoo)
  library(readr)
  library(PerformanceAnalytics)
  library(data.table)
  library(tibble)
  library(scales)
  library(broom)
  library(car)
  library(lmtest)
  library(sandwich)
  library(glmnet)
  library(caret)
  library(purrr)
  library(MASS)
  library(rlang)   # <- behövs för sym()
})

# Importerar datasetet för fonder.
Funds <- read_excel("Funds.xlsx")

# Konverterar monthly return och monthly gross return från procent till decimal.
Funds <- Funds %>%
  mutate(
    across(starts_with("Monthly Return"), ~ . / 100),
    across(starts_with("Monthly Gross Return"), ~ . / 100)
  )

# Importerar datasetet för SIXPRX och konverterar datum.
SIXPRX <- read_excel("SIXPRX.xlsx") %>%
  mutate(Date = as.Date(paste0(Datum, "-01"), format = "%Y-%m-%d"))

# Importerar datasetet för STIBOR1M och konverterar till ett numeriskt format.
STIBOR1M <- read_excel("STIBOR1M.xlsx") %>%
  mutate(STIBOR1M = as.numeric(STIBOR1M))

# Funktion för att omstrukturera data till ett långt format.
reshape_funds <- function(data, col_pattern, value_name) {
  data %>%
    pivot_longer(
      cols = starts_with(col_pattern),
      names_to = "Month",
      values_to = value_name
    ) %>%
    mutate(
      Date = ymd(paste0(str_extract(Month, "\\d{4}-\\d{2}"), "-01"))
    ) %>%
    dplyr::select(Name, Date, all_of(value_name), Management) %>%
    group_by(Name, Date, Management) %>%
    summarise(
      !!sym(value_name) := mean(!!sym(value_name), na.rm = TRUE),
      .groups = 'drop'
    )
}

# Omstrukturerar netto- och bruttoavkastning.
Funds_long_net <- reshape_funds(Funds, "Monthly Return", "Monthly_Return_Net")
Funds_long_gross <- reshape_funds(Funds, "Monthly Gross Return", "Monthly_Return_Gross")

# Tar bort rader som saknar Monthly_Return_Net.
Funds_long_net <- Funds_long_net %>%
  filter(!is.na(Monthly_Return_Net))

# Undersöker block av sammanhängade månader (netto).
Funds_long_net <- Funds_long_net %>%
  group_by(Name) %>%
  arrange(Date) %>%
  mutate(
    month_gap = as.numeric(difftime(Date, lag(Date), units = "days")) / 30.4375,
    block_id  = cumsum(if_else(is.na(month_gap) | month_gap > 1.5, 1, 0))
  ) %>%
  ungroup()

# Kollar blocklängder och behåller endast fonder med block >= 36(netto).
block_sizes_net <- Funds_long_net %>%
  group_by(Name, block_id) %>%
  summarise(block_length = n(), .groups= "drop") %>%
  group_by(Name) %>%
  summarise(longest_consecutive_block = max(block_length), .groups = "drop")

passed_net_funds <- block_sizes_net %>%
  filter(longest_consecutive_block >= 36) %>%
  pull(Name)

# Sparar filtrerad version.
Funds_long_net_filtered <- Funds_long_net %>%
  filter(Name %in% passed_net_funds) %>%
  dplyr::select(-month_gap, -block_id)

# Tar bort rader som saknar Monthly_Return_Gross.
Funds_long_gross <- Funds_long_gross %>%
  filter(!is.na(Monthly_Return_Gross))

# Kollar block av sammanhängande månader (brutto).
Funds_long_gross <- Funds_long_gross %>%
  group_by(Name) %>%
  arrange(Date) %>%
  mutate(
    month_gap = as.numeric(difftime(Date, lag(Date), units = "days")) / 30.4375,
    block_id = cumsum(if_else(is.na(month_gap) | month_gap > 1.5, 1, 0))
  ) %>%
  ungroup()

# Kollar blocklängder och behåller endast fonder med block >= 36 (brutto).
block_sizes_gross <- Funds_long_gross %>%
  group_by(Name, block_id) %>%
  summarise(block_length = n(), .groups = "drop") %>%
  group_by(Name) %>%
  summarise(longest_consecutive_block = max(block_length), .groups = "drop")

passed_gross_funds <- block_sizes_gross %>%
  filter(longest_consecutive_block >= 36) %>%
  pull(Name)

# Sparar filtrerad version.
Funds_long_gross_filtered <- Funds_long_gross %>%
  filter(Name %in% passed_gross_funds) %>%
  dplyr::select(-month_gap, -block_id)

# Slår ihop net och gross data med full_join.
Funds_long <- full_join(
  Funds_long_net_filtered,
  Funds_long_gross_filtered,
  by = c("Name", "Date", "Management")
)

# Exkluderar rader där netto eller brutto är NA (inga rader med båda NA finns kvar).
Funds_long <- Funds_long %>%
  filter(!is.na(Monthly_Return_Net) & !is.na(Monthly_Return_Gross))

net_funds_after_filter <- unique(Funds_long_net_filtered$Name)
cat("\nAntal fonder som klarade 36-månadersfiltret för netto:", length(net_funds_after_filter), "\n")

gross_funds_after_filter <- unique(Funds_long_gross_filtered$Name)
cat("\nAntal fonder som klarade 36-månadersfiltret för brutto:", length(gross_funds_after_filter), "\n")

final_funds <- unique(Funds_long$Name)
cat("\nAntal fonder som finns kvar i det sammanslagna 'Funds_long':", length(final_funds), "\n")

# Kontrollerar saknade värden 
total_rows <- nrow(Funds_long)
na_net  <- sum(is.na(Funds_long$Monthly_Return_Net))
na_gross <- sum(is.na(Funds_long$Monthly_Return_Gross))
na_both <- sum(is.na(Funds_long$Monthly_Return_Net) & is.na(Funds_long$Monthly_Return_Gross))

cat("Totalt antal rader:", total_rows, "\n")
cat("Antal NA i Monthly_Return_Net:", na_net, "\n")
cat("Antal NA i Monthly_Return_Gross:", na_gross, "\n")
cat("Antal rader där båda är NA:", na_both, "\n")

#-------------------------------------------------------------------------------
# Deskriptiv statistik
#-------------------------------------------------------------------------------

# Använder hjälpfunktion för att beräkna månadsvis snittavkastning.
compute_monthly_avg_returns <- function(data, mgmt = NULL) {
  if (!is.null(mgmt)) {
    data <- data %>% filter(Management == mgmt)
  }
  data %>%
    group_by(Date) %>%
    summarise(
      Monthly_Avg_Return_Net = mean(Monthly_Return_Net, na.rm = TRUE) * 100,
      Monthly_Avg_Return_Gross = mean(Monthly_Return_Gross, na.rm = TRUE) * 100,
      .groups = "drop"
    )
}

# Hjälpfunktion som sammanfatar månatlig snittsavkastning till medelvärde och std (netto/brutto).
compute_overall_stats_from_monthly <- function(data, mgmt_label, name_label) {
  data %>%
    summarise(
      Mean_Return_Net = mean(Monthly_Avg_Return_Net, na.rm = TRUE),
      Std_Dev_Return_Net = sd(Monthly_Avg_Return_Net, na.rm = TRUE),
      Mean_Return_Gross = mean(Monthly_Avg_Return_Gross, na.rm = TRUE),
      Std_Dev_Return_Gross = sd(Monthly_Avg_Return_Gross, na.rm = TRUE)
    ) %>%
    mutate(
      Category = name_label,
      Name = name_label,
      Management = mgmt_label
    )
}

# Individuella fonder (månadsvis),
average_std_funds_combined <- Funds_long %>%
  group_by(Name, Management) %>%
  summarise(
    Mean_Return_Net = mean(Monthly_Return_Net, na.rm = TRUE) * 100,
    Std_Dev_Return_Net = sd(Monthly_Return_Net, na.rm = TRUE) * 100,
    Mean_Return_Gross = if (all(is.na(Monthly_Return_Gross))) NA else mean(Monthly_Return_Gross, na.rm = TRUE) * 100,
    Std_Dev_Return_Gross = if (all(is.na(Monthly_Return_Gross))) NA else sd(Monthly_Return_Gross, na.rm = TRUE) * 100,
    .groups = "drop"
  ) %>%
  mutate(Category = "Individual Funds")

# Månadsvis snitt för aktiva, passiva och alla fonder.
monthly_active_returns <- compute_monthly_avg_returns(Funds_long, mgmt = "Active")
monthly_passive_returns <- compute_monthly_avg_returns(Funds_long, mgmt = "Passive")
monthly_all_funds_returns <- compute_monthly_avg_returns(Funds_long, mgmt = NULL)

overall_active_funds_stats <- compute_overall_stats_from_monthly(
  monthly_active_returns, 
  mgmt_label = "Active", 
  name_label = "Overall Active Funds"
)

overall_passive_funds_stats <- compute_overall_stats_from_monthly(
  monthly_passive_returns, 
  mgmt_label = "Passive", 
  name_label = "Overall Passive Funds"
)

overall_all_funds_stats <- compute_overall_stats_from_monthly(
  monthly_all_funds_returns, 
  mgmt_label = "All", 
  name_label = "Overall All Funds"
)

# Hjälpfunktion för indexdata (SIXPRX, STIBOR).
compute_monthly_index_stats <- function(df, ret_col, index_name) {
  df %>%
    summarise(
      Mean_Return_Net = mean({{ ret_col }} * 100, na.rm = TRUE),
      Std_Dev_Return_Net = sd({{ ret_col }} * 100, na.rm = TRUE)
    ) %>%
    mutate(
      Mean_Return_Gross = Mean_Return_Net,
      Std_Dev_Return_Gross = Std_Dev_Return_Net,
      Name = index_name,
      Category = index_name,
      Management = NA_character_
    )
}

# SIXPRX
SIXPRX_stats <- compute_monthly_index_stats(
  df = SIXPRX,
  ret_col = Avkastning,
  index_name = "SIXPRX"
)

# STIBOR1M 
STIBOR_stats <- compute_monthly_index_stats(
  df = STIBOR1M,
  ret_col = STIBOR1M,
  index_name = "STIBOR1M"
)

# Slår ihop allt.
final_stats_combined <- bind_rows(
  average_std_funds_combined,
  overall_active_funds_stats,
  overall_passive_funds_stats,
  overall_all_funds_stats,   
  SIXPRX_stats,
  STIBOR_stats
)

print(final_stats_combined)

# Gör samma sak för final_stats_combined_yearly.

# Funktion för att beräkna individfonderna årsvis (geometrisk).
compute_average_std_funds_yearly <- function(data) {
  data %>%
    mutate(Year = year(Date)) %>%
    group_by(Name, Management, Year) %>%
    filter(n() == 12) %>%
    summarise(
      Geom_Yearly_Net = (prod(1 + Monthly_Return_Net) - 1) * 100,
      Geom_Yearly_Gross = (prod(1 + Monthly_Return_Gross) - 1) * 100,
      .groups = "drop"
    ) %>%
    group_by(Name, Management) %>%
    summarise(
      Mean_Return_Net = mean(Geom_Yearly_Net, na.rm = TRUE),
      Std_Dev_Return_Net = sd(Geom_Yearly_Net, na.rm = TRUE),
      Mean_Return_Gross = mean(Geom_Yearly_Gross, na.rm = TRUE),
      Std_Dev_Return_Gross = sd(Geom_Yearly_Gross, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(Category = "Individual Funds (Yearly, Geom)")
}

average_std_funds_combined_yearly <- compute_average_std_funds_yearly(Funds_long)

# Använder en hjälpfunktion för att annualisera en vektor av månadsvisa avkatningar.
annualize_from_monthly <- function(r_vec) {
  r_vec <- r_vec[!is.na(r_vec)]
  n_obs <- length(r_vec)
  if (n_obs < 1) {
    return(list(mean = NA_real_, sd = NA_real_))
  }
  geom_ret <- (prod(1 + r_vec)^(12 / n_obs) - 1) * 100
  ann_sd <- sd(r_vec) * sqrt(12) * 100
  list(mean = geom_ret, sd = ann_sd)
}

# Samlar aktiv data, passiv data, all data, och annualiserar (årsvis)
compute_overall_monthly_annualized <- function(data, category_label, mgmt_label) {
  if (nrow(data) == 0) {
    return(tibble(
      Mean_Return_Net = NA_real_,
      Std_Dev_Return_Net = NA_real_,
      Mean_Return_Gross = NA_real_,
      Std_Dev_Return_Gross = NA_real_,
      Category = category_label,
      Name = category_label,
      Management = mgmt_label
    ))
  }
  
  net_list <- annualize_from_monthly(data$Monthly_Return_Net)
  gross_list <- annualize_from_monthly(data$Monthly_Return_Gross)
  
  tibble(
    Mean_Return_Net = net_list$mean,
    Std_Dev_Return_Net = net_list$sd,
    Mean_Return_Gross = gross_list$mean,
    Std_Dev_Return_Gross = gross_list$sd,
    Category = category_label,
    Name = category_label,
    Management = mgmt_label
  )
}

overall_active_funds_stats_yearly <- compute_overall_monthly_annualized(
  data = Funds_long %>% filter(Management == "Active"),
  category_label = "Overall Active Funds (Yearly, Geom)",
  mgmt_label = "Active"
)

overall_passive_funds_stats_yearly <- compute_overall_monthly_annualized(
  data = Funds_long %>% filter(Management == "Passive"),
  category_label = "Overall Passive Funds (Yearly, Geom)",
  mgmt_label = "Passive"
)

overall_all_funds_stats_yearly <- compute_overall_monthly_annualized(
  data = Funds_long,  
  category_label = "Overall All Funds (Yearly, Geom)",
  mgmt_label = "All"
)

# Använder hjälpfunktion för att annualisera index (SIXPRX/STIBOR) på samma sätt.
compute_overall_index_annualized <- function(index_df, ret_col, label_name) {
  if (nrow(index_df) == 0) {
    return(tibble(
      Mean_Return_Net = NA_real_,
      Std_Dev_Return_Net = NA_real_,
      Mean_Return_Gross = NA_real_,
      Std_Dev_Return_Gross = NA_real_,
      Category = label_name,
      Name = label_name,
      Management = NA_character_
    ))
  }
  r_list <- annualize_from_monthly(index_df[[ret_col]])
  tibble(
    Mean_Return_Net = r_list$mean,
    Std_Dev_Return_Net = r_list$sd,
    Mean_Return_Gross = r_list$mean,
    Std_Dev_Return_Gross = r_list$sd,
    Category = label_name,
    Name = label_name,
    Management = NA_character_
  )
}

# SIXPRX (årsvis, gemoetrisk)
SIXPRX_stats_yearly <- compute_overall_index_annualized(
  index_df = SIXPRX,
  ret_col = "Avkastning",
  label_name = "SIXPRX (Yearly, Geom)"
)

# STIBOR1M (årsvis, geometrisk).
STIBOR_stats_yearly <- compute_overall_index_annualized(
  index_df = STIBOR1M,
  ret_col = "STIBOR1M",
  label_name = "STIBOR1M (Yearly, Geom)"
)

# Slår ihop Individual + overall i en enda tabell (årsvis).
final_stats_combined_yearly <- bind_rows(
  average_std_funds_combined_yearly,
  overall_active_funds_stats_yearly,
  overall_passive_funds_stats_yearly,
  overall_all_funds_stats_yearly,
  SIXPRX_stats_yearly,
  STIBOR_stats_yearly
)
print(final_stats_combined_yearly)

#-------------------------------------------------------------------------------
# Kumulativ totalavkastning
#-------------------------------------------------------------------------------
# Beräknar genomsnittlig månatlig avkastning per kategori.
monthly_returns_avg <- Funds_long %>%
  group_by(Management, Date) %>%
  summarise(
    Avg_Monthly_Return_Net = mean(Monthly_Return_Net, na.rm = TRUE),
    Avg_Monthly_Return_Gross = mean(Monthly_Return_Gross, na.rm = TRUE),
    .groups = "drop"
  )

# Förbereder SIXPRX för att matcha fondernas datumintervall.
fond_start <- min(monthly_returns_avg$Date)
fond_end <- max(monthly_returns_avg$Date)
cat("Fondernas startdatum:", format(fond_start, "%Y-%m-%d"), "\n")
cat("Fondernas slutdatum:", format(fond_end, "%Y-%m-%d"), "\n")

# Filtrerar SIXPRX till samma datumintervall
SIXPRX_filtered <- SIXPRX %>%
  filter(Date >= fond_start & Date <= fond_end) %>%
  arrange(Date)

# Beräknar kumulativ avkastning för SIXPRX.
SIXPRX_cumulative <- SIXPRX_filtered %>%
  mutate(
    Cumulative_Return = cumprod(1 + Avkastning) - 1,
    Category = "SIXPRX"
  ) %>%
  dplyr::select(Date, Cumulative_Return, Category)

# Beräknar kumulativ avkastning för varje kategori
cumulative_returns_avg <- monthly_returns_avg %>%
  group_by(Management) %>%
  arrange(Date, .by_group = TRUE) %>%
  mutate(
    Cumulative_Return_Net = cumprod(1 + Avg_Monthly_Return_Net) - 1,
    Cumulative_Return_Gross = cumprod(1 + Avg_Monthly_Return_Gross) - 1
  ) %>%
  ungroup()

# Skapar dataset för nettoavkastningens plott.
cumulative_returns_net <- cumulative_returns_avg %>%
  mutate(
    Category = paste0(ifelse(Management == "Active", "Aktiv", "Passiv"), " (Netto)"),
    Cumulative_Return = Cumulative_Return_Net
  ) %>%
  dplyr::select(Date, Cumulative_Return, Category) %>%
  bind_rows(SIXPRX_cumulative)

# Skapar dataset för bruttoavkastningens plott.
cumulative_returns_gross <- cumulative_returns_avg %>%
  mutate(
    Category = paste0(ifelse(Management == "Active", "Aktiv", "Passiv"), " (Brutto)"),
    Cumulative_Return = Cumulative_Return_Gross
  ) %>%
  dplyr::select(Date, Cumulative_Return, Category) %>%
  bind_rows(SIXPRX_cumulative)

color_values_net <- c(
  "Aktiv (Netto)" = "red",
  "Passiv (Netto)" = "blue",
  "SIXPRX" = "green"
)

color_values_gross <- c(
  "Aktiv (Brutto)" = "red",
  "Passiv (Brutto)" = "blue",
  "SIXPRX" = "green"
)

# Funktion för att skapa plott.
create_cumulative_plot <- function(data, title, subtitle, y_label, color_values) {
  max_cumulative <- max(data$Cumulative_Return, na.rm = TRUE)
  upper_limit <- ceiling(max_cumulative / 0.25) * 0.25
  
  ggplot(data, aes(x = Date, y = Cumulative_Return, color = Category)) +
    geom_line(linewidth = 1.0) +
    scale_color_manual(values = color_values) +
    labs(
      title = title,
      subtitle = subtitle,
      x = "Datum",
      y = y_label,
      color = "Kategori"
    ) +
    scale_x_date(
      date_breaks = "6 months",
      date_labels = "%Y-%m",
      expand = c(0, 0)
    ) +
    scale_y_continuous(
      labels = scales::percent_format(accuracy = 1),
      breaks = seq(0, upper_limit, by = 0.25),
      expand = c(0, 0)
    ) +
    theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(hjust = 0.5, size = 16),
      plot.subtitle = element_text(hjust = 0.5, size = 12, face = "italic"),
      axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
      axis.text.y = element_text(size = 10),
      axis.title.x = element_text(size = 14),
      axis.title.y = element_text(size = 14),
      legend.position = "bottom",
      legend.title = element_text(size = 12),
      legend.text = element_text(size = 10),
      panel.grid.major = element_line(color = "grey"),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(color = "black", fill = NA, linewidth = 1)
    ) +
    guides(color = guide_legend(title.position = "top", nrow = 1, title.hjust = 0.5))
}

# Skapar nettoavkastningens plott.
plot_net <- create_cumulative_plot(
  data = cumulative_returns_net,
  title = "Kumulativ Avkastning: Aktiva och Passiva Fonder",
  subtitle = "Nettoavkastning (Månadsvis)",
  y_label = "Kumulativ Avkastning (%)",
  color_values = color_values_net
)
print(plot_net)

# Skapar bruttoavkastningens plott.
plot_gross <- create_cumulative_plot(
  data = cumulative_returns_gross,
  title = "Kumulativ Avkastning: Aktiva och Passiva Fonder",
  subtitle = "Bruttoavkastning (Månadsvis)",
  y_label = "Kumulativ Avkastning (%)",
  color_values = color_values_gross
)
print(plot_gross)

# Beräknar total kumulativ avkastning per kategori.
total_returns_grouped <- cumulative_returns_avg %>%
  group_by(Management) %>%
  summarise(
    Avg_Total_Return_Net   = dplyr::last(Cumulative_Return_Net[!is.na(Cumulative_Return_Net)],   default = NA_real_),
    Avg_Total_Return_Gross = dplyr::last(Cumulative_Return_Gross[!is.na(Cumulative_Return_Gross)], default = NA_real_),
    .groups = "drop"
  )

# Beräknar total kumulativ avkastning för SIXPRX under samma period.
sixprx_total_return <- SIXPRX_cumulative %>%
  summarise(
    Avg_Total_Return_Net   = dplyr::last(Cumulative_Return[!is.na(Cumulative_Return)], default = NA_real_),
    Avg_Total_Return_Gross = Avg_Total_Return_Net,
    Management = "SIXPRX"
  )

# Kombinerar total kumulativ avkastning
total_returns_combined <- bind_rows(
  total_returns_grouped,
  sixprx_total_return
) %>%
  mutate(
    Avg_Total_Return_Net = scales::percent(Avg_Total_Return_Net, accuracy = 0.1),
    Avg_Total_Return_Gross = scales::percent(Avg_Total_Return_Gross, accuracy = 0.1)
  )
print(total_returns_combined)

# Sätter Management till Index för SIXPRX.
average_std_funds_combined <- average_std_funds_combined %>%
  mutate(Management = ifelse(Name == "SIXPRX", "Index", Management))

# Statistiska tester
#-------------------------------------------------------------------------------
run_tests <- function(return_type) {
  active_data <- monthly_returns_avg %>%
    filter(Management == "Active") %>%
    dplyr::select(Date, Active = all_of(return_type))
  
  passive_data <- monthly_returns_avg %>%
    filter(Management == "Passive") %>%
    dplyr::select(Date, Passive = all_of(return_type))
  
  matched_data <- inner_join(active_data, passive_data, by = "Date")
  
  active <- matched_data$Active
  passive <- matched_data$Passive
  
  if (length(active) < 3 || length(passive) < 3) {
    cat("För liten provstorlek ", return_type, ".\n", sep = "")
    return(NULL)
  }
  
  shapiro_active <- shapiro.test(active)
  cat("Shapiro-Wilk test för aktiva fonder (", return_type, "):\n", sep = "")
  print(shapiro_active)
  
  shapiro_passive <- shapiro.test(passive)
  cat("Shapiro-Wilk test för passiva fonder (", return_type, "):\n", sep = "")
  print(shapiro_passive)
  
  if (shapiro_active$p.value > 0.05 && shapiro_passive$p.value > 0.05) {
    var_test <- var.test(active, passive)
    if (var_test$p.value > 0.05) {
      test_result <- t.test(active, passive, var.equal = TRUE, paired = TRUE)
      test_type <- "T-test med lika varians (parat)"
    } else {
      test_result <- t.test(active, passive, paired = TRUE)
      test_type <- "Welch's T-test (parat)"
    }
  } else {
    test_result <- wilcox.test(active, passive, paired = TRUE)
    test_type <- "Wilcoxon signed-rank test (parat)"
  }
  
  cat("\n", test_type, " för ", return_type, " mellan aktiva och passiva fonder:\n", sep = "")
  print(test_result)
}

for (type in c("Avg_Monthly_Return_Net", "Avg_Monthly_Return_Gross")) {
  run_tests(type)
}

# Statistiska tester mellan netto- och bruttoavkastning.
run_paired_test <- function(data, management_type) {
  paired_returns <- data %>%
    filter(
      Management == management_type &
        !is.na(Mean_Return_Net) &
        !is.na(Mean_Return_Gross)
    ) %>%
    mutate(Return_Difference = Mean_Return_Gross - Mean_Return_Net)
  
  if (nrow(paired_returns) < 3) {
    cat("För få observationer för ", management_type, " fonder.\n", sep = "")
  } else {
    shapiro_diff <- shapiro.test(paired_returns$Return_Difference)
    cat("Shapiro-Wilk test för skillnaden mellan brutto- och nettoavkastning (", management_type, " fonder):\n", sep = "")
    print(shapiro_diff)
    
    if (shapiro_diff$p.value > 0.05) {
      test_result <- t.test(paired_returns$Mean_Return_Gross, paired_returns$Mean_Return_Net, paired = TRUE)
      test_type <- "Parat t-test"
    } else {
      test_result <- wilcox.test(paired_returns$Mean_Return_Gross, paired_returns$Mean_Return_Net, paired = TRUE)
      test_type <- "Wilcoxon teckenrangtest"
    }
    
    cat("\n", test_type, " mellan brutto- och nettoavkastning för ", management_type, " fonder:\n", sep = "")
    print(test_result)
  }
}

run_paired_test(average_std_funds_combined, "Active")
run_paired_test(average_std_funds_combined, "Passive")

paired_returns_all <- average_std_funds_combined %>%
  filter(!is.na(Mean_Return_Net) & !is.na(Mean_Return_Gross)) %>%
  mutate(Return_Difference = Mean_Return_Gross - Mean_Return_Net)

if (nrow(paired_returns_all) < 3) {
  cat("För få observationer för alla fonder.\n")
} else {
  shapiro_diff_all <- shapiro.test(paired_returns_all$Return_Difference)
  cat("Shapiro-Wilk test för skillnaden mellan brutto- och nettoavkastning (alla fonder):\n")
  print(shapiro_diff_all)
  
  if (shapiro_diff_all$p.value > 0.05) {
    test_result_all <- t.test(paired_returns_all$Mean_Return_Gross, paired_returns_all$Mean_Return_Net, paired = TRUE)
    test_type_all <- "Parat t-test"
  } else {
    test_result_all <- wilcox.test(paired_returns_all$Mean_Return_Gross, paired_returns_all$Mean_Return_Net, paired = TRUE)
    test_type_all <- "Wilcoxon teckenrangtest"
  }
  
  cat("\n", test_type_all, " mellan brutto- och nettoavkastning för alla fonder:\n", sep = "")
  print(test_result_all)
}

#-------------------------------------------------------------------------------
# Korrelation: årsavkastning vs avgift 
#-------------------------------------------------------------------------------

# Skapar årsavkastning (netto respektive brutto) från det 36-månadsfiltrerade datasetet.

# funds_net_yearly: en rad per (Name, Management, år) med geometrisk årsavkastning (netto). 
funds_net_yearly <- Funds_long_net_filtered %>%
  mutate(yr = year(Date)) %>%
  group_by(Name, Management, yr) %>%
  filter(n() == 12) %>%
  summarise(
    YearlyReturnNet = prod(1 + Monthly_Return_Net) - 1,  
    .groups = "drop"
  )

# funds_gross_yearly: en rad per (Name, Management, år) med geometrisk årsavkastning (brutto). 
funds_gross_yearly <- Funds_long_gross_filtered %>%
  mutate(yr = year(Date)) %>%
  group_by(Name, Management, yr) %>%
  filter(n() == 12) %>%
  summarise(
    YearlyReturnGross = prod(1 + Monthly_Return_Gross) - 1,
    .groups = "drop"
  )

# Skapar en tabell med genomsnittlig avgift per fond. 
Funds_avg_fee <- Funds %>%
  group_by(Name) %>%
  summarise(
    AvgFee = mean(`Management Fee`, na.rm = TRUE),
    .groups = "drop"
  )

# Slår ihop årsavkastning med avgift (netto respektive brutto) 
funds_net_yearly_fee <- funds_net_yearly %>%
  left_join(Funds_avg_fee, by = "Name") %>%
  filter(!is.na(AvgFee))

funds_gross_yearly_fee <- funds_gross_yearly %>%
  left_join(Funds_avg_fee, by = "Name") %>%
  filter(!is.na(AvgFee))

# Funktion för spridningsdiagram "Årsavkastning vs Avgift".
plot_correlation_fee_vs_return <- function(
    data, 
    x_col,        
    y_col,        
    plot_title, 
    subtitle = NULL,
    x_breaks = NULL,      
    x_lim = c(-40, 50),   
    y_breaks = NULL,      
    y_lim = c(0, 2)       
) {
  cor_value <- cor(data[[x_col]], data[[y_col]], use = "complete.obs")
  cat(sprintf("\nKorrelation (%s vs %s): %.4f\n", x_col, y_col, cor_value))
  
  ggplot(data, aes(x = .data[[x_col]] * 100, y = .data[[y_col]])) +
    geom_point(color = "black", alpha = 0.7, size = 2, na.rm = TRUE) +
    geom_smooth(method = "lm", se = FALSE, color = "purple", linewidth = 1, na.rm = TRUE) +
    labs(
      title = plot_title,
      subtitle = subtitle,
      x = "Årsavkastning (%)",
      y = "Avgift (%)"
    ) +
    scale_x_continuous(breaks = x_breaks, expand = c(0.02, 0.02)) +
    scale_y_continuous(breaks = y_breaks, expand = c(0.02, 0.02)) +
    coord_cartesian(xlim = x_lim, ylim = y_lim) +
    theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(hjust = 0.5, size = 16),
      plot.subtitle = element_text(hjust = 0.5, size = 12, face = "italic"),
      axis.text.x = element_text(size = 10),
      axis.text.y = element_text(size = 10),
      legend.position = "none",
      panel.grid.major = element_line(color = "grey"),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(color = "black", fill = NA, linewidth = 1)
    )
}

# Hjälpfunktion för att skapa och plotta.
create_and_print_plot <- function(
    data, mgmt_filter, x_col, y_col,
    plot_title, subtitle,
    x_breaks, x_lim, y_breaks, y_lim
) {
  df_filtered <- data %>% filter(Management == mgmt_filter)
  plot_obj <- plot_correlation_fee_vs_return(
    data = df_filtered,
    x_col = x_col,
    y_col = y_col,
    plot_title = plot_title,
    subtitle = subtitle,
    x_breaks = x_breaks,
    x_lim = x_lim,
    y_breaks = y_breaks,
    y_lim = y_lim
  )
  print(plot_obj)
}

# Aktiv (netto)
create_and_print_plot(
  data = funds_net_yearly_fee,
  mgmt_filter = "Active",
  x_col = "YearlyReturnNet",
  y_col = "AvgFee",
  plot_title = "Korrelation: Årsavkastning vs. avgift - Aktiv (Netto)",
  subtitle = "En punkt per fond och år (geometrisk årsavkastning)",
  x_breaks = seq(-40, 50, by = 10),
  x_lim = c(-40, 50),
  y_breaks = seq(0, 2, by = 0.25),
  y_lim = c(0, 2)
)

# Passiv (netto)
create_and_print_plot(
  data = funds_net_yearly_fee,
  mgmt_filter = "Passive",
  x_col = "YearlyReturnNet",
  y_col = "AvgFee",
  plot_title = "Korrelation: Årsavkastning vs. avgift - Passiv (Netto)",
  subtitle = "En punkt per fond och år (geometrisk årsavkastning)",
  x_breaks = seq(-30, 40, by = 10),
  x_lim = c(-30, 40),
  y_breaks = seq(0, 1.25, by = 0.25),
  y_lim = c(0, 1.25)
)

# Aktiv (brutto)
create_and_print_plot(
  data = funds_gross_yearly_fee,
  mgmt_filter = "Active",
  x_col = "YearlyReturnGross",
  y_col = "AvgFee",
  plot_title = "Korrelation: Årsavkastning vs. avgift - Aktiv (Brutto)",
  subtitle = "En punkt per fond och år (geometrisk årsavkastning)",
  x_breaks = seq(-40, 50, by = 10),
  x_lim = c(-40, 50),
  y_breaks = seq(0, 2, by = 0.25),
  y_lim = c(0, 2)
)

# Passiv (brutto)
create_and_print_plot(
  data = funds_gross_yearly_fee,
  mgmt_filter = "Passive",
  x_col = "YearlyReturnGross",
  y_col = "AvgFee",
  plot_title = "Korrelation: Årsavkastning vs. avgift - Passiv (Brutto)",
  subtitle = "En punkt per fond och år (geometrisk årsavkastning)",
  x_breaks = seq(-30, 40, by = 10),
  x_lim = c(-30, 40),
  y_breaks = seq(0, 1.25, by = 0.25),
  y_lim = c(0, 1.25)
)

# ------------------------------------------------------------------------------
# CAPM
# ------------------------------------------------------------------------------

# Säkerställer att Date-kolumnen finns i STIBOR1M.
if (!"Date" %in% colnames(STIBOR1M)) {
  STIBOR1M <- STIBOR1M %>%
    mutate(Date = as.Date(paste0(str_extract(Datum, "\\d{4}-\\d{2}"), "-01"),
                          format = "%Y-%m-%d"))
}

# Förbereder marknadsavkastning (SIXPRX).
if (!exists("market_returns")) {
  market_returns <- SIXPRX %>%
    mutate(
      Date = as.Date(paste0(Datum, "-01"), format = "%Y-%m-%d"),
      Market_Return = Avkastning
    ) %>%
    dplyr::select(Date, Market_Return)
}

# Förbereder riskfri ränta (STIBOR1M).
risk_free_rate <- STIBOR1M %>%
  dplyr::select(Date, STIBOR1M) %>%
  rename(Risk_Free_Rate = STIBOR1M)

# Säkerställer att datum anges per månad för fonder, marknad och riskfri ränta.
fund_returns_net <- Funds_long_net_filtered %>%
  dplyr::select(Date, Name, Monthly_Return_Net) %>%
  mutate(Date = floor_date(Date, "month"))

fund_returns_gross <- Funds_long_gross_filtered %>%
  dplyr::select(Date, Name, Monthly_Return_Gross) %>%
  mutate(Date = floor_date(Date, "month"))

market_returns <- market_returns %>%
  mutate(Date = floor_date(Date, "month"))

risk_free_rate <- risk_free_rate %>%
  mutate(Date = floor_date(Date, "month"))

# Förbereder data för fonders storlek (Average_Market_Cap) och värde (BM_Ratio).
average_market_cap <- Funds %>%
  pivot_longer(
    cols = starts_with("Average Market Cap (mil) (Long)"),
    names_to = "Month", values_to = "Average_Market_Cap"
  ) %>%
  mutate(Date = as.Date(paste0(str_extract(Month, "\\d{4}-\\d{2}"), "-01"),
                        format = "%Y-%m-%d")) %>%
  group_by(Name, Date) %>%
  summarise(
    Average_Market_Cap = mean(Average_Market_Cap, na.rm = TRUE),
    Management = first(Management),
    .groups = "drop"
  )

pb_ratio <- Funds %>%
  pivot_longer(
    cols = starts_with("P/B Ratio (TTM) (Long)"),
    names_to = "Month", values_to = "PB_Ratio"
  ) %>%
  mutate(Date = as.Date(paste0(str_extract(Month, "\\d{4}-\\d{2}"), "-01"),
                        format = "%Y-%m-%d")) %>%
  group_by(Name, Date) %>%
  summarise(
    PB_Ratio = mean(PB_Ratio, na.rm = TRUE),
    .groups = "drop"
  )

# Skapar Funds_cleaned med netto- och bruttoavkastning, storleks- och värdefaktorer.
Funds_cleaned <- fund_returns_net %>%
  group_by(Date, Name) %>%
  summarise(Monthly_Return_Net = mean(Monthly_Return_Net, na.rm = TRUE), .groups = "drop") %>%
  inner_join(
    fund_returns_gross %>%
      group_by(Date, Name) %>%
      summarise(Monthly_Return_Gross = mean(Monthly_Return_Gross, na.rm = TRUE), .groups = "drop"),
    by = c("Date", "Name")
  ) %>%
  left_join(average_market_cap, by = c("Date", "Name")) %>%
  left_join(pb_ratio, by = c("Date", "Name")) %>%
  mutate(BM_Ratio = ifelse(PB_Ratio == 0, NA, 1 / PB_Ratio))

# Kontrollerar antalet NA och filtrerar bort ofullständig data.
total_rows <- nrow(Funds_cleaned)
na_monthly_return_net   <- sum(is.na(Funds_cleaned$Monthly_Return_Net))
na_monthly_return_gross <- sum(is.na(Funds_cleaned$Monthly_Return_Gross))
na_average_market_cap   <- sum(is.na(Funds_cleaned$Average_Market_Cap))
na_bm_ratio             <- sum(is.na(Funds_cleaned$BM_Ratio))
na_both_returns         <- sum(is.na(Funds_cleaned$Monthly_Return_Net) & is.na(Funds_cleaned$Monthly_Return_Gross))
na_any <- sum(
  is.na(Funds_cleaned$Monthly_Return_Net) |
    is.na(Funds_cleaned$Monthly_Return_Gross) |
    is.na(Funds_cleaned$Average_Market_Cap) |
    is.na(Funds_cleaned$BM_Ratio)
)

cat("Totalt antal rader i Funds_cleaned:", total_rows, "\n")
cat("Antal NA i Monthly_Return_Net:", na_monthly_return_net, "\n")
cat("Antal NA i Monthly_Return_Gross:", na_monthly_return_gross, "\n")
cat("Antal NA i Average_Market_Cap:", na_average_market_cap, "\n")
cat("Antal NA i BM_Ratio:", na_bm_ratio, "\n")
cat("Antal rader där både Monthly_Return_Net och Monthly_Return_Gross är NA:", na_both_returns, "\n")
cat("Antal rader med minst ett NA:", na_any, "\n")

Funds_cleaned <- Funds_cleaned %>%
  filter(!is.na(Average_Market_Cap) & !is.na(BM_Ratio))

total_rows_after_filtering <- nrow(Funds_cleaned)
cat("Totalt antal rader i Funds_cleaned efter filtrering:", total_rows_after_filtering, "\n")

# Definierar giltiga fonder efter filtrering.
valid_funds <- Funds_cleaned$Name %>% unique()

# Lägger till marknadsavkastning och riskfri ränta i Funds_cleaned.
Funds_cleaned <- Funds_cleaned %>%
  left_join(market_returns, by = "Date") %>%
  left_join(risk_free_rate, by = "Date")

na_market_return   <- sum(is.na(Funds_cleaned$Market_Return))
na_risk_free_rate  <- sum(is.na(Funds_cleaned$Risk_Free_Rate))
cat("Antal NA Market_Return:", na_market_return, "\n")
cat("Antal NA Risk_Free_Rate:", na_risk_free_rate, "\n")

Funds_cleaned <- Funds_cleaned %>%
  filter(
    !is.na(Monthly_Return_Net), !is.na(Monthly_Return_Gross),
    !is.na(Market_Return), !is.na(Risk_Free_Rate)
  )

total_rows_after_filtering_all <- nrow(Funds_cleaned)
cat("Totalt antal rader i Funds_cleaned efter filtrering av alla NA:", total_rows_after_filtering_all, "\n")

# Exkluderar om det finns upprepningar.
Funds_cleaned <- Funds_cleaned %>% distinct()

# Beräknar överavkastningar för fonder och marknad.
Funds_cleaned <- Funds_cleaned %>%
  mutate(
    Excess_Return_Net   = Monthly_Return_Net   - Risk_Free_Rate,
    Excess_Return_Gross = Monthly_Return_Gross - Risk_Free_Rate,
    Market_Excess_Return = Market_Return - Risk_Free_Rate
  )

individual_funds_stats <- Funds_cleaned %>%
  group_by(Name, Management) %>%
  summarise(
    Mean_Return_Net   = mean(Monthly_Return_Net, na.rm = TRUE),
    Mean_Return_Gross = mean(Monthly_Return_Gross, na.rm = TRUE),
    .groups = "drop"
  )

# Definierar en lm-funktion som hanterar fel.
safe_lm <- possibly(lm, otherwise = NULL)

# Beräknar beta och alfa för nettoavkastning via en regression.
beta_alpha_net <- Funds_cleaned %>%
  group_by(Name) %>%
  nest() %>%
  mutate(
    model  = map(data, ~ safe_lm(Excess_Return_Net ~ Market_Excess_Return, data = .x, na.action = na.exclude)),
    tidied = map(model, ~ if (!is.null(.x)) tidy(.x) else tibble(term = c("(Intercept)", "Market_Excess_Return"),
                                                                 estimate = c(NA_real_, NA_real_)))
  ) %>%
  unnest(tidied) %>%
  pivot_wider(names_from = term, values_from = estimate) %>%
  rename(
    Alpha_Net = `(Intercept)`,
    Beta_Net  = Market_Excess_Return
  ) %>%
  dplyr::select(Name, Alpha_Net, Beta_Net) %>%
  group_by(Name) %>%
  summarise(
    Alpha_Net = mean(Alpha_Net, na.rm = TRUE),
    Beta_Net  = mean(Beta_Net,  na.rm = TRUE),
    .groups = "drop"
  )

# Beräknar beta och alfa för bruttoavkastning via en regression.
beta_alpha_gross <- Funds_cleaned %>%
  group_by(Name) %>%
  nest() %>%
  mutate(
    model  = map(data, ~ safe_lm(Excess_Return_Gross ~ Market_Excess_Return, data = .x, na.action = na.exclude)),
    tidied = map(model, ~ if (!is.null(.x)) tidy(.x) else tibble(term = c("(Intercept)", "Market_Excess_Return"),
                                                                 estimate = c(NA_real_, NA_real_)))
  ) %>%
  unnest(tidied) %>%
  pivot_wider(names_from = term, values_from = estimate) %>%
  rename(
    Alpha_Gross = `(Intercept)`,
    Beta_Gross  = Market_Excess_Return
  ) %>%
  dplyr::select(Name, Alpha_Gross, Beta_Gross) %>%
  group_by(Name) %>%
  summarise(
    Alpha_Gross = mean(Alpha_Gross, na.rm = TRUE),
    Beta_Gross  = mean(Beta_Gross,  na.rm = TRUE),
    .groups = "drop"
  )

# Kontrollerar och tar bort upprepningar i individual_funds_stats.
individual_funds_stats <- individual_funds_stats %>%
  group_by(Name) %>%
  summarise(
    Management       = first(Management),
    Mean_Return_Net  = mean(Mean_Return_Net,  na.rm = TRUE),
    Mean_Return_Gross= mean(Mean_Return_Gross,na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(beta_alpha_net,   by = "Name") %>%
  left_join(beta_alpha_gross, by = "Name")

# Lägger till Beta_Net och Beta_Gross i Funds_cleaned
Funds_cleaned <- Funds_cleaned %>%
  left_join(beta_alpha_net   %>% dplyr::select(Name, Beta_Net),  by = "Name") %>%
  left_join(beta_alpha_gross %>% dplyr::select(Name, Beta_Gross), by = "Name")

# Exkluderar fonder med NA eller NaN.
clean_result_table <- individual_funds_stats %>%
  filter(
    !is.na(Mean_Return_Gross),
    !is.na(Beta_Gross),
    !is.na(Mean_Return_Net),
    !is.na(Beta_Net)
  )

# Beräknar medelvärden för fonderna (för varje datum).

# För nettoavkastning.
overall_active_net <- Funds_cleaned %>%
  filter(Name %in% valid_funds & Management == "Active") %>%
  group_by(Date) %>%
  summarise(
    Monthly_Return_Net    = mean(Monthly_Return_Net, na.rm = TRUE),
    Monthly_Beta_Net      = mean(Beta_Net, na.rm = TRUE),
    Monthly_Risk_Free_Rate= mean(Risk_Free_Rate, na.rm = TRUE),
    Monthly_Market_Return = mean(Market_Return, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Monthly_Excess_Return_Net     = Monthly_Return_Net - Monthly_Risk_Free_Rate,
    Monthly_Market_Excess_Return  = Monthly_Market_Return - Monthly_Risk_Free_Rate,
    Monthly_Expected_Excess_Return_Net = Monthly_Beta_Net * Monthly_Market_Excess_Return,
    Monthly_Difference_Net        = Monthly_Excess_Return_Net - Monthly_Expected_Excess_Return_Net
  ) %>%
  summarise(
    Name                        = "Aktiv",
    Mean_Return_Net             = mean(Monthly_Return_Net, na.rm = TRUE),
    Beta_Net                    = mean(Monthly_Beta_Net,   na.rm = TRUE),
    Excess_Return_Net           = mean(Monthly_Excess_Return_Net,          na.rm = TRUE),
    Expected_Excess_Return_Net  = mean(Monthly_Expected_Excess_Return_Net, na.rm = TRUE),
    Difference_Net              = mean(Monthly_Difference_Net,             na.rm = TRUE),
    Management                  = "Aktiv",
    .groups = "drop"
  )

# För bruttoavkastning.
overall_active_gross <- Funds_cleaned %>%
  filter(Name %in% valid_funds & Management == "Active") %>%
  group_by(Date) %>%
  summarise(
    Monthly_Return_Gross   = mean(Monthly_Return_Gross, na.rm = TRUE),
    Monthly_Beta_Gross     = mean(Beta_Gross, na.rm = TRUE),
    Monthly_Risk_Free_Rate = mean(Risk_Free_Rate, na.rm = TRUE),
    Monthly_Market_Return  = mean(Market_Return, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Monthly_Excess_Return_Gross     = Monthly_Return_Gross - Monthly_Risk_Free_Rate,
    Monthly_Market_Excess_Return    = Monthly_Market_Return - Monthly_Risk_Free_Rate,
    Monthly_Expected_Excess_Return_Gross = Monthly_Beta_Gross * Monthly_Market_Excess_Return,
    Monthly_Difference_Gross        = Monthly_Excess_Return_Gross - Monthly_Expected_Excess_Return_Gross
  ) %>%
  summarise(
    Name                         = "Aktiv",
    Mean_Return_Gross            = mean(Monthly_Return_Gross, na.rm = TRUE),
    Beta_Gross                   = mean(Monthly_Beta_Gross,   na.rm = TRUE),
    Excess_Return_Gross          = mean(Monthly_Excess_Return_Gross,          na.rm = TRUE),
    Expected_Excess_Return_Gross = mean(Monthly_Expected_Excess_Return_Gross, na.rm = TRUE),
    Difference_Gross             = mean(Monthly_Difference_Gross,             na.rm = TRUE),
    .groups = "drop"
  )

# Kombinerar netto och brutto för genomsnittlig aktiv.
overall_active <- overall_active_net %>%
  left_join(
    overall_active_gross %>% dplyr::select(Name, Mean_Return_Gross, Beta_Gross,
                                           Excess_Return_Gross, Expected_Excess_Return_Gross, Difference_Gross),
    by = "Name"
  ) %>%
  mutate(Management = "Aktiv")

# Gör samma sak för genomsnittlig passiv.

# För nettoavkastning.
overall_passive_net <- Funds_cleaned %>%
  filter(Name %in% valid_funds & Management == "Passive") %>%
  group_by(Date) %>%
  summarise(
    Monthly_Return_Net     = mean(Monthly_Return_Net, na.rm = TRUE),
    Monthly_Beta_Net       = mean(Beta_Net, na.rm = TRUE),
    Monthly_Risk_Free_Rate = mean(Risk_Free_Rate, na.rm = TRUE),
    Monthly_Market_Return  = mean(Market_Return, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Monthly_Excess_Return_Net     = Monthly_Return_Net - Monthly_Risk_Free_Rate,
    Monthly_Market_Excess_Return  = Monthly_Market_Return - Monthly_Risk_Free_Rate,
    Monthly_Expected_Excess_Return_Net = Monthly_Beta_Net * Monthly_Market_Excess_Return,
    Monthly_Difference_Net        = Monthly_Excess_Return_Net - Monthly_Expected_Excess_Return_Net
  ) %>%
  summarise(
    Name                        = "Passiv",
    Mean_Return_Net             = mean(Monthly_Return_Net, na.rm = TRUE),
    Beta_Net                    = mean(Monthly_Beta_Net,   na.rm = TRUE),
    Excess_Return_Net           = mean(Monthly_Excess_Return_Net,          na.rm = TRUE),
    Expected_Excess_Return_Net  = mean(Monthly_Expected_Excess_Return_Net, na.rm = TRUE),
    Difference_Net              = mean(Monthly_Difference_Net,             na.rm = TRUE),
    Management                  = "Passiv",
    .groups = "drop"
  )

# För bruttoavkastning.
overall_passive_gross <- Funds_cleaned %>%
  filter(Name %in% valid_funds & Management == "Passive") %>%
  group_by(Date) %>%
  summarise(
    Monthly_Return_Gross   = mean(Monthly_Return_Gross, na.rm = TRUE),
    Monthly_Beta_Gross     = mean(Beta_Gross, na.rm = TRUE),
    Monthly_Risk_Free_Rate = mean(Risk_Free_Rate, na.rm = TRUE),
    Monthly_Market_Return  = mean(Market_Return, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Monthly_Excess_Return_Gross     = Monthly_Return_Gross - Monthly_Risk_Free_Rate,
    Monthly_Market_Excess_Return    = Monthly_Market_Return - Monthly_Risk_Free_Rate,
    Monthly_Expected_Excess_Return_Gross = Monthly_Beta_Gross * Monthly_Market_Excess_Return,
    Monthly_Difference_Gross        = Monthly_Excess_Return_Gross - Monthly_Expected_Excess_Return_Gross
  ) %>%
  summarise(
    Name                         = "Passiv",
    Mean_Return_Gross            = mean(Monthly_Return_Gross, na.rm = TRUE),
    Beta_Gross                   = mean(Monthly_Beta_Gross,   na.rm = TRUE),
    Excess_Return_Gross          = mean(Monthly_Excess_Return_Gross,          na.rm = TRUE),
    Expected_Excess_Return_Gross = mean(Monthly_Expected_Excess_Return_Gross, na.rm = TRUE),
    Difference_Gross             = mean(Monthly_Difference_Gross,             na.rm = TRUE),
    .groups = "drop"
  )

# Kombinerar netto och brutto för genomsnittligt passiv.
overall_passive <- overall_passive_net %>%
  left_join(
    overall_passive_gross %>% dplyr::select(Name, Mean_Return_Gross, Beta_Gross,
                                            Excess_Return_Gross, Expected_Excess_Return_Gross, Difference_Gross),
    by = "Name"
  ) %>%
  mutate(Management = "Passiv")

# Beräknar faktorer för SIXPRX (marknadsindex)
sixprx_stats <- market_returns %>%
  left_join(risk_free_rate, by = "Date") %>%
  mutate(
    Excess_Return_Net    = Market_Return - Risk_Free_Rate,
    Expected_Excess_Return_Net = Excess_Return_Net,
    Difference_Net       = Excess_Return_Net - Expected_Excess_Return_Net,
    Excess_Return_Gross  = Excess_Return_Net,
    Expected_Excess_Return_Gross = Expected_Excess_Return_Net,
    Difference_Gross     = Difference_Net
  ) %>%
  summarise(
    Name                     = "SIXPRX",
    Mean_Return_Net          = mean(Market_Return, na.rm = TRUE),
    Excess_Return_Net        = mean(Excess_Return_Net, na.rm = TRUE),
    Expected_Excess_Return_Net = mean(Expected_Excess_Return_Net, na.rm = TRUE),
    Difference_Net           = mean(Difference_Net, na.rm = TRUE),
    Mean_Return_Gross        = Mean_Return_Net,
    Excess_Return_Gross      = Excess_Return_Net,
    Expected_Excess_Return_Gross = Expected_Excess_Return_Net,
    Difference_Gross         = Difference_Net,
    Beta_Net = 1,
    Beta_Gross = 1,
    Management = "Index",
    .groups = "drop"
  )

# Sätter upp/skapar en gemensam struktur för genomsnittsvärden i olika kategorier.
aggregated_categories <- bind_rows(
  overall_active,
  overall_passive,
  sixprx_stats
) %>%
  dplyr::select(
    Name,
    Mean_Return_Net,
    Expected_Excess_Return_Net, Difference_Net,
    Excess_Return_Net,
    Mean_Return_Gross,
    Expected_Excess_Return_Gross, Difference_Gross,
    Excess_Return_Gross,
    Beta_Net, Beta_Gross,
    Management
  )

# Kontrollerar att Management är en character i både clean_result_table och aggregated_categories.
clean_result_table$Management    <- as.character(clean_result_table$Management)
aggregated_categories$Management <- as.character(aggregated_categories$Management)

# Beräknar genomsnittlig riskfri ränta och marknadens avkastning.
avg_risk_free_rate_net <- mean(Funds_cleaned$Risk_Free_Rate, na.rm = TRUE)
avg_market_return_net  <- mean(Funds_cleaned$Market_Return,  na.rm = TRUE)

avg_risk_free_rate_gross <- avg_risk_free_rate_net
avg_market_return_gross  <- avg_market_return_net

# Beräknar marknadens genomsnittliga överavkastning.
Mean_Market_Excess_Return_Net   <- mean(Funds_cleaned$Market_Excess_Return, na.rm = TRUE)
Mean_Market_Excess_Return_Gross <- Mean_Market_Excess_Return_Net

# Skapar den slutgiltiga result_table med individuella fonder och kategorier.
result_table <- bind_rows(
  clean_result_table %>%
    mutate(
      Excess_Return_Net  = Mean_Return_Net  - avg_risk_free_rate_net,
      Expected_Excess_Return_Net = Beta_Net  * Mean_Market_Excess_Return_Net,
      Difference_Net     = Excess_Return_Net - Expected_Excess_Return_Net,
      
      Excess_Return_Gross = Mean_Return_Gross - avg_risk_free_rate_gross,
      Expected_Excess_Return_Gross = Beta_Gross * Mean_Market_Excess_Return_Gross,
      Difference_Gross    = Excess_Return_Gross - Expected_Excess_Return_Gross
    ) %>%
    dplyr::select(
      Name,
      Mean_Return_Net,
      Expected_Excess_Return_Net,
      Difference_Net,
      Excess_Return_Net,
      Mean_Return_Gross,
      Expected_Excess_Return_Gross,
      Difference_Gross,
      Excess_Return_Gross,
      Beta_Net,
      Beta_Gross,
      Management
    ),
  aggregated_categories
)
print(result_table)

# Dummyregression på CAPM-alfa.
# Skapar ett dataframe med fondens CAPM-alfa (netto och brutto) och Management.
df_capm_alpha <- clean_result_table %>%
  dplyr::select(Name, Management, Alpha_Net, Alpha_Gross) %>%
  filter(!is.na(Alpha_Net), !is.na(Alpha_Gross))

# Skapar dummy: Active_dummy = 1 om active, 0 om passive (exkluderar index).
df_capm_alpha <- df_capm_alpha %>%
  mutate(
    Active_dummy = case_when(
      Management == "Active"  ~ 1,
      Management == "Passive" ~ 0,
      TRUE ~ NA_real_
    )
  ) %>%
  filter(!is.na(Active_dummy))

# Regressioner för nettoalfa och bruttoalfa.
model_alpha_net   <- lm(Alpha_Net   ~ Active_dummy, data = df_capm_alpha)
model_alpha_gross <- lm(Alpha_Gross ~ Active_dummy, data = df_capm_alpha)

# Extraherar resultat i en tabell.
res_alpha_net   <- tidy(model_alpha_net)
res_alpha_gross <- tidy(model_alpha_gross)

# Extraherar justerad R², 1-R² och F-statistik
summary_net   <- summary(model_alpha_net)
summary_gross <- summary(model_alpha_gross)

r2_net    <- summary_net$r.squared
adjr2_net <- summary_net$adj.r.squared
fstat_net <- summary_net$fstatistic
f_value_net <- fstat_net[1]
df1_net     <- fstat_net[2]
df2_net     <- fstat_net[3]
p_f_net     <- pf(f_value_net, df1_net, df2_net, lower.tail = FALSE)
one_minus_r2_net <- 1 - r2_net

r2_gross    <- summary_gross$r.squared
adjr2_gross <- summary_gross$adj.r.squared
fstat_gross <- summary_gross$fstatistic
f_value_gross <- fstat_gross[1]
df1_gross     <- fstat_gross[2]
df2_gross     <- fstat_gross[3]
p_f_gross     <- pf(f_value_gross, df1_gross, df2_gross, lower.tail = FALSE)
one_minus_r2_gross <- 1 - r2_gross

# Skapar en sammanfattande tabell.
capm_dummy_table <- data.frame(
  Term = c("Intercept (Passiv=0)", "Active_dummy (1)"),
  AlphaNet_Estimate   = res_alpha_net$estimate,
  AlphaNet_Pvalue     = res_alpha_net$p.value,
  AlphaGross_Estimate = res_alpha_gross$estimate,
  AlphaGross_Pvalue   = res_alpha_gross$p.value
)
print(capm_dummy_table)

# Skriver ut extra mått (R2, justerad R2, 1-R2, F, p) för netto och brutto.
cat("\nCAPM nettoalfa regression:\n")
cat("R^2 =", r2_net,
    "Justerad R^2 =", adjr2_net,
    "1 - R^2 =", one_minus_r2_net, "\n")
cat("F =", f_value_net,
    "df1 =", df1_net,
    "df2 =", df2_net,
    "p(F) =", p_f_net,
    "nobs =", nobs(model_alpha_net), "\n")

cat("\nCAPM bruttoalfa regression:\n")
cat("R^2 =", r2_gross,
    "Justerad R^2 =", adjr2_gross,
    "1 - R^2 =", one_minus_r2_gross, "\n")
cat("F =", f_value_gross,
    "df1 =", df1_gross,
    "df2 =", df2_gross,
    "p(F) =", p_f_gross,
    "nobs =", nobs(model_alpha_gross), "\n")

# Statistiska tester
#-------------------------------------------------------------------------------
if (nrow(clean_result_table) > 0) {
  
  perform_capm_tests <- function(data, actual_excess_col, expected_excess_col, return_type) {
    differences <- data[[actual_excess_col]] - data[[expected_excess_col]]
    differences <- differences[!is.na(differences)]
    
    # Shapiro-Wilk-test.
    if (length(differences) >= 3) { 
      shapiro_result <- shapiro.test(differences)
      cat("\nShapiro-Wilk test för skillnader mellan Faktiskt och CAPM ", return_type, ":\n", sep = "")
      print(shapiro_result)
      
      # Väljer parat test baserat på normalfördelning.
      if (shapiro_result$p.value > 0.05) {
        test_result <- t.test(data[[actual_excess_col]], data[[expected_excess_col]], paired = TRUE)
        test_name <- "t-test (parat)"
      } else {
        test_result <- wilcox.test(data[[actual_excess_col]], data[[expected_excess_col]], paired = TRUE)
        test_name <- "Wilcoxon Signed-Rank Test (parat)"
      }
      
      cat("\n", test_name, "för ", return_type, ":\n", sep = "")
      print(test_result)
    } else {
      cat("\nShapiro-Wilk test kunde inte utföras för ", return_type, " då det finns för få värden.\n", sep = "")
    }
  }
  
  # Utför statistiska tester för netto och bruttoöveravkastning.
  perform_capm_tests(result_table, "Excess_Return_Net",   "Expected_Excess_Return_Net",   "netto")
  perform_capm_tests(result_table, "Excess_Return_Gross", "Expected_Excess_Return_Gross", "brutto")
  
  # Plottar och diagram etc.
  #-----------------------------------------------------------------------------
  
  # Skapar ett separat dataset för stapeldiagrammen som innehåller de genomsnittliga kategorierna.
  aggregated_plot_data <- result_table %>%
    filter(Name %in% c("Aktiv", "Passiv", "SIXPRX"))
  
  # Säkerställer att Management är en character.
  clean_result_table$Management    <- as.character(clean_result_table$Management)
  aggregated_plot_data$Management  <- as.character(aggregated_plot_data$Management)
  
  # Uppdaterad create_capm_plots-funktion accepterar avg_market_return och avg_risk_free_rate.
  create_capm_plots <- function(data_bar, data_sml, bar_actual_return_col, bar_expected_return_col,
                                mean_return_col, capm_return_col, beta_col, return_type,
                                avg_market_return, avg_risk_free_rate) {
    
    # Omstrukturerar data till långt format för stapeldiagram
    data_long <- data_bar %>%
      pivot_longer(
        cols = all_of(c(bar_actual_return_col, bar_expected_return_col)),
        names_to = "Return_Type",
        values_to = "Return_Value"
      ) %>%
      mutate(
        Return_Category = case_when(
          Return_Type == bar_actual_return_col    ~ "Överavkastning",
          Return_Type == bar_expected_return_col  ~ "CAPM Förväntad Överavkastning",
          TRUE ~ "Okänd"
        ),
        Legend_Label = case_when(
          Return_Category == "CAPM Förväntad Överavkastning" ~ "CAPM Förväntad Överavkastning",
          Name == "Aktiv"  & Return_Category == "Överavkastning" ~ "Aktiv Överavkastning",
          Name == "Passiv" & Return_Category == "Överavkastning" ~ "Passiv Överavkastning",
          Name == "SIXPRX" & Return_Category == "Överavkastning" ~ "SIXPRX Överavkastning",
          TRUE ~ "Okänd"
        )
      ) %>%
      mutate(
        Legend_Label = factor(Legend_Label, levels = c(
          "Aktiv Överavkastning",
          "Passiv Överavkastning",
          "SIXPRX Överavkastning",
          "CAPM Förväntad Överavkastning"
        ))
      ) %>%
      filter(!is.na(Return_Value))
    
    # Skapar stapeldiagram.
    plot_bar <- ggplot(data_long, aes(x = Name, y = Return_Value * 100, fill = Legend_Label)) +
      geom_bar(stat = "identity", position = position_dodge(width = 0.7), color = "black") +
      labs(
        title = paste("Överavkastning vs CAPM (", return_type, ")", sep = ""),
        x = "Fondkategori",
        y = "Överavkastning (%)",
        fill = "Avkastningstyp"
      ) +
      theme_minimal() +
      theme(
        axis.text.x = element_text(angle = 0, hjust = 0.5, size = 12),
        axis.text.y = element_text(size = 10),
        plot.title  = element_text(hjust = 0.5, size = 16),
        legend.title= element_text(size = 12),
        legend.text = element_text(size = 10),
        legend.position = "right"
      ) +
      scale_fill_manual(values = c(
        "Aktiv Överavkastning"  = "red",
        "Passiv Överavkastning" = "blue",
        "SIXPRX Överavkastning" = "green",
        "CAPM Förväntad Överavkastning" = "black"
      ))
    print(plot_bar)
    
    data_sml <- data_sml %>% filter(!is.na(.data[[beta_col]]), !is.na(.data[[mean_return_col]]))
    
    sml_colors <- c("Active" = "red", "Passive" = "blue")
    sml_labels <- c("Active" = "Aktiv", "Passive" = "Passiv")
    
    plot_sml <- ggplot(data_sml, aes(x = .data[[beta_col]], y = .data[[mean_return_col]] * 100, color = Management)) +
      geom_point(size = 3) +
      geom_abline(intercept = avg_risk_free_rate * 100,
                  slope = (avg_market_return - avg_risk_free_rate) * 100,
                  color = "black", linetype = "dashed", linewidth = 1.2) +
      labs(
        title = paste("Security Market Line", return_type),
        x = "Beta",
        y = "Förväntad avkastning (%)",
        color = "Fondtyp"
      ) +
      theme_minimal() +
      theme(
        plot.title = element_text(hjust = 0.5, size = 16),
        axis.text   = element_text(size = 12),
        legend.title= element_text(size = 12),
        legend.text = element_text(size = 10)
      ) +
      scale_y_continuous(labels = scales::percent_format(scale = 1)) +
      scale_color_manual(values = sml_colors, labels = sml_labels)
    
    print(plot_sml)
  }
  
  create_capm_plots(
    data_bar = aggregated_plot_data,
    data_sml = clean_result_table,
    bar_actual_return_col  = "Excess_Return_Net",
    bar_expected_return_col= "Expected_Excess_Return_Net",
    mean_return_col = "Mean_Return_Net",
    capm_return_col = "Expected_Excess_Return_Net",
    beta_col = "Beta_Net",
    return_type = "netto",
    avg_market_return = avg_market_return_net,
    avg_risk_free_rate = avg_risk_free_rate_net
  )
  
  create_capm_plots(
    data_bar = aggregated_plot_data,
    data_sml = clean_result_table,
    bar_actual_return_col  = "Excess_Return_Gross",
    bar_expected_return_col= "Expected_Excess_Return_Gross",
    mean_return_col = "Mean_Return_Gross",
    capm_return_col = "Expected_Excess_Return_Gross",
    beta_col = "Beta_Gross",
    return_type = "brutto",
    avg_market_return = avg_market_return_gross,
    avg_risk_free_rate = avg_risk_free_rate_gross
  )
  
} else {
  cat("Inga fonder uppfyller kraven efter filtreringen.\n")
}

# ------------------------------------------------------------------------------
# Fama-French trefaktorsmodell
# ------------------------------------------------------------------------------

# Hämtar nettoavkastning.
fund_returns_net <- Funds_long_net_filtered %>%
  dplyr::select(Date, Name, Monthly_Return_Net) %>%
  mutate(Date = floor_date(Date, "month"))

# Hämtar bruttoavkastning.
fund_returns_gross <- Funds_long_gross_filtered %>%
  dplyr::select(Date, Name, Monthly_Return_Gross) %>%
  mutate(Date = floor_date(Date, "month"))

# Hämtar och omstrukturerar data för genomsnittligt marknadsvärde (Average_Market_Cap).
average_market_cap <- Funds %>%
  pivot_longer(cols = starts_with("Average Market Cap (mil) (Long)"), 
               names_to = "Month", values_to = "Average_Market_Cap") %>%
  mutate(Date = as.Date(paste0(str_extract(Month, "\\d{4}-\\d{2}"), "-01"), format="%Y-%m-%d")) %>%
  group_by(Name, Date) %>%
  summarise(
    Average_Market_Cap = mean(Average_Market_Cap, na.rm = TRUE),
    Management = first(Management),
    .groups = 'drop'
  )

# Hämtar och omstrukturerar data för P/B-tal (PB_Ratio).
pb_ratio <- Funds %>%
  pivot_longer(cols = starts_with("P/B Ratio (TTM) (Long)"), 
               names_to = "Month", values_to = "PB_Ratio") %>%
  mutate(Date =as.Date(paste0(str_extract(Month, "\\d{4}-\\d{2}"), "-01"), format="%Y-%m-%d")) %>%
  group_by(Name, Date) %>%
  summarise(
    PB_Ratio = mean(PB_Ratio, na.rm = TRUE),
    .groups = 'drop'
  )

# Slår ihop netto- och bruttoavkastning, och lägger till Market Cap och P/B.
Funds_cleaned <- fund_returns_net %>%
  group_by(Date, Name) %>%
  summarise(Monthly_Return_Net = mean(Monthly_Return_Net, na.rm = TRUE), .groups = "drop") %>%
  inner_join(
    fund_returns_gross %>%
      group_by(Date, Name) %>%
      summarise(Monthly_Return_Gross = mean(Monthly_Return_Gross, na.rm = TRUE), .groups = "drop"),
    by = c("Date", "Name")
  ) %>%
  left_join(average_market_cap, by = c("Date", "Name")) %>%
  left_join(pb_ratio, by = c("Date", "Name")) %>%
  mutate(BM_Ratio = ifelse(PB_Ratio == 0, NA, 1 / PB_Ratio)) %>%
  filter(!is.na(Average_Market_Cap) & !is.na(BM_Ratio))

# Kollar om det finns duplicerade rader för (Name, Date).
duplicates <-  Funds_cleaned %>%
  group_by(Name, Date) %>%
  filter(n() > 1)

# Skapar market_data med Market_Return och Market_Excess_Return (SIXPRX - STIBOR1M).
market_data <- SIXPRX %>%
  mutate(
    Date = as.Date(paste0(Datum, "-01"), format="%Y-%m-%d"),
    Market_Return = Avkastning
  ) %>%
  left_join(STIBOR1M, by = "Date") %>%
  mutate(Market_Excess_Return = Market_Return - STIBOR1M) %>%
  dplyr::select(Date, Market_Return, Market_Excess_Return)

# Lägger till en extra rad för SIXPRX i Funds_cleaned för att kunna analysera indexet.
Funds_cleaned <- Funds_cleaned %>%
  bind_rows(
    market_data %>%
      mutate(
        Name = "SIXPRX",
        Monthly_Return_Net = Market_Return,
        Monthly_Return_Gross = Market_Return,
        Average_Market_Cap = NA_real_,
        BM_Ratio =NA_real_,
        Management = "Index"
      ) %>%
      dplyr::select(Date, Name, Monthly_Return_Net, Monthly_Return_Gross, Average_Market_Cap, BM_Ratio, Management)
  )

# Beräknar Fama-French faktorrer (SMB och HML).
compute_ff_factors <- function(data) {
  # Tar endast fonder med data för Market Cap och BM_Ratio
  data_filtered <- data %>%
    filter(!is.na(Average_Market_Cap) & !is.na(BM_Ratio))
  
  # Sorterar datan i kvintiler av storlek (Size_Group) och värde (Value_Group).
  sorted_data <- data_filtered %>%
    group_by(Date) %>%
    mutate(
      Size_Group = ntile(Average_Market_Cap, 5),
      Value_Group = ntile(BM_Ratio, 5)
    ) %>%
    ungroup()
  
  # Skapar textetikett som identifierar varje portfölj (t.ex. Q1V1).
  portfolios <- sorted_data %>%
    mutate(Portfolio = paste("Q", Size_Group, "V", Value_Group, sep = ""))
  
  # pivotar / omformar data så att Monthly_Return_Net och Monthly_Return_Gross behandlas som netto respektive brutto.
  portfolio_returns <- portfolios %>%
    pivot_longer(
      cols = c("Monthly_Return_Net", "Monthly_Return_Gross"), 
      names_to = "Return_Type", 
      values_to="Monthly_Return"
    ) %>%
    mutate(Return_Type = ifelse(Return_Type == "Monthly_Return_Net", "Net", "Gross")) %>%
    group_by(Date, Portfolio, Return_Type) %>%
    summarise(Portfolio_Return = mean(Monthly_Return, na.rm = TRUE), .groups = "drop")
  
  # SMB-beräkning (smal minus big).
  smb <- portfolio_returns %>%
    mutate(Size_Category = case_when(
      str_detect(Portfolio, "^Q1V") | str_detect(Portfolio, "^Q2V") ~"Small",
      str_detect(Portfolio, "^Q4V") | str_detect(Portfolio, "^Q5V") ~ "Big",
      TRUE ~ "Neutral"
    )) %>%
    filter(Size_Category %in% c("Small", "Big")) %>%
    group_by(Date, Return_Type, Size_Category) %>%
    summarise(Size_Return = mean(Portfolio_Return, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = Size_Category, values_from = Size_Return) %>%
    mutate(SMB = Small - Big) %>%
    dplyr::select(Date, Return_Type, SMB)
  
  # HML-beräkning (high minus low).
  hml <- portfolio_returns %>%
    mutate(Value_Category = case_when(
      str_detect(Portfolio, "V4$") | str_detect(Portfolio,"V5$") ~ "High",
      str_detect(Portfolio, "V1$")| str_detect(Portfolio, "V2$") ~ "Low",
      TRUE ~ "Neutral"
    )) %>%
    filter(Value_Category %in% c("High", "Low")) %>%
    group_by(Date, Return_Type, Value_Category) %>%
    summarise(Value_Return = mean(Portfolio_Return, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = Value_Category, values_from = Value_Return) %>%
    mutate(HML = High - Low) %>%
    dplyr::select(Date, Return_Type, HML)
  
  # Slår ihop smb och hml.
  ff_factors <- smb %>%
    inner_join(hml, by = c("Date", "Return_Type"))
  
  return(ff_factors)
}
# Filtrerar bort aktiv, passiv och SIXPRX innan jag beräknar factor returns.
Funds_cleaned_no_aggregated <- Funds_cleaned %>%
  filter(!Name %in% c("Aktiv", "Passiv", "SIXPRX"))

# compute_ff_factors för att få fram fama-frenchfaktorer.
ff_factors <- compute_ff_factors(Funds_cleaned_no_aggregated)

#hjälpfunktion för att skapa aggregator för aktiva / passiva fonder (utan index)
create_aggregated_returns <- function(data) {
  data %>%
    filter(Management %in% c("Active", "Passive")) %>%
    group_by(Date, Management) %>%
    summarise(
      Monthly_Return_Net = mean(Monthly_Return_Net, na.rm = TRUE),
      Monthly_Return_Gross = mean(Monthly_Return_Gross, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      Name = case_when(
        Management == "Active" ~"Aktiv",
        Management == "Passive" ~ "Passiv"
      )
    ) %>%
    dplyr::select(Date, Name, Monthly_Return_Net, Monthly_Return_Gross, Management) %>%
    mutate(
      Average_Market_Cap =NA_real_,
      BM_Ratio = NA_real_
    )
}

# Skapar aggregatorns data och binder ihop med Funds_cleaned.
aggregated_returns <- create_aggregated_returns(Funds_cleaned)
Funds_cleaned <- Funds_cleaned %>%
  bind_rows(aggregated_returns)

# Långt format (Return_Type = netto / brutto), och slår ihop med ff_factors, STIBOR, market data.
funds_ff <- Funds_cleaned %>%
  pivot_longer(
    cols = c("Monthly_Return_Net", "Monthly_Return_Gross"), 
    names_to = "Return_Type", 
    values_to = "Monthly_Return"
  ) %>%
  mutate(Return_Type = ifelse(Return_Type == "Monthly_Return_Net", "Net", "Gross")) %>%
  left_join(ff_factors, by = c("Date", "Return_Type")) %>%
  left_join(STIBOR1M, by = "Date") %>%
  left_join(market_data, by = "Date") %>%
  mutate(Excess_Return = Monthly_Return - STIBOR1M)

# Definierar en säkerhetsfunktion för regressioner, ifall något kraschar.
safe_regression <- possibly(function(data, formula) {
  lm(as.formula(formula), data = data)
}, otherwise = NULL)

# Kör FF3-regressioner per Name och Return_Type (netto / brutto) och extraherar koefficienter.
FF3_results <- funds_ff %>%
  filter(!Name %in% c("SIXPRX"), !is.na(Name)) %>%
  group_by(Name, Return_Type) %>%
  nest() %>%
  mutate(
    # n_obs: antal rader med relevant data.
    n_obs = map_int(data, ~ nrow(na.omit(.x %>% dplyr::select(Excess_Return, Market_Excess_Return, SMB, HML)))),
    #skapar en linjär modell
    model = map(data, ~ safe_regression(.x, "Excess_Return ~ Market_Excess_Return + SMB + HML")),
    # coeftest: använder robusta standardfel(HC1) för att ta fram teststatistik
    coeftest = map2(model, n_obs, ~ if (!is.null(.x) && .y > 4) coeftest(.x, vcov = vcovHC(.x, type = "HC1")) else NULL),
    # tidied: extraherar estimate, p-value, etc, eller NA om modellen är tom.
    tidied = map(
      coeftest, 
      ~ if (!is.null(.x)) tidy(.x) else tibble(
        term = c("(Intercept)", "Market_Excess_Return", "SMB", "HML"), 
        estimate = NA_real_, 
        std.error =NA_real_, 
        statistic = NA_real_, 
        p.value = NA_real_
      )
    )
  ) %>%
  unnest(tidied) %>%
  filter(term %in% c("(Intercept)", "Market_Excess_Return", "SMB", "HML")) %>%
  dplyr::select(Name, Return_Type, n_obs, term, estimate, std.error, statistic, p.value)

# Separerar netto och brutto, pivotar kolumner för alfa, beta.
FF3_net <- FF3_results %>%
  filter(Return_Type == "Net") %>%
  pivot_wider(
    id_cols = Name,
    names_from = term,
    values_from = estimate,
    names_prefix = "FF3_Net_"
  ) %>%
  dplyr::select(Name, `FF3_Net_(Intercept)`, FF3_Net_Market_Excess_Return, FF3_Net_SMB, FF3_Net_HML) %>%
  rename(
    FF3_Net_Alpha = `FF3_Net_(Intercept)`,
    FF3_Net_Beta_Market = FF3_Net_Market_Excess_Return,
    FF3_Net_Beta_SMB = FF3_Net_SMB,
    FF3_Net_Beta_HML = FF3_Net_HML
  )
FF3_gross <- FF3_results %>%
  filter(Return_Type == "Gross") %>%
  pivot_wider(
    id_cols = Name,
    names_from = term,
    values_from = estimate,
    names_prefix = "FF3_Gross_"
  ) %>%
  dplyr::select(Name, `FF3_Gross_(Intercept)`, FF3_Gross_Market_Excess_Return, FF3_Gross_SMB, FF3_Gross_HML) %>%
  rename(
    FF3_Gross_Alpha = `FF3_Gross_(Intercept)`,
    FF3_Gross_Beta_Market = FF3_Gross_Market_Excess_Return,
    FF3_Gross_Beta_SMB = FF3_Gross_SMB,
    FF3_Gross_Beta_HML = FF3_Gross_HML
  )

# Skapar en rad för SIXPRX (index) med alfa = 0, beta = 1 osv.
FF3_sixprx <- data.frame(
  Name = "SIXPRX",
  FF3_Net_Alpha = 0,
  FF3_Net_Beta_Market = 1,
  FF3_Net_Beta_SMB=0,
  FF3_Net_Beta_HML = 0,
  FF3_Gross_Alpha = 0,
  FF3_Gross_Beta_Market = 1,
  FF3_Gross_Beta_SMB = 0,
  FF3_Gross_Beta_HML =  0,
  stringsAsFactors = FALSE
)

# Slår ihop netto och brutto i FF3_coefficients.
FF3_coefficients <- FF3_net %>%
  left_join(FF3_gross, by = "Name") %>%
  bind_rows(FF3_sixprx)

# Lägger in FF3-koeff. i funds_ff.
funds_ff <- funds_ff %>%
  left_join(FF3_coefficients, by = "Name")

# Beräknar förväntad överavkastning (FF3) och skillnad mot faktisk.
funds_ff <- funds_ff %>%
  left_join(Funds_cleaned %>% dplyr::select(Name, Management) %>% distinct(), by = "Name", suffix = c("", ".y")) %>%
  mutate(Management = coalesce(Management, Management.y)) %>%
  dplyr::select(-Management.y)

funds_ff <- funds_ff %>%
  mutate(
    Expected_Excess_Return = case_when(
      Return_Type == "Net" & !is.na(FF3_Net_Alpha) ~ FF3_Net_Alpha +
        FF3_Net_Beta_Market * Market_Excess_Return +
        FF3_Net_Beta_SMB * SMB +
        FF3_Net_Beta_HML * HML,
      Return_Type == "Gross" & !is.na(FF3_Gross_Alpha) ~ FF3_Gross_Alpha +
        FF3_Gross_Beta_Market * Market_Excess_Return +
        FF3_Gross_Beta_SMB * SMB +
        FF3_Gross_Beta_HML * HML,
      TRUE ~ NA_real_
    ),
    Difference = Excess_Return - Expected_Excess_Return
  )

# Sammanfattar per fond och Return_Type (netto / brutto).
ff_summary <- funds_ff %>%
  filter(!Name %in% c("Aktiv", "Passiv"), !is.na(Name)) %>%
  group_by(Name, Return_Type) %>%
  summarise(
    Mean_Excess_Return = mean(Excess_Return, na.rm = TRUE),
    Mean_Expected_Excess_Return = mean(Expected_Excess_Return, na.rm = TRUE),
    Mean_Difference = mean(Difference, na.rm = TRUE),
    .groups = "drop"
  )

# Gör motsvarande för kategorier (aktiv / passiv), slår ihop i en egen tabell.
ff_summary_category <- funds_ff %>%
  filter(!Name %in% c("SIXPRX", "Aktiv", "Passiv"), !is.na(Management)) %>%
  group_by(Date, Return_Type, Management) %>%
  summarise(
    Excess_Return = mean(Excess_Return, na.rm = TRUE),
    Expected_Excess_Return = mean(Expected_Excess_Return, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Name = case_when(
      Management == "Active" ~"Aktiv",
      Management == "Passive" ~ "Passiv"
    ),
    Difference = Excess_Return - Expected_Excess_Return
  ) %>%
  group_by(Name, Return_Type) %>%
  summarise(
    Mean_Excess_Return =mean(Excess_Return, na.rm = TRUE),
    Mean_Expected_Excess_Return = mean(Expected_Excess_Return, na.rm = TRUE),
    Mean_Difference = mean(Difference, na.rm = TRUE),
    .groups = "drop"
  )

# Slår ihop ff_summary och ff_summary_category.
ff_summary_combined <- bind_rows(ff_summary, ff_summary_category)

# Kollar om det finns duplicerade rader .
duplicates <- ff_summary_combined %>%
  group_by(Name, Return_Type) %>%
  summarise(n = n(), .groups = 'drop') %>%
  filter(n > 1)

if (nrow(duplicates) > 0) {
  print("Upprepningar/duplicates hittades:")
  print(duplicates)
} else {
  print("Inga upprepningar/duplicates hittades.")
}

# Pivotar ihop netto / brutto i brett format.
ff_summary_wide <- ff_summary_combined %>%
  pivot_wider(
    id_cols = Name,
    names_from = Return_Type,
    values_from = c(
      Mean_Excess_Return,
      Mean_Expected_Excess_Return,
      Mean_Difference
    ),
    names_glue = "{.value}_{Return_Type}"
  )

# Integrerarar resultaten i result_table.
result_table <- result_table %>%
  left_join(ff_summary_wide, by = "Name") %>%
  left_join(FF3_coefficients, by = "Name")

required_cols <- c(
  "Mean_Difference_Net", "Mean_Difference_Gross",
  "FF3_Net_Alpha", "FF3_Net_Beta_Market", "FF3_Net_Beta_SMB", "FF3_Net_Beta_HML",
  "FF3_Gross_Alpha", "FF3_Gross_Beta_Market", "FF3_Gross_Beta_SMB", "FF3_Gross_Beta_HML"
)

for (col in required_cols) {
  if (!col %in% names(result_table)) {
    result_table[[col]] <- NA_real_
  }
}

# Byter namn på kolumner i result_table_clean.
result_table_clean<-result_table %>%
  rename(
    Excess_Return_Net_FF3 = Mean_Excess_Return_Net,
    Expected_Excess_Return_FF3_Net = Mean_Expected_Excess_Return_Net,
    Difference_Net_FF3= Mean_Difference_Net,
    Excess_Return_Gross_FF3 = Mean_Excess_Return_Gross,
    Expected_Excess_Return_FF3_Gross = Mean_Expected_Excess_Return_Gross,
    Difference_Gross_FF3 = Mean_Difference_Gross
  )

print(result_table_clean)

# Skapar stapeldiagram för FF3 beräknad (förväntad) vs faktisk överavkastning.
data_net_ff3 <- result_table_clean %>%
  # Väljer endast aktiv, passiv, och SIXPRX.
  filter(Name %in% c("Aktiv", "Passiv", "SIXPRX")) %>%
  # Hämtar kolumnerna med faktisk respektive förväntad nettoöveravkastning.
  dplyr::select(Name, Excess_Return_Net_FF3, Expected_Excess_Return_FF3_Net) %>%
  # Pivotar så Excess_Return_Net_FF3 och Expected_Excess_Return_FF3_Net hamnar i samma kolumn.
  pivot_longer(cols = c(Excess_Return_Net_FF3, Expected_Excess_Return_FF3_Net),
               names_to = "Avkastningstyp", values_to = "Overavkastning") %>%
  # Gör om kolumnen avkastningstyp så att den blir tydligare.
  mutate(
    Avkastningstyp = case_when(
      Avkastningstyp == "Excess_Return_Net_FF3" ~ "Aktiv Överavkastning",
      Avkastningstyp == "Expected_Excess_Return_FF3_Net" ~ "FF3 Förväntad Överavkastning"
    ),
    legend_group = case_when(
      Avkastningstyp == "FF3 Förväntad Överavkastning" ~ "FF3 Förväntad Överavkastning",
      TRUE ~ paste(Name, Avkastningstyp, sep = ".")
    )
  ) %>%
  mutate(legend_group = factor(legend_group, levels = c(
    "Aktiv.Aktiv Överavkastning",
    "Passiv.Aktiv Överavkastning",
    "SIXPRX.Aktiv Överavkastning",
    "FF3 Förväntad Överavkastning"
  ))) %>%
  filter(!is.na(Overavkastning))

data_gross_ff3 <- result_table_clean %>%
  # Väljer samma fonder fast för brutto.
  filter(Name %in%c("Aktiv", "Passiv", "SIXPRX")) %>%
  # Hämtar faktisk och förväntad bruttoöveravkastning.
  dplyr::select(Name, Excess_Return_Gross_FF3, Expected_Excess_Return_FF3_Gross) %>%
  # samma pivot för brutto.
  pivot_longer(cols = c(Excess_Return_Gross_FF3, Expected_Excess_Return_FF3_Gross),
               names_to = "Avkastningstyp", values_to = "Overavkastning") %>%
  mutate(
    Avkastningstyp = case_when(
      Avkastningstyp == "Excess_Return_Gross_FF3" ~ "Aktiv Överavkastning",
      Avkastningstyp == "Expected_Excess_Return_FF3_Gross" ~ "FF3 Förväntad Överavkastning"
    ),
    legend_group = case_when(
      Avkastningstyp == "FF3 Förväntad Överavkastning" ~ "FF3 Förväntad Överavkastning",
      TRUE ~ paste(Name, Avkastningstyp, sep = ".")
    )
  ) %>%
  mutate(legend_group = factor(legend_group, levels = c(
    "Aktiv.Aktiv Överavkastning",
    "Passiv.Aktiv Överavkastning",
    "SIXPRX.Aktiv Överavkastning",
    "FF3 Förväntad Överavkastning"
  ))) %>%
  filter(!is.na(Overavkastning))
custom_colors <- c(
  "Aktiv.Aktiv Överavkastning" = "red",
  "Passiv.Aktiv Överavkastning" = "blue",
  "SIXPRX.Aktiv Överavkastning" = "green",
  "FF3 Förväntad Överavkastning" = "black"
)

custom_labels <- c(
  "Aktiv.Aktiv Överavkastning" = "Aktiv Överavkastning",
  "Passiv.Aktiv Överavkastning" = "Passiv Överavkastning",
  "SIXPRX.Aktiv Överavkastning" = "SIXPRX Överavkastning",
  "FF3 Förväntad Överavkastning" = "FF3 Förväntad Överavkastning"
)

# Skapar diagram för netto (data_net_ff3).
plot_net_ff3 <- ggplot(data_net_ff3, aes(x = Name, y = Overavkastning * 100, fill = legend_group)) +
  geom_bar(stat = "identity", position = position_dodge2(padding = 0), color = "black") +
  scale_fill_manual(
    values = custom_colors,
    labels = custom_labels,
    name = "Avkastningstyp",
    drop = FALSE
  ) +
  labs(
    title = "Överavkastning vs FF3 (Netto)",
    x = "Fond",
    y = "Överavkastning (%)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust=0.5,size=16),
    legend.title = element_text(size=12),
    legend.text = element_text(size=10)
  )
# Skapar diagram för brutto (data_gross_ff3).
plot_gross_ff3 <- ggplot(data_gross_ff3, aes(x = Name, y = Overavkastning * 100, fill = legend_group))+
  geom_bar(stat = "identity", position = position_dodge2(padding = 0),color = "black")+
  scale_fill_manual(
    values = custom_colors,
    labels = custom_labels,
    name = "Avkastningstyp",
    drop = FALSE
  ) +
  labs(
    title = "Överavkastning vs FF3 (Brutto)",
    x = "Fond",
    y = "Överavkastning (%)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust=0.5,size=16),
    legend.title = element_text(size=12),
    legend.text = element_text(size=10)
  )

print(plot_net_ff3)
print(plot_gross_ff3)

# Definierar färger för alfa och beta (net/brutto).
consistent_colors <- c(
  "Alfa (Netto)" = "purple", 
  "Beta (Marknad, Netto)" = "orange",
  "Beta (SMB, Netto)" = "yellow",
  "Beta (HML, Netto)" = "brown",
  "Alfa (Brutto)" = "purple",
  "Beta (Marknad, Brutto)" = "orange",
  "Beta (SMB, Brutto)" = "yellow",
  "Beta (HML, Brutto)" = "brown"
)

# data för netto: plockar ut FF3_Net_Alpha, beta osv, pivotar till (koefficienttyp, värde).
data_net <- result_table_clean %>%
  filter(Name %in% c("Aktiv", "Passiv")) %>%
  dplyr::select(
    Name,
    FF3_Net_Alpha,
    FF3_Net_Beta_Market,
    FF3_Net_Beta_SMB,
    FF3_Net_Beta_HML
  ) %>%
  pivot_longer(
    cols = starts_with("FF3_Net"),
    names_to = "Koefficienttyp",
    values_to = "Värde"
  ) %>%
  mutate(
    Koefficienttyp = case_when(
      Koefficienttyp == "FF3_Net_Alpha"         ~ "Alfa (Netto)",
      Koefficienttyp == "FF3_Net_Beta_Market"   ~ "Beta (Marknad, Netto)",  # <- FIX
      Koefficienttyp == "FF3_Net_Beta_SMB"      ~ "Beta (SMB, Netto)",
      Koefficienttyp == "FF3_Net_Beta_HML"      ~ "Beta (HML, Netto)"
    ),
    Koefficienttyp = factor(
      Koefficienttyp,
      levels = c("Alfa (Netto)", "Beta (Marknad, Netto)", "Beta (SMB, Netto)", "Beta (HML, Netto)")
    )
  ) %>%
  filter(!is.na(Värde))

# Data för brutto: FF3_Gross_Alpha, beta osv, pivotar på samma sätt.
data_gross <- result_table_clean %>%
  filter(Name %in% c("Aktiv", "Passiv")) %>%
  dplyr::select(
    Name,
    FF3_Gross_Alpha,
    FF3_Gross_Beta_Market,
    FF3_Gross_Beta_SMB,
    FF3_Gross_Beta_HML
  ) %>%
  pivot_longer(
    cols = starts_with("FF3_Gross"),
    names_to = "Koefficienttyp",
    values_to = "Värde"
  ) %>%
  mutate(
    Koefficienttyp = case_when(
      Koefficienttyp == "FF3_Gross_Alpha"       ~ "Alfa (Brutto)",
      Koefficienttyp == "FF3_Gross_Beta_Market" ~ "Beta (Marknad, Brutto)",
      Koefficienttyp == "FF3_Gross_Beta_SMB"    ~ "Beta (SMB, Brutto)",     # <- FIX
      Koefficienttyp == "FF3_Gross_Beta_HML"    ~ "Beta (HML, Brutto)"
    ),
    Koefficienttyp = factor(
      Koefficienttyp,
      levels = c("Alfa (Brutto)", "Beta (Marknad, Brutto)", "Beta (SMB, Brutto)", "Beta (HML, Brutto)")
    )
  ) %>%
  filter(!is.na(Värde))

# Stapeldiagram för nettokoefficienter.
plot_net <- ggplot(data_net, aes(x = Name, y = Värde, fill = Koefficienttyp)) +
  geom_bar(stat = "identity", position = "dodge", color = "black") +
  scale_fill_manual(values = consistent_colors, drop = FALSE) +
  geom_text(aes(label = sprintf("%.4f", Värde)), position = position_dodge(width = 0.9), vjust = -0.5,size =3) +
  labs(
    title = "Alfa och Beta Koefficienter (Netto)",
    x = "Förvaltningstyp",
    y = "Värde"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_blank(),
    plot.title = element_text(hjust=0.5,size=16)
  )

# Stpeldiagram för bruttokoefficienter.
plot_gross <- ggplot(data_gross, aes(x = Name, y = Värde, fill = Koefficienttyp)) +
  geom_bar(stat = "identity", position = "dodge", color = "black") +
  scale_fill_manual(values = consistent_colors, drop = FALSE) +
  geom_text(aes(label = sprintf("%.4f", Värde)), position = position_dodge(width = 0.9), vjust = -0.5, size = 3) +
  labs(
    title = "Alfa och Beta Koefficienter (Brutto)",
    x = "Förvaltningstyp",
    y = "Värde"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_blank(),
    plot.title = element_text(hjust=0.5,size=16)
  )

print(plot_net)
print(plot_gross)

# Statistiska tester
# ------------------------------------------------------------------------------
if (nrow(result_table_clean) > 0) {
  perform_excess_tests <- function(data, actual_excess_col, expected_excess_col, return_type) {
    # Räknar differensen mellan faktisk och förväntad excess return.
    differences <- na.omit(data[[actual_excess_col]] - data[[expected_excess_col]])
    
    if (length(differences) > 2) {
      shapiro_result <- shapiro.test(differences)
      cat("\nShapiro-Wilk test för skillnader mellan Faktisk och Fama-French Förväntad Överavkastning (", return_type, "):\n", sep = "")
      print(shapiro_result)
    } else {
      cat("\nShapiro-Wilk test kunde inte utföras ", return_type, " eftersom det finns för få värden.\n", sep = "")
      return()
    }
    
    # väljer test baserat på normalitet.
    if (shapiro_result$p.value>0.05) {
      test_result <- t.test(data[[actual_excess_col]], data[[expected_excess_col]], paired = TRUE, na.action = na.omit)
      test_name <- "t-test (Parat)"
    } else {
      test_result <- wilcox.test(data[[actual_excess_col]], data[[expected_excess_col]], paired = TRUE, na.action = na.omit)
      test_name <- "Wilcoxon Signed-Rank Test (Parat)"
    }
    
    cat("\n", test_name, " för ", return_type, ":\n", sep = "")
    print(test_result)
  }
  
  # Funktion för netto respektive brutto.
  perform_excess_tests(result_table_clean, "Excess_Return_Net_FF3","Expected_Excess_Return_FF3_Net", "Nettoöveravkastning")
  perform_excess_tests(result_table_clean, "Excess_Return_Gross_FF3", "Expected_Excess_Return_FF3_Gross", "Bruttoöveravkastning")
}

# Dummyregression (FF3-alfa) för aktiv / passiv - plockar ut FF3_Net_Alpha och FF3_Gross_Alpha.
df_ff3_alpha <- result_table_clean %>%
  dplyr::select(Name, Management, FF3_Net_Alpha, FF3_Gross_Alpha) %>%
  filter(!is.na(FF3_Net_Alpha), !is.na(FF3_Gross_Alpha))

# Skapar en dummy (Active_dummy = 1, Passive=0), utesluter index.
df_ff3_alpha <- df_ff3_alpha %>%
  mutate(
    Active_dummy = case_when(
      Management== "Active"  ~ 1,
      Management == "Passive" ~ 0,
      TRUE ~ NA_real_
    )
  ) %>%
  filter(!is.na(Active_dummy))

# Kör regressionsmodeller för nettoalfa och bruttoalfa.
model_ff3_net <- lm(FF3_Net_Alpha ~ Active_dummy, data = df_ff3_alpha)
model_ff3_gross <- lm(FF3_Gross_Alpha ~ Active_dummy, data =df_ff3_alpha)

# Extraherar resultat.
res_ff3_net <- tidy(model_ff3_net)
res_ff3_gross <- tidy(model_ff3_gross)

# Sammanfattar (R^2, F, osv) för netto respektive brutto.
summary_ff3_net  <- summary(model_ff3_net)
r2_net <- summary_ff3_net$r.squared
adjr2_net <- summary_ff3_net$ adj.r.squared
fstat_net <- summary_ff3_net$fstatistic
f_value_net <- fstat_net[1]
df1_net <- fstat_net[2]
df2_net <- fstat_net[3]
p_f_net <- pf(f_value_net, df1_net, df2_net, lower.tail=  FALSE)
one_minus_r2_net <- 1 - r2_net

summary_ff3_gross <- summary(model_ff3_gross)
r2_gross <- summary_ff3_gross$r.squared
adjr2_gross <- summary_ff3_gross$adj.r.squared
fstat_gross <- summary_ff3_gross$fstatistic
f_value_gross <- fstat_gross[1]
df1_gross <- fstat_gross[2]
df2_gross <- fstat_gross[3]
p_f_gross<- pf(f_value_gross, df1_gross, df2_gross, lower.tail=FALSE)
one_minus_r2_gross<- 1 - r2_gross

# Skapar en tabell över FF3-dummy-regression (netto / brutto).
ff3_dummy_table <- data.frame(
  Term = c("Intercept (Passiv=0)", "Active_dummy(1)"),
  FF3_NetAlpha_Estimate = res_ff3_net$estimate,
  FF3_NetAlpha_Pvalue = res_ff3_net$p.value,
  FF3_GrossAlpha_Estimate = res_ff3_gross$estimate,
  FF3_GrossAlpha_Pvalue = res_ff3_gross$p.value
)

print(ff3_dummy_table)

cat("\nFF3 Net-Alpha regression:\n")
cat("R^2 =", r2_net, 
    "Justerad R^2 =", adjr2_net, 
    "1 - R^2 =", one_minus_r2_net, "\n")
cat("F =", f_value_net, 
    "df1 =", df1_net, 
    "df2 =", df2_net, 
    "p(F) =", p_f_net, 
    "nobs =", nobs(model_ff3_net), "\n")

cat("\nFF3 Gross-Alpha regression:\n")
cat("R^2 =", r2_gross, 
    "Justerad R^2 =", adjr2_gross, 
    "1 - R^2 =", one_minus_r2_gross,"\n")
cat("F =", f_value_gross, 
    "df1 =", df1_gross, 
    "df2 =", df2_gross, 
    "p(F) =", p_f_gross, 
    "nobs =", nobs(model_ff3_gross), "\n")

# Beräknar smb och hml (månad vs. år), och skriver ut tabeller.
smb_hml_monthly <- ff_factors %>%
  filter(!is.na(SMB), !is.na(HML)) %>%
  group_by(Return_Type) %>%
  summarise(
    SMB_Mean = mean(SMB, na.rm = TRUE)*100,
    SMB_Std = sd(SMB,  na.rm = TRUE)*100,
    HML_Mean = mean(HML, na.rm = TRUE)*100,
    HML_Std = sd(HML,  na.rm = TRUE)*100,
    .groups = "drop"
  )

print(smb_hml_monthly)

smb_hml_yearly_all <- ff_factors %>%
  filter(!is.na(SMB), !is.na(HML)) %>%
  mutate(Year = year(Date)) %>%
  group_by(Year, Return_Type) %>%
  filter(n() == 12) %>%  
  summarise(
    SMB_Yearly = (prod(1 + SMB) - 1)*100,
    HML_Yearly = (prod(1 + HML) - 1)*100,
    .groups = "drop"
  ) %>%
  arrange(Year, Return_Type)

# Sammanfattar smb / hml (årsvis).
smb_hml_yearly_summary <- smb_hml_yearly_all %>%
  group_by(Return_Type) %>%
  summarise(
    SMB_Yearly_Mean = mean(SMB_Yearly, na.rm=TRUE),
    SMB_Yearly_Std  = sd(SMB_Yearly, na.rm=TRUE),
    HML_Yearly_Mean = mean(HML_Yearly, na.rm=TRUE),
    HML_Yearly_Std  = sd(HML_Yearly, na.rm=TRUE),
    .groups = "drop"
  )

print(smb_hml_yearly_all)
print(smb_hml_yearly_summary)

# ------------------------------------------------------------------------------
# Sharpekvot
# ------------------------------------------------------------------------------

# Hämtar filtrerade netto- och bruttodataseten från tidigare steg.
funds_net_filtered <- Funds_long_net_filtered
funds_gross_filtered <- Funds_long_gross_filtered

# Skapar en lista över fonder som är giltiga i Funds_cleaned efter all rensning.
filtered_fund_names <- unique(Funds_cleaned$Name)

# Filtrerar bort fonder som inte finns i Funds_cleaned (netto och brutto).
funds_net_filtered <- funds_net_filtered %>%
  filter(Name %in% filtered_fund_names)

funds_gross_filtered <- funds_gross_filtered %>%
  filter(Name %in% filtered_fund_names)

# Lägger till STIBOR1M för att kunna räkna ut överavkastning för netto och brutto.
funds_net_filtered <- funds_net_filtered %>%
  left_join(STIBOR1M, by = "Date") %>%
  mutate(
    Excess_Return_Net = Monthly_Return_Net - STIBOR1M
  )

funds_gross_filtered <- funds_gross_filtered %>%
  left_join(STIBOR1M, by = "Date") %>%
  mutate(
    Excess_Return_Gross = Monthly_Return_Gross -STIBOR1M
  )

# Funktion för att beräknar sharpekvoter per kategori.
calculate_category_sharpe <- function(data, excess_return_col) {
  category_monthly_excess <- data %>%
    group_by(Date, Management) %>%
    summarise(
      Category_Excess_Return = mean({{ excess_return_col }}, na.rm = TRUE),
      .groups = 'drop'
    )
  
  # Beräknar sharpekvoter per kategori.
  category_sharpe <- category_monthly_excess %>%
    group_by(Management) %>%
    summarise(
      Mean_Excess_Return = mean(Category_Excess_Return, na.rm = TRUE),
      Std_Dev_Excess_Return = sd(Category_Excess_Return, na.rm = TRUE),
      Sharpe_Ratio = Mean_Excess_Return / Std_Dev_Excess_Return,
      .groups = 'drop'
    )
  
  return(category_sharpe)
}

# Funktion för att skapa dataframe med kategorier och månatlig överavkastning.
get_category_monthly_excess <- function(data, excess_return_col) {
  category_monthly_excess <- data %>%
    group_by(Date, Management) %>%
    summarise(
      Category_Excess_Return = mean({{ excess_return_col }},na.rm = TRUE),
      .groups = 'drop'
    )
  return(category_monthly_excess)
}

# Beräknar sharpekvoter för kategorier.
category_sharpe_net <- calculate_category_sharpe(funds_net_filtered, Excess_Return_Net)
category_sharpe_gross <- calculate_category_sharpe(funds_gross_filtered, Excess_Return_Gross)

# Sharpekvot för SIXPRX.
SIXPRX_excess_returns <- SIXPRX %>%
  left_join(STIBOR1M, by = "Date") %>%
  mutate(Excess_Return = Avkastning - STIBOR1M) %>%
  dplyr::select(Date, Excess_Return)

SIXPRX_sharpe <- SIXPRX_excess_returns %>%
  summarise(
    Mean_Excess_Return = mean(Excess_Return, na.rm = TRUE),
    Std_Dev_Excess_Return = sd(Excess_Return, na.rm = TRUE),
    Sharpe_Ratio = Mean_Excess_Return / Std_Dev_Excess_Return
  )

# Förbereder data för individuella fonder.
sharpe_data_net <- funds_net_filtered %>%
  group_by(Name, Management) %>%
  summarise(
    Sharpe_Ratio = mean(Excess_Return_Net, na.rm = TRUE) /
      sd(Excess_Return_Net, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  filter(!is.na(Sharpe_Ratio))

sharpe_data_gross <- funds_gross_filtered %>%
  group_by(Name, Management) %>%
  summarise(
    Sharpe_Ratio = mean(Excess_Return_Gross, na.rm = TRUE) /
      sd(Excess_Return_Gross, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  filter(!is.na(Sharpe_Ratio))

# Ändrar management till svenska (Aktiv/Passiv) för fonderna.
sharpe_data_net$Management <- dplyr::recode(sharpe_data_net$Management, Active = "Aktiv", Passive = "Passiv")
sharpe_data_gross$Management <- dplyr::recode(sharpe_data_gross$Management, Active = "Aktiv", Passive = "Passiv")

# Gör samma sak men för kategorierna.
category_sharpe_net$Management <- dplyr::recode(category_sharpe_net$Management, Active = "Aktiv", Passive = "Passiv")
category_sharpe_gross$Management <- dplyr::recode(category_sharpe_gross$Management, Active = "Aktiv", Passive = "Passiv")

# Samma men på månatliga överavkastningar.
category_monthly_excess_net <- get_category_monthly_excess(funds_net_filtered, Excess_Return_Net)
category_monthly_excess_net$Management <- dplyr::recode(category_monthly_excess_net$Management, Active = "Aktiv", Passive = "Passiv")

category_monthly_excess_gross <- get_category_monthly_excess(funds_gross_filtered, Excess_Return_Gross)
category_monthly_excess_gross$Management <- dplyr::recode(category_monthly_excess_gross$Management, Active = "Aktiv", Passive = "Passiv")

print(sharpe_data_net)
print(sharpe_data_gross)
print(category_sharpe_net)
print(category_sharpe_gross)
print(SIXPRX_sharpe)

# Hämtar sharpekvoten för SIXPRX.
sharpe_sixprx <- SIXPRX_sharpe$Sharpe_Ratio

# Begränsar extremvärden för att undvika outliers.
cap_sharpe_ratio <- function(x, lower = -2, upper= 2) {
  pmax(pmin(x, upper), lower)
}

sharpe_data_net <- sharpe_data_net %>%
  mutate(Sharpe_Ratio_Capped = cap_sharpe_ratio(Sharpe_Ratio))

sharpe_data_gross <- sharpe_data_gross %>%
  mutate(Sharpe_Ratio_Capped = cap_sharpe_ratio(Sharpe_Ratio))

# Hjälpfunktion för att skapa boxplott med sharpekvot.
create_sharpe_boxplot <- function(data, y_col, mgmt_col, title_text, subtitle_text, sharpe_index,caption_text) {
  ggplot(data, aes(x = .data[[mgmt_col]], y = .data[[y_col]], fill = .data[[mgmt_col]]))+
    geom_boxplot(coef = 3) +
    geom_jitter(width = 0.2, alpha = 0.5, size = 1) +
    labs(
      title = title_text,
      subtitle = subtitle_text,
      x = "Kategori",
      y = "Sharpekvot",
      caption = caption_text,
      fill = "Kategori"
    ) +
    theme_minimal() +
    theme(
      plot.caption = element_text(hjust = 0.5, size = 10, face = "italic"),
      plot.title = element_text(hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5)
    ) +
    scale_fill_manual(values = c("Aktiv" = "red", "Passiv" = "blue")) +
    geom_hline(yintercept = sharpe_index, linetype = "dashed", color = "green",linewidth = 1)
}

plot_title_net <- "Boxplott Sharpekvoter: Nettoavkastning"
plot_subtitle_net <- "Med SIXPRX referens"
plot_caption <- "Grön streckad linje representerar Sharpekvot för SIXPRX index"

plot_net <- create_sharpe_boxplot(
  data = sharpe_data_net,
  y_col = "Sharpe_Ratio_Capped",
  mgmt_col = "Management",
  title_text = plot_title_net,
  subtitle_text = plot_subtitle_net,
  sharpe_index = sharpe_sixprx,
  caption_text = plot_caption
)

plot_title_gross <- "Boxplott Sharpekvoter: Bruttoavkastning"
plot_subtitle_gross <- "Med SIXPRX referens"

plot_gross <- create_sharpe_boxplot(
  data = sharpe_data_gross,
  y_col = "Sharpe_Ratio_Capped",
  mgmt_col = "Management",
  title_text = plot_title_gross,
  subtitle_text = plot_subtitle_gross,
  sharpe_index = sharpe_sixprx,
  caption_text = plot_caption
)

print(plot_net)
print(plot_gross)

# -----------------------------------------------------------------------------
# Sortinokvot
# -----------------------------------------------------------------------------

# Beräknar nedsidesrisk.
calculate_downside_deviation <- function(returns,risk_free_rates) {
  negative_returns <- returns - risk_free_rates
  negative_returns[negative_returns > 0] <- 0
  sqrt(mean(negative_returns^2, na.rm = TRUE))
}

# Beräknar sortinokvot på kategorinivå (aktiv / passiv).
calculate_category_sortino<- function(data, return_col) {
  category_monthly_returns <- data %>%
    group_by(Date, Management) %>%
    summarise(
      Category_Return = mean({{ return_col }}, na.rm = TRUE),
      .groups = 'drop'
    ) %>%
    left_join(STIBOR1M, by = "Date")
  
  category_sortino <- category_monthly_returns %>%
    group_by(Management) %>%
    summarise(
      Mean_Return = mean(Category_Return, na.rm = TRUE),
      Downside_Deviation = calculate_downside_deviation(Category_Return,STIBOR1M),
      Sortino_Ratio= (Mean_Return - mean(STIBOR1M, na.rm = TRUE)) / Downside_Deviation,
      .groups = 'drop'
    )
  
  category_sortino
}

# Beräknars sortinokvoter för enskilda/individuella fonder (netto/brutto).
sortino_data_net <- funds_net_filtered %>%
  group_by(Name, Management) %>%
  summarise(
    Mean_Return = mean(Monthly_Return_Net, na.rm = TRUE),
    Downside_Deviation = calculate_downside_deviation(Monthly_Return_Net, STIBOR1M),
    Sortino_Ratio =(Mean_Return - mean(STIBOR1M, na.rm = TRUE)) /Downside_Deviation,
    .groups = 'drop'
  ) %>%
  filter(!is.na(Sortino_Ratio) & is.finite(Sortino_Ratio)) %>%
  mutate(Management = dplyr::recode(Management, Active = "Aktiv", Passive = "Passiv"))

sortino_data_gross <- funds_gross_filtered %>%
  group_by(Name, Management) %>%
  summarise(
    Mean_Return = mean(Monthly_Return_Gross, na.rm = TRUE),
    Downside_Deviation = calculate_downside_deviation(Monthly_Return_Gross, STIBOR1M),
    Sortino_Ratio = (Mean_Return - mean(STIBOR1M, na.rm = TRUE)) / Downside_Deviation,
    .groups = 'drop'
  ) %>%
  filter(!is.na(Sortino_Ratio) & is.finite(Sortino_Ratio)) %>%
  mutate(Management= dplyr::recode(Management, Active = "Aktiv", Passive = "Passiv"))

print(sortino_data_net)
print(sortino_data_gross)

# Visar därefter sortinokvoter (netto/brutto) för kategorierna.
category_sortino_net <- calculate_category_sortino(funds_net_filtered, Monthly_Return_Net) %>%
  mutate(Management = dplyr::recode(Management, Active = "Aktiv", Passive = "Passiv"))

category_sortino_gross <- calculate_category_sortino(funds_gross_filtered, Monthly_Return_Gross) %>%
  mutate(Management = dplyr::recode(Management, Active = "Aktiv", Passive = "Passiv"))

print(category_sortino_net)
print(category_sortino_gross)

# Sortinokvot för SIXPRX.
sortino_sixprx <- SIXPRX %>%
  left_join(STIBOR1M, by = "Date") %>%
  summarise(
    Mean_Return = mean(Avkastning, na.rm = TRUE),
    Downside_Deviation =calculate_downside_deviation(Avkastning, STIBOR1M),
    Sortino_Ratio = (Mean_Return - mean(STIBOR1M, na.rm = TRUE)) / Downside_Deviation
  )

print(sortino_sixprx)

# Begränsar sortinokvoter vid plottning (cappar).
sortino_sixprx_value <- sortino_sixprx$Sortino_Ratio

cap_sortino_ratio <- function(x, lower= -1, upper = 1) {
  pmax(pmin(x, upper), lower)
}

sortino_data_net_plot <- sortino_data_net %>%
  mutate(Sortino_Ratio_Capped = cap_sortino_ratio(Sortino_Ratio))

sortino_data_gross_plot <- sortino_data_gross %>%
  mutate(Sortino_Ratio_Capped = cap_sortino_ratio(Sortino_Ratio))

# Hjälpfunktion för boxplott.
create_sortino_boxplot <- function(data, y_col, mgmt_col, title_text, subtitle_text, caption_text, index_value) {
  ggplot(data, aes(x = .data[[mgmt_col]], y = .data[[y_col]], fill =.data[[mgmt_col]])) +
    geom_boxplot(coef = 3) +
    geom_jitter(width = 0.2, alpha = 0.5, size = 1) +
    labs(
      title = title_text,
      subtitle = subtitle_text,
      x = "Kategori",
      y = "Sortinokvot",
      caption = caption_text,
      fill = "Kategori"
    ) +
    theme_minimal() +
    theme(
      plot.caption = element_text(hjust = 0.5, size = 10, face ="italic"),
      plot.title = element_text(hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5)
    ) +
    scale_fill_manual(values = c("Aktiv" = "red", "Passiv"= "blue")) +
    geom_hline(
      yintercept = cap_sortino_ratio(index_value),
      linetype = "dashed",
      color = "green",
      linewidth = 1
    )
}

# Skapar boxplott: netto.
plot_title_net <- "Boxplott Sortinokvoter: Nettoavkastning"
plot_subtitle_net <- "Med SIXPRX referens"
plot_caption <- "Grön streckad linje representerar Sortinokvot för SIXPRX index"

plot_net <- create_sortino_boxplot(
  data = sortino_data_net_plot,
  y_col = "Sortino_Ratio_Capped",
  mgmt_col = "Management",
  title_text = plot_title_net,
  subtitle_text = plot_subtitle_net,
  caption_text = plot_caption,
  index_value = sortino_sixprx_value
)

# Skapar boxplott: brutto.
plot_title_gross <- "Boxplott Sortinokvoter: Bruttoavkastning"
plot_subtitle_gross <- "Med SIXPRX referens"

plot_gross <- create_sortino_boxplot(
  data = sortino_data_gross_plot,
  y_col = "Sortino_Ratio_Capped",
  mgmt_col = "Management",
  title_text = plot_title_gross,
  subtitle_text = plot_subtitle_gross,
  caption_text = plot_caption,
  index_value = sortino_sixprx_value
)

print(plot_net)
print(plot_gross)

# ------------------------------------------------------------------------------
# Treynorkvot
# ------------------------------------------------------------------------------

# Kodar om management till svenska (netto och brutto).
funds_net_filtered <- funds_net_filtered %>%
  mutate(
    Management = dplyr::case_when(
      Management == "Active" ~ "Aktiv",
      Management == "Passive" ~ "Passiv",
      TRUE ~ Management
    ),
    Management = factor(Management, levels = c("Aktiv", "Passiv", "Index"))
  )

funds_gross_filtered <- funds_gross_filtered %>%
  mutate(
    Management = dplyr::case_when(
      Management == "Active" ~ "Aktiv",
      Management == "Passive" ~"Passiv",
      TRUE ~ Management
    ),
    Management = factor(Management, levels = c("Aktiv", "Passiv", "Index"))
  )

# Hjälpfunktioner

# Funktion för att beräkna beta för en enskild fond.
calculate_beta <- function(fund_returns, market_returns) {
  combined_data <- data.frame(
    Fund_Return = fund_returns,
    Market_Return = market_returns
  )
  combined_data <- na.omit(combined_data)
  
  if (nrow(combined_data) > 1) {
    model <- lm(Fund_Return ~ Market_Return, data = combined_data)
    beta  <- coef(model)[["Market_Return"]]
  } else {
    beta <- NA
  }
  
  return(beta)
}

# Beräknar individull treynorkvot för varje fond.
calculate_individual_treynor <- function(funds_data, market_data, risk_free_rates, return_col) {
  return_col <- enquo(return_col)
  treynor_list <- list()
  fund_names <- unique(funds_data$Name)
  
  for (fund in fund_names) {
    fund_data <- funds_data %>% filter(Name == fund)
    
    merged_data <- fund_data %>%
      dplyr::select(Date, Fund_Return = !!return_col) %>%
      left_join(
        market_data %>% dplyr::select(Date, Market_Return = Avkastning),
        by = "Date"
      ) %>%
      left_join(risk_free_rates, by = "Date")  
    
    merged_data <- merged_data %>%
      mutate(
        Excess_Fund_Return = Fund_Return -STIBOR1M,
        Excess_Market_Return = Market_Return - STIBOR1M
      ) %>%
      filter(!is.na(Excess_Fund_Return) & !is.na(Excess_Market_Return))
    
    if (nrow(merged_data) > 1) {
      mean_excess_return <- mean(merged_data$Excess_Fund_Return, na.rm = TRUE)
      beta <- calculate_beta(
        merged_data$Excess_Fund_Return,
        merged_data$Excess_Market_Return
      )
      treynor_ratio <- ifelse(
        !is.na(beta) && beta != 0,
        mean_excess_return / beta,
        NA
      )
      
      treynor_list[[fund]] <- data.frame(
        Name = fund,
        Mean_Excess_Return = mean_excess_return,
        Beta = beta,
        Treynor_Ratio = treynor_ratio
      )
    }
  }
  
  if (length(treynor_list) > 0) {
    treynor_data <- do.call(rbind, treynor_list)
  } else {
    treynor_data <- data.frame()
  }
  
  return(treynor_data)
}

# Beräknar treynorkvot på kategorinivå (aktiv / passiv / index).
calculate_category_treynor_overall <- function(funds_data, market_data, risk_free_rates, return_col) {
  return_col <- enquo(return_col)
  
  merged_data <- funds_data %>%
    dplyr::select(Date, Name, Management, Fund_Return = !!return_col) %>%
    left_join(
      market_data %>% dplyr::select(Date, Market_Return = Avkastning),
      by = "Date"
    ) %>%
    left_join(risk_free_rates, by = "Date") %>%
    mutate(
      Excess_Fund_Return = Fund_Return- STIBOR1M,
      Excess_Market_Return = Market_Return - STIBOR1M
    ) %>%
    filter(!is.na(Excess_Fund_Return) & !is.na(Excess_Market_Return))
  
  category_overall <- merged_data %>%
    group_by(Management) %>%
    summarise(
      Mean_Excess_Return = mean(Excess_Fund_Return,na.rm = TRUE),
      Beta = calculate_beta(Excess_Fund_Return, Excess_Market_Return),
      .groups = 'drop'
    )
  
  return(category_overall)
}

# Beräknar månadsvis treynor per kategori.
calculate_monthly_category_treynor <- function(funds_data, market_data, risk_free_rates,
                                               return_col, category_overall) {
  return_col <- enquo(return_col)
  
  monthly_data <- funds_data %>%
    dplyr::select(Date, Name, Management, Fund_Return = !!return_col) %>%
    left_join(
      market_data %>% dplyr::select(Date, Market_Return = Avkastning),
      by = "Date"
    ) %>%
    left_join(risk_free_rates, by = "Date") %>%
    mutate(Excess_Fund_Return = Fund_Return - STIBOR1M) %>%
    group_by(Date, Management) %>%
    summarise(
      Monthly_Mean_Excess_Return = mean(Excess_Fund_Return, na.rm = TRUE),
      .groups = 'drop'
    ) %>%
    left_join(category_overall %>% dplyr::select(Management, Beta), by = "Management")
  
  monthly_data <- monthly_data %>%
    mutate(
      Monthly_Treynor = ifelse(!is.na(Beta) & Beta != 0,
                               Monthly_Mean_Excess_Return / Beta,
                               NA)
    )
  
  return(monthly_data)
}

# Beräknar treynorkvot för index (SIXPRX).
calculate_treynor_index <- function(market_data, risk_free_rates) {
  index_data <- market_data %>%
    dplyr::select(Date, Market_Return = Avkastning) %>%
    left_join(risk_free_rates, by = "Date") %>%
    mutate(
      Excess_Market_Return = Market_Return - STIBOR1M
    ) %>%
    filter(!is.na(Excess_Market_Return))
  
  mean_excess_return <- mean(index_data$Excess_Market_Return, na.rm = TRUE)
  beta <- 1
  treynor_ratio <- mean_excess_return / beta
  
  data.frame(
    Name = "SIXPRX",
    Mean_Excess_Return = mean_excess_return,
    Beta = beta,
    Treynor_Ratio =treynor_ratio
  )
}

# Skapar boxplot för treynorkvoter.
create_treynor_boxplot <- function(treynor_data, category_col = "Management", type_label) {
  treynor_data <- treynor_data %>%
    filter(!is.na(Treynor_Ratio) & is.finite(Treynor_Ratio))
  
  treynor_plot_data <- treynor_data %>%
    mutate(
      Management = factor(Management, levels = c("Aktiv", "Passiv", "Index")),
      Category = Management
    )
  
  # Hämtar treynor-värdet för SIXPRX.
  sixprx_value <- treynor_plot_data %>%
    filter(Name == "SIXPRX") %>%
    pull(Treynor_Ratio)
  
  ggplot(treynor_plot_data %>% filter(Name != "SIXPRX"),
         aes(x = Category, y =Treynor_Ratio, fill = Category)) +
    geom_boxplot(coef = 3) +
    geom_jitter(width = 0.2, alpha = 0.5, size = 1) +
    geom_hline(yintercept = sixprx_value, linetype = "dashed",
               color = "green", size = 1) +
    labs(
      title = paste("Boxplott Treynorkvoter (", type_label, ")", sep = ""),
      subtitle = "Med SIXPRX referens",
      x = "Kategori",
      y = "Treynorkvot",
      fill = "Kategori",
      caption = "Grön streckad linje representerar Treynorkvot för SIXPRX index"
    ) +
    theme_minimal() +
    theme(
      plot.caption = element_text(hjust = 0.5),
      plot.title = element_text(hjust = 0.5, size = 14),
      plot.subtitle = element_text(hjust = 0.5, size = 12),
      legend.title = element_text()
    ) +
    scale_fill_manual(values = c(
      "Aktiv" = "red",
      "Passiv" = "blue",
      "Index" = "green"
    )) +
    guides(fill = guide_legend(title = "Kategori")) +
    scale_x_discrete(labels = c(
      "Aktiv" = "Aktiv",
      "Passiv"= "Passiv",
      "Index"  = "Index"
    )) +
    scale_y_continuous(labels = scales::comma)
}

# Treynor för enskilda fonder (netto och brutto).
treynor_individual_net <- calculate_individual_treynor(
  funds_data = funds_net_filtered,
  market_data = SIXPRX,
  risk_free_rates= STIBOR1M,
  return_col = Monthly_Return_Net
)

if (nrow(treynor_individual_net) == 0) {
  stop("Kan inte beräkna treynorkvoter (netto).")
}

treynor_individual_gross <- calculate_individual_treynor(
  funds_data = funds_gross_filtered,
  market_data = SIXPRX,
  risk_free_rates = STIBOR1M,
  return_col = Monthly_Return_Gross
)

if (nrow(treynor_individual_gross) == 0) {
  stop("Kan inte beräkna treynorkvoter (btutto).")
}

treynor_individual_net_clean <- treynor_individual_net %>%
  left_join(
    funds_net_filtered %>% dplyr::select(Name, Management) %>% distinct(),
    by = "Name"
  ) %>%
  mutate(Management = factor(Management, levels = c("Aktiv", "Passiv", "Index"))) %>%
  filter(!is.na(Treynor_Ratio) & is.finite(Treynor_Ratio))

print(treynor_individual_net_clean %>% as_tibble())

treynor_individual_gross_clean<- treynor_individual_gross %>%
  left_join(
    funds_gross_filtered %>% dplyr::select(Name, Management) %>% distinct(),
    by = "Name"
  ) %>%
  mutate(Management = factor(Management, levels = c("Aktiv", "Passiv", "Index"))) %>%
  filter(!is.na(Treynor_Ratio) & is.finite(Treynor_Ratio))

print(treynor_individual_gross_clean %>% as_tibble())

# Treynorkvot för SIXPRX.
treynor_sixprx <-calculate_treynor_index(
  market_data = SIXPRX,
  risk_free_rates = STIBOR1M
)
treynor_sixprx$Management <- "Index"

print(treynor_sixprx)

# Treynorkvot på kategorinivå (netto och brutto).
category_overall_net <- calculate_category_treynor_overall(
  funds_data = funds_net_filtered,
  market_data  = SIXPRX,
  risk_free_rates = STIBOR1M,
  return_col = Monthly_Return_Net
)

category_overall_net_print <- category_overall_net %>%
  mutate(Treynor_Ratio = Mean_Excess_Return / Beta) %>%
  mutate(Name = ifelse(Management == "Aktiv", "Aktiv", "Passiv")) %>%
  dplyr::select(Name, Mean_Excess_Return, Beta, Treynor_Ratio, Management)

print(category_overall_net_print %>% filter(Management == "Aktiv"))
print(category_overall_net_print %>% filter(Management == "Passiv"))

category_overall_gross <- calculate_category_treynor_overall(
  funds_data = funds_gross_filtered,
  market_data = SIXPRX,
  risk_free_rates = STIBOR1M,
  return_col= Monthly_Return_Gross
)

category_overall_gross_print <- category_overall_gross %>%
  mutate(Treynor_Ratio = Mean_Excess_Return /Beta) %>%
  mutate(Name = ifelse(Management == "Aktiv",  "Aktiv", "Passiv")) %>%
  dplyr::select(Name, Mean_Excess_Return, Beta, Treynor_Ratio, Management)

print(category_overall_gross_print %>% filter(Management== "Aktiv"))
print(category_overall_gross_print %>% filter(Management == "Passiv"))

# Skapar boxplots för enskilda fonder + SIXPRX (netto och brutto).
treynor_data_net <- treynor_individual_net_clean %>%
  bind_rows(treynor_sixprx %>% dplyr::select(Name, Treynor_Ratio, Management))

plot_treynor_net <- create_treynor_boxplot(
  treynor_data_net,
  type_label = "Nettoavkastning"
)
print(plot_treynor_net)

treynor_data_gross <- treynor_individual_gross_clean %>%
  bind_rows(treynor_sixprx %>% dplyr::select(Name, Treynor_Ratio, Management))

plot_treynor_gross <- create_treynor_boxplot(
  treynor_data_gross,
  type_label = "Bruttoavkastning"
)
print(plot_treynor_gross)

# Månadsvis treynorkvot per kategori (netto och brutto).
monthly_treynor_net <-calculate_monthly_category_treynor(
  funds_data = funds_net_filtered,
  market_data = SIXPRX,
  risk_free_rates = STIBOR1M,
  return_col= Monthly_Return_Net,
  category_overall = category_overall_net
)

monthly_treynor_gross <- calculate_monthly_category_treynor(
  funds_data = funds_gross_filtered,
  market_data = SIXPRX,
  risk_free_rates = STIBOR1M,
  return_col= Monthly_Return_Gross,
  category_overall = category_overall_gross
)
# ------------------------------------------------------------------------------
#  Informationskvot 
# ------------------------------------------------------------------------------

# Beräknar informationskvot på individnivå (active return / tracking error).
calculate_information_ratio_individual <-function(funds_data, market_data, return_col) {
  return_col <- enquo(return_col)
  
  fund_market_data <- funds_data %>%
    dplyr::select(Date, Name, Fund_Return = !!return_col) %>%
    left_join(
      market_data %>% dplyr::select(Date, Market_Return = Avkastning),
      by = "Date"
    ) %>%
    group_by(Name) %>%
    mutate(Active_Return = Fund_Return - Market_Return) %>%
    summarise(
      Mean_Active_Return = mean(Active_Return, na.rm = TRUE),
      Tracking_Error = sd(Active_Return, na.rm = TRUE),
      Information_Ratio = ifelse(Tracking_Error ==0, NA, Mean_Active_Return / Tracking_Error),
      .groups = 'drop'
    )
  
  return(fund_market_data)
}

# Räknar informationskvot på kategorinivå (aktiv / passiv).
calculate_information_ratio_category <- function(funds_data, market_data, return_col) {
  return_col <- enquo(return_col)
  
  category_monthly_returns <- funds_data %>%
    group_by(Date, Management) %>%
    summarise(
      Category_Return = mean(!!return_col, na.rm = TRUE),
      .groups = 'drop'
    )
  
  category_market_data <- category_monthly_returns %>%
    left_join(
      market_data %>% dplyr::select(Date, Market_Return = Avkastning),
      by = "Date"
    ) %>%
    mutate(Active_Return = Category_Return - Market_Return)
  
  info_ratio_category <- category_market_data %>%
    group_by(Management) %>%
    summarise(
      Mean_Active_Return = mean(Active_Return, na.rm = TRUE),
      Tracking_Error = sd(Active_Return, na.rm = TRUE),
      Information_Ratio = ifelse(Tracking_Error == 0, NA, Mean_Active_Return / Tracking_Error),
      .groups = 'drop'
    )
  
  return(info_ratio_category)
}
calculate_sixprx_information_ratio <- function() {
  # Sätter informationskvot för SIXPRX till 0.
  tibble(
    Name = "SIXPRX",
    Information_Ratio = 0
  )
}

# Skapar en boxplott för informationskvoter (med referenslinje för SIXPRX).
create_info_ratio_boxplot <- function(info_ratios, sixprx_info_ratio, type_label) {
  info_ratios <- info_ratios %>% 
    filter(!is.na(Information_Ratio))
  
  info_data <- info_ratios %>%
    mutate(
      Category = factor(
        dplyr::recode(Management,
                      ACTIVE = "Aktiv",
                      PASSIVE = "Passiv",
                      "Active" = "Aktiv",
                      "Passive"= "Passiv"
        ),
        levels = c("Aktiv", "Passiv")
      )
    )
  
  colors <- c("Aktiv" = "red", "Passiv" = "blue")
  
  ggplot(info_data, aes(x = Category, y = Information_Ratio, fill = Category)) +
    geom_boxplot(outlier.shape = NA) +
    geom_jitter(width = 0.2, alpha = 0.5) +
    geom_hline(
      yintercept = sixprx_info_ratio,
      linetype = "dashed",
      color = "green",
      size = 1
    ) +
    labs(
      title= paste("Boxplot för Informationskvoter (", type_label, ")", sep = ""),
      subtitle = "Med SIXPRX Referens",
      x= "Kategori",
      y = "Informationskvot",
      fill = "Kategori",
      caption = "Grön streckad linje representera Informationskvot för SIXPRX Index"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, size = 14),
      plot.subtitle = element_text(hjust = 0.5, size = 12),
      plot.caption = element_text(hjust = 0.5, face = "italic"),
      legend.title = element_text(face = "bold")
    ) +
    scale_fill_manual(values = colors) +
    scale_x_discrete(labels = c("Aktiv" = "Aktiv", "Passiv" = "Passiv")) +
    guides(fill = guide_legend(title = "Kategori"))
}

# Individuella fonder: netto.
info_ratios_funds_net <- calculate_information_ratio_individual(
  funds_data= funds_net_filtered,
  market_data = SIXPRX,
  return_col = Monthly_Return_Net
)

info_ratios_funds_net <- info_ratios_funds_net %>%
  left_join(
    funds_net_filtered %>% dplyr::select(Name, Management) %>% distinct(),
    by = "Name"
  ) %>%
  mutate(
    Management = dplyr::recode(
      Management,
      ACTIVE = "Aktiv",
      PASSIVE = "Passiv",
      "Active" = "Aktiv",
      "Passive"= "Passiv"
    )
  ) %>%
  filter(!is.na(Information_Ratio))

cat("\nInformationskvoter: Individuella fonder (Netto)\n")
print(info_ratios_funds_net)

# Individuella fonder: brutto.
info_ratios_funds_gross <- calculate_information_ratio_individual(
  funds_data = funds_gross_filtered,
  market_data = SIXPRX,
  return_col = Monthly_Return_Gross
)

info_ratios_funds_gross <-info_ratios_funds_gross %>%
  left_join(
    funds_gross_filtered %>% dplyr::select(Name, Management) %>% distinct(),
    by = "Name"
  ) %>%
  mutate(
    Management = dplyr::recode(
      Management,
      ACTIVE = "Aktiv",
      PASSIVE = "Passiv",
      "Active" = "Aktiv",
      "Passive"= "Passiv"
    )
  ) %>%
  filter(!is.na(Information_Ratio))

cat("\nInformationskvoter: Individuella fonder (Brutto)\n")
print(info_ratios_funds_gross)

# Kategorier: netto.
info_ratios_category_net <- calculate_information_ratio_category(
  funds_data = funds_net_filtered,
  market_data = SIXPRX,
  return_col = Monthly_Return_Net
)

info_ratios_category_net$Management <- dplyr::recode(
  info_ratios_category_net$Management,
  ACTIVE = "Aktiv",
  PASSIVE = "Passiv",
  "Active" = "Aktiv",
  "Passive"= "Passiv"
)

print(info_ratios_category_net)

#Kategorier: brutto.
info_ratios_category_gross <- calculate_information_ratio_category(
  funds_data  = funds_gross_filtered,
  market_data = SIXPRX,
  return_col  = Monthly_Return_Gross
)

info_ratios_category_gross$Management <- dplyr::recode(
  info_ratios_category_gross$Management,
  ACTIVE = "Aktiv",
  PASSIVE = "Passiv",
  "Active" = "Aktiv",
  "Passive"= "Passiv"
)
print(info_ratios_category_gross)

# Sätter informationskvoten för SIXPRX till 0.
sixprx_info_ratio <- calculate_sixprx_information_ratio()
print(sixprx_info_ratio)

sixprx_info_value <- sixprx_info_ratio$Information_Ratio

# Skapar boxplottar (netto och brutto).
boxplot_net <- create_info_ratio_boxplot(
  info_ratios = info_ratios_funds_net,
  sixprx_info_ratio = sixprx_info_value,
  type_label = "Nettoavkastning"
)
print(boxplot_net)

boxplot_gross <-create_info_ratio_boxplot(
  info_ratios = info_ratios_funds_gross,
  sixprx_info_ratio = sixprx_info_value,
  type_label = "Bruttoavkastning"
)
print(boxplot_gross)

# ------------------------------------------------------------------------------
# Jensens alfa
# ------------------------------------------------------------------------------

# Hjälpfunktion för att beräkna beta. 
calculate_beta <- function(fund_returns, market_returns) {
  combined_data <- data.frame(Fund_Return = fund_returns, Market_Return = market_returns)
  combined_data <- na.omit(combined_data)
  
  if (nrow(combined_data) > 1) {
    model <- lm(Fund_Return ~ Market_Return, data = combined_data)
    beta  <- coef(model)[["Market_Return"]]
  } else {
    beta  <- NA
  }
  
  return(beta)
}

# Räknar jensens alfa för varje enskild fond. 
calculate_jensens_alpha_individual <- function(funds_data, market_data, risk_free_rates,return_col) {
  return_col <- enquo(return_col)
  alpha_list <- list()
  fund_names <- unique(funds_data$Name)
  
  for (fund in fund_names) {
    fund_data <- funds_data %>% filter(Name == fund)
    
    merged_data <- fund_data %>%
      dplyr::select(Date, Fund_Return = !!return_col) %>%
      left_join(
        market_data %>% dplyr::select(Date, Market_Return = Avkastning),
        by = "Date"
      ) %>%
      left_join(risk_free_rates, by = "Date") %>%
      mutate(
        Excess_Fund_Return = Fund_Return - STIBOR1M,
        Excess_Market_Return = Market_Return - STIBOR1M
      ) %>%
      filter(!is.na(Excess_Fund_Return) & !is.na(Excess_Market_Return))
    
    if (nrow(merged_data) >= 2) {
      beta <- calculate_beta(merged_data$Excess_Fund_Return, merged_data$Excess_Market_Return)
      
      mean_excess_fund_return <- mean(merged_data$Excess_Fund_Return, na.rm = TRUE)
      mean_excess_market_return <- mean(merged_data$Excess_Market_Return, na.rm = TRUE)
      
      jensens_alpha <- mean_excess_fund_return - beta * mean_excess_market_return
      
      alpha_list[[fund]] <- data.frame(
        Name = fund,
        Mean_Excess_Fund_Return = mean_excess_fund_return,
        Beta = beta,
        Jensens_Alpha = jensens_alpha
      )
    }
  }
  
  alpha_data <- do.call(rbind, alpha_list)
  return(alpha_data)
}

# Beräknar jensens alfa på kategorinivå (aktiv/ passiv).
calculate_jensens_alpha_category <- function(funds_data, market_data, risk_free_rates, return_col) {
  return_col <- enquo(return_col)
  
  category_monthly_returns <- funds_data %>%
    group_by(Date, Management) %>%
    summarise(
      Category_Return = mean(!!return_col, na.rm = TRUE),
      .groups ='drop'
    )
  
  merged_data <- category_monthly_returns %>%
    left_join(
      market_data %>% dplyr::select(Date, Market_Return = Avkastning),
      by = "Date"
    ) %>%
    left_join(risk_free_rates, by = "Date") %>%
    mutate(
      Excess_Category_Return = Category_Return - STIBOR1M,
      Excess_Market_Return = Market_Return - STIBOR1M
    ) %>%
    filter(!is.na(Excess_Category_Return) & !is.na(Excess_Market_Return))
  
  alpha_data <- merged_data %>%
    group_by(Management) %>%
    summarise(
      Beta = calculate_beta(Excess_Category_Return, Excess_Market_Return),
      Mean_Excess_Category_Return = mean(Excess_Category_Return, na.rm = TRUE),
      Mean_Excess_Market_Return = mean(Excess_Market_Return, na.rm = TRUE),
      Jensens_Alpha = Mean_Excess_Category_Return - Beta * Mean_Excess_Market_Return,
      .groups = 'drop'
    )
  
  return(alpha_data)
}

# Sätter jensens alfa för SIXPRX till 0 (beta = 1).
calculate_jensens_alpha_sixprx <- function(market_data, risk_free_rates) {
  merged_data <- market_data %>%
    dplyr::select(Date, Market_Return = Avkastning) %>%
    left_join(risk_free_rates, by = "Date") %>%
    mutate(
      Excess_Market_Return = Market_Return - STIBOR1M
    ) %>%
    filter(!is.na(Excess_Market_Return))
  
  beta <-1
  mean_excess_market_return <- mean(merged_data$Excess_Market_Return, na.rm = TRUE)
  jensens_alpha <- 0
  
  data.frame(
    Name = "SIXPRX",
    Mean_Excess_Fund_Return = mean_excess_market_return,
    Beta = beta,
    Jensens_Alpha = jensens_alpha
  )
}

# Skapar boxplott för jensens alfa (netto / brutto).
create_jensens_alpha_boxplot <- function(alpha_data, type_label) {
  alpha_data <- alpha_data %>%
    filter(!is.na(Jensens_Alpha)) %>%
    mutate(
      Management = factor(
        dplyr::recode(
          Management,
          ACTIVE = "Aktiv",
          PASSIVE = "Passiv",
          "Active"= "Aktiv",
          "Passive"= "Passiv",
          "Index" = "Index"     
        ),
        levels = c("Aktiv", "Passiv", "Index")
      )
    )
  
  colors <- c("Aktiv" = "red", "Passiv" = "blue", "Index"= "green")
  
  ggplot(alpha_data %>% filter(Management != "Index"), aes(x = Management, y = Jensens_Alpha, fill = Management)) +
    geom_boxplot(outlier.shape = NA) +
    geom_jitter(width = 0.2, alpha = 0.5) +
    geom_hline(
      yintercept = 0,
      linetype   = "dashed",
      color      = "green",
      size       = 1
    ) +
    labs(
      title = paste("Boxplot för Jensens Alfa (", type_label, ")", sep = ""),
      subtitle = "Med SIXPRX Referens",
      x = "Kategori",
      y = "Jensens Alfa",
      fill = "Kategori",
      caption = "Grön streckad linje representerar Jensens Alfa för SIXPRX Index"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, size = 14),
      plot.subtitle = element_text(hjust = 0.5, size = 12),
      plot.caption = element_text(hjust = 0.5, face = "italic"),
      legend.title = element_text(face = "bold")
    ) +
    scale_fill_manual(values = colors) +
    scale_x_discrete(labels = c("Aktiv" = "Aktiv", "Passiv" = "Passiv", "Index" = "Index")) +
    guides(fill = guide_legend(title = "Kategori"))
}

# Förbereder data (netto / brutto) och filtrerar. 
Funds_long_filtered_net <- Funds_long_net  %>% filter(Name %in% filtered_fund_names)
Funds_long_filtered_gross <- Funds_long_gross %>% filter(Name %in%filtered_fund_names)

# Beräknar jensens alfa för individuella fonder (netto/brutto). 
jensens_alpha_individual_net <- calculate_jensens_alpha_individual(
  Funds_long_filtered_net,
  SIXPRX,
  STIBOR1M,
  Monthly_Return_Net
)

jensens_alpha_individual_gross <- calculate_jensens_alpha_individual(
  Funds_long_filtered_gross,
  SIXPRX,
  STIBOR1M,
  Monthly_Return_Gross
)

# Lägger till management och kodar om. 
jensens_alpha_individual_net <- jensens_alpha_individual_net %>%
  left_join(
    Funds_long_filtered_net %>% dplyr::select(Name, Management) %>% distinct(),
    by = "Name"
  ) %>%
  mutate(
    Management = dplyr::recode(
      Management,
      ACTIVE = "Aktiv",
      PASSIVE = "Passiv"
    )
  )

jensens_alpha_individual_gross <- jensens_alpha_individual_gross %>%
  left_join(
    Funds_long_filtered_gross %>% dplyr::select(Name, Management) %>% distinct(),
    by = "Name"
  ) %>%
  mutate(
    Management = dplyr::recode(
      Management,
      ACTIVE = "Aktiv",
      PASSIVE = "Passiv"
    )
  )

print(as_tibble(jensens_alpha_individual_net))
print(as_tibble(jensens_alpha_individual_gross))

# Beräknar jensens alfa för kategorier (netto/brutto).
jensens_alpha_category_net <- calculate_jensens_alpha_category(
  Funds_long_filtered_net,
  SIXPRX,
  STIBOR1M,
  Monthly_Return_Net
)

jensens_alpha_category_net$Management <- dplyr::recode(
  jensens_alpha_category_net$Management,
  ACTIVE = "Aktiv",
  PASSIVE = "Passiv"
)

jensens_alpha_category_gross <- calculate_jensens_alpha_category(
  Funds_long_filtered_gross,
  SIXPRX,
  STIBOR1M,
  Monthly_Return_Gross
)

jensens_alpha_category_gross$Management <- dplyr::recode(
  jensens_alpha_category_gross$Management,
  ACTIVE = "Aktiv",
  PASSIVE = "Passiv"
)

print(jensens_alpha_category_net)
print(jensens_alpha_category_gross)

# Jensens alfa för SIXPRX (index). 
jensens_alpha_sixprx <- calculate_jensens_alpha_sixprx(SIXPRX, STIBOR1M)
jensens_alpha_sixprx$Management <- "Index"

print(jensens_alpha_sixprx)

# Skapar boxplottarna.

# Netto.
alpha_data_net <- jensens_alpha_individual_net %>%
  bind_rows(
    jensens_alpha_sixprx %>% 
      dplyr::select(Name,Mean_Excess_Fund_Return, Beta, Jensens_Alpha, Management)
  )
plot_jensens_alpha_net <- create_jensens_alpha_boxplot(alpha_data_net, "Nettoavkastning")
print(plot_jensens_alpha_net)

# Brutto. 
alpha_data_gross <- jensens_alpha_individual_gross %>%
  bind_rows(
    jensens_alpha_sixprx %>% 
      dplyr::select(Name, Mean_Excess_Fund_Return, Beta, Jensens_Alpha, Management)
  )

plot_jensens_alpha_gross <- create_jensens_alpha_boxplot(alpha_data_gross, "Bruttoavkastning")
print(plot_jensens_alpha_gross)
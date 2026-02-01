library(readxl)
library(DT)
library(ggplot2)
library(dplyr)
library(tidyr)
library(ggrepel)
library(plotly)
library(stringr)
library(lubridate) # Added for month() and year()
library(gridExtra) # Added for grid.arrange() and tableGrob()
library(RColorBrewer)
library(writexl)

# --- 1. Load All Station Data ---

# ---PROJECT STATIONS---####
df_and_new<- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/combined data for entry and exit Station wise data.xlsx", sheet=1)
colnames(df_and_new) <- c("Date","Hour","Station","SV Entry","QR Entry","Total Entry","SV Exit","QR Exit","Total Exit")
df_gwc_new<- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/combined data for entry and exit Station wise data.xlsx", sheet=8)
colnames(df_gwc_new) <- c("Date","Hour","Station","SV Entry","QR Entry","Total Entry","SV Exit","QR Exit","Total Exit")
df_icy_new<- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/combined data for entry and exit Station wise data.xlsx", sheet=9)
colnames(df_icy_new) <- c("Date","Hour","Station","SV Entry","QR Entry","Total Entry","SV Exit","QR Exit","Total Exit")
df_nst_new<- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/combined data for entry and exit Station wise data.xlsx", sheet=15)
colnames(df_nst_new) <- c("Date","Hour","Station","SV Entry","QR Entry","Total Entry","SV Exit","QR Exit","Total Exit")
df_vnz_new<- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/combined data for entry and exit Station wise data.xlsx", sheet=27)
colnames(df_vnz_new) <- c("Date","Hour","Station","SV Entry","QR Entry","Total Entry","SV Exit","QR Exit","Total Exit")

df_and_old<- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/Full_QR_Combined_Station_Report_Part_2.xlsx", sheet=1)
df_gwc_old<- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/Full_QR_Combined_Station_Report_Part_2.xlsx", sheet=8)
df_icy_old<- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/Full_QR_Combined_Station_Report_Part_2.xlsx", sheet=10)
df_nst_old<- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/Full_QR_Combined_Station_Report_Part_3.xlsx", sheet=5)
df_vnz_old<- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/Full_QR_Combined_Station_Report_Part_4.xlsx", sheet=8)

df_and <- bind_rows(df_and_old,df_and_new)
df_gwc <- bind_rows(df_gwc_old,df_gwc_new)
df_icy <- bind_rows(df_icy_old,df_icy_new)
df_nst <- bind_rows(df_nst_old,df_nst_new)
df_vnz <- bind_rows(df_vnz_old,df_vnz_new)


#---OTHER STATIONS---####
df_bopodi_new <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/combined data for entry and exit Station wise data.xlsx", sheet=2)
colnames(df_bopodi_new) <- c("Date","Hour","Station","SV Entry","QR Entry","Total Entry","SV Exit","QR Exit","Total Exit")
df_dapodi_new <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/combined data for entry and exit Station wise data.xlsx", sheet=5)
colnames(df_dapodi_new) <- c("Date","Hour","Station","SV Entry","QR Entry","Total Entry","SV Exit","QR Exit","Total Exit")
df_deccan_new  <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/combined data for entry and exit Station wise data.xlsx", sheet=6)
colnames(df_deccan_new) <- c("Date","Hour","Station","SV Entry","QR Entry","Total Entry","SV Exit","QR Exit","Total Exit")
df_kalyani_new <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/combined data for entry and exit Station wise data.xlsx", sheet=10)
colnames(df_kalyani_new) <- c("Date","Hour","Station","SV Entry","QR Entry","Total Entry","SV Exit","QR Exit","Total Exit")
df_nashik_new  <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/combined data for entry and exit Station wise data.xlsx", sheet=16)
colnames(df_nashik_new) <- c("Date","Hour","Station","SV Entry","QR Entry","Total Entry","SV Exit","QR Exit","Total Exit")
df_pcmc_new <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/combined data for entry and exit Station wise data.xlsx", sheet=17)
colnames(df_pcmc_new) <- c("Date","Hour","Station","SV Entry","QR Entry","Total Entry","SV Exit","QR Exit","Total Exit")
df_pmc_new <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/combined data for entry and exit Station wise data.xlsx", sheet=19)
colnames(df_pmc_new) <- c("Date","Hour","Station","SV Entry","QR Entry","Total Entry","SV Exit","QR Exit","Total Exit")
df_shivaji_new <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/combined data for entry and exit Station wise data.xlsx", sheet=25)
colnames(df_shivaji_new) <- c("Date","Hour","Station","SV Entry","QR Entry","Total Entry","SV Exit","QR Exit","Total Exit")

df_deccan_old  <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/Full_QR_Combined_Station_Report_Part_2.xlsx", sheet=6)
df_pmc_old <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/Full_QR_Combined_Station_Report_Part_3.xlsx", sheet=9)
df_kalyani_old <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/Full_QR_Combined_Station_Report_Part_2.xlsx", sheet=11)
df_pcmc_old <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/Full_QR_Combined_Station_Report_Part_3.xlsx", sheet=7)
df_nashik_old  <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/Full_QR_Combined_Station_Report_Part_3.xlsx", sheet=6) #Nashik Phata
df_dapodi_old <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/Full_QR_Combined_Station_Report_Part_2.xlsx", sheet=5)
df_bopodi_old <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/Full_QR_Combined_Station_Report_Part_2.xlsx", sheet=2)
df_shivaji_old <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/Full_QR_Combined_Station_Report_Part_4.xlsx", sheet=5)

df_bopodi <- bind_rows(df_bopodi_old,df_bopodi_new)
df_dapodi <- bind_rows(df_dapodi_old,df_dapodi_new)
df_deccan <- bind_rows(df_deccan_old,df_deccan_new)
df_kalyani <- bind_rows(df_kalyani_old,df_kalyani_new)
df_nashik <- bind_rows(df_nashik_old,df_nashik_new)
df_pcmc <- bind_rows(df_pcmc_old,df_pcmc_new)
df_pmc <- bind_rows(df_pmc_old,df_pmc_new)
df_shivaji <- bind_rows(df_shivaji_old,df_shivaji_new)

###############
#ruby hall, yerwada, mandai, kasarwadi, bund garden
df_ruby_new <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/combined data for entry and exit Station wise data.xlsx", sheet=23)
colnames(df_ruby_new) <- c("Date","Hour","Station","SV Entry","QR Entry","Total Entry","SV Exit","QR Exit","Total Exit")
df_ruby_old <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/Full_QR_Combined_Station_Report_Part_4.xlsx", sheet=3)

df_yerwada_new <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/combined data for entry and exit Station wise data.xlsx", sheet=28)
colnames(df_yerwada_new) <- c("Date","Hour","Station","SV Entry","QR Entry","Total Entry","SV Exit","QR Exit","Total Exit")
df_yerwada_old <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/Full_QR_Combined_Station_Report_Part_4.xlsx", sheet=9)

df_mandai_new <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/combined data for entry and exit Station wise data.xlsx", sheet=14)
colnames(df_mandai_new) <- c("Date","Hour","Station","SV Entry","QR Entry","Total Entry","SV Exit","QR Exit","Total Exit")
df_mandai_old  <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/Full_QR_Combined_Station_Report_Part_3.xlsx", sheet=4)

df_kasarwadi_new <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/combined data for entry and exit Station wise data.xlsx", sheet=11)
colnames(df_kasarwadi_new) <- c("Date","Hour","Station","SV Entry","QR Entry","Total Entry","SV Exit","QR Exit","Total Exit")
df_kasarwadi_old  <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/Full_QR_Combined_Station_Report_Part_3.xlsx", sheet=1)

df_bund_new <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/combined data for entry and exit Station wise data.xlsx", sheet=3)
colnames(df_bund_new) <- c("Date","Hour","Station","SV Entry","QR Entry","Total Entry","SV Exit","QR Exit","Total Exit")
df_bund_old <- read_excel("C:/Users/sonal/Documents/Nudges/Ridership/Full_QR_Combined_Station_Report_Part_2.xlsx", sheet=3)

df_ruby <- bind_rows(df_ruby_old,df_ruby_new)
df_yerwada <- bind_rows(df_yerwada_old,df_yerwada_new)
df_mandai <- bind_rows(df_mandai_old,df_mandai_new)
df_kasarwadi <- bind_rows(df_kasarwadi_old,df_kasarwadi_new)
df_bund <- bind_rows(df_bund_old,df_bund_new)


############

# --- 2. Combine Dataframes ---
# Create a list of all dataframes
project_station_names <- na.omit(unique(c(
  df_and$Station, 
  df_gwc$Station, 
  df_icy$Station, 
  df_nst$Station, 
  df_vnz$Station
)))


all_dfs_list <- list(
  df_and, df_gwc, df_icy, df_nst, df_vnz,
  df_dapodi, df_deccan, df_bund,
  df_nashik, df_pcmc, df_pmc,
  df_ruby, df_shivaji, df_yerwada#,
  #df_mandai, df_kasarwadi,  df_bopodi,df_kalyani
)

# Combine them into one large dataframe
all_stations_df <- bind_rows(all_dfs_list)

#Select Station
df_raw <- df_yerwada


getdata_hourly <- function(raw_data, start_date_str, end_date_str){
  
  start_date <- as.Date(start_date_str)
  end_date <- as.Date(end_date_str)
  
  station_name <- "Unknown Station" # Default value
  if("Station" %in% colnames(raw_data) && nrow(raw_data) > 0) {
    station_name <- raw_data$Station[1]
  }
  
  summary_data <- raw_data %>%
    filter(as.Date(Date) >= start_date & as.Date(Date) <= end_date) %>%
    group_by(Hour) %>%
    summarise(
      Entry = sum(`Total Entry`, na.rm = TRUE),
      Exit = sum(`Total Exit`, na.rm = TRUE)
    ) %>%
    arrange(Hour)
  
  long_data <- summary_data %>%
    pivot_longer(
      cols = c("Entry", "Exit"),
      names_to = "Metric",
      values_to = "Total"
    )
  
  return(list(summary = summary_data, long = long_data, station = station_name))
}

getdata_hourly_by_dow <- function(raw_data, start_date_str, end_date_str){
  
  start_date <- as.Date(start_date_str)
  end_date <- as.Date(end_date_str)
  
  station_name <- "Unknown Station" # Default value
  if("Station" %in% colnames(raw_data) && nrow(raw_data) > 0) {
    station_name <- first(na.omit(raw_data$Station))
  }
  
  summary_data_dow <- raw_data %>%
    filter(as.Date(Date) >= start_date & as.Date(Date) <= end_date) %>%
    # week_start = 1 makes Monday the first day
    mutate(DayOfWeek = wday(as.Date(Date), label = TRUE, week_start = 1)) %>%
    group_by(DayOfWeek, Hour) %>%
    summarise(
      Entry = sum(`Total Entry`, na.rm = TRUE),
      Exit = sum(`Total Exit`, na.rm = TRUE)
    ) %>%
    arrange(DayOfWeek, Hour)
  
  long_data_dow <- summary_data_dow %>%
    pivot_longer(
      cols = c("Entry", "Exit"),
      names_to = "Metric",
      values_to = "Total"
    )
  
  return(list(long = long_data_dow, station = station_name))
}

#Process Data
start_date <- "2025-01-01"
end_date <- "2025-07-30"
df_hrly <- getdata_hourly(df_raw, start_date, end_date)  
hourly_summary <- df_hrly$summary
hourly_summary_long <- df_hrly$long
station_name <- df_hrly$station


avg_entry <- mean(hourly_summary$Entry)
avg_exit <- mean(hourly_summary$Exit)
max_entry <- max(hourly_summary$Entry)
max_exit <- max(hourly_summary$Exit)

annotation_text <- paste(
  sprintf("Avg. Entries: %s", format(round(avg_entry, 0), big.mark = ",")),
  sprintf("Avg. Exits: %s", format(round(avg_exit, 0), big.mark = ",")),
  sprintf("Max Entries: %s", format(max_entry, big.mark = ",")),
  sprintf("Max Exits: %s", format(max_exit, big.mark = ",")),
  sep = "\n" # Separate each line with a new line
)


hourly_plot <- ggplot(hourly_summary_long, aes(x = factor(Hour), y = Total, fill = Metric)) +
  geom_bar(stat = "identity", position = "dodge") +
  geom_hline(yintercept = 27000)+
  labs(
    title = paste("Total Metro Ridership by Hour for", station_name),
    subtitle = "Aggregated across all dates (Jan-July 2025)",
    x = "Hour of the Day",
    y = "Total Ridership (Entries/Exits)",
    fill = "Ridership Type" # Legend title
  ) +
  scale_fill_manual(values = c("Entry" = "#4E79A7", "Exit" = "#F28E2B")) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold")) +
  annotate(
    "text",
    x = Inf,
    y = Inf,
    label = annotation_text,
    hjust = 1.05, # Right-align, with a small padding from the edge
    vjust = 1.05, # Top-align, with a small padding from the edge
    size = 3.5,     # Font size
    color = "gray20", # Text color
    lineheight = 0.9, # Adjust line spacing
  )

print(hourly_plot)

safe_station_name <- gsub("[^A-Za-z0-9_]", "", gsub(" ", "_", station_name))
plot_filename <- paste0(safe_station_name, "_hourly_ridership.png")

#Save the plot
ggsave(
  filename = plot_filename,
  plot = hourly_plot,
  width = 10,  # Width in inches
  height = 6,  # Height in inches
  dpi = 300    # Resolution
)

print(paste("Plot saved as:", plot_filename))


#########################################


df_dow <- getdata_hourly_by_dow(df_raw, start_date, end_date)
dow_long_data <- df_dow$long

dow_long_data_summary <- dow_long_data %>%
  group_by(DayOfWeek, Metric) %>%
  summarise(
    Avg_dow = mean(Total)
  )

#print(dow_long_data_summary)
excel_filename <- paste0(safe_station_name, "_hourly_ridership.xlsx")
write_xlsx(dow_long_data_summary, excel_filename)

dow_plot <- ggplot(dow_long_data, aes(x = Hour, y = Total, color = Metric)) +
  # Use geom_line and map group to Metric to connect the dots correctly
  geom_line(aes(group = Metric), linewidth = 1) + 
  geom_point(size = 1.5) + # Optional: add points
  # Facet_wrap creates a separate plot for each DayOfWeek
  facet_wrap(~ DayOfWeek, ncol = 4) +
  #geom_hline(yintercept = 27000)+
  labs(
    title = paste("Hourly Ridership by Day of Week for", station_name),
    subtitle = "Aggregated across all dates (Jan-July 2025)",
    x = "Hour of the Day",
    y = "Total Ridership (Entries/Exits)",
    color = "Ridership Type" # Legend title
  ) +
  # Use scale_color_manual for lines (not scale_fill)
  scale_color_manual(values = c("Entry" = "#4E79A7", "Exit" = "#F28E2B")) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold") # Make the day labels (Mon, Tue) bold
  )

print(dow_plot)

# Save Plot 2
dow_plot_filename <- paste0(safe_station_name, "_hourly_by_dow_ridership.png")

ggsave(
  filename = dow_plot_filename,
  plot = dow_plot,
  width = 12, # Made wider to accommodate all days
  height = 7,
  dpi = 300
)

print(paste("Plot 2 saved as:", dow_plot_filename))




library(readxl)
library(writexl)
library(dplyr)
library(tidyr)
library(purrr)
library(stringr) #string editing
library(lubridate) # Added for month() and year()
library(gridExtra) # Added for grid.arrange() and tableGrob()
library(RColorBrewer)
library(ggplot2)
library(ggrepel)

####----LOAD DATA----####

#define column names
df_cols <- c("Date", "Hour", "Station", "SV Entry", "QR Entry", "Total Entry", "SV Exit", "QR Exit", "Total Exit")

#define file paths
path_new_dec <- "C:/Users/sonalika/Desktop/PKC/Nudges/Ridership/station hour date entry exit dec 2025 pmrl updated.xlsx"
path_new_sept <- "C:/Users/sonalika/Desktop/PKC/Nudges/Ridership/combined data for entry and exit Station wise data_sept.xlsx"
path_new_nov <- "C:/Users/sonalika/Desktop/PKC/Nudges/Ridership/combined entry and exit for oct and november 1.xlsx"
path_old <- "C:/Users/sonalika/Desktop/PKC/Nudges/Ridership/Full_QR_Combined_Station_Report_Part_"

file_map <- read_excel("C:/Users/sonalika/Desktop/PKC/Nudges/Ridership/ridershipDataFileMapping.xlsx")

#Remove empty columns
file_map <- file_map[,colSums(is.na(file_map))==0]

read_station_data <- function(old_file_part,old_sheet,new_sept_sheet,new_nov_sheet,new_dec_sheet,...){
  
  df_old <- read_excel(paste0(path_old, old_file_part,".xlsx"), sheet = old_sheet)
  colnames(df_old) <- df_cols
  
  df_new_sept <- read_excel(path_new_sept, sheet = new_sept_sheet)
  colnames(df_new_sept) <- df_cols
  
  df_new_nov <- read_excel(path_new_nov, sheet = new_nov_sheet)
  colnames(df_new_nov) <- df_cols
  
  df_new_dec <- read_excel(path_new_dec, sheet = new_dec_sheet)
  colnames(df_new_dec) <- df_cols
  
  df_old <- df_old %>%
    mutate(Date=as.Date(Date),
           Hour=as.numeric(Hour),
           `SV Entry` = as.numeric(`SV Entry`),
           `QR Entry` = as.numeric(`QR Entry`),
           `Total Entry` = as.numeric(`Total Entry`),
           `SV Exit` = as.numeric(`SV Exit`),
           `QR Exit` = as.numeric(`QR Exit`),
           `Total Exit` = as.numeric(`Total Exit`)
    )
  df_new_sept <- df_new_sept %>%
    mutate(Date=as.Date(Date),
           Hour=as.numeric(Hour),
           `SV Entry` = as.numeric(`SV Entry`),
           `QR Entry` = as.numeric(`QR Entry`),
           `Total Entry` = as.numeric(`Total Entry`),
           `SV Exit` = as.numeric(`SV Exit`),
           `QR Exit` = as.numeric(`QR Exit`),
           `Total Exit` = as.numeric(`Total Exit`)
    )
  df_new_nov <- df_new_nov %>%
    mutate(Date=as.Date(Date),
           Hour=as.numeric(Hour),
           `SV Entry` = as.numeric(`SV Entry`),
           `QR Entry` = as.numeric(`QR Entry`),
           `Total Entry` = as.numeric(`Total Entry`),
           `SV Exit` = as.numeric(`SV Exit`),
           `QR Exit` = as.numeric(`QR Exit`),
           `Total Exit` = as.numeric(`Total Exit`)
    )
  df_new_dec <- df_new_dec %>%
    mutate(Date=as.Date(Date),
           Hour=as.numeric(Hour),
           `SV Entry` = as.numeric(`SV Entry`),
           `QR Entry` = as.numeric(`QR Entry`),
           `Total Entry` = as.numeric(`Total Entry`),
           `SV Exit` = as.numeric(`SV Exit`),
           `QR Exit` = as.numeric(`QR Exit`),
           `Total Exit` = as.numeric(`Total Exit`)
    )
  
  df_name <- bind_rows(df_old, df_new_sept, df_new_nov, df_new_dec)
  
  return(df_name)
}

all_stations_list <- pmap(
  list(
    file_map$old_file_part,
    file_map$old_sheet, 
    file_map$new_sept_sheet, 
    file_map$new_nov_sheet,
    file_map$new_dec_sheet
  ), 
  read_station_data, 
)

all_stations_df <- bind_rows(all_stations_list)




#######--Define Function to process data for Monthly Trend Analysis--####


get_monthly_trend <- function(raw_data, start_date_str, end_date_str) {
  
  start_date <- as.Date(start_date_str)
  end_date <- as.Date(end_date_str)
  
  monthly_data <- raw_data %>%
    mutate(Station = as.character(Station)) %>%
    filter(as.Date(Date) >= start_date & as.Date(Date) <= end_date) %>%
    mutate(
      YearMonth = floor_date(as.Date(Date), "month"), #Month = month(YearMonth, label = TRUE) # e.g., "Jan", "Feb"
      MonthYear = format(YearMonth, "%b %y") # e.g., "Jul 24", "Jan 25"
    ) %>%
    group_by(Station, YearMonth, MonthYear) %>%
    summarise(
      Boarding = sum(`Total Entry`, na.rm = TRUE),
      Alighting = sum(`Total Exit`, na.rm = TRUE)
    ) %>%
    mutate(
      Total_Ridership = (Boarding + Alighting)
    ) %>%
    ungroup() %>%
    filter(!is.na(Station)) %>%
    arrange(Station, YearMonth)
  
  # Get month levels in correct order for the table
  month_levels <- format(
    seq(as.Date(start_date_str), as.Date(end_date_str), by = "month"),
    "%b %y"
  )
  
  table_data <- monthly_data %>%
    pivot_longer(
      cols = c("Boarding", "Alighting", "Total_Ridership"),
      names_to = "Metric",
      values_to = "Value"
    ) %>%
    unite("Metric_MonthYear", Metric, MonthYear, sep = "_") %>%
    select(Station, Metric_MonthYear, Value) %>%
    pivot_wider(
      names_from = Metric_MonthYear,
      values_from = Value,
      values_fill = 0 # Fill missing station/month combos with 0
    ) #%>%
  # # 3. Arrange by Station and then Metric
  # arrange(Station, factor(Metric, levels = c("Boarding", "Alighting", "Total_Ridership")))
  # 
  metric_order <- c("Boarding", "Alighting", "Total_Ridership")
  ordered_columns <- c("Station", as.vector(outer(metric_order, month_levels, paste, sep = "_")))
  
  
  # Ensure table_data has all month columns in the correct order
  missing_cols <- setdiff(ordered_columns, names(table_data))
  for (col in missing_cols) {
    if (col != "Station") {
      table_data[[col]] <- 0
    }
  }
  
  # Reorder table columns
  table_data <- table_data %>%
    select(all_of(ordered_columns)) %>%
    # Format numbers with commas for the table
    mutate(across(where(is.numeric), ~ format(., big.mark = ",", trim = TRUE))) %>%
    rename_with(~ gsub("_", " ", .), .cols = -Station)
  
  
  return(list(plot_data = monthly_data, table_data = table_data))
}


#####----RUN FUNCTION----####

start_date <- "2025-01-01"
end_date <- "2025-12-31"
project_station_names <- unique(all_stations_df$Station)[1:5]

# Process all stations
processed_data <- get_monthly_trend(all_stations_df, start_date, end_date)

plot_data <- processed_data$plot_data
table_data <- processed_data$table_data

# --- 5. Create the Bar Plot (Faceted by Station) ---
# Create the correct month-year levels for ordering
month_levels <- format(
  seq(as.Date(start_date), as.Date(end_date), by = "month"),"%b %y"
)

# Ensure MonthYear is an ordered factor for correct plotting
plot_data$MonthYear <- factor(plot_data$MonthYear, levels = month_levels)


# Ensure MonthYear is an ordered factor for correct plotting
plot_data$MonthYear <- factor(plot_data$MonthYear, levels = month_levels)




#####----PLOT DATA: BAR+TABLE---#####

#Plot
monthly_boarding_plot <- ggplot(plot_data, aes(x = MonthYear, y = Boarding, fill = MonthYear)) +
  geom_bar(stat = "identity") +
  scale_y_continuous(labels = scales::comma) + # Format y-axis labels
  labs(
    title = "Monthly Boarding Trend by Station (Jan 2025 - Dec 2025)",
    subtitle = "Each panel represents one station",
    x = "Month",
    y = "Total Monthly Boarding (Entries)"
  ) +
  # Use facet_wrap to create a separate panel for each Station
  facet_wrap(~ Station, scales = "free_y") + # 'scales = "free_y"' allows each station to have its own y-axis
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 24),
    plot.subtitle = element_text(face = "bold", size = 20),
    strip.text = element_text(face = "bold", size = 22), # Style the facet titles (station names)
    legend.position = "none", # Hide legend (fill=Month is redundant with x-axis)
    axis.text.x = element_text(angle = 45, hjust = 1) # Angle x-axis text
  )

# --- 6. Create the Table Grob ---
# Create a static table from the table_data dataframe
table_grob <- tableGrob(
  table_data, 
  rows = NULL, # Don't show row numbers
  theme = ttheme_minimal(
    core = list(bg_params = list(fill = c("grey95", "white"), col = "grey80")),
    colhead = list(
      bg_params = list(fill = "grey90", col = "grey50"),
      fg_params = list(fontface = "bold") # Corrected: fontface is a foreground param
    )
  )
)

# --- 7. Combine Plot and Table & Save ---
# Arrange the plot and table vertically (plot on top)
# Use 'heights' to give more space to the plot
# *** FIX 2: Call the correct plot object name ***
combined_plot_table <- grid.arrange(
  monthly_boarding_plot, 
  table_grob, 
  ncol = 1, 
  heights = c(3, 1) # Give plot 3x the height of the table
)

#Save the combined output
ggsave(
  filename = "monthly_boarding_trend_barplot.png",
  plot = combined_plot_table,
  width = 18, # WIDER to accommodate 12-month table with new labels
  height = 18, # Taller to accommodate both
  dpi = 300
)

write_xlsx(table_data,"ridership_other_till_dec.xlsx") 

print("Combined monthly boarding trend plot and table saved")



####----PLOT DATA: TREND LINE----####


all_station_names <- unique(plot_data$Station)
other_station_names <- setdiff(all_station_names, project_station_names)

#project_color_palette <- brewer.pal(n = max(3, length(project_station_names)), name = "Reds")
project_color_val <- "#DE2D26"
project_color_palette <- rep(project_color_val, length(project_station_names) )
print(project_color_palette)
project_colors <- project_color_palette[1:length(project_station_names)]
#other_colors <- grey.colors(length(other_station_names), start = 0.6, end = 0.6)
other_color_val <- "blue"
other_colors <-  rep(other_color_val, length(other_station_names) )

names(project_colors) <- project_station_names
names(other_colors) <- other_station_names

combined_colors <- c(project_colors, other_colors)

label_data <- plot_data %>%
  filter(YearMonth == max(YearMonth))


all_stations_line_plot <- ggplot(plot_data, aes(x = MonthYear, y = Boarding, color = Station, group = Station)) +
  geom_line(linewidth = 1) + # Use linewidth instead of size for lines
  geom_point(size = 2) +
  scale_y_continuous(labels = scales::comma) +
  scale_color_manual(values = combined_colors) +
  geom_text_repel(
    data = label_data,
    aes(label = Station),
    hjust = 0,
    nudge_x = 1.0, # Push labels to the right of the plot area
    direction = "y",
    segment.color = "grey50",
    segment.size = 0.2,
    size = 4
  ) +
  labs(
    title = "Monthly Boarding Trend: All Stations (Jan 2025 - Dec 2025)",
    subtitle = "Each line represents one station",
    x = "Month",
    y = "Total Monthly Boarding (Entry)",
    color = "Station" # This will title the legend
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.text.x = element_text(angle = 45, hjust = 1, face = "bold", size = 12), # Angle x-axis text
    axis.text.y = element_text( face = "bold", size = 12),
    legend.position = "bottom" # Move legend to the bottom
  )

#--- 9. Save the Combined Line Plot ---
ggsave(
  filename = "all_stations_boarding_trend_till_dec.png",
  plot = all_stations_line_plot,
  width = 14,
  height = 8,
  dpi = 300
)

print("Combined line plot saved as 'all_stations_boarding_trend_till_dec.png'")





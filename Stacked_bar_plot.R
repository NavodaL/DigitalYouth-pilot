#This plot 100% stacked bar graph for #DY pilot study paper

#1. Clear the environment
rm(list = ls())

#2. Set working directory - #Change the file directory accordingly
setwd("C:/Users/navoda/OneDrive - Deakin University/Digital youth study/Pilot study/Publication/Journal article/Results")

#3. Load required packages
library(readxl)
library(dplyr)
library(ggplot2)
library(scales)
library(RColorBrewer)
library(writexl)

#4. Read the Excel file
data = read_excel("Ad and brand exposure results.xlsx", sheet = "Brand exposure usual time")

# 2. Summarise totals
totals <- data %>%
  group_by(`Age group`, Category, Brand) %>%
  summarise(
    weekday_total = sum(`Usual weekday`, na.rm = TRUE),
    weekend_total = sum(`Usual weekend`, na.rm = TRUE),
    .groups = "drop"
  )

# 3. Calculate average weekly exposure
totals <- totals %>%
  mutate(avg_weekly_exposure = (weekday_total * 5 + weekend_total * 2) / 7)

# 4. Prepare data for plotting
plot_data <- totals %>%
  group_by(`Age group`, Category) %>%
  mutate(
    total_category = sum(avg_weekly_exposure),
    pct_contribution = avg_weekly_exposure / total_category
  ) %>%
  ungroup() %>%
  filter(Brand != "NA") %>%
  mutate(Brand = ifelse(pct_contribution < 0.05, "Other", Brand))

#Rearraging plot data after assigning other
plot_data <- plot_data %>%
  group_by(`Age group`, Category, Brand) %>%
  summarise(pct_contribution = sum(pct_contribution), .groups = "drop") 

# 5. Order categories
plot_data$Category <- factor(plot_data$Category, levels = c("Food", "Alcohol", "Gambling"))
plot_data$`Age group` <- factor(plot_data$`Age group`,
                                levels = c("18 to 25", "14 to 17", "8 to 13"))

plot_data <- plot_data %>%
  group_by(`Age group`, Category) %>%
  mutate(Brand = reorder(Brand, -pct_contribution)) %>%
  ungroup()

# 6. Create combined variable for legend grouping
plot_data$LegendGroup <- paste(plot_data$Category, plot_data$Brand, sep = " - ")

# 7. Generate color palette for all brands
brands <- unique(plot_data$LegendGroup)

#Define custom colors for brands (example palette)
brand_colors <- c(
  "Alcohol - Alcohol consumption" = "#98F5FF", "Alcohol - Bilsons" = "#aec7e8", "Alcohol - Bailyes" = "#BBFFFF", "Alcohol - Bombay Sapphire" = "#87CEFA", 
  "Gambling - Crypto.com" = "#ffbb78", "Gambling - Jackpot world - Casino plots" = "#CDB38B", 
  "Food - Coca cola" = "#FF6A6A", "Food - Door Dash" = "#CD4F39","Food - Doritos" = "#ff7f0e","Food - Fanta" = "#FFC125", "Food - Gatroade" = "#C0FF3E", 
  "Food - Goldern Circle" = "#FFFF00", "Food - Guzman and Gomez" = "#8B4500", "Food - Hungry Jacks" = "#FF7256", "Food - Jack Links" = "#8B6969",
  "Food - KFC" = "#FFBBFF", "Food - Kitkat" = "#FFD700", "Food - Lindt" = "#FFF68F", "Food - Macdonalds" = "#8B7E66", "Food - Monster" = "#bcbd22", 
   "Food - Pepsi" = "#D8BFD8", "Food - Red bull" = "#FFC1C1", "Food - Red Rock Deli" = "#FFDAB9", "Food - Seven eleven" = "#54FF9F","Food - Other" = "#E8E8E8")


# 8. Plot
Fig = ggplot(plot_data, aes(x = pct_contribution, y = Category, fill = LegendGroup)) +
  geom_bar(stat = "identity", position = "fill") +
  scale_x_continuous(labels = percent) +
  scale_fill_manual(values = brand_colors) +
  facet_grid(rows = vars(`Age group`), switch = "y") +
  labs(
    title = " ",
    x = "Percentage Contribution",
    y = " ",
    fill = " "
  ) +
  theme_minimal() +
  theme(
    strip.placement = "outside",
    strip.text.y = element_text(angle = 0),
    axis.text.y = element_text(size = 10),
    panel.grid = element_blank(),
    axis.line.x = element_line(color = "black"),
    axis.line.y = element_line(color = "black"),
    legend.position = "bottom"
  ) +
  guides(fill = guide_legend(ncol = 6))

#9. Saving the image and graphs
ggsave("Figure 2 Brand Exposure.tiff", plot = Fig, units="in", width=14, height=10, dpi=1200, compression = 'lzw')
write_xlsx(plot_data, "Percentage contribution brands.xlsx")


#This code will combined the csv files in a folder and then calculate ad count: 
#By commodity
#By age group and commodity

#1. Clear the environment
rm(list=ls())

#2. Load necessary library
library(readxl)
library(dplyr)
library(stringr)
library(tidyr)
library(writexl)
library(readr)


#Section 01 - Combining different csv diles 
#1.1.Set the path to your folder containing CSV files (Raw Excel files can be provided on request pending approval)
folder_path <- "Z:/RDS67735-Digital-youth/Pilot-study/Screen capture data/New version results/Excel sheets"

#1.2.List all CSV files in the folder
csv_files <- list.files(path = folder_path, pattern = "\\.csv$", full.names = TRUE)

#1.3. Read and combine all CSV files, forcing all columns to be character
combined_data <- lapply(csv_files, function(file) {
  tryCatch({
    read_csv(file, col_types = cols(.default = "c"))
  }, error = function(e) {
    message(paste("Error reading file:", file))
    NULL
  })
}) %>%
  bind_rows()

#1.4.Extract details from 'Video data' column
combined_data <- combined_data %>%
  select(where(~ !all(is.na(.)))) %>% #removing all NA columns
  mutate(Participant_ID = str_extract(`Video name`, "^\\w+"))%>% #Extracting participant ID
  mutate(Participant_ID = str_remove(Participant_ID, "_$")) %>% #Removing unncessary _
  #Extracting dates 
  mutate(Date = str_extract(`Video name`, "day_0[1-2]"),
         Date = str_replace(Date, "_", " "),
         Date = ifelse(is.na(Date), "NA", Date))


#1.5.Save the combined data to a new CSV file in the same folder as original .csv files
write_xlsx(combined_data, path = file.path(folder_path, "Combined_data.xlsx"))  #Saved in the tab named "SCANNER output" in the Excel sheet named Ad and brand exposure

#Section 02 - Counting the ad count by participant for each category
#SCANNER output only provides Ad count by video not by participant

#2.1. Count ads by Participant_ID, Model, and Date
#Filtering the dataset - Filtered dataset in saved in the tab named "Filtered SCANNER results" in the Excel sheet named Ad and brand exposure
Unique_ads = combined_data %>%
  distinct(Participant_ID, Model, `Video name`, `Ad number`, .keep_all = TRUE) %>%
  filter(`Brand Count` >= 4) %>%  # Remove rows with Brand Count < 4 %>%
  filter(Model != "BMS") %>%
  filter(!region %in% c("UK", "IR"))

summary_table <- Unique_ads %>%
  group_by(Participant_ID, Model, Date) %>%
  summarise(Ad_Count = n(), .groups = "drop") %>%
  pivot_wider(names_from = Date, values_from = Ad_Count, values_fill = 0) %>%
  rename(`Day 1` = `day 01`, `Day 2` = `day 02`, "Unknown" = `NA`) #Unknown means 'Day 1' and 'Day 2' data is not available in the video data because we don't know when the videos are recorded, Day 1 or Day 2

#Calculate row sums across the three columns - Total ad count for a participant
summary_table <- summary_table %>%
  mutate(`Total Ad Count` = rowSums(across(c(`Day 1`, `Day 2`, Unknown), ~ as.numeric(.)), na.rm = TRUE))

#2.2. Saving the ad count summary table in same folder as original .csv files 
# Create the full path for the output file
output_path <- file.path(folder_path, "Ad_Count_Summary.xlsx")
# Save the summary to the same folder
write_xlsx(summary_table, path = output_path)






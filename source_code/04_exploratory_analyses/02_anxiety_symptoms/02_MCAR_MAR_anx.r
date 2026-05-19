# Determining MCAR or MAR or not random at all nature of our data.
#
#################################################################
# anxiety scores instead of depression scores at W11
##################################################################
#
# This (short) script performs Little's MCAR test
# on the dataset and prints the results.

# Set seed for reproducibility ----
set.seed(123)

# Set sink to capture all output in a text file ----
sink("data/analysis/MCAR_MAR_anx.txt")

# Load libraries ----
library(tidyverse)
library(naniar)

# Load data ----
data <- read_csv("data/merged/merged_data_with_anx.csv")
gender <- read.csv("data/raw/basic_demo_early_waves.csv", sep = ";") |>
  select(id, Gender_child) |>
  rename(sex = Gender_child)

# Add gender info to main dataset ----
# First harmonize join key type
data <- data |>
  mutate(ID = trimws(as.character(ID)))
gender <- gender |>
  mutate(ID = trimws(as.character(id)))
data <- data|>
  left_join(gender, by = "ID") |>
  select(-id) # remove redundant id column

# Save the updated dataset for future use
write_csv(data, "data/merged/merged_data_with_gender_and_anx.csv")

# Perform MCAR test ----
result <- mcar_test(data) 
print(result)

# End sink to stop capturing output in the text file ----
sink(file = NULL)
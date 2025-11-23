# ------------------------------------------------------------
# run_analysis.R
# Coursera Getting and Cleaning Data Course Project
# ------------------------------------------------------------

# set your directory for the data that we will download

#setwd("/Users/.../Desktop/coursera")

# 1. Download and unzip data if needed
if (!file.exists("UCI HAR Dataset")) {
  zipfile <- "dataset.zip"
  download.file("https://d396qusza40orc.cloudfront.net/getdata%2Fprojectfiles%2FUCI%20HAR%20Dataset.zip",
                zipfile, mode = "wb")
  unzip(zipfile)
}

# 2. Read data files ---------------------------------------------------------

# Feature names
features <- read.table("UCI HAR Dataset/features.txt", col.names = c("index", "feature"))

# Activity labels
activity_labels <- read.table("UCI HAR Dataset/activity_labels.txt",
                              col.names = c("code", "activity"))

# Training data
subject_train <- read.table("UCI HAR Dataset/train/subject_train.txt",
                            col.names = "subject")
x_train <- read.table("UCI HAR Dataset/train/X_train.txt",
                      col.names = features$feature)
y_train <- read.table("UCI HAR Dataset/train/y_train.txt",
                      col.names = "activity_code")

# Test data
subject_test <- read.table("UCI HAR Dataset/test/subject_test.txt",
                           col.names = "subject")
x_test <- read.table("UCI HAR Dataset/test/X_test.txt",
                     col.names = features$feature)
y_test <- read.table("UCI HAR Dataset/test/y_test.txt",
                     col.names = "activity_code")

# 3. Merge training and test datasets --------------------------------------

subject_all <- rbind(subject_train, subject_test)
x_all <- rbind(x_train, x_test)
y_all <- rbind(y_train, y_test)

merged <- cbind(subject_all, y_all, x_all)

# 4. Extract mean/std columns ------------------------------------------------

selected_cols <- grepl("mean\\(\\)|std\\(\\)", features$feature)
tidy1 <- merged[, c(TRUE, TRUE, selected_cols)]  # keep subject + activity_code + features

# 5. Apply descriptive activity names ----------------------------------------

tidy1$activity <- factor(tidy1$activity_code, 
                         levels = activity_labels$code,
                         labels = activity_labels$activity)

tidy1$activity_code <- NULL  # remove numeric code

# 6. Label dataset with descriptive variable names ----------------------------

names(tidy1) <- gsub("^t", "TimeDomain_", names(tidy1))
names(tidy1) <- gsub("^f", "FrequencyDomain_", names(tidy1))
names(tidy1) <- gsub("Acc", "Accelerometer_", names(tidy1))
names(tidy1) <- gsub("Gyro", "Gyroscope_", names(tidy1))
names(tidy1) <- gsub("Mag", "Magnitude_", names(tidy1))
names(tidy1) <- gsub("BodyBody", "Body_", names(tidy1))
names(tidy1) <- gsub("-mean\\(\\)", "_Mean", names(tidy1))
names(tidy1) <- gsub("-std\\(\\)", "_STD", names(tidy1))
names(tidy1) <- gsub("-", "_", names(tidy1))

# 7. Create second dataset with averages for each subject/activity -----------

install.packages ("dplyr")

library(dplyr)

tidy2 <- tidy1 %>%
  group_by(subject, activity) %>%
  summarise(across(everything(), mean), .groups = "drop")

# 8. Write output file -------------------------------------------------------

write.table(tidy2, "tidy_dataset.txt", row.name = FALSE)

# End of script

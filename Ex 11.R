
# EXPERIMENT 11
# Reading Data, Nested Lists and S3 Class

cat("EXPERIMENT 11 - DATA HANDLING\n")

# 1. Reading different types of files

# Create sample text file
writeLines(c("101 Ravi Chennai",
             "102 Priya Mumbai",
             "103 Arun Delhi"), "students.txt")

data1 <- read.table("students.txt",
                    col.names = c("ID", "Name", "City"))

cat("\nText File Data:\n")
print(data1)

# Create and read CSV file
students <- data.frame(
  ID = c(1, 2, 3),
  Name = c("Anu", "Ram", "John"),
  Marks = c(85, 90, 78)
)

write.csv(students, "students.csv", row.names = FALSE)

data2 <- read.csv("students.csv")

cat("\nCSV Data:\n")
print(data2)

# 2. Working with nested lists

people <- list(
  list(Name = "Ravi", Age = 22, Planet = "Earth"),
  list(Name = "Priya", Age = 21, Planet = "Mars"),
  list(Name = "John", Age = 23, Planet = "Earth")
)

person_data <- do.call(rbind, lapply(people, as.data.frame))

cat("\nNested List Data:\n")
print(person_data)

# 3. Merge and summarize data

planets <- data.frame(
  Planet = c("Earth", "Mars"),
  Climate = c("Normal", "Cold")
)

merged <- merge(person_data, planets,
                by.x = "Planet", by.y = "Planet")

cat("\nMerged Data:\n")
print(merged)

cat("\nAverage Age by Planet:\n")
print(aggregate(Age ~ Planet, merged, mean))

# 4. Create S3 class for data quality

dq <- function(x) {
  result <- list(
    Rows = nrow(x),
    Columns = ncol(x),
    Missing = sum(is.na(x)),
    Duplicates = sum(duplicated(x))
  )
  class(result) <- "dqreport"
  return(result)
}

print.dqreport <- function(x) {
  cat("\nDATA QUALITY REPORT\n")
  cat("Rows:", x$Rows, "\n")
  cat("Columns:", x$Columns, "\n")
  cat("Missing Values:", x$Missing, "\n")
  cat("Duplicate Rows:", x$Duplicates, "\n")
}

report <- dq(merged)
print(report)

# 5. Save and reload data

saveRDS(merged, "student_data.rds")

new_data <- readRDS("student_data.rds")

cat("\nReloaded Data:\n")
print(new_data)

cat("\nFile Size Comparison:\n")
write.csv(merged, "student_data.csv", row.names = FALSE)

print(file.info(c("student_data.csv",
                  "student_data.rds"))$size)

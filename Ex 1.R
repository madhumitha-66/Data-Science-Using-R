# Variance and Standard Deviation
var(Marks)
sd(Marks)

# Interquartile Range (IQR)
iqr <- IQR(Marks)

# Calculate Q1 and Q3
Q1 <- quantile(Marks, c(0.25))
Q1

Q3 <- quantile(Marks, c(0.75))
Q3

# Calculate Lower and Upper Limits
Lower <- Q1 - 1.5 * iqr
Lower

Upper <- Q3 + 1.5 * iqr
Upper

# Identify Outliers
outlier <- Marks[Marks < Lower | Marks > Upper]
outlier

# Create Data Frame
d <- data.frame(
  Name = c("A", "B", "C", "D", "D"),
  Attendance = c(60, 70, 80, 70, 70),
  Marks = c(100, 80, 83, 97, 97)
)			

# Display Data Frame
print(d, row.names = FALSE)

# Find Duplicate Rows
duplicated(d)

# Display Unique Rows
unique(d)
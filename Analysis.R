# =====================================================================
# 7COM1079 Team Research and Development Project
# Group 44 | Dataset ds240: Student Performance (student-mat.csv)
#
# Research question: Does the median final maths grade (G3, 0-20) differ
# between students with internet access at home and students without it?
#   H0: G3 has the same distribution in both groups, so the population
#       medians are equal
#   H1: G3 in one group is shifted relative to the other, so the
#       population medians differ
#   Test: Wilcoxon rank-sum test, wilcox.test(), two-sided, alpha = 0.05
#
# Run from the project folder:  Rscript Analysis.R > Rscript.log 2>&1
# =====================================================================

library(dplyr, warn.conflicts = FALSE)
library(ggplot2)
options(width = 100)  # so the summary table prints on one line in the log

# ---- 1. Load the data ------------------------------------------------
students <- read.csv("student-mat.csv")
cat("Rows and columns in the raw data:", dim(students), "\n")

# ---- 2. Clean and prepare --------------------------------------------
# Keep only the two variables needed for the research question
grades <- students %>%
  select(internet, G3)

# Check for missing values and for grades outside the 0-20 scale
cat("\nMissing values per column:\n")
print(colSums(is.na(grades)))
cat("Grades outside the 0-20 scale:", sum(grades$G3 < 0 | grades$G3 > 20), "\n")

# A final grade of 0 is a recorded result, so these students are kept
cat("Students with a final grade of 0:", sum(grades$G3 == 0), "\n")

# Make internet access a labelled factor (any value other than yes/no
# would become NA and show up in the table below)
grades <- grades %>%
  mutate(internet = factor(trimws(internet),
                           levels = c("yes", "no"),
                           labels = c("Internet at home",
                                      "No internet at home")))
cat("\nStudents per group:\n")
print(table(grades$internet, useNA = "ifany"))

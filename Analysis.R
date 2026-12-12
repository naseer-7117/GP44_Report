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
# ---- 3. Descriptive statistics ---------------------------------------
# Medians and quartiles come first because the test compares medians
group_summary <- grades %>%
  group_by(internet) %>%
  summarise(n = n(),
            median = median(G3),
            q1 = quantile(G3, 0.25),
            q3 = quantile(G3, 0.75),
            iqr = IQR(G3),
            mean = round(mean(G3), 2),
            sd = round(sd(G3), 2),
            zero_grades = sum(G3 == 0),
            zero_pct = round(100 * mean(G3 == 0), 1),
            pass_rate = round(100 * mean(G3 >= 10), 1))  # pass mark is 10
cat("\nFinal grade (G3) by group:\n")
print(as.data.frame(group_summary))

# Colours for the two groups (colour-blind safe blue and orange)
group_colours <- c("Internet at home" = "#2a78d6",
                   "No internet at home" = "#eb6834")

# ---- 4. Main plot: box plot with jittered points ---------------------
# The thick line in each box is the group median, the statistic the
# Wilcoxon test is about; the axes run slightly past 0 and 20
boxplot_fig <- ggplot(grades, aes(x = internet, y = G3, fill = internet)) +
  geom_boxplot(width = 0.5, alpha = 0.35, outlier.shape = NA,
               median.linewidth = 1.6) +
  geom_jitter(aes(colour = internet), width = 0.15, height = 0,
              alpha = 0.5, size = 1.6, show.legend = FALSE) +
  geom_label(data = group_summary,
             aes(x = internet, y = median, label = paste("Median =", median)),
             nudge_x = 0.48, size = 3.2, fill = "white",
             inherit.aes = FALSE) +
  scale_fill_manual(values = group_colours) +
  scale_colour_manual(values = group_colours) +
  scale_x_discrete(labels = paste0(levels(grades$internet), "\n(n = ",
                                   table(grades$internet), ")"),
                   expand = expansion(add = c(0.6, 0.8))) +
  scale_y_continuous(breaks = seq(0, 20, 2),
                     expand = expansion(mult = c(0.06, 0.06))) +
  coord_cartesian(ylim = c(-0.5, 20.5)) +
  labs(title = "Final maths grade (G3) by home internet access",
       subtitle = paste0("Portuguese secondary students, student-mat.csv",
                         " (n = ", nrow(grades), ")"),
       x = "Home internet access",
       y = "Final grade G3 (points, 0-20 scale)",
       fill = "Group",
       caption = paste("Thick line = group median; box = middle 50% of",
                       "grades (IQR);\nwhiskers reach the furthest grade",
                       "within 1.5 x IQR; dots = individual students")) +
  theme_bw(base_size = 13) +
  theme(legend.position = "right",
        plot.caption = element_text(hjust = 0),
        plot.caption.position = "plot")
ggsave("Figure1_G3_boxplot_by_internet.png", boxplot_fig,
       width = 7, height = 3.8, dpi = 300)


# ---- 5. Supplementary plot: histograms with normal curves -----------
# Each bell curve uses its group's mean and SD; if G3 were normal, the
# bars would follow the curve. The dashed line marks the group median
normal_curves <- grades %>%
  group_by(internet) %>%
  reframe(x = seq(-1, 21, by = 0.1), y = dnorm(x, mean(G3), sd(G3)))

hist_fig <- ggplot(grades, aes(x = G3, fill = internet)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 1,
                 colour = "white", alpha = 0.8) +
  geom_line(data = normal_curves,
            aes(x = x, y = y, linetype = "Normal curve (group mean and SD)"),
            inherit.aes = FALSE, linewidth = 0.8) +
  geom_vline(data = group_summary,
             aes(xintercept = median, linetype = "Group median"),
             linewidth = 0.7) +
  facet_wrap(~ internet) +
  scale_fill_manual(values = group_colours) +
  scale_linetype_manual(values = c("Normal curve (group mean and SD)" = "solid",
                                   "Group median" = "dashed")) +
  scale_x_continuous(breaks = seq(0, 20, 2),
                     expand = expansion(mult = c(0.02, 0.02))) +
  coord_cartesian(xlim = c(-1, 21)) +
  labs(title = "Distribution of final maths grades (G3) by internet access",
       subtitle = "Bars show proportions; normal grades would follow the bell curve",
       x = "Final grade G3 (points, 0-20 scale)",
       y = "Proportion of students (density)",
       fill = "Group", linetype = NULL) +
  theme_bw(base_size = 12) +
  theme(legend.position = "bottom", legend.box = "vertical",
        legend.margin = margin(0, 0, 0, 0))
ggsave("Figure2_G3_histogram_by_internet.png", hist_fig,
       width = 8, height = 5, dpi = 300)

# ---- 6. Normality check: Shapiro-Wilk test for each group ------------
# Backs up Figure 2; p < 0.05 means the grades are not normal
yes <- grades$G3[grades$internet == "Internet at home"]
no <- grades$G3[grades$internet == "No internet at home"]
cat("\nShapiro-Wilk normality test, internet group:\n")
print(shapiro.test(yes))
cat("Shapiro-Wilk normality test, no-internet group:\n")
print(shapiro.test(no))

# ---- 7. Hypothesis test: Wilcoxon rank-sum test ----------------------
# G3 is not normal and internet has exactly two independent groups, so
# the module decision tree leads to wilcox.test(). exact = FALSE because
# tied grades rule out an exact p-value; conf.int = TRUE adds the
# Hodges-Lehmann estimate of the shift between the two groups
wilcox_res <- wilcox.test(G3 ~ internet, data = grades,
                          alternative = "two.sided", exact = FALSE,
                          conf.int = TRUE)
print(wilcox_res)

cat("Difference in medians (internet - no internet):",
    median(yes) - median(no), "\n")
cat("Decision at alpha = 0.05:",
    ifelse(wilcox_res$p.value < 0.05, "reject H0", "do not reject H0"), "\n")

# ---- 8. Effect size r ------------------------------------------------
# r = |Z| / sqrt(N), with Z taken back from the two-sided p-value;
# qnorm(p / 2) is always negative, so only the size of Z is used.
# About 0.1 is a small effect, 0.3 medium and 0.5 large
z_value <- qnorm(wilcox_res$p.value / 2)
cat("Z:", round(z_value, 2), "\n")
cat("Effect size r:", round(abs(z_value) / sqrt(nrow(grades)), 2), "\n")

# ---- 9. Sensitivity check without the zero grades --------------------
# A zero may mean the student missed the final exam, so the test is run
# again on students with G3 > 0 to see whether the decision changes
cat("\nStudents with G3 > 0 per group:\n")
print(table(filter(grades, G3 > 0)$internet))
print(wilcox.test(G3 ~ internet, data = filter(grades, G3 > 0),
                  exact = FALSE))

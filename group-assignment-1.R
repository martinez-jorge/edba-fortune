################################################################################
# Fortune 1000 data set analysis
# February 13, 2026
################################################################################

# Purpose: Develop testable hypotheses using the fortune 1000 data set

# load libraries
library(tidyverse)
library(janitor)
library(haven)

# load data
data <- read_sav("Fortune1000.sav") |> 
  clean_names()


# one-sample t-test -------------------------------------------------------

# calculate mean roi for all data
mean(data$roi) # 3.918

table(data$ceo_woman)

# no yes 
# 917  83 

roi_gender <- data |> 
  group_by(ceo_woman) |> 
  summarize(mean_roi=mean(roi, na.rm=TRUE))

# # A tibble: 2 × 2
# ceo_woman mean_roi
# <chr>        <dbl>
# 1 no            4.11
# 2 yes           1.82

# run one-sample t-test
female <- data |> 
  filter(ceo_woman=="yes")


t.test(female$roi, mu=3.918)

# One Sample t-test
# 
# data:  female$roi
# t = -0.69549, df = 82, p-value = 0.4887
# alternative hypothesis: true mean is not equal to 3.918
# 95 percent confidence interval:
#   -4.183762  7.822316
# sample estimates:
#   mean of x 
#   1.819277 


# independent sample t-test -----------------------------------------------

# refactor so the comparison group is female not male
data <- data |> 
  mutate(ceo_woman=fct_relevel(ceo_woman, "yes", "no"))

t.test(roi ~ ceo_woman, data=data)

# Welch Two Sample t-test
# 
# data:  roi by ceo_woman
# t = -0.72936, df = 95.82, p-value = 0.4676
# alternative hypothesis: true difference in means between group yes and group no is not equal to 0
# 95 percent confidence interval:
#   -8.517553  3.940186
# sample estimates:
#   mean in group yes  mean in group no 
#            1.819277          4.107961 

# # test equal variances assumption
# t.test(roi ~ ceo_woman, data=data, var.equal=FALSE)
# 
# Welch Two Sample t-test
# 
# data:  roi by ceo_woman
# t = -0.72936, df = 95.82, p-value = 0.4676
# alternative hypothesis: true difference in means between group yes and group no is not equal to 0
# 95 percent confidence interval:
#   -8.517553  3.940186
# sample estimates:
#   mean in group yes  mean in group no 
#            1.819277          4.107961 
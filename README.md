# STA304 Exploratory Data Analysis: Part-Time Work, Study Time, and Academic Performance

Khadija Benza, Abdirashid Einte, Giulian Giannone, Jiayi Guo, Ali Mohamed, Munieba Zia

2026-10-23

## 1 Prerequisites

Before rendering (one-time setup): Install R and RStudio. Recent RStudio versions include Quarto; otherwise install Quarto from quarto.org. Install LaTeX for the PDF output: run `quarto install tinytex` in the RStudio Terminal. Install the R packages: run `install.packages(c("tidyverse", "easystats", "knitr"))` in the R console. Put the responses csv file in the same folder as this .qmd file.

To render: Open this file in RStudio and click "Render", or run `quarto render STA304_EDA_Report.qmd`

## 2 Introduction

This report explores the relationship between part-time employment and academic performance for Fall 2026 STA304 students. We collected 71 survey responses, with 22 employed and 49 unemployed students. The survey asked about employment status, weekly work hours, study hours, work energy, and sessional GPA. We begin with descriptive statistics to summarize the data and compare students based on their employment status. We then use correlation analysis to assess the relationships between work hours, work energy, and study hours among employed students. Finally, we use multiple linear regression to see how work hours and work energy relate to academic performance.

## 3 Summary statistics

**Table 1: Summary statistics for the quantitative variables (all respondents).**

| Variable            | Median |  Mean |    SD | IQR | Range         |  n |
|:--------------------|-------:|------:|------:|----:|:-------------:|---:|
| Course load         |      5 |  4.65 |  0.66 |   1 | (3.00, 6.00)  | 71 |
| Weekly study hours  |     11 | 12.87 |  8.57 |  13 | (0.00, 40.00) | 71 |
| Weekly work hours   |      0 |  4.29 |  8.42 |   8 | (0.00, 40.00) | 71 |
| Commute time (minutes) |   0 | 10.17 | 20.01 |  15 | (0.00, 90.00) | 71 |
| Work energy rating  |      0 |  1.76 |  3.01 |   3 | (0.00, 9.00)  | 71 |

**Table 2: Summary statistics for the work-related variables (employed respondents only).**

| Variable               | Median |  Mean |    SD |   IQR | Range         |  n |
|:-----------------------|-------:|------:|------:|------:|:-------------:|---:|
| Weekly work hours      |  10.00 | 13.84 |  9.90 |  8.12 | (1.00, 40.00) | 22 |
| Commute time (minutes) |  28.50 | 32.82 | 23.57 | 22.50 | (3.00, 90.00) | 22 |
| Work energy rating     |   6.50 |  5.68 |  2.61 |  4.25 | (1.00, 9.00)  | 22 |

**Table 3: Frequency table for the qualitative variables.**

| Variable        | Value               |  N | Raw % | Valid % | Cumulative % |
|:----------------|--------------------:|---:|------:|--------:|-------------:|
| Employed        | No                  | 49 | 69.01 |   69.01 |        69.01 |
|                 | Yes                 | 22 | 30.99 |   30.99 |       100.00 |
|                 | (NA)                |  0 |  0.00 |    (NA) |         (NA) |
| Work sector     | Corporate           |  4 |  5.63 |   18.18 |        18.18 |
|                 | Education & Research |  8 | 11.27 |   36.36 |        54.55 |
|                 | Retail & Services   |  9 | 12.68 |   40.91 |        95.45 |
|                 | Tech                |  1 |  1.41 |    4.55 |       100.00 |
|                 | (NA)                | 49 | 69.01 |    (NA) |         (NA) |
| Missed a deadline | No                | 17 | 23.94 |   77.27 |        77.27 |
|                 | Yes                 |  5 |  7.04 |   22.73 |       100.00 |
|                 | (NA)                | 49 | 69.01 |    (NA) |         (NA) |
| GPA band        | Below 2.3           |  4 |  5.63 |    5.63 |         5.63 |
|                 | 2.3-2.69            | 15 | 21.13 |   21.13 |        26.76 |
|                 | 2.7-2.99            | 14 | 19.72 |   19.72 |        46.48 |
|                 | 3.0-3.29            | 15 | 21.13 |   21.13 |        67.61 |
|                 | 3.3-3.69            | 11 | 15.49 |   15.49 |        83.10 |
|                 | 3.7-4.0             | 12 | 16.90 |   16.90 |       100.00 |
|                 | (NA)                |  0 |  0.00 |    (NA) |         (NA) |

**Analysis:**

Of the 71 respondents, 22 (30.99%) were employed, and 49 (69.01%) were not. For the whole sample, students spent an average of 12.87 hours studying per week, with a median of 11 hours and a standard deviation of 8.57. There was a large variation since weekly study hours ranged from 0 to 40. The most common GPA ranges in the whole sample were 2.3–2.69 and 3.0–3.29, with 15 students in each.

For employed students, the mean was 13.84 work hours per week (median = 10, SD = 9.90), and the average commute time was 32.82 minutes. Their mean work energy rating was 5.68. Most of them were employed in retail & services (9 students) or education & research (8 students). Of the 22 working students, 5 (22.73%) missed a deadline due to work.

## 4 Plots and outlier checks

![Figure 1: Histograms of the quantitative variables.](images/fig1-distributions.png)

**Figure 1:** Histograms of the quantitative variables.

**Analysis:**

Figure 1 shows the distributions of the five quantitative variables. Most students were taking 4 or 5 courses. The weekly study hours were right-skewed, mostly between 5 and 20 hours, with some higher values including 30 and 40 hours. For weekly work hours, commute time, and work energy rating, there were many zero values because most students didn't have jobs. Therefore, the employed-only summaries are more useful for understanding these variables. Among employed students, their work hours and commute times were spread across a wide range, up to 40 work hours and 90 minutes of commuting. These higher values might be potential outliers. Overall, the distributions are not symmetric.

![Figure 2: Weekly study hours by employment status.](images/fig2-study-by-employment.png)

**Figure 2:** Weekly study hours by employment status.

**Analysis:**

Figure 2 compares weekly study hours between students with and without jobs. Employed students had a slightly higher median study time of around 11.5 hours, compared to 10 hours for those who are unemployed. Even though the medians were close, study hours varied more in the employed group.

**Table 4: Sessional GPA band by employment status (column percentages).**

| GPA band  | No          | Yes         | (NA)       | Total |
|:----------|------------:|------------:|-----------:|------:|
| Below 2.3 |  3 (6.1%)   |  1 (4.5%)   | 0 (0.0%)   |     4 |
| 2.3-2.69  | 10 (20.4%)  |  5 (22.7%)  | 0 (0.0%)   |    15 |
| 2.7-2.99  |  8 (16.3%)  |  6 (27.3%)  | 0 (0.0%)   |    14 |
| 3.0-3.29  |  9 (18.4%)  |  6 (27.3%)  | 0 (0.0%)   |    15 |
| 3.3-3.69  | 10 (20.4%)  |  1 (4.5%)   | 0 (0.0%)   |    11 |
| 3.7-4.0   |  9 (18.4%)  |  3 (13.6%)  | 0 (0.0%)   |    12 |
| (NA)      |  0 (0.0%)   |  0 (0.0%)   | 0 (0.0%)   |     0 |
| **Total** | 49          | 22          | 0          |    71 |

**Analysis:**

Table 4 compares the GPA distributions of students with and without jobs. About 54.5% of employed students and 34.7% of unemployed students had GPAs between 2.7 and 3.29. For GPAs of 3.3 or higher, the percentage was higher for unemployed students (38.8%) than for employed students (18.2%). This implies that students without jobs tend to have higher GPAs in our sample, but Table 4 only shows differences in GPA distributions, so we cannot say for sure if having a job affects students' GPAs.

## 5 Simple statistical test: correlation analysis

For each work variable (weekly work hours and work energy rating), we find the sample correlation coefficient *r* with weekly study hours, and test H₀: the true correlation is 0 against Hₐ: the true correlation is not 0. This is a *t*-test with *n* − 2 degrees of freedom, and it is equivalent to the *t*-test for the slope in a simple linear regression.

### 5.1 Checking assumptions

This test assumes that the relationship between the two variables is roughly linear (see the scatterplots in the results below) and that the variables are approximately normally distributed. We check normality with normal Q-Q plots of the three variables for the employed respondents.

![Figure 3: Normal Q-Q plots of weekly work hours, work energy rating, and weekly study hours (employed respondents).](images/fig3-qq-plots.png)

**Figure 3:** Normal Q-Q plots of weekly work hours, work energy rating, and weekly study hours (employed respondents). If a variable is approximately normal, the points fall along the line.

**Analysis:**

Figure 3 shows the normal Q-Q plots for weekly work hours, work energy rating, and weekly study hours among employed students. For each variable, the points follow the reference line fairly well in the middle but spread away from it at the ends. This shows that the data are not perfectly normally distributed, meaning the normality assumption is only roughly met.

### 5.2 Results

![Figure 4: Weekly study hours against weekly work hours and work energy rating.](images/fig4-correlation-scatter.png)

**Figure 4:** Weekly study hours against weekly work hours (left) and against work energy rating (right) for employed respondents, with fitted lines and the correlation test results (correlation coefficient r, 95% confidence interval, and p-value) printed in each panel.

**Analysis:**

Figure 4 displays scatterplots of weekly study hours against weekly work hours (left) and work energy rating (right) for employed students, including fitted trend lines. The points are widely spread out in both graphs, and the trend lines are nearly flat. This indicates that there is little to no linear relationship between a student's study hours and either their work hours or their work energy rating.

![Figure 5: Correlation coefficients with 95% confidence intervals.](images/fig5-correlation-forest.png)

**Figure 5:** Correlation coefficient r of each work variable with weekly study hours, with 95% confidence intervals.

```
Effect sizes were labelled following Funder's (2019) recommendations.

The Pearson's product-moment correlation between Weekly work hours and Weekly
study hours is positive, statistically not significant, and large (r = 0.32,
95% CI [-0.12, 0.65], t(20) = 1.52, p = 0.145)


Effect sizes were labelled following Funder's (2019) recommendations.

The Pearson's product-moment correlation between Work energy rating and Weekly
study hours is positive, statistically not significant, and medium (r = 0.21,
95% CI [-0.23, 0.58], t(20) = 0.97, p = 0.345)
```

**Analysis:**

Figure 5 summarizes the correlation coefficients for each work variable with weekly study hours, along with their 95% confidence intervals. Because both confidence intervals cross the zero line, neither correlation is statistically significant. This confirms that neither weekly work hours nor work energy rating has a reliable linear connection to weekly study hours.

**Conclusion:**

Based on the correlation analysis for employed students, neither weekly work hours nor work energy rating has a statistically significant relationship with weekly study hours. Therefore, we can conclude that within this sample, an employed student's work hours and work energy do not meaningfully change how many hours they spend studying.

## 6 Advanced statistical test: multiple linear regression

We fit a multiple linear regression of the sessional GPA band score on weekly work hours and work energy rating, using the employed respondents.

### 6.1 Checking assumptions

![Figure 6: Assumption checks for the multiple linear regression.](images/fig6-regression-assumptions.png)

**Figure 6:** Assumption checks for the multiple linear regression of GPA band score on weekly work hours and work energy rating.

**Analysis:**

The normality Q-Q plot shows that most of the residuals are close to the horizontal reference line, and the distribution of residuals is approximately normal. This suggests that the normality assumption is reasonably met. However, for both the linearity and homogeneity of variance plots, the green reference lines are not completely flat and horizontal as expected. The linearity plot shows some curvature, especially at higher fitted values, while the homogeneity of variance plot shows changes in the spread of residuals. This suggests that both the linearity and constant variance assumptions may be violated. We will still proceed while keeping these possible violations in mind.

### 6.2 Results

![Figure 7: Standardized regression coefficients with 95% confidence intervals.](images/fig7-regression-coefficients.png)

**Figure 7:** Standardized regression coefficients (effect of a one standard deviation increase in each predictor on GPA band, in standard deviations of GPA band) with 95% confidence intervals.

**Analysis:**

Both variables have negative coefficients, with work energy rating showing a stronger negative relationship (β = -0.34) compared to weekly work hours (β = -0.22). However, both confidence intervals include zero, suggesting that neither variable has a statistically significant relationship with GPA band score. Hence, although both variables show a negative relationship with academic performance, there is not enough evidence to conclude that these relationships exist in the population.

![Figure 8: Predicted sessional GPA band score.](images/fig8-predicted-gpa.png)

**Figure 8:** Predicted sessional GPA band score across the observed range of weekly work hours (left) and work energy rating (right), holding the other predictor at its average, with 95% confidence bands.

```
We fitted a linear model (estimated using OLS) to predict GPA.band.score with
Weekly.work.hours and Work.energy.rating (formula: GPA.band.score ~
Weekly.work.hours + Work.energy.rating). The model explains a statistically not
significant and moderate proportion of variance (R2 = 0.21, F(2, 19) = 2.46, p
= 0.112, adj. R2 = 0.12). The model's intercept, corresponding to
Weekly.work.hours = 0 and Work.energy.rating = 0, is at 4.92 (95% CI [3.41,
6.43], t(19) = 6.81, p < .001). Within this model:

  - The effect of Weekly work hours is statistically non-significant and negative
(beta = -0.03, 95% CI [-0.10, 0.03], t(19) = -1.04, p = 0.310; Std. beta =
-0.22, 95% CI [-0.67, 0.22])
  - The effect of Work energy rating is statistically non-significant and
negative (beta = -0.18, 95% CI [-0.42, 0.06], t(19) = -1.57, p = 0.133; Std.
beta = -0.34, 95% CI [-0.78, 0.11])

Standardized parameters were obtained by fitting the model on a standardized
version of the dataset. 95% Confidence Intervals (CIs) and p-values were
computed using a Wald t-distribution approximation.
```

**Analysis:**

Both predicted lines show a downward trend, suggesting that as weekly work hours or work energy rating increases, the predicted GPA band score decreases. However, the confidence bands become wider, especially at the ends of the observed ranges, indicating that the estimates are less precise. Hence, although both variables show a negative relationship with academic performance, these trends should be interpreted with caution, as neither relationship is statistically significant.

**Conclusion:**

The multiple linear regression analysis shows that both weekly work hours and work energy rating have a negative relationship with GPA band score among employed students. However, neither relationship is statistically significant, with p-values of 0.310 and 0.133. The overall regression model is also not statistically significant (p = 0.112). Therefore, although both variables show a negative relationship with academic performance in our sample, there is not enough evidence to conclude that these relationships exist in the population.

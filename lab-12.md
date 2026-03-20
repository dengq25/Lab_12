Lab 12 - Smoking during pregnancy
================
Cynthia Deng
03/03/2026

### Load packages and data

``` r
library(tidyverse) 
library(tidymodels)
library(openintro)
```

``` r
data(ncbirths)
```

``` r
knitr::opts_chunk$set(echo = TRUE)
set.seed(123)
```

### Exercise 1

``` r
ncbirths %>%
  select(where(is.numeric)) %>%
  map_dfr(~ tibble(
    mean   = mean(.x, na.rm = TRUE),
    sd     = sd(.x, na.rm = TRUE),
    min    = min(.x, na.rm = TRUE),
    max    = max(.x, na.rm = TRUE),
    n_miss = sum(is.na(.x))
  ), .id = "variable")
```

    ## # A tibble: 6 × 6
    ##   variable  mean    sd   min   max n_miss
    ##   <chr>    <dbl> <dbl> <dbl> <dbl>  <int>
    ## 1 fage     30.3   6.76    14  55      171
    ## 2 mage     27     6.21    13  50        0
    ## 3 weeks    38.3   2.93    20  45        2
    ## 4 visits   12.1   3.95     0  30        9
    ## 5 gained   30.3  14.2      0  85       27
    ## 6 weight    7.10  1.51     1  11.8      0

``` r
# Wide → Long, then plot
ncbirths %>%
  select(where(is.numeric)) %>% 
  pivot_longer(
    everything(),                    
    names_to  = "variable",          
    values_to = "value"             
  ) %>%
  ggplot(aes(y = value)) +
  geom_boxplot() +
  facet_wrap(~ variable, scales = "free") + 
  labs(title = "Boxplots of Numeric Variables")
```

    ## Warning: Removed 209 rows containing non-finite outside the scale range
    ## (`stat_boxplot()`).

![](lab-12_files/figure-gfm/unnamed-chunk-2-1.png)<!-- -->

The dataset has 6 numeric variables: fage, mage, weeks, visits, gained,
and weight.

fage: Mean of 30.3 years, ranging from 14 to 55. Has 171 missing values

mage: Mean of 27 years, ranging from 13 to 50. No missing values.
Roughly symmetric with a high outlier visible around 50.

weeks : Mean of 38.3 weeks, but the minimum of 20 weeks indicates
premature births pulling the distribution left. The boxplot shows
several low outliers well below 30 weeks.

visits: Mean of 12.1, ranging from 0 to 30. The boxplot shows high
outliers above 25 visits

gained: mean of 30.3 lbs but max of 85 lbs with an SD of 14.2. The
boxplot shows clear high outliers above 70 lbs

weight: Mean of 7.1 lbs, ranging from 1 to 11.75. No missing values. The
boxplot shows low outliers near 1–3 lbs

gained (extreme high outliers), weeks (extreme low outliers from
premature births), and fage (heavy missingness) are most likely to
effect analysis

### Exercise 2

``` r
ncbirths_white <- ncbirths %>%
  filter(whitemom == "white")

ncbirths_white %>%
  summarize(mean_weight = mean(weight))
```

    ## # A tibble: 1 × 1
    ##   mean_weight
    ##         <dbl>
    ## 1        7.25

## Exercise 3

``` r
nrow(ncbirths_white)
```

    ## [1] 714

``` r
ggplot(ncbirths_white, aes(x = weight)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "white") +
  labs(
    title = "Distribution of Baby Weights (White Mothers)",
    x = "Birth Weight (lbs)",
    y = "Count"
  )
```

![](lab-12_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

Are observations in the sample independent of each other? Yes

Is the sample size reasonably large? Yes, 714 observations

Does the shape of the distribution pose any concerns (e.g., extreme skew
or clustering)? The histogram shows a slight left skew with notable low
outliers (babies under 4 lbs) visible in the boxplot,

## Exercise 4

``` r
# 4a

boot_dist <- ncbirths_white %>%
  specify(response = weight) %>%
  generate(reps = 1000, type = "bootstrap") %>%
  calculate(stat = "mean")

# 4b
obs_mean <- ncbirths_white %>%
  summarize(mean_weight = mean(weight)) %>%
  pull(mean_weight)

boot_dist_shifted <- boot_dist %>%
  mutate(stat = stat - mean(stat) + 7.43)

# 4c observed mean
ggplot(boot_dist_shifted, aes(x = stat)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "white") +
  geom_vline(xintercept = obs_mean, linetype = "dashed", color = "red", linewidth = 1) +
  labs(
    title = "Shifted Null Distribution of Sample Means",
    subtitle = "Red dashed line = observed sample mean",
    x = "Mean Birth Weight (lbs)",
    y = "Count"
  )
```

![](lab-12_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

``` r
# 4d
boot_dist_shifted %>%
  summarize(p_value = mean(abs(stat - 7.43) >= abs(obs_mean - 7.43)))
```

    ## # A tibble: 1 × 1
    ##   p_value
    ##     <dbl>
    ## 1       0

The p-value is essentially 0, which is well below the significance level
of 0.05. The observed sample mean of approximately 7.25 lbs falls far
into the left tail of the null distribution centered at 7.43 lbs. Thus,
we reject H0 and conclude that the average birth weight of White babies
has statistically significantly changed since 1995

## Exercise 5

``` r
ggplot(ncbirths, aes(x = habit, y = weight, fill = habit)) +
  geom_boxplot() +
  labs(
    title = "Baby Birth Weight by Mother's Smoking Habit",
    x = "Smoking Habit",
    y = "Birth Weight (lbs)"
  ) +
  theme(legend.position = "none")
```

![](lab-12_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

Shape: Both groups show a slight left skew with low outliers visible
below the whiskers.

Center: Non-smokers have a visibly higher median birth weight than
smokers. Spread: The IQR is similar between the two groups, though
non-smokers show a slightly wider spread.

There is a noticeable difference in the median between the two groups,
but we cannot conclude it is statistically significant until we run a
hypothesis test.

## Exercise 6

``` r
ncbirths_clean <- ncbirths %>%
  filter(!is.na(habit), !is.na(weight))
```

If rows with missing values in habit or weight are kept in the data, R
cannot assign those observations to either group.

## Exercise 7

``` r
ncbirths_clean %>%
  group_by(habit) %>%
  summarize(mean_weight = mean(weight))
```

    ## # A tibble: 2 × 2
    ##   habit     mean_weight
    ##   <fct>           <dbl>
    ## 1 nonsmoker        7.14
    ## 2 smoker           6.83

``` r
obs_diff <- ncbirths_clean %>%
  specify(weight ~ habit) %>%
  calculate(stat = "diff in means", order = c("nonsmoker", "smoker"))

obs_diff
```

    ## Response: weight (numeric)
    ## Explanatory: habit (factor)
    ## # A tibble: 1 × 1
    ##    stat
    ##   <dbl>
    ## 1 0.316

This positive difference suggests that maternal smoking is associated
with lower infant birth weight.

## Exercise 8

H0: There is no difference in mean birth weight between babies born to
smoking and non-smoking mothers. H0: μ1 = μ2

H1: There is a difference in mean birth weight between babies born to
smoking and non-smoking mothers. H1: μ1 ≠ μ2

## Exercise 9

``` r
null_dist <- ncbirths_clean %>%
  specify(weight ~ habit) %>%
  hypothesize(null = "independence") %>%
  generate(reps = 1000, type = "permute") %>%
  calculate(stat = "diff in means", order = c("nonsmoker", "smoker"))

# Visualize null distribution with observed statistic
visualize(null_dist) +
  shade_p_value(obs_stat = obs_diff, direction = "two-sided") +
  labs(
    title = "Null Distribution: Difference in Mean Birth Weight",
    x = "Difference in Means (nonsmoker - smoker)",
    y = "Count"
  )
```

![](lab-12_files/figure-gfm/unnamed-chunk-9-1.png)<!-- -->

``` r
# Calculate p-value
get_p_value(null_dist, obs_stat = obs_diff, direction = "two-sided")
```

    ## # A tibble: 1 × 1
    ##   p_value
    ##     <dbl>
    ## 1   0.026

## Exercise 10

``` r
boot_diff <- ncbirths_clean %>%
  specify(weight ~ habit) %>%
  generate(reps = 1000, type = "bootstrap") %>%
  calculate(stat = "diff in means", order = c("nonsmoker", "smoker"))

ci <- get_ci(boot_diff, level = 0.95)
ci
```

    ## # A tibble: 1 × 2
    ##   lower_ci upper_ci
    ##      <dbl>    <dbl>
    ## 1   0.0703    0.584

## Exercise 11

``` r
ncbirths %>%
  group_by(mature) %>%
  summarize(
    min_age = min(mage),
    max_age = max(mage)
  )
```

    ## # A tibble: 2 × 3
    ##   mature      min_age max_age
    ##   <fct>         <int>   <int>
    ## 1 mature mom       35      50
    ## 2 younger mom      13      34

## Exercise 12

H0: There is no difference in the proportion of low birthweight babies
between mature and younger mothers

H1: There is a difference in the proportion of low birthweight babies
between mature and younger mothers

``` r
obs_prop_diff <- ncbirths %>%
  specify(lowbirthweight ~ mature, success = "low") %>%
  calculate(stat = "diff in props", order = c("mature mom", "younger mom"))

obs_prop_diff
```

    ## Response: lowbirthweight (factor)
    ## Explanatory: mature (factor)
    ## # A tibble: 1 × 1
    ##     stat
    ##    <dbl>
    ## 1 0.0281

``` r
null_prop_dist <- ncbirths %>%
  specify(lowbirthweight ~ mature, success = "low") %>%
  hypothesize(null = "independence") %>%
  generate(reps = 1000, type = "permute") %>%
  calculate(stat = "diff in props", order = c("mature mom", "younger mom"))

# P-value
get_p_value(null_prop_dist, obs_stat = obs_prop_diff, direction = "two-sided")
```

    ## # A tibble: 1 × 1
    ##   p_value
    ##     <dbl>
    ## 1   0.402

The p-value of 0.434 is greater than the significance level of 0.05, so
we fail to reject H0 and conclude that there is no statistically
significant difference in the proportion of low birthweight babies
between mature and younger mothers.

## Exercise 13

``` r
boot_prop <- ncbirths %>%
  specify(lowbirthweight ~ mature, success = "low") %>%
  generate(reps = 1000, type = "bootstrap") %>%
  calculate(stat = "diff in props", order = c("mature mom", "younger mom"))

# Get the CI
ci_prop <- get_ci(boot_prop, level = 0.95)
ci_prop
```

    ## # A tibble: 1 × 2
    ##   lower_ci upper_ci
    ##      <dbl>    <dbl>
    ## 1  -0.0338   0.0936

``` r
# Visualize
visualize(boot_prop) +
  shade_ci(endpoints = ci_prop) +
  labs(
    title = "Bootstrap CI: Difference in Proportion of Low Birthweight",
    x = "Difference in Proportions (mature - younger)",
    y = "Count"
  )
```

![](lab-12_files/figure-gfm/unnamed-chunk-13-1.png)<!-- -->

We are 95% confident that the true difference in the proportion of low
birth weight babies between mature and younger mothers is between -0.033
and 0.093.

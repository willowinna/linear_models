cross_validation
================

``` r
library(tidyverse)
```

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.2.1     ✔ readr     2.2.0
    ## ✔ forcats   1.0.1     ✔ stringr   1.6.0
    ## ✔ ggplot2   4.0.3     ✔ tibble    3.3.1
    ## ✔ lubridate 1.9.5     ✔ tidyr     1.3.2
    ## ✔ purrr     1.2.2     
    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
library(p8105.datasets)
library(modelr)
library(mgcv)
```

    ## 载入需要的程序包：nlme
    ## 
    ## 载入程序包：'nlme'
    ## 
    ## The following object is masked from 'package:dplyr':
    ## 
    ##     collapse
    ## 
    ## This is mgcv 1.9-4. For overview type '?mgcv'.

## LIDAR data

``` r
data("lidar")

lidar_df = 
  lidar |>
  mutate(id = row_number()) |>
  select(id,everything())

lidar_df |>
  ggplot(aes(x = range, y = logratio)) +
  geom_point()
```

![](cross_validation_files/figure-gfm/unnamed-chunk-2-1.png)<!-- -->

- BUild training and testing datasets.

``` r
train_df = sample_frac(lidar_df, size = 0.8)

test_df = anti_join(lidar_df, train_df, by = "id")
```

``` r
ggplot(train_df, aes(x = range, y = logratio)) +
  geom_point() + 
  geom_point(data = test_df, colour = "red")
```

![](cross_validation_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

- fit some models

``` r
linear_mod = lm(logratio ~ range, data = train_df)
smooth_mod = gam(logratio ~ s(range), data = train_df)
wiggly_mod = gam(logratio ~ s(range, k = 30), sp = 10e-6, data = train_df)
```

make a plot

``` r
train_df |>
  add_predictions(wiggly_mod) |>
  ggplot(aes(x = range, y = logratio)) +
  geom_point() +
  geom_line(aes(y = pred), colour = "red")
```

![](cross_validation_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

do a model comparison

``` r
rmse(linear_mod, test_df)
```

    ## [1] 0.1349109

``` r
rmse(smooth_mod, test_df)
```

    ## [1] 0.07916958

``` r
rmse(wiggly_mod, test_df)
```

    ## [1] 0.08327373

## Repeat a bunch of times

use some nice tool

``` r
#random training dataset
cv_df = 
  crossv_mc(lidar_df, 100)

cv_df |>
  pull(train) |>
  nth(2)
```

    ## <resample [176 x 3]> 1, 2, 4, 5, 6, 7, 8, 9, 10, 11, ...

``` r
cv_df = 
  crossv_mc(lidar_df, 100) |>
  mutate(
    train = map(train, as_tibble),
    test = map(test, as_tibble)
  )
```

fit some moedel and get some rmse

``` r
rmse_comp = function(model, dataset){
  
  rmse(model, dataset)
  
  
}
```

``` r
cv_df |>
  mutate(
    linear_fit = map(train, \(df) lm(logratio ~ range, data = df)), 
    smooth_fit = map(train, \(df) gam(logratio ~ s(range), data = df)), 
    wiggly_fit = map(train, \(df) gam(logratio ~ s(range, k = 30), sp = 10e-6, data = df))
  ) |>
  mutate(
    rmse_linear = map2_dbl(linear_fit, test, rmse),
    rmse_smooth = map2_dbl(smooth_fit, test, rmse),
    rmse_wiggly = map2_dbl(wiggly_fit, test, rmse)
  ) |>
  select(starts_with("rmse_")) |>
  pivot_longer(
    everything(),
    names_to = "model",
    names_prefix = "rmse_",
    values_to = "rmse"
  ) |>
  ggplot(aes(x = model, y = rmse)) +
  geom_violin()
```

![](cross_validation_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->

## Child growth

``` r
growth_df  = read_csv("./data/nepalese_children.csv") |>
  mutate(
    weight_ch7 = (weight > 7) * (weight - 7),
    id = row_number()
  )
```

    ## Rows: 2705 Columns: 5
    ## ── Column specification ────────────────────────────────────────────────────────
    ## Delimiter: ","
    ## dbl (5): age, sex, weight, height, armc
    ## 
    ## ℹ Use `spec()` to retrieve the full column specification for this data.
    ## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.

``` r
train_df2 = sample_frac(growth_df, size = 0.8)

test_df2 = anti_join(growth_df, train_df, by = "id")
```

``` r
linear_fit = lm(armc ~ weight, data = growth_df)
pwl_fit = lm(armc~ weight + weight_ch7, data = growth_df)
smooth = gam(armc ~ s(weight), data = growth_df)

train_df2 |>
  add_predictions(pwl_fit) |>
  ggplot(aes(x = weight, y = armc)) +
  geom_point() +
  geom_line(aes(y = pred), colour = "red")
```

![](cross_validation_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->

``` r
growth_df = 
  crossv_mc(growth_df, 100) |>
  mutate(
    train = map(train, as_tibble),
    test = map(test, as_tibble)
  )
```

- repeat cv stuff

``` r
growth_df |>
  mutate(
    linear_fit = map(train, \(df) lm(armc ~ weight, data = df)), 
    pwl_fit = map(train, \(df) lm(armc ~ weight + weight_ch7, data = df)), 
    smooth_fit = map(train, \(df) gam(armc ~ s(weight), sp = 10e-6, data = df))
  ) |>
  mutate(
    rmse_linear = map2_dbl(linear_fit, test, rmse),
    rmse_pwl = map2_dbl(pwl_fit, test, rmse),
    rmse_smooth = map2_dbl(smooth_fit, test, rmse)
  ) |>
  select(starts_with("rmse_")) |>
  pivot_longer(
    everything(),
    names_to = "model",
    names_prefix = "rmse_",
    values_to = "rmse"
  ) |>
  ggplot(aes(x = model, y = rmse)) +
  geom_violin()
```

![](cross_validation_files/figure-gfm/unnamed-chunk-16-1.png)<!-- -->

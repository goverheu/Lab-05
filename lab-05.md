Lab 05 - La Quinta is Spanish for next to Denny’s, Pt. 2
================
Insert your name here
Insert date here

### Load packages and data

``` r
library(tidyverse) 
library(dsbox) 
```

``` r
states <- read_csv("data/states.csv")
```

### Exercise 1

``` r
dennys_ak <- dennys %>%
  filter(state == "AK")
nrow(dennys_ak)
```

    ## [1] 3

There are 3 Denny’s locations in Alaska.

``` r
laquinta_ak <- laquinta %>%
  filter(state == "AK")

nrow(laquinta_ak)
```

    ## [1] 2

There are 2 La Quinta locations in Alaska.

### Exercise 2

``` r
nrow(dennys_ak) * nrow(laquinta_ak)
```

    ## [1] 6

There are six pairings.

### Exercise 3

``` r
dennys_laquinta_ak <- full_join(dennys_ak, laquinta_ak,
  by = "state"
)
```

    ## Warning in full_join(dennys_ak, laquinta_ak, by = "state"): Detected an unexpected many-to-many relationship between `x` and `y`.
    ## ℹ Row 1 of `x` matches multiple rows in `y`.
    ## ℹ Row 1 of `y` matches multiple rows in `x`.
    ## ℹ If a many-to-many relationship is expected, set `relationship =
    ##   "many-to-many"` to silence this warning.

``` r
dennys_laquinta_ak
```

    ## # A tibble: 6 × 11
    ##   address.x     city.x state zip.x longitude.x latitude.x address.y city.y zip.y
    ##   <chr>         <chr>  <chr> <chr>       <dbl>      <dbl> <chr>     <chr>  <chr>
    ## 1 2900 Denali   Ancho… AK    99503       -150.       61.2 3501 Min… "\nAn… 99503
    ## 2 2900 Denali   Ancho… AK    99503       -150.       61.2 4920 Dal… "\nFa… 99709
    ## 3 3850 Debarr … Ancho… AK    99508       -150.       61.2 3501 Min… "\nAn… 99503
    ## 4 3850 Debarr … Ancho… AK    99508       -150.       61.2 4920 Dal… "\nFa… 99709
    ## 5 1929 Airport… Fairb… AK    99701       -148.       64.8 3501 Min… "\nAn… 99503
    ## 6 1929 Airport… Fairb… AK    99701       -148.       64.8 4920 Dal… "\nFa… 99709
    ## # ℹ 2 more variables: longitude.y <dbl>, latitude.y <dbl>

### Exercise 4

As obtained from exercise 3, there are six observations.

### Exercise 5

We would use the mutate function.

### Exercise 6

``` r
haversine <- function(long1, lat1, long2, lat2, round = 3) {
  # convert to radians
  long1 <- long1 * pi / 180
  lat1 <- lat1 * pi / 180
  long2 <- long2 * pi / 180
  lat2 <- lat2 * pi / 180

  R <- 6371 # Earth mean radius in km

  a <- sin((lat2 - lat1) / 2)^2 + cos(lat1) * cos(lat2) * sin((long2 - long1) / 2)^2
  d <- R * 2 * asin(sqrt(a))

  return(round(d, round)) # distance in km
}
```

``` r
dennys_laquinta_ak <- dennys_laquinta_ak %>%
  mutate(distance = haversine(longitude.x, latitude.x,
                              longitude.y, latitude.y))
```

## Exercise 7

``` r
dennys_min_ak <- dennys_laquinta_ak %>%
  group_by(address.x) %>%
  summarise(min_distance = min(distance))
```

## Exercise 8

``` r
summary(dennys_min_ak$min_distance)
```

    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    ##   2.035   3.616   5.197   4.410   5.598   5.998

``` r
dennys_min_ak %>%
  summarise(
    min = min(min_distance),
    max = max(min_distance),
    mean = mean(min_distance),
    median = median(min_distance),
    sd = sd(min_distance)
  )
```

    ## # A tibble: 1 × 5
    ##     min   max  mean median    sd
    ##   <dbl> <dbl> <dbl>  <dbl> <dbl>
    ## 1  2.04  6.00  4.41   5.20  2.10

``` r
ggplot(dennys_min_ak, aes(x = min_distance)) +
  geom_histogram(binwidth = 10) +
  labs(
    title = "Distance Between La Quinta and Denny's Locations in Alaska",
    x = "Distance (km)",
    y = "Number"
  )
```

![](lab-05_files/figure-gfm/unnamed-chunk-10-1.png)<!-- -->

The data distribution displays a mean distance of 4.4 kilometers, with a
minimum of 2 km and a maximum of 6 km. There is also a standard
deviation of 2.1. Though I cannot interpret its skewness that
accurately, I will say that it seems to be moderately sparse in nature.

## Exercise 9

``` r
dennys_nc <- dennys %>% filter(state == "NC")
laquinta_nc <- laquinta %>% filter(state == "NC")
```

``` r
nrow(dennys_nc) * nrow(laquinta_nc)
```

    ## [1] 336

``` r
dennys_laquinta_nc <- full_join(dennys_nc, laquinta_nc, by = "state")
```

    ## Warning in full_join(dennys_nc, laquinta_nc, by = "state"): Detected an unexpected many-to-many relationship between `x` and `y`.
    ## ℹ Row 1 of `x` matches multiple rows in `y`.
    ## ℹ Row 1 of `y` matches multiple rows in `x`.
    ## ℹ If a many-to-many relationship is expected, set `relationship =
    ##   "many-to-many"` to silence this warning.

``` r
dennys_laquinta_nc <- dennys_laquinta_nc %>%
  mutate(distance = haversine(longitude.x, latitude.x,
                              longitude.y, latitude.y))
```

``` r
dennys_min_nc <- dennys_laquinta_nc %>%
  group_by(address.x) %>%
  summarise(min_distance = min(distance))
```

``` r
ggplot(dennys_min_nc, aes(x = min_distance)) +
  geom_histogram(binwidth = 5) +
  labs(
    title = "Distance Between La Quinta and Denny's Locations in North Carolina",
    x = "Distance (km)",
    y = "Number"
  )
```

![](lab-05_files/figure-gfm/unnamed-chunk-16-1.png)<!-- --> This data
set exhibits a right skew, with most locations being in very close
proximity to each other. while a select few are not. Regarding specific
statistics, the data set has a minimum of 1.8, a mean of 65.4, a median
of 54.5, and a standard deviation of 53.4.

## Exercise 10

``` r
dennys_va <- dennys %>% filter(state == "VA")
laquinta_va <- laquinta %>% filter(state == "VA")
```

``` r
nrow(dennys_va) * nrow(laquinta_va)
```

    ## [1] 392

``` r
dennys_laquinta_va <- full_join(dennys_va, laquinta_va, by = "state")
```

    ## Warning in full_join(dennys_va, laquinta_va, by = "state"): Detected an unexpected many-to-many relationship between `x` and `y`.
    ## ℹ Row 1 of `x` matches multiple rows in `y`.
    ## ℹ Row 1 of `y` matches multiple rows in `x`.
    ## ℹ If a many-to-many relationship is expected, set `relationship =
    ##   "many-to-many"` to silence this warning.

``` r
dennys_laquinta_va <- dennys_laquinta_va %>%
  mutate(distance = haversine(longitude.x, latitude.x,
                              longitude.y, latitude.y))
```

``` r
dennys_min_va <- dennys_laquinta_va %>%
  group_by(address.x) %>%
  summarise(min_distance = min(distance))
```

``` r
dennys_min_va %>%
  summarise(
    min = min(min_distance),
    max = max(min_distance),
    mean = mean(min_distance),
    median = median(min_distance),
    sd = sd(min_distance)
  )
```

    ## # A tibble: 1 × 5
    ##     min   max  mean median    sd
    ##   <dbl> <dbl> <dbl>  <dbl> <dbl>
    ## 1 0.052  60.7  17.2   12.9  15.4

``` r
dennys_min_nc <- dennys_laquinta_nc %>%
  group_by(address.x) %>%
  summarise(min_distance = min(distance))
```

``` r
ggplot(dennys_min_va, aes(x = min_distance)) +
  geom_histogram(binwidth = 5) +
  labs(
    title = "Distance Between La Quinta and Denny's Locations in Virginia",
    x = "Distance (km)",
    y = "Number"
  )
```

![](lab-05_files/figure-gfm/unnamed-chunk-24-1.png)<!-- --> This data
set is also right skewed, with many locations being close together and a
few being further away from each other, a feature which also resonated
with that of North Carolina. Regarding specific statistics, the data set
exhibited a minimum of 0.052, a maximum of 60.7, a mean of 17.2, and a
standard deviation of 15.4.

## Exercise 12

Mitch Hedberg’s joke seems to hold most true to the state of Virginia
(out of the ones I ran an analysis for), as it had the smallest mean
distance between La Quinta and Denny’s locations, and even a minimum of
0.052 km.

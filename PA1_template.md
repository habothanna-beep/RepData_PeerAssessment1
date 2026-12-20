---
title: "Reproducible Research: Peer Assessment 1"
output: 
  html_document:
    keep_md: true
---



## Loading and preprocessing the data


``` r
if (!file.exists("activity.csv")) {
  unzip("activity.zip")
}
activity <- read.csv("activity.csv")
activity$date <- as.Date(activity$date, format = "%Y-%m-%d")
str(activity)
```

```
## 'data.frame':	17568 obs. of  3 variables:
##  $ steps   : int  NA NA NA NA NA NA NA NA NA NA ...
##  $ date    : Date, format: "2012-10-01" "2012-10-01" ...
##  $ interval: int  0 5 10 15 20 25 30 35 40 45 ...
```

## What is mean total number of steps taken per day?


``` r
total_steps_day <- aggregate(steps ~ date, data = activity, FUN = sum, na.rm = TRUE)

hist(total_steps_day$steps,
     breaks = 20,
     col = "steelblue",
     main = "Total Number of Steps Taken Each Day",
     xlab = "Total Steps per Day")
```

![](figure/steps-per-day-1.png)<!-- -->

``` r
mean_steps <- mean(total_steps_day$steps)
median_steps <- median(total_steps_day$steps)

mean_steps
```

```
## [1] 10766.19
```

``` r
median_steps
```

```
## [1] 10765
```

The mean total number of steps taken per day is **10766.19** and the median is **10765**.

## What is the average daily activity pattern?


``` r
avg_steps_interval <- aggregate(steps ~ interval, data = activity, FUN = mean, na.rm = TRUE)

plot(avg_steps_interval$interval, avg_steps_interval$steps,
     type = "l",
     col = "darkblue",
     lwd = 2,
     main = "Average Daily Activity Pattern",
     xlab = "5-minute Interval",
     ylab = "Average Number of Steps")
```

![](figure/daily-pattern-1.png)<!-- -->

``` r
max_interval <- avg_steps_interval$interval[which.max(avg_steps_interval$steps)]
max_interval
```

```
## [1] 835
```

The 5-minute interval that, on average, contains the maximum number of steps is **835**.

## Imputing missing values


``` r
# 1. Total number of missing values
total_na <- sum(is.na(activity$steps))
total_na
```

```
## [1] 2304
```

``` r
# 2. Strategy: fill missing values with the mean for that 5-minute interval
activity_imputed <- activity
interval_means <- setNames(avg_steps_interval$steps, avg_steps_interval$interval)
na_indices <- is.na(activity_imputed$steps)
activity_imputed$steps[na_indices] <- interval_means[as.character(activity_imputed$interval[na_indices])]

# 3. Histogram, mean, and median after imputation
total_steps_imputed <- aggregate(steps ~ date, data = activity_imputed, FUN = sum)

hist(total_steps_imputed$steps,
     breaks = 20,
     col = "seagreen",
     main = "Total Number of Steps per Day (Imputed Data)",
     xlab = "Total Steps per Day")
```

![](figure/impute-missing-1.png)<!-- -->

``` r
mean_imputed <- mean(total_steps_imputed$steps)
median_imputed <- median(total_steps_imputed$steps)

mean_imputed
```

```
## [1] 10766.19
```

``` r
median_imputed
```

```
## [1] 10766.19
```

There are **2304** missing values in the dataset. After imputing missing values using the mean for each 5-minute interval, the new mean is **10766.19** and the new median is **10766.19**. The mean remains unchanged, while the median shifts slightly to match the mean, and the frequency of days near the center of the distribution increases.

## Are there differences in activity patterns between weekdays and weekends?


``` r
# Using POSIXlt wday (0 = Sunday, 6 = Saturday) avoids language/locale issues
day_num <- as.POSIXlt(activity_imputed$date)$wday
activity_imputed$day_type <- factor(ifelse(day_num %in% c(0, 6), "weekend", "weekday"),
                                    levels = c("weekday", "weekend"))

avg_day_type <- aggregate(steps ~ interval + day_type, data = activity_imputed, FUN = mean)

library(lattice)
xyplot(steps ~ interval | day_type,
       data = avg_day_type,
       type = "l",
       layout = c(1, 2),
       xlab = "Interval",
       ylab = "Number of steps",
       main = "Average Steps per 5-Minute Interval: Weekdays vs. Weekends")
```

![](figure/weekday-weekend-1.png)<!-- -->

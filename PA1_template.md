# Daily Activity Patterns from Five-Minute Step Counts

*Reproducible worked example prepared with AI assistance for private study.*

This report summarizes an anonymous person's activity-monitor data for October and November 2012. It compares daily totals before and after filling in missing step counts and examines weekday and weekend activity profiles.


``` r
knitr::opts_chunk$set(echo = TRUE, fig.path = "figure/",
                      fig.width = 8, fig.height = 4.5, dpi = 120)
number <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")
minutes <- function(hhmm) (hhmm %/% 100) * 60 + hhmm %% 100
clock_ticks <- seq(0, 1440, by = 240)
clock_labels <- sprintf("%02d:00", clock_ticks / 60)
```

## Loading and preprocessing the data

Use the original `activity.csv` from the course repository when present. Otherwise, obtain the same file from the course archive. The interval field uses HHMM notation, which is converted to minutes since midnight for uniformly spaced time axes.


``` r
if (file.exists("activity.csv")) {
  activity <- read.csv("activity.csv")
} else {
  archive <- "activity.zip"
  if (!file.exists(archive)) {
    url <- paste0("https://d396qusza40orc.cloudfront.net/",
                  "repdata%2Fdata%2Factivity.zip")
    download.file(url, archive, mode = "wb")
  }
  connection <- unz(archive, "activity.csv", open = "rt")
  activity <- tryCatch(read.csv(connection), finally = close(connection))
}
activity$date <- as.Date(activity$date)
activity$minute <- minutes(activity$interval)
stopifnot(nrow(activity) == 17568L,
          !anyNA(activity[c("date", "interval", "minute")]),
          !anyDuplicated(activity[c("date", "interval")]))
```

## Mean total steps per day

Exclude missing step counts from the observed-data calculation. A day with no observed intervals is absent from the observed totals, so a missing day is not counted as a zero-step day.


``` r
observed <- subset(activity, !is.na(steps))
daily <- aggregate(steps ~ date, data = observed, FUN = sum)
observed_mean <- mean(daily$steps)
observed_median <- median(daily$steps)
```

Across 53 days with observations, the mean was **10,766.19 steps** and the median was **10,765.00 steps**. Both histograms use identical bins and axis limits to show how imputation changes the distribution.


``` r
bins <- seq(0, 25000, by = 2500)
hist(daily$steps, breaks = bins, include.lowest = TRUE,
     xlim = range(bins), ylim = c(0, 30),
     col = "#27758C", border = "white",
     main = "Observed daily step totals", xlab = "Steps per day",
     ylab = "Days")
```

![Distribution of observed daily step totals.](figure/observed-histogram-1.png)

## Average daily activity pattern


``` r
profile <- aggregate(steps ~ interval + minute, data = observed, FUN = mean)
profile <- profile[order(profile$minute), ]
peak <- profile[which.max(profile$steps), ]
peak_time <- sprintf("%02d:%02d", peak$minute %/% 60, peak$minute %% 60)
plot(profile$minute, profile$steps, type = "l", lwd = 2,
     col = "#27758C", xaxt = "n", xlim = range(clock_ticks),
     xlab = "Time of day", ylab = "Mean steps per five minutes",
     main = "Average observed activity")
axis(1, at = clock_ticks, labels = clock_labels)
points(peak$minute, peak$steps, pch = 19, col = "#B65235")
```

![Mean observed steps for each five-minute interval across days.](figure/activity-pattern-1.png)

The busiest five-minute interval began at **08:35** (interval 835), with **206.17 steps** on average.

## Imputing missing values

Replace each missing count with the mean observed at the same time of day. This retains the average daily pattern. The imputed data keep the same rows and all original step counts that were observed.


``` r
missing <- is.na(activity$steps)
missing_count <- sum(missing)
missing_days <- sum(tapply(missing, activity$date, all))
activity_complete <- activity
replacement <- profile$steps[match(activity$interval[missing], profile$interval)]
stopifnot(!anyNA(replacement))
activity_complete$steps[missing] <- replacement
stopifnot(!anyNA(activity_complete$steps),
          all(activity_complete$steps[!missing] == activity$steps[!missing]))

daily_complete <- aggregate(steps ~ date, data = activity_complete, FUN = sum)
complete_mean <- mean(daily_complete$steps)
complete_median <- median(daily_complete$steps)
```

The dataset has **2,304 missing counts** across **8 fully missing days**. After imputation, the mean is **10,766.19 steps** and the median is **10,766.19 steps** per day. The mean is unchanged because each fully missing day receives the sum of the interval means, which equals the mean observed daily total in this dataset. Adding days at this value shifts the median by **1.19 steps** and concentrates more days around the center of the histogram. This imputation assumes missing days would have followed a typical observed pattern.


``` r
hist(daily_complete$steps, breaks = bins, include.lowest = TRUE,
     xlim = range(bins), ylim = c(0, 30),
     col = "#B65235", border = "white",
     main = "Daily step totals after imputation", xlab = "Steps per day",
     ylab = "Days")
```

![Distribution of daily step totals after filling missing intervals.](figure/imputed-histogram-1.png)

## Weekday and weekend activity

Use the imputed data for both groups. Numeric weekday codes keep the classification independent of the computer's language settings. The two panels share a vertical scale to make the comparison direct.


``` r
weekday_number <- as.POSIXlt(activity_complete$date, tz = "UTC")$wday
activity_complete$day_type <- factor(
  ifelse(weekday_number %in% c(0, 6), "weekend", "weekday"),
  levels = c("weekday", "weekend")
)
by_day_type <- aggregate(steps ~ minute + day_type,
                         data = activity_complete, FUN = mean)
y_range <- c(0, max(by_day_type$steps) * 1.05)
saved_par <- par(mfrow = c(2, 1), mar = c(3, 5, 2.7, 1), oma = c(1, 0, 0, 0))
for (group in levels(by_day_type$day_type)) {
  panel <- by_day_type[by_day_type$day_type == group, ]
  panel <- panel[order(panel$minute), ]
  plot(panel$minute, panel$steps, type = "l", lwd = 2,
       col = if (group == "weekday") "#27758C" else "#B65235",
       xaxt = "n", xlim = range(clock_ticks), ylim = y_range,
       xlab = "", ylab = "Mean steps", main = tools::toTitleCase(group))
  axis(1, at = clock_ticks, labels = clock_labels)
}
mtext("Time of day", side = 1, outer = TRUE, line = 0)
```

![Mean steps per five-minute interval on weekdays and weekends.](figure/weekday-weekend-1.png)

``` r
par(saved_par)

peaks <- vapply(split(by_day_type, by_day_type$day_type), function(panel) {
  m <- panel$minute[which.max(panel$steps)]
  sprintf("%02d:%02d", m %/% 60, m %% 60)
}, character(1))
```

The largest weekday peak begins at **08:35**, while the largest weekend peak begins at **09:15**. The weekend profile shows more activity later in the day. These patterns describe the person in the dataset and may partly reflect the interval-mean imputation.

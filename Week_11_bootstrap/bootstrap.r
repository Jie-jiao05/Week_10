library(here)
library(dplyr)
library(boot)

finaldata <- read.csv(here("Data", "final_data.csv"))

# Slide 4: summary statistics by armed conflict ---------------------------

data2017 <- finaldata |>
  filter(year == 2017 & !is.na(maternal_mortality))

slide4_summary <- data2017 |>
  group_by(armed_conflict) |>
  summarise(
    n = n(),
    median.maternal_mortality = median(maternal_mortality, na.rm = TRUE),
    .groups = "drop"
  )

slide4_summary

obs.med.diff <-
  median(data2017[data2017$armed_conflict == 1, ]$maternal_mortality) -
  median(data2017[data2017$armed_conflict == 0, ]$maternal_mortality)

obs.med.diff

################
maternal_mortality.arm1 <- finaldata |>
  dplyr::filter(year == 2017 & !is.na(maternal_mortality) & armed_conflict == 1) |>
  dplyr::select(iso, maternal_mortality)
maternal_mortality.arm0 <- finaldata |>
  dplyr::filter(year == 2017 & !is.na(maternal_mortality) & armed_conflict == 0) |>
  dplyr::select(iso, maternal_mortality)

set.seed(2024)
B <- 1000
med.diff <- rep(NA, B)
for(b in 1:B){
  resamp.arm1 <- maternal_mortality.arm1[sample(nrow(maternal_mortality.arm1), size = nrow(maternal_mortality.arm1), replace = TRUE),]
  resamp.arm0 <- maternal_mortality.arm0[sample(nrow(maternal_mortality.arm0), size = nrow(maternal_mortality.arm0), replace = TRUE),]
  med.diff[b] <- median(resamp.arm1$maternal_mortality) - median(resamp.arm0$maternal_mortality)
}
head(resamp.arm1, 12)

hist(med.diff, main = "Distribution of bootstrap statistic")

library(boot)

get_median_diff <- function(data, indices) {
  sample_data <- data[indices, ]
  group_meds <- tapply(sample_data$maternal_mortality, sample_data$armed_conflict, FUN = median)
  meddiff <- group_meds[2] - group_meds[1]
  return(meddiff)
}

bootout <- boot(data2017, statistic = get_median_diff, strata = data2017$armed_conflict, R = 1000)

names(bootout)

bootout$t0

head(bootout$t)

sd(bootout$t)

quantile(bootout$t, probs = c(0.025, 0.975))

2 * bootout$t0 - quantile(bootout$t, probs = 0.975)

2 * bootout$t0 - quantile(bootout$t, probs = 0.025)

boot.ci(boot.out = bootout, conf = 0.95, type = c("basic", "perc", "bca"))

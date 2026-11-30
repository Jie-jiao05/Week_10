# Run from the Week 10 project or its Week_11_bootstrap folder.
library(boot)
finaldata <- read.csv(here::here("Data", "final_data.csv"))
countries <- subset(finaldata, year == 2017 & armed_conflict %in% c(0, 1))
stopifnot(!anyDuplicated(countries$iso))

# Slide 4 reports maternal deaths per 100,000 live births.
maternal <- subset(countries, !is.na(maternal_mortality))
groups <- split(maternal$maternal_mortality, maternal$armed_conflict)
slide4 <- data.frame(armed_conflict = as.integer(names(groups)),
                     n = unname(lengths(groups)),
                     median_maternal = unname(vapply(groups, median, numeric(1))))
maternal_difference <- median(groups[["1"]]) - median(groups[["0"]])
stopifnot(identical(slide4$armed_conflict, 0:1),
          identical(slide4$n, c(134L, 49L)),
          identical(slide4$median_maternal, c(37.5, 164)),
          maternal_difference == 126.5)
print(slide4, row.names = FALSE)
cat("Slide 4 verified. Maternal median difference =", maternal_difference, "\n\n")

# Child mortality rates are deaths per 1,000 live births.
median_difference <- function(data, indices) {
  draw <- data[indices, ]
  median(draw$rate[draw$armed_conflict == 1]) -
    median(draw$rate[draw$armed_conflict == 0])
}

bootstrap_outcome <- function(outcome) {
  # Each outcome uses all countries with an observed rate for that outcome.
  data <- na.omit(data.frame(rate = countries[[outcome]],
                             armed_conflict = countries$armed_conflict))
  fit <- boot(data, median_difference, R = 1000, strata = data$armed_conflict)
  ci <- boot.ci(fit, conf = 0.95, type = c("perc", "basic", "bca"))
  data.frame(outcome = outcome,
             median_conflict = median(data$rate[data$armed_conflict == 1]),
             median_no_conflict = median(data$rate[data$armed_conflict == 0]),
             difference = fit$t0,
             percentile_low = ci$percent[4], percentile_high = ci$percent[5],
             basic_low = ci$basic[4], basic_high = ci$basic[5],
             bca_low = ci$bca[4], bca_high = ci$bca[5])
}

set.seed(2024)
outcomes <- c("infant_mortality", "under5_mortality", "neonatal_mortality")
results <- do.call(rbind, lapply(outcomes, bootstrap_outcome))
print(results, row.names = FALSE, digits = 6)

# Export both results as a single table for sharing.
save_results_png <- function(results, slide4, maternal_difference) {
  path <- here::here("Week_11_bootstrap", "mortality_bootstrap_2017.png")
  png(path, width = 2200, height = 950, res = 160, bg = "white")
  on.exit(dev.off())
  draw_text <- function(text, x, y, size, bold = FALSE, align = "left") {
    grid::grid.text(text, x, y, just = align,
                    gp = grid::gpar(fontsize = size, col = "#173649",
                                    fontface = if (bold) "bold" else "plain"))
  }
  draw_text("Mortality by armed conflict, 2017", .04, .92, 26, TRUE)
  draw_text("Slide 4   |   Maternal deaths per 100,000 live births", .04, .79, 16, TRUE)
  draw_text(sprintf("No conflict: %.1f (%d countries)     Conflict: %.1f (%d countries)     Difference in medians: %.1f",
                    slide4$median_maternal[1], slide4$n[1], slide4$median_maternal[2],
                    slide4$n[2], maternal_difference), .04, .71, 14)
  draw_text("Child deaths per 1,000 live births", .04, .57, 16, TRUE)
  draw_text("95% bootstrap intervals for the median difference", .745, .57, 13, TRUE, "centre")
  interval <- function(low, high) sprintf("%.2f-%.2f", low, high)
  cells <- cbind(c("Infant", "Under-5", "Neonatal"),
                 sprintf("%.2f", results$median_conflict),
                 sprintf("%.2f", results$median_no_conflict),
                 sprintf("%.2f", results$difference),
                 interval(results$percentile_low, results$percentile_high),
                 interval(results$basic_low, results$basic_high),
                 interval(results$bca_low, results$bca_high))
  headers <- c("Outcome", "Conflict median", "No-conflict median", "Difference",
               "Percentile", "Basic", "BCa")
  x <- c(.04, .20, .365, .505, .635, .785, .925)
  grid::grid.rect(.5, .47, .95, .08, gp = grid::gpar(fill = "#e4eff2", col = NA))
  for (j in seq_along(headers)) {
    align <- if (j == 1) "left" else "centre"
    draw_text(headers[j], x[j], .47, 12, TRUE, align)
    for (i in seq_len(nrow(cells))) {
      draw_text(cells[i, j], x[j], .47 - i * .085, 13, align = align)
    }
  }
  draw_text("Differences are conflict minus no conflict. Each interval uses 1,000 country resamples within conflict groups.",
            .04, .08, 12)
  invisible(path)
}
save_results_png(results, slide4, maternal_difference)

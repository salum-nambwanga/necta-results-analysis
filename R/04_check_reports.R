# Compares figures printed in the four original reports with the recomputed ones.
printed <- read.csv("data/reported_figures.csv")
results <- read.csv("output/summary.csv")

key <- c("exam", "year", "area", "sex", "measure")
check <- merge(printed, results, by = key, all.x = TRUE)
stopifnot(nrow(check) == nrow(printed), !anyNA(check$value))

# Equal if the difference is no more than half of the last printed decimal
check$match <- abs(check$reported - check$value) <= 0.5 * 10^-check$decimals + 1e-6
write.csv(check[order(check$report, check$year, check$area, check$sex), ],
          "output/check.csv", row.names = FALSE)

print(table(report = check$report, match = check$match))
if (any(!check$match)) print(check[!check$match, ], row.names = FALSE)

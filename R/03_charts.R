# Draws the charts from output/summary.csv
results <- read.csv("output/summary.csv")
blue <- "#257de0"; light <- "#9dc8f7"; orange <- "#f47230"; grey <- "grey45"

get <- function(measure, area = "Kimadoi", sex = "All", exam = "FTNA", years = 2022:2026) {
  d <- results[results$measure == measure & results$area == area &
                 results$sex == sex & results$exam == exam, ]
  d$value[match(years, d$year)]
}
open_png <- function(file, width = 1600, height = 1000) {
  png(file.path("output", file), width = width, height = height, res = 200)
  par(las = 1, family = "sans", col.axis = grey, cex.main = 1.05)
}
labelled_bars <- function(values, names, title, col, digits = 1) {
  at <- barplot(values, names.arg = names, col = col, border = NA, axes = FALSE,
                ylim = c(0, max(values) * 1.18), main = title, space = 0.5)
  text(at, values, formatC(values, format = "f", digits = digits), pos = 3, cex = 0.85, xpd = NA)
}
years <- 2022:2026
highlight <- function(v) ifelse(v == max(v), blue, light)

# 1. Five-year trend
open_png("kimadoi_trend.png", height = 1900)
par(mfrow = c(3, 1), mar = c(2.5, 3, 3, 1), cex = 0.85)
labelled_bars(get("pass_pct"), years, "Pass rate, Division I to IV (%)", highlight(get("pass_pct")))
labelled_bars(get("div1_3_pct"), years, "Division I to III (%)", highlight(get("div1_3_pct")))
gpa <- get("gpa")
plot(years, gpa, type = "b", pch = 19, lwd = 2, col = blue, ylim = rev(range(gpa) + c(-0.08, 0.05)),
     axes = FALSE, xlab = "", ylab = "", main = "School GPA (lower is better, so up is better)")
axis(1, years, lwd = 0); text(years, gpa, sprintf("%.4f", gpa), pos = 3, cex = 0.85, xpd = NA)
invisible(dev.off())

# 2. Girls and boys
open_png("kimadoi_by_sex.png")
par(mar = c(3, 4, 4.5, 1))
girls <- get("div1_3_pct", sex = "Girls"); boys <- get("div1_3_pct", sex = "Boys")
plot(years, girls, type = "n", ylim = c(0, 55), axes = FALSE, xlab = "", ylab = "",
     main = "Division I to III at Kimadoi (%)")
abline(h = seq(0, 50, 10), col = "grey92"); axis(1, years, lwd = 0); axis(2, lwd = 0)
lines(years, girls, type = "b", pch = 19, lwd = 2, col = orange)
lines(years, boys, type = "b", pch = 17, lwd = 2, col = blue)
text(years, girls, sprintf("%.1f", girls), pos = ifelse(girls > boys, 3, 1), cex = 0.8)
text(years, boys, sprintf("%.1f", boys), pos = ifelse(boys > girls, 3, 1), cex = 0.8)
legend("top", c("Girls", "Boys"), col = c(orange, blue), pch = c(19, 17), lwd = 2,
       horiz = TRUE, bty = "n", inset = c(0, -0.1), xpd = NA)
invisible(dev.off())

# 3. Mathematics and science
open_png("kimadoi_science.png", height = 1200)
par(mfrow = c(2, 2), mar = c(2.5, 1.5, 3, 1))
for (s in c("Mathematics", "Physics", "Chemistry", "Biology")) {
  v <- get(paste0("subject_pass_pct: ", s))
  at <- barplot(v, names.arg = years, col = highlight(v), border = NA, axes = FALSE,
                ylim = c(0, 58), main = paste(s, "(% passed)"), space = 0.5)
  text(at, v, sprintf("%.1f", v), pos = 3, cex = 0.8)
}
invisible(dev.off())

# 4. Schools in Itigi DC, 2026
open_png("district_2026.png", height = 1300)
par(mar = c(1.5, 9, 3, 3))
d <- subset(results, exam == "FTNA" & year == 2026 & sex == "All" & measure == "div1_3_pct" &
              !grepl("^Itigi DC", area))
d <- d[order(d$value), ]
at <- barplot(d$value, horiz = TRUE, names.arg = d$area, border = NA, axes = FALSE, cex.names = 0.85,
              col = ifelse(d$area == "Kimadoi", blue, light), xlim = c(0, 105),
              main = "FTNA 2026: Division I to III by school (%)")
district <- get("div1_3_pct", "Itigi DC", years = 2026)
segments(district, 0, district, max(at) + 0.8, lty = 2, col = grey)
label <- sprintf("%.1f", d$value)                           # white boxes keep labels clear of the line
rect(d$value + 0.8, at - 0.4, d$value + 1.8 + strwidth(label, cex = 0.8), at + 0.4, col = "white", border = NA)
text(d$value, at, label, pos = 4, cex = 0.8, xpd = NA)
text(district, 0.2, sprintf("Itigi DC %.1f", district), pos = 4, cex = 0.75, col = grey)
invisible(dev.off())

# 5. School GPA, 2025 and 2026
open_png("district_gpa_change.png", height = 1300)
par(mar = c(4, 9, 4.5, 1))
g <- subset(results, measure == "gpa" & exam == "FTNA" & year >= 2025 & area != "Itigi DC")
g <- merge(g[g$year == 2025, c("area", "value")], g[g$year == 2026, c("area", "value")], by = "area")
names(g) <- c("school", "y2025", "y2026")
g <- g[order(g$y2025 - g$y2026), ]
rows <- seq_len(nrow(g))
plot(range(g[-1]), range(rows), type = "n", xlim = rev(range(g[-1])), axes = FALSE, ylab = "",
     xlab = "GPA (further right is better)", main = "School GPA, FTNA 2025 and 2026")
axis(1, lwd = 0); axis(2, rows, g$school, lwd = 0, cex.axis = 0.85)
segments(g$y2025, rows, g$y2026, rows, col = "grey80", lwd = 2)
points(g$y2025, rows, pch = 17, col = orange); points(g$y2026, rows, pch = 19, col = blue)
legend("top", c("2025", "2026"), col = c(orange, blue), pch = c(17, 19), horiz = TRUE,
       bty = "n", inset = c(0, -0.09), xpd = NA)
invisible(dev.off())

# 6. Form Two to Form Four
open_png("cohorts.png")
par(mfrow = c(1, 2), mar = c(3, 1.5, 6, 1), cex.main = 0.95)
pair <- function(m, title, col, key) {
  at <- barplot(m, beside = TRUE, col = col, border = NA, axes = FALSE, main = title,
                ylim = c(0, max(m) * 1.15), names.arg = c("2022 to 2024", "2023 to 2025"))
  text(at, m, round(m), pos = 3, cex = 0.8)
  legend("top", key, fill = col, border = NA, horiz = TRUE, bty = "n", inset = c(0, -0.12), xpd = NA, cex = 0.85)
}
pair(rbind(get("sat", years = 2022:2023), get("sat", exam = "CSEE", years = 2024:2025)),
     "Candidates who sat\n", c(light, blue), c("Form Two", "Form Four"))
pair(rbind(get("csee_sat_per_100_passed", sex = "Girls", years = 2022:2023),
           get("csee_sat_per_100_passed", sex = "Boys", years = 2022:2023)),
     "Form Four candidates per 100\nwho passed Form Two\n", c(orange, blue), c("Girls", "Boys"))
invisible(dev.off())
cat("Charts saved in output/\n")

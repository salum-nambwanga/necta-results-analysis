# Computes every percentage and GPA from the NECTA counts. One row per measure.
schools  <- read.csv("data/schools.csv")
by_sex   <- read.csv("data/divisions_by_sex.csv")
subjects <- read.csv("data/subjects.csv")
subj_sex <- read.csv("data/kimadoi_subjects_by_sex.csv")

# Basic data checks: divisions add up to candidates who sat, and both sexes add up to the school
divisions <- c("div1", "div2", "div3", "div4", "div0")
stopifnot(!anyNA(schools), !anyDuplicated(schools[c("exam", "year", "centre")]))
stopifnot(rowSums(schools[divisions]) == schools$sat)
stopifnot(schools$registered - schools$absent == schools$sat)
stopifnot(subjects$passed <= subjects$sat)
both <- aggregate(cbind(div1, div2, div3, div4, div0) ~ exam + year + centre, by_sex, sum)
both <- merge(both, schools, by = c("exam", "year", "centre"), suffixes = c("", "_school"))
stopifnot(both[divisions] == both[paste0(divisions, "_school")])

# NECTA counts Division I as 1 point and Division 0 as 5, so a lower GPA is better
division_gpa <- function(d) sum(colSums(d[divisions]) * 1:5) / sum(d$sat)
subject_gpa  <- function(s) sum(s$gpa * s$sat) / sum(s$sat)

rows <- list()
record <- function(exam, year, area, sex, measure, value) {
  rows[[length(rows) + 1]] <<- data.frame(exam, year, area, sex, measure, value = as.numeric(value))
}

record_divisions <- function(exam, year, area, sex, d) {
  sat <- sum(d[divisions])
  for (v in divisions) {
    record(exam, year, area, sex, v, sum(d[[v]]))
    record(exam, year, area, sex, paste0(v, "_pct"), 100 * sum(d[[v]]) / sat)
  }
  top <- sum(d[c("div1", "div2", "div3")])
  record(exam, year, area, sex, "sat", sat)
  record(exam, year, area, sex, "div1_3", top)
  record(exam, year, area, sex, "div1_3_pct", 100 * top / sat)
  record(exam, year, area, sex, "pass_pct", 100 * (sat - sum(d$div0)) / sat)
}

record_area <- function(exam, year, area, d, s, x) {
  record_divisions(exam, year, area, "All", d)
  record(exam, year, area, "All", "registered", sum(d$registered))
  record(exam, year, area, "All", "absent", sum(d$absent))
  record(exam, year, area, "All", "absent_pct", 100 * sum(d$absent) / sum(d$registered))
  if (nrow(d) == 1) {
    record(exam, year, area, "All", "gpa", d$gpa)            # published by NECTA
  } else {                                                   # NECTA's rule applied to the district
    record(exam, year, area, "All", "division_gpa", division_gpa(d))
    record(exam, year, area, "All", "subject_gpa", subject_gpa(s))
    record(exam, year, area, "All", "gpa", (division_gpa(d) + subject_gpa(s)) / 2)
  }
  for (sex in unique(x$sex)) record_divisions(exam, year, area, sex, x[x$sex == sex, ])
  for (name in unique(s$subject)) {
    k <- s[s$subject == name, ]
    record(exam, year, area, "All", paste0("subject_sat: ", name), sum(k$sat))
    record(exam, year, area, "All", paste0("subject_pass_pct: ", name), 100 * sum(k$passed) / sum(k$sat))
  }
}

groups <- unique(schools[c("exam", "year")])
for (i in seq_len(nrow(groups))) {
  e <- groups$exam[i]; y <- groups$year[i]
  pick <- function(d) d[d$exam == e & d$year == y, ]
  d <- pick(schools); s <- pick(subjects); x <- pick(by_sex)
  for (name in d$school)
    record_area(e, y, name, d[d$school == name, ], s[s$school == name, ], x[x$school == name, ])
  if (nrow(d) == 1) next                                     # Kimadoi only: no district figures
  record_area(e, y, "Itigi DC", d, s, x)
  no_mn <- d[d$school != "Margareta Naseau", ]
  record_divisions(e, y, "Itigi DC without Margareta Naseau", "All", no_mn)
  record(e, y, "Margareta Naseau", "All", "share_of_district_div1_pct",
         100 * d$div1[d$school == "Margareta Naseau"] / sum(d$div1))
  record(e, y, "Kimadoi", "All", "rank_gpa", rank(d$gpa)[d$school == "Kimadoi"])
  top <- (d$div1 + d$div2 + d$div3) / d$sat
  record(e, y, "Kimadoi", "All", "rank_div1_3", rank(-top)[d$school == "Kimadoi"])
}

for (i in seq_len(nrow(subj_sex))) with(subj_sex[i, ],
  record(exam, year, school, sex, paste0("subject_pass_pct: ", subject), 100 * passed / sat))

# Seven subjects that every Kimadoi candidate took in all five years
core <- c("Kiswahili", "English", "Geography", "Mathematics", "Physics", "Chemistry", "Biology")
for (y in 2022:2026) {
  k <- subset(subjects, exam == "FTNA" & year == y & school == "Kimadoi" & subject %in% core)
  stopifnot(nrow(k) == 7)
  record("FTNA", y, "Kimadoi", "All", "core7_gpa", mean(k$gpa))
}

# Form Two (FTNA) to Form Four (CSEE) two years later.
# Totals are compared; individual students are not tracked.
for (y in 2022:2023) for (group in c("Girls", "Boys")) {
  two  <- subset(by_sex, exam == "FTNA" & year == y & school == "Kimadoi" & sex == group)
  four <- subset(by_sex, exam == "CSEE" & year == y + 2 & school == "Kimadoi" & sex == group)
  passed <- sum(two[c("div1", "div2", "div3", "div4")])
  record("FTNA", y, "Kimadoi", group, "passed", passed)
  record("FTNA", y, "Kimadoi", group, "csee_sat_per_100_passed", 100 * sum(four[divisions]) / passed)
}

summary_table <- do.call(rbind, rows)
stopifnot(!anyDuplicated(summary_table[1:5]))
summary_table$value <- round(summary_table$value, 6)
write.csv(summary_table, "output/summary.csv", row.names = FALSE)

kimadoi <- subset(summary_table, exam == "FTNA" & area == "Kimadoi" & sex == "All" &
                    measure %in% c("sat", "pass_pct", "div1_3_pct", "gpa", "core7_gpa"))
trend <- reshape(kimadoi[c("year", "measure", "value")], idvar = "year", timevar = "measure", direction = "wide")
names(trend) <- sub("value.", "", names(trend), fixed = TRUE)
trend <- trend[order(trend$year), c("year", "sat", "pass_pct", "div1_3_pct", "gpa", "core7_gpa")]
trend[3:4] <- round(trend[3:4], 1); trend$core7_gpa <- round(trend$core7_gpa, 4)
print(trend, row.names = FALSE)
write.csv(trend, "output/kimadoi_trend.csv", row.names = FALSE)

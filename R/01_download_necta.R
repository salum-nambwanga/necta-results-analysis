# Downloads public NECTA results pages and saves school-level totals only.
# Exam numbers and PReM numbers are read in memory and are never written to disk.
#
#   Rscript R/01_download_necta.R              download from the NECTA websites
#   Rscript R/01_download_necta.R html_folder  use pages already saved
options(timeout = 120)
folder <- commandArgs(trailingOnly = TRUE)

schools <- c(S1032 = "Itigi", S1096 = "Mitundu", S2192 = "Kimadoi", S2795 = "Rungwa",
             S2796 = "Sanjaranda", S2797 = "Ipamuda", S2798 = "Idodyandole",
             S2799 = "Kamenyanga", S4865 = "Handu", S5072 = "Mgandu", S5073 = "Kalekwa",
             S5371 = "Margareta Naseau", S7011 = "Mwamagembe", S7012 = "Kitaraka",
             S7158 = "Itigi Majengo", S7593 = "Kalangali")

# Subject codes, and the short names NECTA uses in each candidate's list of grades.
# Mathematics is 041 (B/MATH) up to 2025 and 043 (MATH) in FTNA 2026.
subjects <- data.frame(
  code  = c("011", "012", "013", "015", "021", "022", "031", "032", "033", "041", "043", "060", "065"),
  name  = c("Civics", "History", "Geography", "Islamic Knowledge", "Kiswahili", "English",
            "Physics", "Chemistry", "Biology", "Mathematics", "Mathematics",
            "History of Tanzania and Ethics", "Business Studies"),
  short = c("CIV", "HIST", "GEO", "E/D/KIISLAMU", "KISW", "ENGL", "PHY", "CHEM", "BIO",
            "B/MATH", "MATH", "HIST TZ", "B/STUDIES"))

pages <- rbind(
  expand.grid(exam = "FTNA", year = 2025:2026, centre = names(schools), stringsAsFactors = FALSE),
  data.frame(exam = "FTNA", year = 2022:2024, centre = "S2192"),
  data.frame(exam = "CSEE", year = 2024:2025, centre = "S2192"))
# NECTA has no FTNA 2025 page for Kalangali (error 404)
pages <- subset(pages, !(exam == "FTNA" & year == 2025 & centre == "S7593"))
pages <- pages[order(pages$exam, pages$year, pages$centre), ]

read_page <- function(exam, year, centre) {
  if (length(folder)) {
    file <- file.path(folder[1], sprintf("%s%d_%s.htm", tolower(substr(exam, 1, 1)), year, centre))
  } else {
    server <- if (exam == "FTNA" && year == 2026) "matokeo" else "onlinesys"
    id     <- if (exam == "CSEE") tolower(centre) else centre
    file   <- tempfile(fileext = ".htm")
    on.exit(unlink(file))
    download.file(sprintf("https://%s.necta.go.tz/results/%d/%s/results/%s.htm",
                          server, year, tolower(exam), id), file, quiet = TRUE, mode = "wb")
  }
  text <- paste(readLines(file, warn = FALSE, encoding = "latin1"), collapse = " ")
  iconv(text, "latin1", "ASCII", sub = " ")
}

# Turn a page into a list of table rows, each a character vector of cells
page_rows <- function(text) {
  text <- gsub("</t[dh]>", "\001", text, ignore.case = TRUE)
  text <- gsub("</tr>", "\002", text, ignore.case = TRUE)
  text <- gsub("<[^>]+>|-->", "", text)
  text <- gsub("&nbsp;", " ", gsub("&amp;", "&", text))
  rows <- strsplit(text, "\002")[[1]]
  lapply(strsplit(rows, "\001"), function(cells) trimws(gsub("[[:space:]]+", " ", cells)))
}
is_number <- function(x) grepl("^[0-9]+$", x)

school_rows <- sex_rows <- subject_rows <- grade_rows <- list()
add <- function(rows, new) c(rows, list(new))

for (i in seq_len(nrow(pages))) {
  id <- data.frame(pages[i, ], school = schools[[pages$centre[i]]], row.names = NULL)
  gpa <- NA; totals_next <- FALSE; found <- FALSE
  for (cells in page_rows(read_page(id$exam, id$year, id$centre))) {
    cells <- cells[seq_len(max(which(cells != ""), 0))]      # drop empty cells at the end
    n <- length(cells)
    if (n == 0) next
    if (n == 6 && cells[1] %in% c("F", "M") && all(is_number(cells[-1]))) {
      v <- as.integer(cells[-1])
      sex_rows <- add(sex_rows, data.frame(id, sex = if (cells[1] == "F") "Girls" else "Boys",
        div1 = v[1], div2 = v[2], div3 = v[3], div4 = v[4], div0 = v[5]))
    } else if (cells[1] == "EXAMINATION CENTRE GPA") {
      gpa <- as.numeric(sub("^([0-9.]+).*", "\\1", cells[2]))
    } else if (cells[1] == "REGIST") {
      totals_next <- TRUE
    } else if (totals_next && n == 11 && all(is_number(cells))) {
      v <- as.integer(cells)   # registered, absent, sat, withheld, no-CA, clean, divisions
      school_rows <- add(school_rows, data.frame(id, registered = v[1], absent = v[2], sat = v[3],
        div1 = v[7], div2 = v[8], div3 = v[9], div4 = v[10], div0 = v[11], gpa = gpa))
      totals_next <- FALSE; found <- TRUE
    } else if (n == 10 && grepl("^[0-9]{3}$", cells[1])) {
      k <- match(cells[1], subjects$code)                    # other subjects keep NECTA's name
      name <- if (is.na(k)) tools::toTitleCase(tolower(cells[2])) else subjects$name[k]
      subject_rows <- add(subject_rows, data.frame(id, code = cells[1], subject = name,
        registered = as.integer(cells[3]), sat = as.integer(cells[7]),
        passed = as.integer(cells[8]), gpa = as.numeric(cells[9])))
    } else if (id$centre == "S2192" && grepl("^S2192/[0-9]{4}$", cells[1])) {
      # Grades look like  GEO-'B' KISW-'C'  (FTNA) or  GEO - 'B'  (CSEE)
      hits  <- regmatches(cells[n], gregexpr("[A-Z/ ]+ ?- ?'[A-Z]'", cells[n]))[[1]]
      if (!length(hits)) next
      grade <- sub(".*'([A-Z])'$", "\\1", hits)
      short <- trimws(sub(" ?- ?'.*", "", hits))
      sat   <- grade %in% c("A", "B", "C", "D", "F")         # X means did not sit
      if (any(sat)) grade_rows <- add(grade_rows, data.frame(exam = id$exam, year = id$year,
        school = id$school, sex = if (cells[n - 3] == "F") "Girls" else "Boys",
        subject = subjects$name[match(short[sat], subjects$short)], passed = grade[sat] != "F"))
    }
  }
  if (!found || is.na(gpa)) stop("Page could not be read: ", paste(unlist(id), collapse = " "))
}

save_csv <- function(d, file) write.csv(d, file.path("data", file), row.names = FALSE)
save_csv(do.call(rbind, school_rows), "schools.csv")
save_csv(do.call(rbind, sex_rows), "divisions_by_sex.csv")
save_csv(do.call(rbind, subject_rows), "subjects.csv")

grades <- do.call(rbind, grade_rows)
by_sex <- aggregate(passed ~ exam + year + school + subject + sex, grades,
                    function(x) c(length(x), sum(x)))
by_sex <- data.frame(by_sex[1:5], sat = by_sex$passed[, 1], passed = by_sex$passed[, 2])
save_csv(by_sex, "kimadoi_subjects_by_sex.csv")
cat(nrow(pages), "pages read\n")

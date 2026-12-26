# NECTA results analysis: Kimadoi Secondary School and Itigi DC

**Status: complete for FTNA 2022 to 2026 and CSEE 2024 to 2025. Uses real, published school-level results. This is not an official NECTA report.**

## Question
How have Form Two (FTNA) results at Kimadoi changed since 2022, how does the school compare with others in Itigi District Council, and how many students go on to sit the Form Four exam (CSEE)?

## Data
NECTA's public results pages, read by `R/01_download_necta.R`:
- FTNA 2025 and 2026 for the schools of Itigi DC (15 in 2025, because NECTA has no page for Kalangali that year, and 16 in 2026)
- FTNA 2022 to 2026 and CSEE 2024 to 2025 for Kimadoi (centre S2192)

Only school-level totals are saved. No exam numbers or student records are in this repository.

## Method
- Percentages are of candidates who sat the exam, not of those registered.
- A school's GPA is the one NECTA publishes. **A lower GPA is better.**
- The district GPA applies NECTA's rule to all schools together: the average of the division GPA and the subject GPA.
- Form Two is compared with Form Four two years later using totals. Individual students are not tracked.
- `R/04_check_reports.R` compares 501 figures printed in the four original reports with the recomputed values. All 501 match.

## Results

| Kimadoi, FTNA | 2022 | 2023 | 2024 | 2025 | 2026 |
|---|---|---|---|---|---|
| Candidates who sat | 206 | 238 | 213 | 177 | 185 |
| Passed, Division I to IV (%) | 88.8 | 78.6 | 90.1 | 88.7 | 94.6 |
| Division I to III (%) | 24.8 | 18.9 | 26.8 | 33.3 | 37.8 |
| School GPA | 3.9727 | 4.1157 | 3.9148 | 3.8745 | 3.7761 |
| Mean GPA, seven core subjects | 4.1997 | 4.2967 | 4.1790 | 4.2123 | 4.2399 |

- **Best overall result in 2026, but not in the core subjects.** On the seven subjects taken in all five years, 2026 ranks fourth.
- **Science fell in 2026.** Chemistry passes dropped from 29.4% to 8.7%, and Physics from 24.3% to 12.0%.
- **Girls moved ahead of boys.** Division I to III rose from 24.3% to 42.6% for girls and fell from 45.9% to 31.2% for boys between 2025 and 2026.
- **District, 2026:** Kimadoi's 37.8% in Division I to III is close to the district's 38.2%. It ranks 6th of 16 on this measure and 9th on GPA.
- **Fewer boys reach Form Four.** For every 100 boys who passed Form Two, 71 to 72 sat the CSEE at Kimadoi two years later, against 88 to 90 girls.

![Kimadoi trend](output/kimadoi_trend.png)
![Girls and boys](output/kimadoi_by_sex.png)

**How to read this:** the subjects changed in 2026. Civics was dropped, and History of Tanzania and Ethics and Business Studies were added, so part of the overall gain may come from the change of subjects. Each year is a different group of students, so differences between years do not show their cause. Students who did not sit the CSEE at Kimadoi may have transferred or repeated a year. They are not all dropouts.

## Run it
From the project folder:

    Rscript R/01_download_necta.R
    Rscript R/02_summarise.R
    Rscript R/03_charts.R
    Rscript R/04_check_reports.R

Base R only, no packages needed. The first script needs internet. The others use the files in `data/`.

## Files
- `data/`: counts from NECTA, and `reported_figures.csv` with the figures printed in the reports
- `output/`: charts, `summary.csv` with every measure, and `check.csv`
- `reports/`: the four original reports (Swahili, PDF)

The original reports are dated 25 December 2026. The R code was written afterwards to reproduce and check them.

Reports: Salum M. Nambwanga. Data source: National Examinations Council of Tanzania (NECTA).

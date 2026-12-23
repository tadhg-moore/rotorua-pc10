# Data for the interactive figures in report-volume-1.qmd (website/www/report/report.js).
# Run from the repository root after the loads or dose records change:
#   Rscript website/scripts/build_report_data.R
# Output: website/www/report/report-data.js (committed: small, and the site build does not make it)
rd <- function(n) {
  f <- file.path("_targets", "objects", n)
  tryCatch(readRDS(f), error = function(e) qs2::qs_read(f))
}

# Annual external loads (PC10 2026 loads, before in-stream alum removal), t/yr by hydrological year
chk <- as.data.frame(rd("pc10_compare")$chk)
get <- function(storm, bound, v) {
  d <- chk[chk$alum == "noalum" & chk$storm == storm & chk$bound == bound, ]
  round(d[[v]][order(d$hy)], 1)
}
hy <- sort(unique(chk$hy))
loads <- lapply(c(tn = "tn", tp = "tp"), function(v) list(
  central = get("nostorm", "central", v), lower = get("nostorm", "lower", v),
  upper = get("nostorm", "upper", v), storm = get("storm", "central", v)))
stopifnot(all(lengths(unlist(loads, recursive = FALSE)) == length(hy)))

# Daily alum dose, monthly means (1000 L alum/day), as in scripts/nzfss/make_dosing_fig.R
d <- as.data.frame(rd("alum_dosing"))
m <- format(d$Date, "%Y-%m")
mon <- function(x) round(as.numeric(tapply(x, m, mean, na.rm = TRUE)) / 1000, 3)
dose <- list(month = sort(unique(m)), utuhina = mon(d$utuhina_alum_l_per_day),
             puarenga = mon(d$puarenga_alum_l_per_day))

js <- jsonlite::toJSON(list(loads = c(list(hy = hy), loads), dose = dose),
                       auto_unbox = TRUE, na = "null", digits = 4)
writeLines(paste0("// Made by scripts/build_report_data.R; do not edit\nwindow.REPORT_DATA = ", js, ";"),
           file.path("website", "www", "report", "report-data.js"), useBytes = TRUE)

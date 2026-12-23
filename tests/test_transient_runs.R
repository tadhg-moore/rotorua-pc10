# Tests for R/transient_runs.R with a folder standing in for OneDrive. Run from the repo root: Rscript --vanilla tests/test_transient_runs.R
source("R/sync_aeme_onedrive.R"); source("R/transient_runs.R"); .fails <- 0L
test <- function(d, code) { r <- tryCatch({ code; NULL }, error = conditionMessage); cat(if (is.null(r)) "PASS" else "FAIL", "-", d, r, "\n"); if (!is.null(r)) .fails <<- .fails + 1L }
expect_error <- function(code, p) { m <- tryCatch({ code; "" }, error = conditionMessage); if (!grepl(p, m)) stop("expected '", p, "', got '", m, "'") }
R <- tempfile("od_"); dir.create(R); ups <- character()
od <- list(get_item = function(p) { q <- file.path(R, p); if (!file.exists(q)) stop("Not Found (HTTP 404)"); list(properties = list(folder = list()), list_items = function(info) { f <- list.files(q); data.frame(name = f, isdir = dir.exists(file.path(q, f)), size = file.size(file.path(q, f))) }) },
  upload_file = function(src, dest) { ups <<- c(ups, basename(dest)); d <- file.path(R, dest); dir.create(dirname(d), recursive = TRUE, showWarnings = FALSE); stopifnot(file.copy(src, d, overwrite = TRUE)) },
  download_file = function(src, dest, overwrite) stopifnot(file.copy(file.path(R, src), dest, overwrite = overwrite)))
D <- file.path(tempfile("set_"), "x"); dir.create(D, recursive = TRUE); w <- tempfile(); dir.create(w)
g <- gzfile(file.path(w, "daily_ens01_control_D1.csv.gz"), "w"); write.csv(data.frame(Date = "2030-01-01", tp = 20.5), g, row.names = FALSE); close(g)
o <- setwd(w); utils::tar(file.path(D, "daily_ens01.tar"), files = ".", tar = "internal"); file.rename("daily_ens01_control_D1.csv.gz", "daily_ens02_control_D2.csv.gz")
utils::tar(file.path(D, "daily_ens02_D2.tar"), files = ".", tar = "internal"); setwd(o)          # one file per member (first pilot) or per member and dose
writeLines('{"run_set": "s1"}', file.path(D, "MANIFEST.json")); writeLines("a", file.path(D, "ensemble_climate_effect.csv"))
f <- list.files(D); writeLines(paste0(vapply(file.path(D, f), .sha256_file, ""), "  ", f), file.path(D, "SHA256SUMS"))
G <- tempfile("get_")
test("a run set is uploaded, checksums last", { store_transient_runs(D, od); stopifnot(tail(ups, 1) == "SHA256SUMS", length(ups) == 5) })
test("a stored set is never overwritten", expect_error(store_transient_runs(D, od), "never overwritten"))
test("an interrupted upload continues", { unlink(file.path(R, TRANSIENT_OD_ROOT, "s1", c("SHA256SUMS", "MANIFEST.json"))); ups <<- character(); store_transient_runs(D, od); stopifnot(setequal(ups, c("SHA256SUMS", "MANIFEST.json"))) })
test("tables come without the daily files", { get_transient_runs("s1", dest = G, od = od); stopifnot(!file.exists(file.path(G, "daily_ens01.tar")), file.exists(file.path(G, "ensemble_climate_effect.csv"))) })
test("daily files come on request and can be read", { get_transient_runs("s1", daily = "ens01", dest = G, od = od); stopifnot(read_transient_daily(G, "ens01", "control", "D1")$tp == 20.5) })
test("files per member and dose are found by member or by dose", { for (k in c("ens02", "ens02_D2")) { g <- tempfile(); get_transient_runs("s1", daily = k, dest = g, od = od)
  stopifnot(read_transient_daily(g, "ens02", "control", "D2")$tp == 20.5, !file.exists(file.path(g, "daily_ens01.tar"))) }; expect_error(get_transient_runs("s1", daily = "ens02_D1", dest = G, od = od), "not in") })
test("a missing run is reported", expect_error(read_transient_daily(G, "ens01", "nodelta", "D1"), "no run"))
test("a changed file is caught before upload", { writeLines("b", file.path(D, "ensemble_climate_effect.csv")); expect_error(store_transient_runs(D, od), "damaged") })
cat(if (.fails) paste(.fails, "failed\n") else "All passed\n"); quit(status = as.integer(.fails > 0))
